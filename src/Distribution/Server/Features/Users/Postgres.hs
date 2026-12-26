{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Users.Postgres
  ( postgresStore
  ) where

import qualified Distribution.Server.Features.Users.Store as Store
import Distribution.Server.Framework
import Distribution.Server.Users.AuthToken (parseAuthToken, renderAuthToken)
import qualified Distribution.Server.Users.Group as Group
import Distribution.Server.Users.Types
import Distribution.Server.Users.Users
    ( ErrDeletedUser(..), ErrNoSuchUserId(..), ErrTokenNotOwned(..), ErrUserNameClash(..) )

import Distribution.Simple.Utils (lowercase)

import Data.Int (Int32)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as Vec
import Database.PostgreSQL.Simple (Only(..))
import qualified Database.PostgreSQL.Simple as PG
import Database.PostgreSQL.Simple.Types (PGArray(..))

postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.lookupUserId = \uid -> liftIO $ fmap snd . listToMaybe <$>
            dbSelectUsers pool "user_id = ?" (Only (userIdToInt uid))
        , Store.lookupUserName = \(UserName uname) -> liftIO $ listToMaybe <$>
            dbSelectUsers pool "user_name = ? AND status <> 'deleted'" (Only (T.pack uname))
        , Store.lookupUserIds = \uids -> liftIO $ Map.fromList <$>
            dbSelectUsers pool "user_id = ANY (?)" (Only (PGArray (map userIdToInt uids)))
        , Store.lookupAuthToken = \token -> liftIO $ listToMaybe <$>
            dbSelectUsers pool "user_id IN (SELECT user_id FROM authtokens WHERE token = ?)"
              (Only (renderAuthToken token))
        , Store.enumerateAllUsers = liftIO $ dbSelectUsers pool "TRUE" ()
        , Store.enumerateActiveUsers = liftIO $ dbSelectUsers pool "status <> 'deleted'" ()
          -- User names are ASCII, so @lower@ agrees with 'lowercase'
        , Store.searchUserNames = \terms -> liftIO $
            dbSelectUsers pool
              "EXISTS (SELECT FROM unnest(?::TEXT[]) AS term WHERE strpos(lower(user_name), term) > 0)"
              (Only (PGArray (map (T.pack . lowercase) terms)))
        , Store.addUser = \uname (UserAuth (PasswdHash hash)) -> liftIO $
            dbAddUser pool uname "enabled" (Just (T.pack hash))
        , Store.addDisabledUser = \uname -> liftIO $ dbAddUser pool uname "disabled" Nothing
        , Store.setUserEnabledStatus = \uid enabled -> liftIO $ dbSetUserEnabledStatus pool uid enabled
        , Store.deleteUser = liftIO . dbDeleteUser pool
        , Store.setUserAuth = \uid auth -> liftIO $ dbSetUserAuth pool uid auth
        , Store.addAuthToken = \uid token description -> liftIO $ dbAddAuthToken pool uid token description
        , Store.revokeAuthToken = \uid token -> liftIO $ dbRevokeAuthToken pool uid token
        , Store.getAdminList = liftIO $ dbGetAdminList pool
        , Store.addAdmin = liftIO . dbAddAdmin pool
        , Store.removeAdmin = liftIO . dbRemoveAdmin pool
        }
    }

userIdToInt :: UserId -> Int32
userIdToInt (UserId uid) = fromIntegral uid

------------------------------------------------------------------------
-- Queries
--

-- | The users that satisfy a condition on a row of @users@, ordered by id.
dbSelectUsers :: PG.ToRow q => PgConnection -> PG.Query -> q -> IO [(UserId, UserInfo)]
dbSelectUsers pool condition params = runPgStatement pool $
    map toUser <$> pgQuery
      ("SELECT user_id, user_name, status, auth_info,\
       \ ARRAY(SELECT t.token FROM authtokens t WHERE t.user_id = users.user_id ORDER BY t.token),\
       \ ARRAY(SELECT t.description FROM authtokens t WHERE t.user_id = users.user_id ORDER BY t.token)\
       \ FROM users WHERE " <> condition <> " ORDER BY user_id") params
  where
    toUser :: (Int32, Text, Text, Maybe Text, Vec.Vector Text, Vec.Vector Text) -> (UserId, UserInfo)
    toUser (uid, name, status, hash, tokens, descriptions) =
      ( UserId (fromIntegral uid)
      , UserInfo
          { userName   = UserName (T.unpack name)
          , userStatus = toStatus status (UserAuth . PasswdHash . T.unpack <$> hash)
          , userTokens = Map.fromList
              [ (token, description)
              | (Right token, description) <-
                  zip (map parseAuthToken (Vec.toList tokens)) (Vec.toList descriptions) ]
          } )

    toStatus :: Text -> Maybe UserAuth -> UserStatus
    toStatus "enabled"  (Just auth) = AccountEnabled auth
    toStatus "enabled"  Nothing     = AccountEnabled (UserAuth (PasswdHash ""))
    toStatus "disabled" mauth       = AccountDisabled mauth
    toStatus _          _           = AccountDeleted

------------------------------------------------------------------------
-- Updates
--

-- | Add a user with the next id, unless there is an active user of that name.
dbAddUser :: PgConnection -> UserName -> Text -> Maybe Text -> IO (Either ErrUserNameClash UserId)
dbAddUser pool (UserName name) status hash = runPgTx pool $ do
  rows <- pgQuery
    "INSERT INTO users (user_id, user_name, status, auth_info)\
    \ SELECT coalesce(max(user_id) + 1, 0), ?, ?, ? FROM users\
    \ ON CONFLICT (user_name) WHERE status <> 'deleted' DO NOTHING\
    \ RETURNING user_id"
    (T.pack name, status, hash)
  return $ case rows :: [Only Int32] of
    Only uid : _ -> Right (UserId (fromIntegral uid))
    []           -> Left ErrUserNameClash

-- | A disabled user without a password cannot be enabled, which counts as
-- being deleted.
dbSetUserEnabledStatus :: PgConnection -> UserId -> Bool -> IO (Maybe (Either ErrNoSuchUserId ErrDeletedUser))
dbSetUserEnabledStatus pool uid enabled = updateActiveUser pool uid $
  if enabled
    then pgExecute
           "UPDATE users SET status = 'enabled'\
           \ WHERE user_id = ? AND (status = 'enabled' OR status = 'disabled' AND auth_info IS NOT NULL)"
           (Only (userIdToInt uid))
    else pgExecute
           "UPDATE users SET status = 'disabled' WHERE user_id = ? AND status <> 'deleted'"
           (Only (userIdToInt uid))

dbSetUserAuth :: PgConnection -> UserId -> UserAuth -> IO (Maybe (Either ErrNoSuchUserId ErrDeletedUser))
dbSetUserAuth pool uid (UserAuth (PasswdHash hash)) = updateActiveUser pool uid $
  pgExecute "UPDATE users SET auth_info = ? WHERE user_id = ? AND status <> 'deleted'"
    (T.pack hash, userIdToInt uid)

-- | Run an update of a user that leaves alone those it does not apply to, and
-- find out why if it changed none.
updateActiveUser :: PgConnection -> UserId -> PgTx Int -> IO (Maybe (Either ErrNoSuchUserId ErrDeletedUser))
updateActiveUser pool uid update = runPgTx pool $ do
  updated <- update
  if updated > 0
    then return Nothing
    else do
      exists <- userExists uid
      return $ Just $ if exists then Right ErrDeletedUser else Left ErrNoSuchUserId

userExists :: UserId -> PgTx Bool
userExists uid = any fromOnly <$>
  pgQuery "SELECT EXISTS (SELECT FROM users WHERE user_id = ?)" (Only (userIdToInt uid))

dbDeleteUser :: PgConnection -> UserId -> IO (Maybe ErrNoSuchUserId)
dbDeleteUser pool uid = runPgStatement pool $ do
  deleted <- pgExecute "UPDATE users SET status = 'deleted', auth_info = NULL WHERE user_id = ?"
    (Only (userIdToInt uid))
  return $ if deleted > 0 then Nothing else Just ErrNoSuchUserId

dbAddAuthToken :: PgConnection -> UserId -> AuthToken -> Text -> IO (Maybe ErrNoSuchUserId)
dbAddAuthToken pool uid token description = runPgStatement pool $ do
  added <- pgExecute
    "INSERT INTO authtokens (user_id, token, description)\
    \ SELECT user_id, ?, ? FROM users WHERE user_id = ?\
    \ ON CONFLICT (user_id, token) DO UPDATE SET description = excluded.description"
    (renderAuthToken token, description, userIdToInt uid)
  return $ if added > 0 then Nothing else Just ErrNoSuchUserId

dbRevokeAuthToken :: PgConnection -> UserId -> AuthToken -> IO (Maybe (Either ErrNoSuchUserId ErrTokenNotOwned))
dbRevokeAuthToken pool uid token = runPgTx pool $ do
  revoked <- pgExecute "DELETE FROM authtokens WHERE user_id = ? AND token = ?"
    (userIdToInt uid, renderAuthToken token)
  if revoked > 0
    then return Nothing
    else do
      exists <- userExists uid
      return $ Just $ if exists then Right ErrTokenNotOwned else Left ErrNoSuchUserId

------------------------------------------------------------------------
-- Admins
--

dbGetAdminList :: PgConnection -> IO Group.UserIdSet
dbGetAdminList pool = runPgStatement pool $ do
  rows <- pgQuery "SELECT user_id FROM admins" ()
  return $ Group.fromList [ UserId (fromIntegral uid) | Only uid <- rows :: [Only Int32] ]

dbAddAdmin :: PgConnection -> UserId -> IO ()
dbAddAdmin pool uid = runPgStatement pool $ void $
  pgExecute "INSERT INTO admins (user_id) VALUES (?) ON CONFLICT DO NOTHING" (Only (userIdToInt uid))

dbRemoveAdmin :: PgConnection -> UserId -> IO ()
dbRemoveAdmin pool uid = runPgStatement pool $ void $
  pgExecute "DELETE FROM admins WHERE user_id = ?" (Only (userIdToInt uid))

{-# LANGUAGE FlexibleContexts, TypeFamilies #-}
{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Users.Backup (
    -- Importing user data
    usersRestore,
    groupBackup,
    -- Exporting user data
    usersBackup,
    groupToBackup
  ) where

import qualified Distribution.Server.Users.Users as Users
import Distribution.Server.Users.Users (Users)
import Distribution.Server.Users.UserIdSet (UserIdSet)
import qualified Distribution.Server.Users.UserIdSet as UserIdSet
import Distribution.Server.Users.Types
import qualified Distribution.Server.Framework.Auth as Auth

import Distribution.Server.Framework.BackupDump
import Distribution.Server.Framework.BackupRestore
import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as M


usersTable, authTokensTable :: Table
usersTable      = Table "users" ["user_id", "user_name", "status", "auth_info"]
authTokensTable = Table "authtokens" ["user_id", "token", "description"]

-- Import for the user database
usersRestore :: RestoreBackup Users
usersRestore = restoreTables Users.emptyUsers
    [ (usersTable, addUserRow)
    , (authTokensTable, addAuthTokenRow)
    ]

addUserRow :: Record -> Users -> Restore Users
addUserRow [idStr, nameStr, status, authStr] users = do
    uid   <- parseText "user id"   idStr
    uname <- parseText "user name" nameStr
    auth  <- parseNullable (return . UserAuth . PasswdHash . BS8.unpack) authStr
    ustatus <- case (status, auth) of
      ("enabled", Just uauth) -> return (AccountEnabled uauth)
      ("disabled", _)         -> return (AccountDisabled auth)
      ("deleted", Nothing)    -> return AccountDeleted
      _                       -> fail $ "Invalid status or auth_info for user " ++ show idStr
    insertUser users uid $ UserInfo uname ustatus M.empty
addUserRow row _ = badRow usersTable row

insertUser :: Users -> UserId -> UserInfo -> Restore Users
insertUser users uid uinfo =
    case Users.insertUserAccount uid uinfo users of
        Left (Left Users.ErrUserIdClash)    -> fail $ "duplicate user id " ++ display uid
        Left (Right Users.ErrUserNameClash) -> fail $ "duplicate user name " ++ display (userName uinfo)
        Right users'                        -> return users'

addAuthTokenRow :: Record -> Users -> Restore Users
addAuthTokenRow [idStr, tokenStr, descr] users = do
    uid   <- parseText "user id"    idStr
    token <- parseText "auth token" tokenStr
    case Users.addAuthToken uid token (fieldText descr) users of
      Right users' -> return users'
      Left Users.ErrNoSuchUserId ->
        fail $ "auth token for non-existent user id " ++ display uid
addAuthTokenRow row _ = badRow authTokensTable row

-- A single group: a table of user ids
groupTable :: String -> Table
groupTable name = Table name ["user_id"]

groupBackup :: String -> RestoreBackup UserIdSet
groupBackup name = restoreTables UserIdSet.empty [(groupTable name, addMember)]
  where
    addMember [idStr] group = do
        uid <- parseText "user id" idStr
        return (UserIdSet.insert uid group)
    addMember row _ = badRow (groupTable name) row

groupToBackup :: String -> UserIdSet -> BackupEntry
groupToBackup name uidset =
    tableToBackup (groupTable name) [ [BS8.pack (display uid)] | uid <- UserIdSet.toList uidset ]

-------------------------------------------------- Exporting

usersBackup :: BackupType -> Users -> [BackupEntry]
usersBackup backuptype users =
  [ tableToBackup usersTable
      [ [ BS8.pack (display uid)
        , BS8.pack (display (userName uinfo))
        , infoToStatus uinfo
        , nullable BS8.pack (infoToAuth uinfo)
        ]
      | (uid, uinfo) <- Users.enumerateAllUsers users ]
  , tableToBackup authTokensTable
      [ [ BS8.pack (display uid)
        , BS8.pack (display token)
        , textField descr
        ]
      | backuptype == FullBackup
      , (uid, uinfo)   <- Users.enumerateAllUsers users
      , (token, descr) <- M.toList (userTokens uinfo) ]
  ]
  where
    -- one of "enabled" "disabled" or "deleted"
    infoToStatus :: UserInfo -> BS8.ByteString
    infoToStatus userInfo = case userStatus userInfo of
        AccountEnabled  _ -> "enabled"
        AccountDisabled _ -> "disabled"
        AccountDeleted    -> "deleted"

    infoToAuth :: UserInfo -> Maybe String
    infoToAuth userInfo = case userStatus userInfo of
        AccountEnabled        auth  -> Just (authHash userInfo auth)
        AccountDisabled (Just auth) -> Just (authHash userInfo auth)
        _                           -> Nothing

    authHash :: UserInfo -> UserAuth -> String
    authHash userInfo (UserAuth (PasswdHash hash))
      | backuptype == FullBackup = hash
      | otherwise                =
          let PasswdHash testHash = Auth.newPasswdHash Auth.hackageRealm
                                      (userName userInfo) (PasswdPlain "test")
          in testHash

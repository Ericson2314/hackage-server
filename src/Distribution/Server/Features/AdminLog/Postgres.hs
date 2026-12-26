{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DeriveGeneric         #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StandaloneDeriving    #-}
{-# LANGUAGE TypeFamilies          #-}

module Distribution.Server.Features.AdminLog.Postgres
  ( postgresStore
  ) where

import Distribution.Server.Util.Parse (packUTF8, unpackUTF8)
import Distribution.Server.Features.AdminLog.Store
import Distribution.Server.Features.AdminLog.Types
import Distribution.Server.Users.Types (UserId(..))
import Distribution.Server.Framework

import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import Data.Int (Int32, Int64)
import Database.Beam
import Database.Beam.Postgres
import qualified Data.Text as T
import qualified Data.ByteString.Lazy.Char8 as BS

postgresStore :: PgConnection -> IO Backend
postgresStore pool =
  pure Backend {
      backendStore = Store {
          getAdminLog = liftIO $ dbGetAdminLog pool
        , adminLogBetween = \earlier later -> liftIO $ dbAdminLogBetween pool earlier later
        , addAdminLog = \(ts, uid, action, reason) -> liftIO $ dbAddAdminLogEntry pool ts uid action reason
        }
    }

------------------------------------------------------------------------
-- Beam table for AdminLog

data AdminLogEntryT f = AdminLogEntryRow
  { _aleId                :: C f Int64
  , _aleTimestamp         :: C f UTCTime
  , _aleUserId            :: C f Int32
  , _aleActionType        :: C f T.Text
  , _aleActionTargetUserId :: C f Int32
  , _aleGroup             :: C f T.Text
  , _aleReason            :: C f T.Text
  } deriving (Generic, Beamable)

instance Table AdminLogEntryT where
  data PrimaryKey AdminLogEntryT f =
    AdminLogEntryId (C f Int64)
    deriving (Generic, Beamable)
  primaryKey r = AdminLogEntryId (_aleId r)

deriving instance Show (AdminLogEntryT Identity)

data AdminLogDb f = AdminLogDb
  { _adminLogEntries :: f (TableEntity AdminLogEntryT)
  } deriving (Generic, Database Postgres)

adminLogDb :: DatabaseSettings Postgres AdminLogDb
adminLogDb = defaultDbSettings `withDbModification`
  AdminLogDb (setEntityName "admin_log" <>
              modifyTableFields tableModification
                { _aleId                 = "id"
                , _aleTimestamp          = "timestamp"
                , _aleUserId             = "actor_user_id"
                , _aleActionType         = "action_type"
                , _aleActionTargetUserId = "target_user_id"
                , _aleGroup              = "group_description"
                , _aleReason             = "reason"
                })

adminLogEntriesTable :: DatabaseEntity Postgres AdminLogDb (TableEntity AdminLogEntryT)
adminLogEntriesTable = _adminLogEntries adminLogDb

loadAdminLog :: PgTx [(UTCTime, UserId, AdminAction, BS.ByteString)]
loadAdminLog = do
  rows <- beamTx $
    runSelectReturningList $ select $
      orderBy_ (\r -> desc_ (_aleId r)) $
        all_ adminLogEntriesTable
  return (map rowToEntry rows)

rowToEntry :: AdminLogEntryT Identity -> (UTCTime, UserId, AdminAction, BS.ByteString)
rowToEntry (AdminLogEntryRow _id ts uid at target group reason) =
    (ts, UserId (fromIntegral uid), action, packUTF8 (T.unpack reason))
  where
    action = case actionFromFields at (UserId (fromIntegral target)) group of
      Just a  -> a
      Nothing -> error $ "Invalid admin log entry: " ++ show (at, target, group)

------------------------------------------------------------------------
-- Direct database operations (no MVar, no event sourcing)
--

-- | Get the full admin log
dbGetAdminLog :: PgConnection -> IO [(UTCTime, UserId, AdminAction, BS.ByteString)]
dbGetAdminLog pool = runPgStatement pool loadAdminLog

-- | Entries logged after the first time and no later than the second, newest
-- first
dbAdminLogBetween :: PgConnection -> UTCTime -> UTCTime -> IO [(UTCTime, UserId, AdminAction, BS.ByteString)]
dbAdminLogBetween pool earlier later = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $
      orderBy_ (\r -> desc_ (_aleId r)) $
        filter_ (\r -> _aleTimestamp r >. val_ earlier &&. _aleTimestamp r <=. val_ later) $
          all_ adminLogEntriesTable
  return (map rowToEntry rows)

-- | Add a single admin log entry
dbAddAdminLogEntry :: PgConnection -> UTCTime -> UserId -> AdminAction -> BS.ByteString -> IO ()
dbAddAdminLogEntry pool ts (UserId uid) action reason = do
  let (at, UserId target, group) = actionToFields action
  runBeamPg pool $
    runInsert $ insert adminLogEntriesTable $ insertExpressions
      [AdminLogEntryRow default_ (val_ ts) (val_ (fromIntegral uid))
                        (val_ at) (val_ (fromIntegral target)) (val_ group) (val_ (T.pack (unpackUTF8 reason)))]


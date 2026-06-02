{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.AdminLog.Backup (
    adminLogToExport,
    restoreAdminLogBackup
  ) where

import Distribution.Server.Features.AdminLog.Types
import qualified Distribution.Server.Features.AdminLog.State as State
import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Util.Parse (packUTF8, unpackUTF8)

import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8

adminLogTable :: Table
adminLogTable = Table "admin_log"
    ["timestamp", "actor_user_id", "action_type", "target_user_id", "group_description", "reason"]

-- | The log has its newest entry first, but the table's ids count up from the
-- oldest one, so that is the order of the rows.
adminLogToExport :: State.AdminLog -> [BackupEntry]
adminLogToExport (State.AdminLog entries) =
    [ tableToBackup adminLogTable
        [ [ formatUTCTime time
          , BS8.pack (display actor)
          , textField actionType
          , BS8.pack (display target)
          , textField group
          , stringField (unpackUTF8 reason)
          ]
        | (time, actor, action, reason) <- reverse entries
        , let (actionType, target, group) = actionToFields action ]
    ]

restoreAdminLogBackup :: RestoreBackup State.AdminLog
restoreAdminLogBackup = restoreTables (State.AdminLog []) [(adminLogTable, addRow)]
  where
    addRow row@[timeStr, actorStr, actionType, targetStr, group, reason] (State.AdminLog entries) = do
      time   <- parseUTCTime "timestamp" timeStr
      actor  <- parseText "actor user id" actorStr
      target <- parseText "target user id" targetStr
      case actionFromFields (fieldText actionType) target (fieldText group) of
        Just action -> return $ State.AdminLog ((time, actor, action, packUTF8 (fieldString reason)) : entries)
        Nothing     -> badRow adminLogTable row
    addRow row _ = badRow adminLogTable row

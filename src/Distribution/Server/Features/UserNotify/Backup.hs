{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.UserNotify.Backup where

import qualified Distribution.Server.Features.UserNotify.Acid as Acid
import Distribution.Server.Features.UserNotify.Types (NotifyPref(..))
import Prelude

import Distribution.Server.Framework.BackupRestore

import qualified Data.Map as Map

import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8

notifyPrefsTable, notifyMetaTable :: Table
notifyPrefsTable = Table "user_notify_prefs"
    [ "user_id", "opt_out", "revision_range", "upload", "maintainer_group"
    , "doc_builder_report", "pending_tags"
    , "dependency_for_maintained", "dependency_trigger_bounds" ]
-- The last time notifications were sent. Without it we would notify users
-- about everything that ever happened.
notifyMetaTable = Table "user_notify_meta" ["last_time"]

userNotifyBackup :: RestoreBackup Acid.NotifyData
userNotifyBackup = restoreTables (Acid.NotifyData (Map.empty, posixSecondsToUTCTime 0))
    [ (notifyPrefsTable, addPref)
    , (notifyMetaTable, setLastTime)
    ]
  where
    addPref [uid,o,rr,ul,g,db,t,dep1,dep2] (Acid.NotifyData (prefs, lastTime)) = do
        puid <- parseText "user id" uid
        po <- parseRead "notify opt out" o
        prr <- parseRead "notify revsion" rr
        pul <- parseRead "notify upload" ul
        pg <- parseRead "notify group mod" g
        pd <- parseRead "notify docbuilder" db
        pt <- parseRead "notify pending tags" t
        pdep1 <- parseRead "notify dependency for maintained" dep1
        pdep2 <- parseRead "notify dependency trigger bounds" dep2
        return $ Acid.NotifyData (Map.insert puid (NotifyPref po prr pul pg pd pt pdep1 pdep2) prefs, lastTime)
    addPref row _ = badRow notifyPrefsTable row

    setLastTime [timeStr] (Acid.NotifyData (prefs, _)) = do
        lastTime <- parseUTCTime "last notification time" timeStr
        return $ Acid.NotifyData (prefs, lastTime)
    setLastTime row _ = badRow notifyMetaTable row

notifyDataToExport :: Acid.NotifyData -> [BackupEntry]
notifyDataToExport (Acid.NotifyData (tbl, lastTime)) =
    [ tableToBackup notifyPrefsTable
        [ [ BS8.pack (display uid)
          , BS8.pack (show (notifyOptOut np))
          , BS8.pack (show (notifyRevisionRange np))
          , BS8.pack (show (notifyUpload np))
          , BS8.pack (show (notifyMaintainerGroup np))
          , BS8.pack (show (notifyDocBuilderReport np))
          , BS8.pack (show (notifyPendingTags np))
          , BS8.pack (show (notifyDependencyForMaintained np))
          , BS8.pack (show (notifyDependencyTriggerBounds np))
          ]
        | (uid, np) <- Map.toList tbl ]
    , tableToBackup notifyMetaTable [[formatUTCTime lastTime]]
    ]

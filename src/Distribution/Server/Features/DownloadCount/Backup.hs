{-# LANGUAGE FlexibleContexts, OverloadedStrings #-}
module Distribution.Server.Features.DownloadCount.Backup (
    onDiskBackup
  , onDiskRestore
  , inMemBackup
  , inMemRestore
  ) where

import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Features.DownloadCount.State
import Distribution.Server.Util.CountingMap
import Distribution.Package (PackageIdentifier(..))
import Distribution.Text (display, simpleParse)
import qualified Data.ByteString.Char8 as BS8
import Data.Time.Calendar (Day)

downloadHistoryTable, downloadsTodayTable, downloadsTodayMetaTable :: Table
downloadHistoryTable    = Table "download_history" ["pkg_name", "pkg_version", "day", "count"]
downloadsTodayTable     = Table "downloads_today" ["pkg_name", "pkg_version", "count"]
downloadsTodayMetaTable = Table "downloads_today_meta" ["today"]

onDiskBackup :: OnDiskStats -> [BackupEntry]
onDiskBackup onDisk =
    [ tableToBackup downloadHistoryTable
        [ [BS8.pack (display name), BS8.pack (display version), BS8.pack (display day), BS8.pack (show count)]
        | ((name, (day, version)), count) <- cmToList onDisk ]
    ]

onDiskRestore :: RestoreBackup OnDiskStats
onDiskRestore = restoreTables cmEmpty [(downloadHistoryTable, addRow)]
  where
    addRow :: Record -> OnDiskStats -> Restore OnDiskStats
    addRow [nameStr, versionStr, dayStr, countStr] stats = do
      name    <- parseText "package name" nameStr
      version <- parseText "package version" versionStr
      day     <- parseDay dayStr
      count   <- parseRead "count" countStr
      return (cmInsert (name, (day, version)) count stats)
    addRow row _ = badRow downloadHistoryTable row

inMemBackup :: InMemStats -> [BackupEntry]
inMemBackup (InMemStats day counts) =
    [ tableToBackup downloadsTodayMetaTable [[BS8.pack (display day)]]
    , tableToBackup downloadsTodayTable
        [ [BS8.pack (display (pkgName pkgid)), BS8.pack (display (pkgVersion pkgid)), BS8.pack (show count)]
        | (pkgid, count) <- cmToList counts ]
    ]

inMemRestore :: RestoreBackup InMemStats
inMemRestore = finish `mapFinalize` restoreTables (Nothing, cmEmpty)
    [ (downloadsTodayMetaTable, setDay)
    , (downloadsTodayTable, addCount)
    ]
  where
    setDay [dayStr] (_, counts) = do
      day <- parseDay dayStr
      return (Just day, counts)
    setDay row _ = badRow downloadsTodayMetaTable row

    addCount :: Record -> (Maybe Day, SimpleCountingMap PackageIdentifier) -> Restore (Maybe Day, SimpleCountingMap PackageIdentifier)
    addCount [nameStr, versionStr, countStr] (day, counts) = do
      name    <- parseText "package name" nameStr
      version <- parseText "package version" versionStr
      count   <- parseRead "count" countStr
      return (day, cmInsert (PackageIdentifier name version) count counts)
    addCount row _ = badRow downloadsTodayTable row

    finish (Just day, counts) = return (InMemStats day counts)
    finish (Nothing, _)       = fail "Missing downloads_today_meta.csv"

parseDay :: BS8.ByteString -> Restore Day
parseDay str = case simpleParse (BS8.unpack str) of
    Just day -> return day
    Nothing  -> fail $ "Invalid day: " ++ show str

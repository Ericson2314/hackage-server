{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Upload.Backup (
    maintainerBackup,
    maintToExport
  ) where

import Distribution.Server.Features.Upload.State

import Distribution.Server.Users.UserIdSet (UserIdSet)
import qualified Distribution.Server.Users.UserIdSet as UserIdSet
import Distribution.Server.Framework.BackupRestore

import Distribution.Package
import Distribution.Text
import qualified Data.ByteString.Char8 as BS8

import Data.Map (Map)
import qualified Data.Map as Map

maintainersTable :: Table
maintainersTable = Table "maintainers" ["pkg_name", "user_id"]

maintainerBackup :: RestoreBackup PackageMaintainers
maintainerBackup = PackageMaintainers <$> restoreTables Map.empty [(maintainersTable, addRow)]
  where
    addRow [packageStr, idStr] mains = do
        pkgname <- parseText "package name" packageStr
        uid     <- parseText "user id" idStr
        return (Map.insertWith (\_ -> UserIdSet.insert uid) pkgname (UserIdSet.fromList [uid]) mains)
    addRow row _ = badRow maintainersTable row

maintToExport :: Map PackageName UserIdSet -> BackupEntry
maintToExport pkgmap = tableToBackup maintainersTable
    [ [BS8.pack (display name), BS8.pack (display uid)]
    | (name, uids) <- Map.toList pkgmap
    , uid <- UserIdSet.toList uids ]

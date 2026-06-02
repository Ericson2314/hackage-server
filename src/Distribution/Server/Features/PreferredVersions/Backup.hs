{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.PreferredVersions.Backup
  ( restorePreferredVersions
  , backupPreferredVersions
  ) where

import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Features.PreferredVersions.State
import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map

deprecatedVersionsTable, packageDeprecationsTable, deprecatedPackagesTable, metaTable :: Table
deprecatedVersionsTable  = Table "deprecated_versions" ["pkg_name", "version"]
packageDeprecationsTable = Table "package_deprecations" ["pkg_name"]
deprecatedPackagesTable  = Table "deprecated_packages" ["pkg_name", "replacement"]
metaTable                = Table "preferred_versions_meta" ["migrated_ephemeral_prefs"]

restorePreferredVersions :: RestoreBackup PreferredVersions
restorePreferredVersions = restoreTables (initialPreferredVersions True)
    [ (deprecatedVersionsTable, addDeprecatedVersion)
    , (packageDeprecationsTable, addDeprecation)
    , (deprecatedPackagesTable, addReplacement)
    , (metaTable, setMeta)
    ]
  where
    addDeprecatedVersion [pkgStr, versionStr] st = do
      pkg     <- parseText "package name" pkgStr
      version <- parseText "version" versionStr
      let info = Map.findWithDefault emptyStoredPreferredInfo pkg (preferredMap st)
          info' = info { deprecatedVersions = deprecatedVersions info ++ [version] }
      return st { preferredMap = Map.insert pkg info' (preferredMap st) }
    addDeprecatedVersion row _ = badRow deprecatedVersionsTable row

    addDeprecation [pkgStr] st = do
      pkg <- parseText "package name" pkgStr
      return st { deprecatedMap = Map.insertWith (++) pkg [] (deprecatedMap st) }
    addDeprecation row _ = badRow packageDeprecationsTable row

    addReplacement [pkgStr, replacementStr] st = do
      pkg         <- parseText "package name" pkgStr
      replacement <- parseText "package name" replacementStr
      return st { deprecatedMap = Map.insertWith (flip (++)) pkg [replacement] (deprecatedMap st) }
    addReplacement row _ = badRow deprecatedPackagesTable row

    setMeta [migratedStr] st = do
      migrated <- parseRead "migrated_ephemeral_prefs" migratedStr
      return st { migratedEphemeralPrefs = migrated }
    setMeta row _ = badRow metaTable row

-- | This leaves out the preferred version ranges, which nothing uses any more.
backupPreferredVersions :: PreferredVersions -> [BackupEntry]
backupPreferredVersions st =
    [ tableToBackup deprecatedVersionsTable
        [ [BS8.pack (display pkg), BS8.pack (display version)]
        | (pkg, info) <- Map.toList (preferredMap st)
        , version <- deprecatedVersions info ]
    , tableToBackup packageDeprecationsTable
        [ [BS8.pack (display pkg)] | pkg <- Map.keys (deprecatedMap st) ]
    , tableToBackup deprecatedPackagesTable
        [ [BS8.pack (display pkg), BS8.pack (display replacement)]
        | (pkg, replacements) <- Map.toList (deprecatedMap st)
        , replacement <- replacements ]
    , tableToBackup metaTable
        [ [BS8.pack (show (migratedEphemeralPrefs st))] ]
    ]

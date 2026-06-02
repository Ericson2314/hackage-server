{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Documentation.Acid
  ( acidStore
  ) where

import qualified Distribution.Server.Features.Documentation.State as State
import qualified Distribution.Server.Features.Documentation.Store as Store
import Distribution.Server.Framework
import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Framework.BlobStorage (blobMd5)

import Distribution.Package (PackageIdentifier(..))
import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map

acidStore :: String -> FilePath -> IO Store.Backend
acidStore name stateDir = do
  documentationState <- documentationStateComponent name stateDir
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.hasDocumentation = \pkgid -> queryState documentationState (State.HasDocumentation pkgid)
        , Store.lookupDocumentation = \pkgid -> queryState documentationState (State.LookupDocumentation pkgid)
        , Store.getDocumentationIndex = State.documentation <$> queryState documentationState State.GetDocumentation
        , Store.insertDocumentation = \pkgid blobid -> updateState documentationState (State.InsertDocumentation pkgid blobid)
        , Store.removeDocumentation = \pkgid -> updateState documentationState (State.RemoveDocumentation pkgid)
        }
    , Store.backendState = [abstractAcidStateComponent documentationState]
    }

documentationStateComponent :: String -> FilePath -> IO (StateComponent AcidState State.Documentation)
documentationStateComponent name stateDir = do
  st <- openLocalStateFrom (stateDir </> "db" </> name) State.initialDocumentation
  return StateComponent {
      stateDesc    = "Package documentation"
    , stateHandle  = st
    , getState     = query st State.GetDocumentation
    , putState     = update st . State.ReplaceDocumentation
    , backupState  = \_ -> documentationToExport (documentationTable name)
    , restoreState = documentationRestore (documentationTable name)
    , resetState   = documentationStateComponent name
    }

-- | Documentation of candidates is kept apart from that of published packages.
documentationTable :: String -> Table
documentationTable name = Table table ["pkg_name", "pkg_version", "blob_id"]
  where
    table | name == "documentation-candidates" = "candidate_documentation"
          | otherwise                          = "documentation"

documentationToExport :: Table -> State.Documentation -> [BackupEntry]
documentationToExport table (State.Documentation docs) =
    tableToBackup table
      [ [BS8.pack (display (pkgName pkgid)), BS8.pack (display (pkgVersion pkgid)), BS8.pack (blobMd5 blob)]
      | (pkgid, blob) <- Map.toList docs ]
    -- the table only has the blobs' ids, so include the blobs too
  : [ BackupBlob [display pkgid, "documentation.tar"] blob | (pkgid, blob) <- Map.toList docs ]

documentationRestore :: Table -> RestoreBackup State.Documentation
documentationRestore table = State.Documentation <$> restoreTables Map.empty [(table, addRow)]
  where
    addRow [nameStr, versionStr, blobStr] docs = do
      name    <- parseText "package name" nameStr
      version <- parseText "package version" versionStr
      blob    <- parseBlobId "blob id" blobStr
      return (Map.insert (PackageIdentifier name version) blob docs)
    addRow row _ = badRow table row

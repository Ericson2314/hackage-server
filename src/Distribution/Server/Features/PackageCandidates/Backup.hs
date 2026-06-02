{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.PackageCandidates.Backup where

import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Features.PackageCandidates.State
import Distribution.Server.Features.PackageCandidates.Types
import Distribution.Server.Features.Core.Backup as CoreBackup
import qualified Distribution.Server.Packages.PackageIndex as PackageIndex
import Distribution.Package (PackageId, PackageIdentifier(..), packageName, packageVersion)
import Distribution.Text (display)
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.ByteString.Char8 as BS8

{-------------------------------------------------------------------------------
  Restore backup
-------------------------------------------------------------------------------}

data PartialCandidate = PartialCandidate {
    partialWarnings :: [String]
  , partialPublic   :: Bool
  }

type PartialCandidates = Map PackageId PartialCandidate

restoreCandidates :: RestoreBackup CandidatePackages
restoreCandidates = updateCandidates (PartialIndex Map.empty Nothing) Map.empty

-- We keep the partial packages separate from the rest of the candidate info
-- so that we can reuse more of CoreBackup
updateCandidates :: PartialIndex -> PartialCandidates -> RestoreBackup CandidatePackages
updateCandidates packageIndex@(PartialIndex packageMap _) candidateMap =
  RestoreBackup {
    restoreEntry = \entry -> do
      packageIndex'   <- doPackageImport CoreBackup.candidateTables packageIndex entry
      candidateMap' <- restoreTablesEntry [(candidatesTable, addCandidateRow)] entry candidateMap
      return (updateCandidates packageIndex' candidateMap')
  , restoreFinalize = do
      let combined = combineMaps packageMap candidateMap
      results <- mapM mkCandidate (Map.toList combined)
      return $ CandidatePackages {
          candidateList = PackageIndex.fromList results
          -- If we restore from a back up there can be no pending transactions
          -- so nothing to migrate
        , candidateMigratedPkgTarball = True
        }
  }
  where
    mkCandidate :: (PackageId, (Maybe PartialPkg, Maybe PartialCandidate)) -> Restore CandPkgInfo
    mkCandidate (pkgId, (Just partialPkg, Just partialCand)) = do
      pkg <- CoreBackup.partialToFullPkg (pkgId, partialPkg)
      return CandPkgInfo { candPkgInfo  = pkg
                         , candWarnings = partialWarnings partialCand
                         , candPublic   = partialPublic   partialCand
                         }
    mkCandidate (pkgId, (Nothing, Just _)) =
      fail $ show pkgId ++ ": candidate without corresponding package"
    mkCandidate (pkgId, (Just _, Nothing)) =
      fail $ show pkgId ++ ": not in candidates.csv"
    mkCandidate _ =
      fail "mkCandidate: the impossible happened"

combineMaps :: Ord k => Map k a -> Map k b -> Map k (Maybe a, Maybe b)
combineMaps map1 map2 =
  let map1' = Map.map (\x -> (Just x, Nothing)) map1
      map2' = Map.map (\y -> (Nothing, Just y)) map2
  in Map.unionWith (\e1 e2 -> (fst e1, snd e2)) map1' map2'

candidatesTable :: Table
candidatesTable = Table "candidates"
    ["pkg_name", "pkg_version", "is_public", "warnings", "migrated_pkg_tarball"]

addCandidateRow :: Record -> PartialCandidates -> Restore PartialCandidates
-- There can be no pending migration in a backup: see 'restoreFinalize' above
addCandidateRow [nameStr, versionStr, public, warnings, _migrated] candidates = do
    pkgId <- PackageIdentifier <$> parseText "package name" nameStr
                               <*> parseText "package version" versionStr
    isPublic <- parseRead "is_public" public
    let partial = PartialCandidate { partialWarnings = map fieldString (parsePgArray warnings)
                                   , partialPublic   = isPublic
                                   }
    return (Map.insert pkgId partial candidates)
addCandidateRow row _ = badRow candidatesTable row

{-------------------------------------------------------------------------------
  Create backup
-------------------------------------------------------------------------------}

backupCandidates :: CandidatePackages -> [BackupEntry]
backupCandidates st =
    tableToBackup candidatesTable
      [ [ BS8.pack (display (packageName candidate))
        , BS8.pack (display (packageVersion candidate))
        , BS8.pack (show (candPublic candidate))
        , toPgArray (map stringField (candWarnings candidate))
        , "True"
        ]
      | candidate <- candidates ]
  : CoreBackup.packagesToExport CoreBackup.candidateTables (map candPkgInfo candidates)
  where
    candidates = PackageIndex.allPackages (candidateList st)

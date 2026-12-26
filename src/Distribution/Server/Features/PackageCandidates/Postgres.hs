{-# LANGUAGE OverloadedStrings #-}

-- | Package candidates in PostgreSQL.
--
-- The cabal files and tarballs are stored as those of the main package index
-- are. What is particular to candidates is in the @candidates@ table.
module Distribution.Server.Features.PackageCandidates.Postgres
  ( postgresStore
  ) where

import Distribution.Server.Features.Core.Postgres
    ( PkgTables(..), deletePkgInfo, insertPkgInfo, nameText, parsePackageId, selectPkgInfos, versionText )
import qualified Distribution.Server.Features.PackageCandidates.Store as Store
import Distribution.Server.Features.PackageCandidates.Types
import Distribution.Server.Framework (PgConnection, liftIO, runPgSnapshot, runPgStatement, runPgTx)
import Distribution.Server.Framework.PgTx (PgTx, pgExecute, pgQuery)
import Distribution.Server.Packages.Types

import Distribution.Package

import Control.Monad (void)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Vector as Vec
import Database.PostgreSQL.Simple (Only(..))
import qualified Database.PostgreSQL.Simple as PG
import Database.PostgreSQL.Simple.Types (PGArray(..))
postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.lookupCandidateName = \pkgname -> liftIO $
            dbSelectCandidates pool "pkg_name = ?" (Only (nameText pkgname))
        , Store.lookupCandidateId = \pkgid -> liftIO $ listToMaybe <$>
            dbSelectCandidates pool "pkg_name = ? AND pkg_version = ?"
              (nameText (packageName pkgid), versionText pkgid)
        , Store.allCandidates = liftIO $ dbSelectCandidates pool "TRUE" ()
        , Store.candidateTarballIsMigrated = liftIO $ dbCandidateTarballIsMigrated pool
        , Store.setCandidateTarballMigrated = liftIO $ dbSetCandidateTarballMigrated pool
        , Store.addCandidate = liftIO . dbAddCandidate pool
        , Store.deleteCandidate = liftIO . dbDeleteCandidate pool
        , Store.deleteCandidates = liftIO . dbDeleteCandidates pool
        , Store.updateCandidatePkgInfo = \pkgid pkginfo -> liftIO $ dbUpdateCandidatePkgInfo pool pkgid pkginfo
        }
    }

candidatePkgTables :: PkgTables
candidatePkgTables = PkgTables "candidate_uploads" "candidate_tarballs"

-- | The candidates that satisfy a condition on @pkg_name@ and @pkg_version@,
-- ordered by name and then by version.
dbSelectCandidates :: PG.ToRow q => PgConnection -> PG.Query -> q -> IO [CandPkgInfo]
dbSelectCandidates pool condition params = runPgSnapshot pool $ do
  rows <- pgQuery
    ("SELECT pkg_name, pkg_version, warnings, is_public FROM candidates WHERE " <> condition) params
  pkginfos <- selectPkgInfos candidatePkgTables condition params
  let candidates = Map.fromList
        [ (parsePackageId name version, (Vec.toList warnings, public))
        | (name, version, warnings, public) <- rows ]
  return
    [ CandPkgInfo { candPkgInfo = pkginfo, candWarnings = map Text.unpack warnings, candPublic = public }
    | pkginfo <- pkginfos
    , Just (warnings, public) <- [Map.lookup (pkgInfoId pkginfo) candidates] ]

-- | Add a candidate, in place of the one with the same version if there is one.
dbAddCandidate :: PgConnection -> CandPkgInfo -> IO ()
dbAddCandidate pool candidate = runPgTx pool $ do
  let pkgid = candInfoId candidate
  deletePkgInfo candidatePkgTables pkgid
  insertPkgInfo candidatePkgTables (candPkgInfo candidate)
  void $ pgExecute
    "INSERT INTO candidates (pkg_name, pkg_version, warnings, is_public, migrated_pkg_tarball)\
    \ VALUES (?, ?, ?::TEXT[], ?, TRUE)\
    \ ON CONFLICT (pkg_name, pkg_version) DO UPDATE\
    \   SET warnings = excluded.warnings, is_public = excluded.is_public"
    ( nameText (packageName pkgid), versionText pkgid
    , PGArray (map Text.pack (candWarnings candidate)), candPublic candidate )

dbDeleteCandidate :: PgConnection -> PackageId -> IO ()
dbDeleteCandidate pool pkgid =
  deleteCandidatesWhere pool "pkg_name = ? AND pkg_version = ?"
    (nameText (packageName pkgid), versionText pkgid)

-- | Delete every candidate of a package.
dbDeleteCandidates :: PgConnection -> PackageName -> IO ()
dbDeleteCandidates pool pkgname =
  deleteCandidatesWhere pool "pkg_name = ?" (Only (nameText pkgname))

deleteCandidatesWhere :: PG.ToRow q => PgConnection -> PG.Query -> q -> IO ()
deleteCandidatesWhere pool condition params = runPgTx pool $
    mapM_ deleteFrom ["candidates", uploadsTable candidatePkgTables, tarballsTable candidatePkgTables]
  where
    deleteFrom :: PG.Query -> PgTx ()
    deleteFrom table = void $ pgExecute ("DELETE FROM " <> table <> " WHERE " <> condition) params

-- | Replace the package info of a candidate. Returns whether it exists.
dbUpdateCandidatePkgInfo :: PgConnection -> PackageId -> PkgInfo -> IO Bool
dbUpdateCandidatePkgInfo pool pkgid pkginfo = runPgTx pool $ do
  rows <- pgQuery "SELECT pkg_name FROM candidates WHERE pkg_name = ? AND pkg_version = ?"
    (nameText (packageName pkgid), versionText pkgid)
  case rows :: [Only Text] of
    [] -> return False
    _  -> do
      deletePkgInfo candidatePkgTables pkgid
      insertPkgInfo candidatePkgTables pkginfo
      return True

dbCandidateTarballIsMigrated :: PgConnection -> IO Bool
dbCandidateTarballIsMigrated pool = runPgStatement pool $
  all fromOnly <$> pgQuery "SELECT coalesce(bool_and(migrated_pkg_tarball), TRUE) FROM candidates" ()

dbSetCandidateTarballMigrated :: PgConnection -> IO ()
dbSetCandidateTarballMigrated pool = runPgStatement pool $
  void $ pgExecute "UPDATE candidates SET migrated_pkg_tarball = TRUE WHERE NOT migrated_pkg_tarball" ()

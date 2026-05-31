module Distribution.Server.Features.Core.Acid
  ( acidStore
  ) where

import Distribution.Server.Features.Core.Db
import Distribution.Server.Features.Core.Store
import qualified Distribution.Server.Features.Core.State as Acid
import Distribution.Server.Features.Security.Migration
import Distribution.Server.Framework
import qualified Distribution.Server.Packages.PackageIndex as PackageIndex
import Distribution.Server.Packages.Types (PkgInfo, pkgLatestUploadTime, pkgNumRevisions, pkgOriginalUploadTime)
import Distribution.Server.Users.Users (Users)

import Distribution.Package (packageId)

import Control.Monad (when)
import Data.Either (isLeft)
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Ord (Down(Down))

acidStore :: ServerEnv -> Verbosity -> PgConnection -> IO Backend
acidStore env verbosity conn = do
  let withIndex :: MonadIO m => (PackageIndex.PackageIndex PkgInfo -> a) -> m a
      withIndex f = liftIO $ f . Acid.packageIndex <$> dbGetPackagesState conn
  pure Backend {
      backendStore = Store {
          getPackagesState       = liftIO $ dbGetPackagesState conn
        , lookupPackageName      = \pkgname -> withIndex (`PackageIndex.lookupPackageName` pkgname)
        , lookupPackageId        = \pkgid -> withIndex (`PackageIndex.lookupPackageId` pkgid)
        , lookupPackageNames     = \pkgnames -> withIndex $ \index ->
                                     Map.fromList [ (pkgname, pkgs)
                                                  | pkgname <- pkgnames
                                                  , let pkgs = PackageIndex.lookupPackageName index pkgname
                                                  , not (null pkgs) ]
        , latestPackages         = withIndex (map NE.last . PackageIndex.allPackagesByNameNE)
        , allPackageNames        = withIndex PackageIndex.allPackageNames
        , allPackageIds          = withIndex (map packageId . PackageIndex.allPackages)
        , countPackages          = withIndex PackageIndex.indexSize
        , latestUploadsBetween   = \earlier later ->
                                     let isBetween pkginfo =
                                           let t = pkgLatestUploadTime pkginfo
                                           in t > earlier && t <= later
                                     in withIndex (filter isBetween . PackageIndex.allPackages)
        , recentPackageVersions  = withIndex $ \index ->
                                     let versions = PackageIndex.allPackages index
                                     in RecentPackageVersions {
                                          recentPackageVersionsUploads =
                                            sortOn (Down . pkgOriginalUploadTime) versions
                                        , recentPackageVersionsRevisions =
                                            sortOn (Down . pkgLatestUploadTime)
                                              . filter ((> 1) . pkgNumRevisions)
                                              $ versions
                                        }
        , addPackage             = \pkginfo uploadinfo username entries ->
                                     liftIO $ dbModifyPackagesState conn (Acid.addPackage3 pkginfo uploadinfo username entries)
        , deletePackage          = \pkgid ->
                                     liftIO $ dbModifyPackagesState conn (Acid.deletePackage pkgid)
        , addPackageRevision     = \pkgid cabalfile uploadinfo username ->
                                     liftIO $ dbModifyPackagesState conn (Acid.addPackageRevision2 pkgid cabalfile uploadinfo username)
        , addPackageTarball      = \pkgid tarball uploadinfo ->
                                     liftIO $ dbModifyPackagesState conn (Acid.addPackageTarball pkgid tarball uploadinfo)
        , setPackageUploader     = \pkgid userid ->
                                     liftIO $ dbModifyPackagesState conn (Acid.setPackageUploader pkgid userid)
        , setPackageUploadTime   = \pkgid time ->
                                     liftIO $ dbModifyPackagesState conn (Acid.setPackageUploadTime pkgid time)
        , addOtherIndexEntry     = \entry ->
                                     liftIO $ dbModifyPackagesState_ conn (Acid.addOtherIndexEntry entry)
        }
    , backendMigrate = migrate env verbosity conn
    }

-- | One-off complex migration
--
-- As part of the support for TUF we made two changes to the state:
--
-- \* We made the index append-only, and added a package update log
--   to support this.
-- \* We changed the PkgTarball data structure to contain BlobInfo rather
--   rather than BlobId; that is, we additionally record the length and
--   SHA256 hash for all blobs.
--
-- Additionally, we now need `package.json` files for all versions of all
-- packages. For new packages we add these when the package is uploaded,
-- but for previously uploaded packages we need to add them.
--
-- Migrating the package tarball info and introducing metadata for
-- pre-existing packages requires a full search through the package DB.
-- Fortunately, since all these changes were introduced at the same time,
-- we can use the check for the existence of the update log to see if we
-- need any other kind of migration.
migrate :: ServerEnv -> Verbosity -> PgConnection -> IO Users -> IO ()
migrate env verbosity conn getUserDb = do
    migrateUpdateLog <- (isLeft . Acid.packageUpdateLog) <$>
                           dbGetPackagesState conn
    when migrateUpdateLog $ do
      -- Migrate Acid.PackagesState (introduce package update log)
      logTiming verbosity "migrating package update log" $ do
        userdb <- getUserDb
        dbModifyPackagesState_ conn (Acid.migrateAddUpdateLog userdb)

      -- Migrate PkgTarball
      logTiming verbosity "migrating PkgTarball" $
        migratePkgTarball_v1_to_v2 env conn

      -- No checkpoint needed — each update writes directly to PostgreSQL
      return ()

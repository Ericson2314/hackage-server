{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Distribution.Server.Features.Core.State (
    -- * DB state
    PackagesState(..)
  , initialPackagesState
  , mkPackageInfo
    -- * Pure state operations (used by db layer)
  , addPackage3
  , deletePackage
  , addPackageRevision2
  , addPackageTarball
  , setPackageUploader
  , setPackageUploadTime
  , updatePackageInfo
  , addOtherIndexEntry
  , migrateAddUpdateLog
  ) where

import Distribution.Server.Prelude

import Distribution.Package
import Distribution.Server.Packages.PackageIndex (PackageIndex)
import qualified Distribution.Server.Packages.PackageIndex as PackageIndex
import Distribution.Server.Packages.Acid ()
import Distribution.Server.Packages.Types
import Distribution.Server.Packages.Index
import Distribution.Server.Users.Types (UserId, UserName(..), UserInfo(..))
import Distribution.Server.Users.Users (Users, lookupUserId)
import Distribution.Server.Framework.MemSize

import Data.Coerce (Coercible, coerce)
import Data.SafeCopy (Migrate(..), base, extension, deriveSafeCopy)
import Data.Time (UTCTime)
import qualified Data.Vector as Vec
import qualified Data.Sequence as Seq
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (toList)
import Data.Sequence (Seq)

---------------------------------- Index of metadata and tarballs
data PackagesState = PackagesState {
    packageIndex      :: !(PackageIndex PkgInfo),
    packageUpdateLog  :: !(Either ExtraFilesUpdateLog (Seq TarIndexEntry))
    -- for the moment the update log is a 'Either', to help with the transition
    -- we can change that later
  }
  deriving (Eq, Show)

-- transient type used for migration which holds the fields for
-- 'ExtraEntry' carried over from 'PackagesState_v1'
type ExtraFilesUpdateLog = [(FilePath,ByteString,UTCTime)]

--TODO:

instance MemSize PackagesState where
    memSize (PackagesState a b) = 2 + memSize2 a b

-- | Initial packages state
--
-- NOTE: If we are starting from a fresh DB, obviously migration is not needed.
-- However, if we are not, but we _are_ starting from an initial DB value, this
-- must mean we are starting a server with an existing DB but no checkpoint. In
-- this case we might have old transactions to replay, so we might have to
-- migrate. The need for migration is indicated by having a 'Left' value for
-- the 'packageUpdateLog'.
--
-- If we failed to migrate these old transactions, two things would go wrong:
--
-- * We would add the 'CabalFileEntry's to the package log, but we would be
--   missing the corresponding TUF entries.
-- * Since the transaction has a 'PkgTarball' as argument, we would end up with
--   migrated 'PkgTarball's in the package DB (that is, 'PkgTarball_v2_v1's),
--   BUT with a non-'Left' update log, so we would fail to notice on start-up
--   that we need to migrate.
initialPackagesState :: Bool -> PackagesState
initialPackagesState freshDB = PackagesState {
    packageIndex     = mempty,
    packageUpdateLog = if freshDB then Right mempty else Left mempty
  }

-- current transaction (takes tar index entries as well)
addPackage3 :: PkgInfo -> UploadInfo -> UserName -> [TarIndexEntry] -> PackagesState -> (Bool, PackagesState)
addPackage3 !pkginfo (UploadInfo timestamp uid) username entries st@(PackagesState pkgindex updatelog) =
    case PackageIndex.lookupPackageId pkgindex (pkgInfoId pkginfo) of
      Just _  -> (False, st)
      Nothing ->
        let pkgindex'   = PackageIndex.insert pkginfo pkgindex
            !pkgentry   = CabalFileEntry (pkgInfoId pkginfo) (MetadataRevIx 0) timestamp uid username
            updatelog'  = fmap (\ul -> foldr (\e s -> s Seq.|> e) ul (pkgentry:entries)) updatelog
        in (True, PackagesState pkgindex' updatelog')

mkPackageInfo :: PackageIdentifier -> CabalFileText -> UploadInfo -> Maybe PkgTarball -> PkgInfo
mkPackageInfo pkgid cabalfile uploadinfo mtarball =
            PkgInfo {
              pkgInfoId            = pkgid,
              pkgMetadataRevisions = Vec.singleton (cabalfile, uploadinfo),
              pkgTarballRevisions  = case mtarball of
                                       Nothing      -> Vec.empty
                                       Just tarball -> Vec.singleton
                                                         (tarball, uploadinfo)
            }

deletePackage :: PackageId -> PackagesState -> (Maybe PkgInfo, PackagesState)
deletePackage pkgid st@(PackagesState pkgindex updatelog) =
    case PackageIndex.lookupPackageId pkgindex pkgid of
      Nothing      -> (Nothing, st)
      Just pkginfo ->
        let pkgindex' = PackageIndex.deletePackageId pkgid pkgindex
        --TODO: reset and rebuild the update log, or at least note that
        -- it has changed, since it'll need to be recompressed
        in (Just pkginfo, PackagesState pkgindex' updatelog)

addPackageRevision2 :: PackageId -> CabalFileText -> UploadInfo -> UserName
                    -> PackagesState -> ((Maybe PkgInfo, PkgInfo), PackagesState)
addPackageRevision2 pkgid cabalfile uploadinfo@(UploadInfo timestamp uid) username (PackagesState pkgindex updatelog) =
    case PackageIndex.lookupPackageId pkgindex pkgid of
      Just pkginfo ->
        let !pkginfo' = pkginfo {
              pkgMetadataRevisions = pkgMetadataRevisions pkginfo
                                     `Vec.snoc` (cabalfile, uploadinfo)
            }
            pkgindex'   = PackageIndex.insert pkginfo' pkgindex
            newrevision = MetadataRevIx $ fromIntegral $ Vec.length (pkgMetadataRevisions pkginfo)
            !pkgentry   = CabalFileEntry pkgid newrevision timestamp uid username
            updatelog'  = fmap (Seq.|> pkgentry) updatelog
        in ((Just pkginfo, pkginfo'), PackagesState pkgindex' updatelog')
      Nothing ->
        let !pkginfo = PkgInfo {
              pkgInfoId            = pkgid,
              pkgMetadataRevisions = Vec.singleton (cabalfile, uploadinfo),
              pkgTarballRevisions  = Vec.empty
            }
            pkgindex'   = PackageIndex.insert pkginfo pkgindex
            !pkgentry   = CabalFileEntry pkgid (MetadataRevIx 0) timestamp uid username
            updatelog'  = fmap (Seq.|> pkgentry) updatelog
        in ((Nothing, pkginfo), PackagesState pkgindex' updatelog')

addPackageTarball :: PackageId -> PkgTarball -> UploadInfo
                  -> PackagesState -> (Maybe (PkgInfo, PkgInfo), PackagesState)
addPackageTarball pkgid tarball uploadinfo =
    alterPackage pkgid $ \pkginfo ->
      pkginfo {
        pkgTarballRevisions = pkgTarballRevisions pkginfo
                              `Vec.snoc` (tarball, uploadinfo)
      }

setPackageUploader :: PackageId -> UserId
                   -> PackagesState -> (Maybe (PkgInfo, PkgInfo), PackagesState)
setPackageUploader pkgid uid =
    alterPackage pkgid $ \pkginfo ->
      let MetadataRevision cabalfile (UploadInfo time _uid) = pkgLatestRevision pkginfo in
      pkginfo {
        pkgMetadataRevisions = Vec.init (pkgMetadataRevisions pkginfo)
                               `Vec.snoc` (cabalfile, UploadInfo time uid)
      }

setPackageUploadTime :: PackageId -> UTCTime
                     -> PackagesState -> (Maybe (PkgInfo, PkgInfo), PackagesState)
setPackageUploadTime pkgid time =
    alterPackage pkgid $ \pkginfo ->
      let MetadataRevision cabalfile (UploadInfo _time uid) = pkgLatestRevision pkginfo in
      pkginfo {
        pkgMetadataRevisions = Vec.init (pkgMetadataRevisions pkginfo)
                               `Vec.snoc` (cabalfile, UploadInfo time uid)
      }

updatePackageInfo :: PackageId -> PkgInfo -> PackagesState -> PackagesState
updatePackageInfo pkgid pkginfo = snd . alterPackage pkgid (const pkginfo)

alterPackage :: PackageId -> (PkgInfo -> PkgInfo)
             -> PackagesState -> (Maybe (PkgInfo, PkgInfo), PackagesState)
alterPackage pkgid alter st@(PackagesState pkgindex updatelog) =
    case PackageIndex.lookupPackageId pkgindex pkgid of
      Nothing      -> (Nothing, st)
      Just pkginfo ->
        let !pkginfo' = alter pkginfo
            pkgindex' = PackageIndex.insert pkginfo' pkgindex
        in (Just (pkginfo, pkginfo'), PackagesState pkgindex' updatelog)

-- | Add entries into the index (other than cabal files)
addOtherIndexEntry :: TarIndexEntry -> PackagesState -> PackagesState
addOtherIndexEntry !extraentry (PackagesState pkgindex updatelog) =
    let updatelog' = fmap (Seq.|> extraentry) updatelog
    in PackagesState pkgindex updatelog'

migrateAddUpdateLog :: Users -> PackagesState -> PackagesState
migrateAddUpdateLog users (PackagesState pkgindex oldlog) =
    let !updatelog = initialUpdateLog (either id mempty oldlog) users pkgindex
    in PackagesState pkgindex (Right updatelog)

-- | Construct the initial update log (migration)
--
-- NOTES:
--
-- * When migrating from V0 'PackagesState's, this creates only the
--   cabal file entries and TUF entries; the extra entries for
--   preferred-versions are created by 'ephemeralPrefsMigration' in
--   the 'PreferredVersions' feature.
-- * When migrating from V1 'PackagesState's we can carry over
--   pre-existing 'preferred-versions' entries from the V1 'PackagesState' log
--   (since that's the only place we keep track of their history for now)
-- * We do this here rather than in the security feature so that this happens
--   before we set up the hook to update the Hackage on package changes
--   (otherwise the index would continuously be updated during this process,
--   which would be far too expensive).
-- * Moreover, this allows us to order the index such that the TUF files are
--   interleaved with the cabal files.
-- * We use a stable sort to make sure that when timestamps are equal,
--   we keep .cabal files together with their TUF .json counterparts.
initialUpdateLog :: ExtraFilesUpdateLog -> Users -> PackageIndex PkgInfo -> Seq TarIndexEntry
initialUpdateLog oldExtras users pkgs =
      Seq.sortBy (comparing entryTimestamp) -- stable sort; see above
    $ Seq.fromList
    $ (extraEntries++)
    $ concatMap entriesForPackage
    $ PackageIndex.allPackages pkgs
  where
    extraEntries :: [TarIndexEntry]
    extraEntries = [ ExtraEntry fp bs t | (fp,bs,t) <- oldExtras ]

    entriesForPackage :: PkgInfo -> [TarIndexEntry]
    entriesForPackage pkgInfo = concat [
          map (entryCabal pkgId) $ vecToList (pkgMetadataRevisions pkgInfo)
        , map (entryTUF   pkgId) $ vecToList (pkgTarballRevisions  pkgInfo)
        ]
      where
        pkgId = pkgInfoId pkgInfo

    entryCabal :: PackageId -> (MetadataRevIx, (a, UploadInfo)) -> TarIndexEntry
    entryCabal pkgId (revNo, (_cabalFile, UploadInfo timestamp uid)) =
        CabalFileEntry pkgId revNo timestamp uid (uidToName uid)

    entryTUF :: PackageId -> (TarballRevIx, (a, UploadInfo)) -> TarIndexEntry
    entryTUF pkgId (revNo, (_tarball, UploadInfo timestamp _uid)) =
        MetadataEntry pkgId revNo timestamp

    uidToName :: UserId -> UserName
    uidToName uid = maybe (UserName "") userName (lookupUserId uid users)

    entryTimestamp :: TarIndexEntry -> UTCTime
    entryTimestamp (CabalFileEntry _ _ timestamp _ _) = timestamp
    entryTimestamp (MetadataEntry  _ _ timestamp    ) = timestamp
    entryTimestamp (ExtraEntry     _ _ timestamp    ) = timestamp

    vecToList :: (Num ix, Enum ix) => Vec.Vector a -> [(ix, a)]
    vecToList = zip [0..] . Vec.toList

------------------------------------------------------------------------------

-- PackagesState v1

type RevisionNo = Int

data TarIndexEntry_v0 =
    CabalFileEntry_v0 !PackageId !RevisionNo !UTCTime !UserName
  | MetadataEntry_v0 !PackageId !RevisionNo !UTCTime
  | ExtraEntry_v0 !FilePath !ByteString !UTCTime
  deriving (Eq, Show)

deriveSafeCopy 0 'base ''TarIndexEntry_v0

data PackagesState_v0 = PackagesState_v0 !(PackageIndex PkgInfo)

deriveSafeCopy 0 'base ''PackagesState_v0

data PackagesState_v1 = PackagesState_v1 {
    packageIndex_v1      :: !(PackageIndex PkgInfo),
    packageUpdateLog_v1  :: !(Maybe (Seq TarIndexEntry_v0))
    -- for the moment the update log is a Maybe, to help with the transition
    -- we can change that later
  }
  deriving (Eq, Show)

instance Migrate PackagesState_v1 where
    type MigrateFrom PackagesState_v1 = PackagesState_v0
    migrate (PackagesState_v0 pkgs) =
      PackagesState_v1 {
        packageIndex_v1     = pkgs,
        packageUpdateLog_v1 = Nothing -- filled in by a more complex migration
      }

deriveSafeCopy 1 'extension ''PackagesState_v1

instance Migrate PackagesState where
    type MigrateFrom PackagesState = PackagesState_v1
    migrate (PackagesState_v1 pkgs ents) =
      PackagesState {
        packageIndex     = pkgs,
        packageUpdateLog = Left [ (fp, bs, t) | ExtraEntry_v0 fp bs t <- maybe [] toList ents ]
           -- filled in by a more complex migration
      }

deriveSafeCopy 2 'extension ''PackagesState


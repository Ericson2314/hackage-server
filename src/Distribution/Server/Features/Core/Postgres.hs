{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Package versions in PostgreSQL: their cabal file revisions, their
-- tarballs, and the log of updates to the index.
--
-- Package candidates are stored in the same way, in tables of their own, so
-- the first part is shared with "Distribution.Server.Features.PackageCandidates.Postgres".
module Distribution.Server.Features.Core.Postgres (
    postgresStore,

    -- * Package versions
    PkgTables(..),
    selectPkgInfos,
    selectManyPkgInfos,
    insertPkgInfo,
    deletePkgInfo,
    nameText,
    versionText,
    parsePackageId,
  ) where

import Distribution.Server.Features.Core.Store
import Distribution.Server.Features.Security.MD5 (md5DigestBytes, md5digestFromBS)
import Distribution.Server.Features.Security.SHA256 (sha256DigestBytes, sha256digestFromBS)
import Distribution.Server.Framework (PgConnection, liftIO, runPgSnapshot, runPgStatement, runPgTx)
import Distribution.Server.Framework.BlobStorage (BlobId, blobIdFromMd5Digest, blobMd5Digest)
import Distribution.Server.Framework.PackageNames (registerPackageIds)
import Distribution.Server.Framework.PgTx (PgTx, pgExecute, pgExecuteMany, pgForEach, pgQuery, pgQueryBatched)
import Distribution.Server.Packages.Index (TarIndexEntry(..))
import Distribution.Server.Packages.Types
import Distribution.Server.Users.Types (UserId(..), UserName(..))

import Distribution.Package
import Distribution.Text (display, simpleParse)

import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int32, Int64)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import qualified Data.Vector as Vec
import Database.PostgreSQL.Simple (Binary(..), Only(..))
import qualified Database.PostgreSQL.Simple as PG
import Database.PostgreSQL.Simple.Types (PGArray(..))

postgresStore :: PgConnection -> IO Backend
postgresStore pool =
  pure Backend {
      backendStore = Store {
          forIndexFiles          = liftIO . dbForIndexFiles pool
        , forLatestRevisions     = liftIO . dbForLatestRevisions pool
        , lookupPackageName      = \pkgname -> liftIO $
                                     dbSelectPackages pool "pkg_name = ?" (Only (nameText pkgname))
        , lookupPackageId        = \pkgid -> liftIO $ listToMaybe <$>
                                     dbSelectPackages pool "pkg_name = ? AND pkg_version = ?"
                                       (nameText (packageName pkgid), versionText pkgid)
        , lookupPackageNames     = \pkgnames -> liftIO $
                                     Map.fromListWith (flip (++)) . map (\pkg -> (packageName pkg, [pkg])) <$>
                                       dbSelectPackages pool "pkg_name = ANY (?)"
                                         (Only (PGArray (map nameText pkgnames)))
        , lookupPackageNameModuloCase = liftIO . dbLookupPackageNameModuloCase pool
        , latestPackages         = liftIO $ dbLatestPackages pool
        , allPackageNames        = liftIO $ dbAllPackageNames pool
        , allPackageIds          = liftIO $ dbAllPackageIds pool
        , countPackages          = liftIO $ dbCountPackages pool
        , latestUploadsBetween   = \earlier later -> liftIO $ dbLatestUploadsBetween pool earlier later
        , latestRevisions        = liftIO $ dbLatestRevisions pool
        , recentPackageVersions  = liftIO $ dbRecentPackageVersions pool
        , addPackage             = \pkginfo uploadinfo username entries expected ->
                                     liftIO $ dbAddPackage pool pkginfo uploadinfo username entries expected
        , deletePackage          = liftIO . dbDeletePackage pool
        , addMirroredRevision    = \pkgid cabalfile uploadinfo username ->
                                     liftIO $ dbAddPackageRevision pool pkgid cabalfile uploadinfo username
        , addPackageRevisionIfLatest = \pkgid expected cabalfile uploadinfo username ->
                                     liftIO $ dbAddPackageRevisionIfLatest pool pkgid expected cabalfile uploadinfo username
        , addPackageTarball      = \pkgid tarball uploadinfo ->
                                     liftIO $ dbAddPackageTarball pool pkgid tarball uploadinfo
        , setPackageUploader     = \pkgid userid -> liftIO $ dbSetPackageUploader pool pkgid userid
        , setPackageUploadTime   = \pkgid time -> liftIO $ dbSetPackageUploadTime pool pkgid time
        , addOtherIndexEntry     = liftIO . dbAddOtherIndexEntry pool
        }
    }

------------------------------------------------------------------------
-- Package versions
--

-- | A pair of tables that hold package versions.
data PkgTables = PkgTables
  { uploadsTable  :: PG.Query -- ^ The revisions of the cabal files
  , tarballsTable :: PG.Query -- ^ The tarballs
  }

nameText :: PackageName -> Text
nameText = Text.pack . display

versionText :: PackageId -> Text
versionText = Text.pack . display . packageVersion

parsePackageName :: Text -> PackageName
parsePackageName t = fromMaybe (mkPackageName (Text.unpack t)) (simpleParse (Text.unpack t))

parsePackageId :: Text -> Text -> PackageId
parsePackageId name version = PackageIdentifier (parsePackageName name) $
  fromMaybe (error $ "invalid version in the database: " ++ show version)
            (simpleParse (Text.unpack version))

blobIdFromBytes :: ByteString -> BlobId
blobIdFromBytes = blobIdFromMd5Digest . md5digestFromBS

blobIdToBytes :: BlobId -> Binary ByteString
blobIdToBytes = Binary . md5DigestBytes . blobMd5Digest

userIdFromInt :: Int32 -> UserId
userIdFromInt = UserId . fromIntegral

userIdToInt :: UserId -> Int32
userIdToInt (UserId uid) = fromIntegral uid

-- | The package versions that satisfy a condition on @pkg_name@ and
-- @pkg_version@, ordered by name and then by version. This takes two queries,
-- so it has to be in a transaction.
selectPkgInfos :: PG.ToRow q => PkgTables -> PG.Query -> q -> PgTx [PkgInfo]
selectPkgInfos = selectPkgInfosWith pgQuery

-- | The same, for when these are a large part of all package versions.
selectManyPkgInfos :: PG.ToRow q => PkgTables -> PG.Query -> q -> PgTx [PkgInfo]
selectManyPkgInfos = selectPkgInfosWith pgQueryBatched

selectPkgInfosWith :: PG.ToRow q => (forall r. PG.FromRow r => PG.Query -> q -> PgTx [r])
                   -> PkgTables -> PG.Query -> q -> PgTx [PkgInfo]
selectPkgInfosWith query tables condition params = do
    uploads <- query
      ("SELECT pkg_name, pkg_version, revision, cabal_file, upload_time, upload_user_id FROM "
        <> uploadsTable tables <> " WHERE " <> condition) params
    tarballs <- query
      ("SELECT pkg_name, pkg_version, revision, tarball_gz_md5, tarball_gz_length, tarball_gz_sha256,\
       \ tarball_md5, upload_time, upload_user_id FROM "
        <> tarballsTable tables <> " WHERE " <> condition) params
    let tarballsOf = Map.fromListWith (++) (map toTarball tarballs)
        uploadsOf  = Map.fromListWith (++) (map toUpload uploads)
    return $ Map.elems $ Map.fromList
      [ (pkgid, PkgInfo
          { pkgInfoId            = pkgid
          , pkgMetadataRevisions = inOrder revisions
          , pkgTarballRevisions  = inOrder (Map.findWithDefault [] key tarballsOf)
          })
      | (key@(name, version), revisions) <- Map.toList uploadsOf
      , let pkgid = parsePackageId name version ]
  where
    toUpload :: (Text, Text, Int32, ByteString, UTCTime, Int32)
             -> ((Text, Text), [(Int32, (CabalFileText, UploadInfo))])
    toUpload (name, version, revision, cabal, time, uid) =
      ((name, version), [(revision, (CabalFileText cabal, UploadInfo time (userIdFromInt uid)))])

    toTarball :: (Text, Text, Int32, ByteString, Int64, ByteString, ByteString, UTCTime, Int32)
              -> ((Text, Text), [(Int32, (PkgTarball, UploadInfo))])
    toTarball (name, version, revision, gzMd5, gzLength, gzSha256, tarMd5, time, uid) =
      ( (name, version)
      , [ ( revision
          , ( toPkgTarball gzMd5 gzLength gzSha256 tarMd5
            , UploadInfo time (userIdFromInt uid) ) ) ] )

    inOrder :: [(Int32, a)] -> Vec.Vector a
    inOrder = Vec.fromList . map snd . sortOn fst

toPkgTarball :: ByteString -> Int64 -> ByteString -> ByteString -> PkgTarball
toPkgTarball gzMd5 gzLength gzSha256 tarMd5 = PkgTarball
  { pkgTarballGz = BlobInfo
      { blobInfoId         = blobIdFromBytes gzMd5
      , blobInfoLength     = fromIntegral gzLength
      , blobInfoHashSHA256 = sha256digestFromBS gzSha256
      }
  , pkgTarballNoGz = blobIdFromBytes tarMd5
  }

-- | Add a package version that is not there yet.
insertPkgInfo :: PkgTables -> PkgInfo -> PgTx ()
insertPkgInfo tables pkginfo = do
  registerPackageIds [pkgInfoId pkginfo]
  insertUploads tables (pkgInfoId pkginfo) $
    zip [0..] (Vec.toList (pkgMetadataRevisions pkginfo))
  insertTarballs tables (pkgInfoId pkginfo) $
    zip [0..] (Vec.toList (pkgTarballRevisions pkginfo))

insertUploads :: PkgTables -> PackageId -> [(Int32, (CabalFileText, UploadInfo))] -> PgTx ()
insertUploads tables pkgid revisions =
  pgExecuteMany
    ("INSERT INTO " <> uploadsTable tables <>
     " (pkg_name, pkg_version, revision, cabal_file, upload_time, upload_user_id)\
     \ VALUES (?, ?, ?, ?, ?, ?)")
    [ (nameText (packageName pkgid), versionText pkgid, revision, Binary cabal, time, userIdToInt uid)
    | (revision, (CabalFileText cabal, UploadInfo time uid)) <- revisions ]

insertTarballs :: PkgTables -> PackageId -> [(Int32, (PkgTarball, UploadInfo))] -> PgTx ()
insertTarballs tables pkgid tarballs =
  pgExecuteMany
    ("INSERT INTO " <> tarballsTable tables <>
     " (pkg_name, pkg_version, revision, tarball_gz_md5, tarball_gz_length, tarball_gz_sha256,\
     \ tarball_md5, upload_time, upload_user_id) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)")
    [ ( nameText (packageName pkgid), versionText pkgid, revision
      , blobIdToBytes (blobInfoId gz), fromIntegral (blobInfoLength gz) :: Int64
      , Binary (sha256DigestBytes (blobInfoHashSHA256 gz)), blobIdToBytes tar, time, userIdToInt uid )
    | (revision, (PkgTarball gz tar, UploadInfo time uid)) <- tarballs ]

deletePkgInfo :: PkgTables -> PackageId -> PgTx ()
deletePkgInfo tables pkgid = do
    deleteFrom (uploadsTable tables)
    deleteFrom (tarballsTable tables)
  where
    deleteFrom table = void $ pgExecute
      ("DELETE FROM " <> table <> " WHERE pkg_name = ? AND pkg_version = ?")
      (nameText (packageName pkgid), versionText pkgid)

------------------------------------------------------------------------
-- The main package index: queries
--

corePkgTables :: PkgTables
corePkgTables = PkgTables "package_uploads" "package_tarballs"

-- | The package versions that satisfy a condition on @pkg_name@ and
-- @pkg_version@, ordered by name and then by version.
dbSelectPackages :: PG.ToRow q => PgConnection -> PG.Query -> q -> IO [PkgInfo]
dbSelectPackages pool condition params =
  runPgSnapshot pool $ selectPkgInfos corePkgTables condition params

dbForIndexFiles :: PgConnection -> (IndexFile -> IO ()) -> IO ()
dbForIndexFiles pool action = runPgSnapshot pool $ pgForEach
    "SELECT l.entry_type, l.pkg_name, l.pkg_version, l.revision, l.timestamp, l.user_id, l.user_name,\
    \   l.file_path, l.file_data,\
    \   u.cabal_file, t.tarball_gz_md5, t.tarball_gz_length, t.tarball_gz_sha256, t.tarball_md5\
    \ FROM package_update_log l\
    \ LEFT JOIN package_uploads u ON l.entry_type = 'cabal'\
    \   AND (u.pkg_name, u.pkg_version, u.revision) = (l.pkg_name, l.pkg_version, l.revision)\
    \ LEFT JOIN package_tarballs t ON l.entry_type = 'metadata'\
    \   AND (t.pkg_name, t.pkg_version, t.revision) = (l.pkg_name, l.pkg_version, l.revision)\
    \ ORDER BY l.id" () $ mapM_ action . toIndexFile
  where
    -- Entries of deleted packages have no file any more
    toIndexFile :: LogRow ByteString
                PG.:. (Maybe ByteString, Maybe ByteString, Maybe Int64, Maybe ByteString, Maybe ByteString)
                -> Maybe IndexFile
    toIndexFile (row PG.:. (mcabal, mgzMd5, mgzLength, mgzSha256, mtarMd5)) = case toLogEntry row of
      CabalFileEntry pkgid _revision time uid username ->
        IndexCabalFile pkgid time uid username . CabalFileText <$> mcabal
      MetadataEntry pkgid revision time ->
        IndexPackageMetadata pkgid revision time <$>
          (toPkgTarball <$> mgzMd5 <*> mgzLength <*> mgzSha256 <*> mtarMd5)
      ExtraEntry path content time -> Just (IndexExtraFile path time content)

dbForLatestRevisions :: PgConnection -> (PackageId -> MetadataRevision -> IO ()) -> IO ()
dbForLatestRevisions pool action = runPgSnapshot pool $ pgForEach
    "SELECT u.pkg_name, u.pkg_version, u.cabal_file, u.upload_time, u.upload_user_id\
    \ FROM (SELECT pkg_name, pkg_version, max(revision) AS revision\
    \         FROM package_uploads GROUP BY pkg_name, pkg_version) latest\
    \ JOIN package_uploads u USING (pkg_name, pkg_version, revision)\
    \ ORDER BY pkg_name COLLATE \"C\", string_to_array(pkg_version, '.')::INT8[]" () $
    \(name, version, cabal, time, uid) ->
      action (parsePackageId name version)
             (MetadataRevision (CabalFileText cabal) (UploadInfo time (userIdFromInt uid)))

-- | Package names are ASCII, so @lower@ agrees with Cabal about their case.
dbLookupPackageNameModuloCase :: PgConnection -> PackageName -> IO [PkgInfo]
dbLookupPackageNameModuloCase pool pkgname =
  dbSelectPackages pool sameNameModuloCase (Only (nameText pkgname))

sameNameModuloCase :: PG.Query
sameNameModuloCase = "pkg_name IN (SELECT pkg_name FROM packages WHERE lower(pkg_name) = lower(?))"

-- | The latest version of every package. Versions are compared as lists of
-- numbers, which is how Cabal does it, not as text.
dbLatestPackages :: PgConnection -> IO [PkgInfo]
dbLatestPackages pool = runPgSnapshot pool $ selectManyPkgInfos corePkgTables
  "(pkg_name, pkg_version) IN\
  \ (SELECT DISTINCT ON (pkg_name) pkg_name, pkg_version FROM package_uploads WHERE revision = 0\
  \   ORDER BY pkg_name, string_to_array(pkg_version, '.')::INT8[] DESC)" ()

dbLatestUploadsBetween :: PgConnection -> UTCTime -> UTCTime -> IO [PkgInfo]
dbLatestUploadsBetween pool earlier later = dbSelectPackages pool
  "(pkg_name, pkg_version) IN\
  \ (SELECT u.pkg_name, u.pkg_version FROM package_uploads u\
  \   WHERE u.upload_time > ? AND u.upload_time <= ?\
  \     AND NOT EXISTS\
  \       (SELECT FROM package_uploads v\
  \         WHERE v.pkg_name = u.pkg_name AND v.pkg_version = u.pkg_version AND v.revision > u.revision))"
  (earlier, later)

dbLatestRevisions :: PgConnection -> IO [VersionUpload]
dbLatestRevisions pool = runPgStatement pool $
  sortOn versionUploadId . map toVersionUpload <$> pgQuery
    "SELECT DISTINCT ON (pkg_name, pkg_version) pkg_name, pkg_version, revision, upload_time, upload_user_id\
    \ FROM package_uploads ORDER BY pkg_name, pkg_version, revision DESC" ()

dbRecentPackageVersions :: PgConnection -> IO RecentPackageVersions
dbRecentPackageVersions pool = runPgSnapshot pool $ do
  uploads <- pgQuery
    "SELECT pkg_name, pkg_version, revision, upload_time, upload_user_id FROM package_uploads\
    \ WHERE revision = 0 ORDER BY upload_time DESC" ()
  revisions <- pgQuery
    "SELECT pkg_name, pkg_version, revision, upload_time, upload_user_id FROM\
    \   (SELECT DISTINCT ON (pkg_name, pkg_version) pkg_name, pkg_version, revision, upload_time, upload_user_id\
    \      FROM package_uploads WHERE revision > 0 ORDER BY pkg_name, pkg_version, revision DESC) AS latest\
    \ ORDER BY upload_time DESC" ()
  return RecentPackageVersions
    { recentPackageVersionsUploads   = map toVersionUpload uploads
    , recentPackageVersionsRevisions = map toVersionUpload revisions
    }

toVersionUpload :: (Text, Text, Int32, UTCTime, Int32) -> VersionUpload
toVersionUpload (name, version, revision, time, uid) =
  VersionUpload (parsePackageId name version) (MetadataRevIx revision) (UploadInfo time (userIdFromInt uid))

dbAllPackageNames :: PgConnection -> IO [PackageName]
dbAllPackageNames pool = runPgStatement pool $
  sort . map (parsePackageName . fromOnly) <$>
    pgQuery "SELECT DISTINCT pkg_name FROM package_uploads" ()

dbAllPackageIds :: PgConnection -> IO [PackageId]
dbAllPackageIds pool = runPgStatement pool $
  sort . map (uncurry parsePackageId) <$>
    pgQuery "SELECT pkg_name, pkg_version FROM package_uploads WHERE revision = 0" ()

dbCountPackages :: PgConnection -> IO Int
dbCountPackages pool = runPgStatement pool $
  sum . map fromOnly <$> pgQuery "SELECT count(DISTINCT pkg_name) FROM package_uploads" ()

------------------------------------------------------------------------
-- The main package index: updates
--

-- | Add a new package version, if the versions of packages whose name is the
-- same modulo case are exactly the expected ones.
dbAddPackage :: PgConnection -> PkgInfo -> UploadInfo -> UserName -> [TarIndexEntry] -> [PackageId]
             -> IO AddPackageResult
dbAddPackage pool pkginfo (UploadInfo time uid) username entries expected = runPgTx pool $ do
  lockUpdateLog
  rows <- pgQuery
    ("SELECT pkg_name, pkg_version FROM package_uploads WHERE revision = 0 AND " <> sameNameModuloCase)
    (Only (nameText (packageName pkginfo)))
  let current = map (uncurry parsePackageId) rows
  if sort current /= sort expected
    then return PackagesChangedModuloCase
    else if pkgInfoId pkginfo `elem` current
      then return PackageVersionExists
      else do
        insertPkgInfo corePkgTables pkginfo
        -- The cabal file comes after the entries that go with it, which the
        -- index has always had in reverse.
        appendUpdateLog $ reverse $
          CabalFileEntry (pkgInfoId pkginfo) (MetadataRevIx 0) time uid username : entries
        return PackageAdded

-- | Delete a package version. Its entries stay in the update log.
dbDeletePackage :: PgConnection -> PackageId -> IO (Maybe PkgInfo)
dbDeletePackage pool pkgid = runPgTx pool $ do
  mpkginfo <- selectPkgInfo pkgid
  deletePkgInfo corePkgTables pkgid
  return mpkginfo

-- | Add a revision, or the package version if it does not exist yet.
dbAddPackageRevision :: PgConnection -> PackageId -> CabalFileText -> UploadInfo -> UserName
                     -> IO (Maybe PkgInfo, PkgInfo)
dbAddPackageRevision pool pkgid cabalfile uploadinfo username = runPgTx pool $ do
  lockUpdateLog
  mpkginfo <- selectPkgInfo pkgid
  pkginfo' <- addRevisionTx pkgid mpkginfo cabalfile uploadinfo username
  return (mpkginfo, pkginfo')

-- | Add a revision if there are exactly the expected number of them.
dbAddPackageRevisionIfLatest :: PgConnection -> PackageId -> Int -> CabalFileText -> UploadInfo -> UserName
                             -> IO (Maybe (PkgInfo, PkgInfo))
dbAddPackageRevisionIfLatest pool pkgid expected cabalfile uploadinfo username = runPgTx pool $ do
  lockUpdateLog
  mpkginfo <- selectPkgInfo pkgid
  case mpkginfo of
    Just pkginfo | pkgNumRevisions pkginfo == expected -> do
      pkginfo' <- addRevisionTx pkgid mpkginfo cabalfile uploadinfo username
      return (Just (pkginfo, pkginfo'))
    _ -> return Nothing

addRevisionTx :: PackageId -> Maybe PkgInfo -> CabalFileText -> UploadInfo -> UserName -> PgTx PkgInfo
addRevisionTx pkgid mpkginfo cabalfile uploadinfo@(UploadInfo time uid) username = do
  let old      = fromMaybe (PkgInfo pkgid Vec.empty Vec.empty) mpkginfo
      revision = fromIntegral (pkgNumRevisions old)
  registerPackageIds [pkgid]
  insertUploads corePkgTables pkgid [(revision, (cabalfile, uploadinfo))]
  appendUpdateLog [CabalFileEntry pkgid (MetadataRevIx revision) time uid username]
  return old { pkgMetadataRevisions = pkgMetadataRevisions old `Vec.snoc` (cabalfile, uploadinfo) }

dbAddPackageTarball :: PgConnection -> PackageId -> PkgTarball -> UploadInfo -> IO (Maybe (PkgInfo, PkgInfo))
dbAddPackageTarball pool pkgid tarball uploadinfo = alterPackage pool pkgid $ \pkginfo -> do
  let tarballs = pkgTarballRevisions pkginfo
  insertTarballs corePkgTables pkgid [(fromIntegral (Vec.length tarballs), (tarball, uploadinfo))]
  return pkginfo { pkgTarballRevisions = tarballs `Vec.snoc` (tarball, uploadinfo) }

dbSetPackageUploader :: PgConnection -> PackageId -> UserId -> IO (Maybe (PkgInfo, PkgInfo))
dbSetPackageUploader pool pkgid uid =
  setLatestUploadInfo pool pkgid $ \info -> info { uploadInfoUser = uid }

dbSetPackageUploadTime :: PgConnection -> PackageId -> UTCTime -> IO (Maybe (PkgInfo, PkgInfo))
dbSetPackageUploadTime pool pkgid time =
  setLatestUploadInfo pool pkgid $ \info -> info { uploadInfoTime = time }

-- | Change who uploaded the latest revision, or when.
setLatestUploadInfo :: PgConnection -> PackageId -> (UploadInfo -> UploadInfo) -> IO (Maybe (PkgInfo, PkgInfo))
setLatestUploadInfo pool pkgid f = alterPackage pool pkgid $ \pkginfo -> do
  let revisions = pkgMetadataRevisions pkginfo
      (cabalfile, uploadinfo) = Vec.last revisions
      uploadinfo'@(UploadInfo time uid) = f uploadinfo
  void $ pgExecute
    "UPDATE package_uploads SET upload_time = ?, upload_user_id = ?\
    \ WHERE pkg_name = ? AND pkg_version = ? AND revision = ?"
    ( time, userIdToInt uid
    , nameText (packageName pkgid), versionText pkgid, fromIntegral (Vec.length revisions - 1) :: Int32 )
  return pkginfo { pkgMetadataRevisions = Vec.init revisions `Vec.snoc` (cabalfile, uploadinfo') }

-- | Change a package version if it exists. Returns it from before and after.
alterPackage :: PgConnection -> PackageId -> (PkgInfo -> PgTx PkgInfo) -> IO (Maybe (PkgInfo, PkgInfo))
alterPackage pool pkgid alter = runPgTx pool $ do
  mpkginfo <- selectPkgInfo pkgid
  traverse (\pkginfo -> (,) pkginfo <$> alter pkginfo) mpkginfo

selectPkgInfo :: PackageId -> PgTx (Maybe PkgInfo)
selectPkgInfo pkgid = listToMaybe <$>
  selectPkgInfos corePkgTables "pkg_name = ? AND pkg_version = ?"
    (nameText (packageName pkgid), versionText pkgid)

------------------------------------------------------------------------
-- The update log
--

dbAddOtherIndexEntry :: PgConnection -> TarIndexEntry -> IO ()
dbAddOtherIndexEntry pool entry = runPgTx pool $ do
  lockUpdateLog
  appendUpdateLog [entry]

-- | Let only one transaction at a time append to the update log.
--
-- The incremental index lists the log by id, and clients only download what
-- was added to its end. But PostgreSQL hands out ids before transactions
-- commit, so without this an entry could turn up in the middle, before one
-- that clients already have. Readers do not have to wait.
--
-- This has to come first in a transaction, so that the transaction sees what
-- the one it waited for did.
lockUpdateLog :: PgTx ()
lockUpdateLog = void $ pgExecute "LOCK TABLE package_update_log IN SHARE ROW EXCLUSIVE MODE" ()

-- | Append entries, in order. Needs 'lockUpdateLog'.
appendUpdateLog :: [TarIndexEntry] -> PgTx ()
appendUpdateLog entries =
  pgExecuteMany
    "INSERT INTO package_update_log\
    \ (entry_type, pkg_name, pkg_version, revision, timestamp, user_id, user_name, file_path, file_data)\
    \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
    (map fromLogEntry entries)

type LogRow bytes =
  ( Text, Maybe Text, Maybe Text, Maybe Int32, UTCTime
  , Maybe Int32, Maybe Text, Maybe Text, Maybe bytes )

fromLogEntry :: TarIndexEntry -> LogRow (Binary ByteString)
fromLogEntry entry = case entry of
  CabalFileEntry pkgid (MetadataRevIx revision) time uid (UserName username) ->
    ( "cabal", Just (nameText (packageName pkgid)), Just (versionText pkgid), Just revision, time
    , Just (userIdToInt uid), Just (Text.pack username), Nothing, Nothing )
  MetadataEntry pkgid (TarballRevIx revision) time ->
    ( "metadata", Just (nameText (packageName pkgid)), Just (versionText pkgid), Just revision, time
    , Nothing, Nothing, Nothing, Nothing )
  ExtraEntry path content time ->
    ( "extra", Nothing, Nothing, Nothing, time
    , Nothing, Nothing, Just (Text.pack path), Just (Binary (BSL.toStrict content)) )

toLogEntry :: LogRow ByteString -> TarIndexEntry
toLogEntry row = case row of
  ("cabal", Just name, Just version, Just revision, time, Just uid, Just username, _, _) ->
    CabalFileEntry (parsePackageId name version) (MetadataRevIx revision) time
      (userIdFromInt uid) (UserName (Text.unpack username))
  ("metadata", Just name, Just version, Just revision, time, _, _, _, _) ->
    MetadataEntry (parsePackageId name version) (TarballRevIx revision) time
  ("extra", _, _, _, time, _, _, Just path, Just content) ->
    ExtraEntry (Text.unpack path) (BSL.fromStrict content) time
  _ -> error $ "invalid entry in package_update_log: " ++ show row

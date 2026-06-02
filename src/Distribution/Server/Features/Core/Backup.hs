{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternGuards     #-}
{-# LANGUAGE RecordWildCards   #-}
module Distribution.Server.Features.Core.Backup (
    packagesBackup,
    indexToAllVersions,
    PackageTables(..),
    publishedTables,
    candidateTables,
    packagesToExport,
    PartialIndex(..),
    PartialPkg,
    partialToFullPkg,
    parsePackageId,
    doPackageImport
  ) where

import Distribution.Server.Features.Core.State
import Distribution.Server.Packages.Index

import Distribution.Server.Packages.Types
import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Framework.BackupDump (blobToBackup)
import Distribution.Server.Framework.BlobStorage (BlobId, blobMd5)
import Distribution.Server.Users.Types (UserName(..))
import Distribution.Server.Features.Security.SHA256
import qualified Distribution.Server.Packages.PackageIndex as PackageIndex

import Distribution.Package
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Parsec (showPError)
import Distribution.Text

import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Vector as Vec
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Foldable as Foldable
import Data.List
import Data.List.NonEmpty (toList)
import Data.Ord (comparing)
import Control.Monad
import qualified Distribution.Server.Util.GZip as GZip
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BS
import qualified Data.ByteString.Lazy.Char8 as BSC
import System.FilePath ((</>))

packagesBackup :: RestoreBackup PackagesState
packagesBackup = updatePackages (PartialIndex Map.empty Nothing)

updatePackages :: PartialIndex -> RestoreBackup PackagesState
updatePackages accum@(PartialIndex packageMap updatelog) = RestoreBackup {
    restoreEntry = \entry -> do
      accum' <- doPackageImport publishedTables accum entry >>= restoreTablesEntry [(updateLogTable, addUpdateLogRow)] entry
      return (updatePackages accum')
  , restoreFinalize = do
      results <- mapM partialToFullPkg (Map.toList packageMap)
      return $ PackagesState (PackageIndex.fromList results)
                             (maybe (Left []) Right updatelog)
  }

data PartialIndex = PartialIndex !(Map PackageId PartialPkg)
                                 !(Maybe (Seq TarIndexEntry))

data PartialPkg = PartialPkg {
    partialCabal         :: [(Int, CabalFileText)],
    partialCabalUpload   :: [(Int, UploadInfo)],
    partialTarball       :: [(Int, (FilePath, BlobId))],
    partialTarballUpload :: [(Int, (UploadInfo, Maybe TarballInfo))]
}

data TarballInfo = TarballInfo {
    infoTarGzMD5    :: BlobId
  , infoTarGzLength :: Int
  , infoTarGzSHA256 :: SHA256Digest
  , infoTarMD5      :: BlobId
  }

pkgTarballToInfo :: PkgTarball -> TarballInfo
pkgTarballToInfo PkgTarball{..} = TarballInfo {
    infoTarGzMD5    = blobInfoId         pkgTarballGz
  , infoTarGzLength = blobInfoLength     pkgTarballGz
  , infoTarGzSHA256 = blobInfoHashSHA256 pkgTarballGz
  , infoTarMD5      =                    pkgTarballNoGz
  }
pkgTarballToInfo (PkgTarball_v2_v1 _) =
  error "pkgTarballToInfo: unmigrated PkgTarball_v2_v1 — run the server to complete migration before backup"

-- | The tables for the packages' cabal files and tarballs. Candidates have
-- their own.
data PackageTables = PackageTables {
    uploadsTable  :: Table
  , tarballsTable :: Table
  }

mkPackageTables :: String -> String -> PackageTables
mkPackageTables uploads tarballs = PackageTables {
    uploadsTable  = Table uploads
      ["pkg_name", "pkg_version", "revision", "cabal_file", "upload_time", "upload_user_id"]
  , tarballsTable = Table tarballs
      [ "pkg_name", "pkg_version", "revision", "upload_time", "upload_user_id"
      , "tarball_gz_md5", "tarball_gz_length", "tarball_gz_sha256", "tarball_md5" ]
  }

publishedTables, candidateTables :: PackageTables
publishedTables = mkPackageTables "package_uploads" "package_tarballs"
candidateTables = mkPackageTables "candidate_uploads" "candidate_tarballs"

doPackageImport :: PackageTables -> PartialIndex -> BackupEntry -> Restore PartialIndex
doPackageImport PackageTables{..} partialIndex entry = case entry of
  BackupBlob filename@["package",pkgStr,other] blobId -> do
    pkgId <- parsePackageId pkgStr
    case extractVersion other pkgId ".tar.gz" of
      Just version ->
        return $! alterPartial pkgId (\partial -> partial {
            partialTarball = (version, (foldr1 (</>) filename, blobId))
                           : partialTarball partial
          }) partialIndex
      _ ->
       -- Unrecognized file. Ignore
       return partialIndex
  _ ->
    restoreTablesEntry [(uploadsTable, addUpload), (tarballsTable, addTarball)] entry partialIndex
  where
    alterPartial pkgId f (PartialIndex packages updatelog) =
      PartialIndex (Map.insert pkgId (f (Map.findWithDefault emptyPartialPkg pkgId packages)) packages) updatelog

    addUpload [strName, strVer, strIndex, strCabal, strTime, strUser] index = do
       pkgId     <- parsePkgId strName strVer
       revision  <- parseRead    "revision"    strIndex
       cabalFile <- parseBytea   "cabal_file"  strCabal
       utcTime   <- parseUTCTime "upload time" strTime
       user      <- parseText    "user id"     strUser
       return $! alterPartial pkgId (\partial -> partial {
           partialCabal       = (revision, CabalFileText cabalFile) : partialCabal partial
         , partialCabalUpload = (revision, UploadInfo utcTime user) : partialCabalUpload partial
         }) index
    addUpload row _ = badRow uploadsTable row

    addTarball [ strName, strVer, strIndex, strTime, strUser
               , strTarGzMD5, strTarGzLen, strTarGzSHA256, strTarMD5 ] index = do
       pkgId    <- parsePkgId strName strVer
       revision <- parseRead    "revision"    strIndex
       utcTime  <- parseUTCTime "upload time" strTime
       user     <- parseText    "user id"     strUser
       infoTarGzMD5    <- parseBlobId "tarball_gz_md5"    strTarGzMD5
       infoTarGzLength <- parseRead   "tarball_gz_length" strTarGzLen
       infoTarGzSHA256 <- parseSHA    "tarball_gz_sha256" strTarGzSHA256
       infoTarMD5      <- parseBlobId "tarball_md5"       strTarMD5
       return $! alterPartial pkgId (\partial -> partial {
           partialTarballUpload = (revision, (UploadInfo utcTime user, Just TarballInfo{..}))
                                : partialTarballUpload partial
         }) index
    addTarball row _ = badRow tarballsTable row

    extractVersion name text ext = case stripPrefix (display text ++ ext) name of
      Just "" -> Just 0
      Just ('-':num) -> case reads num of
          [(version, "")] -> Just version
          _ -> Nothing
      _ -> Nothing

parsePkgId :: BS8.ByteString -> BS8.ByteString -> Restore PackageId
parsePkgId strName strVer =
    PackageIdentifier <$> parseText "package name" strName <*> parseText "package version" strVer

parsePackageId :: String -> Restore PackageId
parsePackageId pkgStr = case simpleParse pkgStr of
  Nothing    -> fail $ "Package directory " ++ show pkgStr ++ " isn't a valid package id"
  Just pkgId -> return pkgId

emptyPartialPkg :: PartialPkg
emptyPartialPkg = PartialPkg [] [] [] []

partialToFullPkg :: (PackageId, PartialPkg) -> Restore PkgInfo
partialToFullPkg (pkgId, PartialPkg{..}) = do
    cabalDex   <- makeRecord ("cabal file for " ++ display pkgId)
                             partialCabal
                             partialCabalUpload
                             combineCabal
    tarballDex <- makeRecord ("tarball for " ++ display pkgId)
                             partialTarball
                             partialTarballUpload
                             combineTarball
    let cabalRevisions   = sortByUploadTimes cabalDex
        tarballRevisions = sortByUploadTimes tarballDex

    when (null cabalRevisions) $
      fail $ "No cabal files found for " ++ display pkgId

    let (latestCabalFile, _) = last cabalRevisions
        filename = display pkgId ++ ".cabal"

    case runParseResult $ parseGenericPackageDescription $
         cabalFileByteString latestCabalFile of
      (_, Left (_, errs)) -> fail $ unlines (map (showPError filename) $ toList errs)
      (_, Right _)        -> return ()

    return PkgInfo {
      pkgInfoId            = pkgId,
      pkgMetadataRevisions = Vec.fromList cabalRevisions,
      pkgTarballRevisions  = Vec.fromList tarballRevisions
    }
  where
    combineCabal :: CabalFileText -> UploadInfo -> Restore (CabalFileText, UploadInfo)
    combineCabal cabalFile uploadInfo = return (cabalFile, uploadInfo)

    combineTarball :: (FilePath, BlobId) -> (UploadInfo, Maybe TarballInfo) -> Restore (PkgTarball, UploadInfo)
    combineTarball (filename, blobId) (uploadInfo, Just TarballInfo{..}) = do
      pkgTarballGz <-
        -- If the blob ID of the restored file matches the one in the metadata,
        -- we can assume the length and SHA256 are also okay. If not we have to
        -- recompute it.
        if blobId == infoTarGzMD5
          then return BlobInfo {
                   blobInfoId         = infoTarGzMD5
                 , blobInfoLength     = infoTarGzLength
                 , blobInfoHashSHA256 = infoTarGzSHA256
                 }
          else blobInfoFromBS blobId `fmap` restoreGetBlob blobId

      uncompressedExists <- restoreFindBlob infoTarMD5
      pkgTarballNoGz <-
        -- If the blob ID of the compressed tarball matches the reported one,
        -- and the blob ID of the uncompressed tarball exists in the store,
        -- we assume we can just use that blob. Otherwise, we decompress the
        -- restored compressed tarball and recompute its blob ID.
        if uncompressedExists && blobId == infoTarGzMD5
          then return infoTarMD5
          else do bs <- restoreGetBlob blobId
                  let bsDec = GZip.decompressNamed filename (forceLast bs)
                  restoreAddBlob bsDec

      return (PkgTarball{..}, uploadInfo)

    combineTarball (filename, blobId) (uploadInfo, Nothing) = do
      -- We are doing an import from an old backup. We have to recompute hash info
      bs <- restoreGetBlob blobId
      let bsDec = GZip.decompressNamed filename (forceLast bs)
      blobIdDec <- restoreAddBlob bsDec
      -- TODO: This will force the gz blob into memory. Can we avoid that?
      let tb = PkgTarball {
                   pkgTarballGz   = blobInfoFromBS blobId bs
                 , pkgTarballNoGz = blobIdDec
                 }
      return (tb, uploadInfo)

    makeRecord :: String
               -> [(Int, a)]
               -> [(Int, b)]
               -> (a -> b -> Restore c)
               -> Restore [c]
    makeRecord item list list' f =
       makeRecord' item 0 f (mergeBy (\(i, _) (i', _) -> compare i i')
                                     (sortBy (comparing fst) list)
                                     (sortBy (comparing fst) list'))

    -- (OnlyInLeft = no upload entry, OnlyInRight = no file), with checks for indexes
    makeRecord' :: String -- ^ Description of what we are creating (for error messages)
                -> Int    -- ^ Index we are expecting (items should be numbered consecutively)
                -> (a -> b -> Restore c)           -- ^ Combining function
                -> [MergeResult (Int, a) (Int, b)] -- ^ Merged inputs
                -> Restore [c]
    makeRecord' _ _ _ [] = return []
    makeRecord' item index f (InBoth x y:xs) =
       if fst x == index
         then do b  <- f (snd x) (snd y)
                 bs <- makeRecord' item (index+1) f xs
                 return (b:bs)
         else fail $ "Missing index " ++ show (fst x-1) ++ "for " ++ item
    makeRecord' item _ _ (OnlyInLeft  x:_) =
       fail $ item ++ " (index "++ show (fst x)
           ++ ") found without matching upload log entry"
    makeRecord' item _ _ (OnlyInRight y:_) =
       fail $ "Upload log entry for " ++ item ++ " (index "
           ++ show (fst y) ++") found, but file itself missing"

    sortByUploadTimes :: [(a, UploadInfo)] -> [(a, UploadInfo)]
    sortByUploadTimes = sortBy (comparing (uploadInfoTime . snd))

-- Workaround: in zlib prior to 0.5.4.1, GZip.decompress would not fully
-- consume the input data (because the gzip format means it knows when
-- it has got to the end of the expected data). As a consequence the bs
-- we get from restoreGetBlob would not have its file handle closed.
forceLast :: BS.ByteString -> BS.ByteString
forceLast = BS.fromChunks . forceLastBlock . BS.toChunks
  where
    forceLastBlock []     = []
    forceLastBlock [c]    = [c]
    forceLastBlock (c:cs) = c : forceLastBlock cs

--------------------------------------------------------------------------------
-- Every tarball and cabal file ever uploaded for every single package name and version
indexToAllVersions :: PackagesState -> [BackupEntry]
indexToAllVersions st =
    let pkgList = PackageIndex.allPackages . packageIndex $ st
    in maybe id (\l x -> packageUpdateLogToExport l : x)
             (either (const Nothing) Just $ packageUpdateLog st) $
       packagesToExport publishedTables pkgList

---------- Converting PkgInfo to entries
packagesToExport :: PackageTables -> [PkgInfo] -> [BackupEntry]
packagesToExport PackageTables{..} pkgs =
    [ tableToBackup uploadsTable
        [ [ BS8.pack (display (packageName pkg))
          , BS8.pack (display (packageVersion pkg))
          , BS8.pack (show revision)
          , byteaField (cabalFileByteString cabalFile)
          , formatUTCTime time
          , BS8.pack (display user) ]
        | pkg <- pkgs
        , (revision, (cabalFile, UploadInfo time user)) <- indexed (pkgMetadataRevisions pkg) ]
    , tableToBackup tarballsTable
        [ [ BS8.pack (display (packageName pkg))
          , BS8.pack (display (packageVersion pkg))
          , BS8.pack (show revision)
          , formatUTCTime time
          , BS8.pack (display user)
          , BS8.pack ("\\x" ++ blobMd5 infoTarGzMD5)
          , BS8.pack (show infoTarGzLength)
          , BS8.pack ("\\x" ++ show infoTarGzSHA256)
          , BS8.pack ("\\x" ++ blobMd5 infoTarMD5) ]
        | pkg <- pkgs
        , (revision, (tarball, UploadInfo time user)) <- indexed (pkgTarballRevisions pkg)
        , let TarballInfo{..} = pkgTarballToInfo tarball ]
    ]
    -- the tables only have the tarballs' ids, so include the tarballs too
 ++ [ blobToBackup ["package", display pkgId, tarballName] (blobInfoId (pkgTarballGz tarball))
    | pkg <- pkgs
    , let pkgId = pkgInfoId pkg
    , (revision, (tarball, _)) <- indexed (pkgTarballRevisions pkg)
    , let tarballName = display pkgId ++ ".tar.gz" ++ (if revision == 0 then "" else "-" ++ show revision) ]
  where
    indexed :: Vec.Vector a -> [(Int, a)]
    indexed = zip [0..] . Vec.toList

pkgPath :: PackageId -> String -> [String]
pkgPath pkgId file = ["package", display pkgId, file]


----------- Converting TarIndexEntry to and from entries

updateLogTable :: Table
updateLogTable = Table "package_update_log"
    [ "entry_type", "pkg_name", "pkg_version", "revision"
    , "timestamp", "user_id", "user_name", "file_path", "file_data" ]

packageUpdateLogToExport :: Seq TarIndexEntry -> BackupEntry
packageUpdateLogToExport = tableToBackup updateLogTable . map entryToRow . Foldable.toList
  where
    n = nullable id Nothing
    entryToRow (CabalFileEntry pkgid revno time uid username) =
      [ "cabal"
      , BS8.pack (display (packageName pkgid))
      , BS8.pack (display (packageVersion pkgid))
      , BS8.pack (show revno)
      , formatUTCTime time
      , BS8.pack (display uid)
      , BS8.pack (display username)
      , n, n
      ]
    entryToRow (ExtraEntry extrapath content time) =
      [ "extra"
      , n, n, n
      , formatUTCTime time
      , n, n
      , stringField extrapath
      , byteaField (BS.toStrict content)
      ]
    entryToRow (MetadataEntry pkgid revno time) =
      [ "metadata"
      , BS8.pack (display (packageName pkgid))
      , BS8.pack (display (packageVersion pkgid))
      , BS8.pack (show revno)
      , formatUTCTime time
      , n, n, n, n
      ]

addUpdateLogRow :: Record -> PartialIndex -> Restore PartialIndex
addUpdateLogRow row (PartialIndex packages updatelog) = do
    entry <- fromRow row
    return $! PartialIndex packages (Just (maybe Seq.empty id updatelog Seq.|> entry))
  where
    fromRow :: Record -> Restore TarIndexEntry
    fromRow ["cabal", strName, strVer, strRevno, strTime, strUid, username, _, _] = do
       pkgid    <- parsePkgId strName strVer
       revno    <- parseRead    "revision"  strRevno
       utcTime  <- parseUTCTime "timestamp" strTime
       uid      <- parseText    "user id"   strUid
       return $ CabalFileEntry pkgid revno utcTime uid (UserName (BS8.unpack username))

    fromRow ["extra", _, _, _, strTime, _, _, extrapath, extracontent] = do
       utcTime <- parseUTCTime "timestamp" strTime
       content <- parseBytea   "file_data" extracontent
       return $ ExtraEntry (fieldString extrapath) (BS.fromStrict content) utcTime

    fromRow ["metadata", strName, strVer, strRevno, strTime, _, _, _, _] = do
       pkgid    <- parsePkgId strName strVer
       revno    <- parseRead    "revision"  strRevno
       utcTime  <- parseUTCTime "timestamp" strTime
       return $ MetadataEntry pkgid revno utcTime

    fromRow _ = badRow updateLogTable row

{-# LANGUAGE BangPatterns               #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE RankNTypes                 #-}
{-# LANGUAGE RecordWildCards            #-}
{-# LANGUAGE ScopedTypeVariables        #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Distribution.Server.Framework.BackupRestore (
    BackupEntry(..),
    restoreServerBackup,
    importBlank,

    -- * Tables, as CSV files that PostgreSQL can load
    Table(..),
    tableToBackup,
    restoreTables, restoreTablesEntry,
    mapFinalize,
    badRow,
    textField, stringField,
    fieldText, fieldString,
    byteaField, parseBytea,
    nullable, parseNullable,

    importCSV,
    CSV, Record,
    parseText,
    parseRead,
    parseUTCTime, formatUTCTime,
    parseVersion,
    parseBlobId,
    parseSHA,
    parseMD5,
    toPgArray,
    parsePgArray,

    equalTarBall,

    module Distribution.Server.Util.Merge,

    -- * We are slowly transitioning to a pure restore process
    -- Once that transition is complete this will replace RestoreBackup
    RestoreBackup(..),
    restoreBackupUnimplemented,
    concatM,
    Restore,
    restoreAddBlob,
    restoreGetBlob,
    restoreFindBlob,
    runRestore,

    AbstractRestoreBackup(..),
    abstractRestoreBackup
  ) where

import Distribution.Server.Prelude

import qualified Distribution.Server.Framework.BlobStorage as Blob
import Distribution.Server.Framework.BlobStorage (BlobStores(..), BlobId)
import Distribution.Server.Util.ReadDigest
import Distribution.Server.Features.Security.MD5
import Distribution.Server.Features.Security.SHA256

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as Tar
import Distribution.Server.Util.GZip (decompressNamed)
import Control.Monad.State (StateT, evalStateT, MonadState, get, gets, put)
import Control.Monad.Except (ExceptT, runExceptT, MonadError(..))
import Data.Time (UTCTime)
import qualified Data.Time as Time
import Data.Time.Format (defaultTimeLocale)
import Data.Typeable (typeOf)

import Distribution.Parsec (Parsec(..))
import Distribution.Server.Util.Merge
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as BS (readFile)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Csv as Csv
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Vector as Vector
import qualified Data.Map as Map
import System.FilePath ((</>), takeDirectory, splitDirectories)
import System.Directory (doesFileExist, doesDirectoryExist)
import Distribution.Text
import Data.Map (Map)
import Data.Version (Version)
import qualified Data.Version as Version
import Text.ParserCombinators.ReadP (readP_to_S)

--------------------------------------------------------------------------------
-- Creating/restoring backups                                                 --
--------------------------------------------------------------------------------

data BackupEntry =
    BackupByteString [FilePath] ByteString
  | BackupBlob [FilePath] BlobId

data RestoreBackup st = RestoreBackup {
    restoreEntry    :: BackupEntry -> Restore (RestoreBackup st)
  , restoreFinalize :: Restore st
  }

instance Functor RestoreBackup where
  f `fmap` RestoreBackup {..} = RestoreBackup {
      restoreEntry    = liftM (fmap f) . restoreEntry
    , restoreFinalize = liftM f restoreFinalize
    }

restoreBackupUnimplemented :: RestoreBackup st
restoreBackupUnimplemented = RestoreBackup {
    restoreEntry    = const (return restoreBackupUnimplemented)
  , restoreFinalize = fail "Backup unimplemented"
  }

data AbstractRestoreBackup = AbstractRestoreBackup {
    abstractRestoreEntry    :: BlobStores -> BackupEntry -> IO (Either String AbstractRestoreBackup)
  , abstractRestoreFinalize :: BlobStores -> IO (Either String (IO ()))
  }

abstractRestoreBackup :: (st -> IO ()) -> RestoreBackup st -> AbstractRestoreBackup
abstractRestoreBackup putSt = go
  where
    go RestoreBackup {..} = AbstractRestoreBackup {
        abstractRestoreEntry = \store entry ->
          fmap go <$> do runRestore store $ restoreEntry entry
      , abstractRestoreFinalize = \store ->
          fmap putSt <$> runRestore store restoreFinalize
      }

instance Monoid AbstractRestoreBackup where
  mempty = AbstractRestoreBackup {
      abstractRestoreEntry = \_ _ -> return . Right $ mempty
    , abstractRestoreFinalize = \_ -> return . Right $ return ()
    }
  mappend = (<>)

instance Semigroup AbstractRestoreBackup where
  (AbstractRestoreBackup run fin) <> (AbstractRestoreBackup run' fin') = AbstractRestoreBackup {
      abstractRestoreEntry = \store entry -> do
         res <- run store entry
         case res of
           Right backup -> do
             res' <- run' store entry
             return $ fmap (mappend backup) res'
           Left bad -> return $ Left bad
    , abstractRestoreFinalize = \store -> do
         res <- fin store
         case res of
           Right finalizer -> do
             res' <- fin' store
             return $ fmap (finalizer >>) res'
           Left bad -> return $ Left bad
    }

--------------------------------------------------------------------------------
-- Utilities for creating RestoreBackup objects                               --
--------------------------------------------------------------------------------

concatM :: (Monad m) => [a -> m a] -> (a -> m a)
concatM fs = foldr (>=>) return fs

-- | Transitional type aliases. Callers should migrate to typed
-- cassava records ('Csv.ToRecord' / 'Csv.FromRecord').
type CSV    = [[BS8.ByteString]]
type Record = [BS8.ByteString]

-- | A table of @datafiles/schema.sql@, with the columns we export.
--
-- Its export is the file @<table>.csv@, whose first row names the columns. It
-- can be loaded into the table exactly as it is, which is what
-- @datafiles/import-backup.sh@ does, and restoring a backup reads that same
-- file. So the names and the values' formats must be what PostgreSQL expects.
data Table = Table {
    tableName    :: String
  , tableColumns :: [BS8.ByteString]
  }

tableToBackup :: Table -> [Record] -> BackupEntry
tableToBackup table rows =
    BackupByteString [tableName table ++ ".csv"] (Csv.encode (tableColumns table : rows))

-- | Restore some state from its tables, given how to add one row of each.
restoreTables :: st -> [(Table, Record -> st -> Restore st)] -> RestoreBackup st
restoreTables st tables = RestoreBackup {
    restoreEntry    = \entry -> do
      !st' <- restoreTablesEntry tables entry st
      return (restoreTables st' tables)
  , restoreFinalize = return st
  }

-- | Restore one entry, if it is one of the tables
restoreTablesEntry :: [(Table, Record -> st -> Restore st)] -> BackupEntry -> st -> Restore st
restoreTablesEntry tables entry st = case entry of
    BackupByteString [file] bs
      | (table, addRow) : _ <- [ t | t <- tables, tableName (fst t) ++ ".csv" == file ] -> do
          rows <- importCSV file bs
          case rows of
            header : body | header == tableColumns table -> concatM (map addRow body) st
            _ -> fail $ file ++ ": expected the columns " ++ show (tableColumns table)
    _ -> return st

-- | Finish restoring with a step that can fail
mapFinalize :: (a -> Restore b) -> RestoreBackup a -> RestoreBackup b
mapFinalize f RestoreBackup {..} = RestoreBackup {
      restoreEntry    = fmap (mapFinalize f) . restoreEntry
    , restoreFinalize = restoreFinalize >>= f
    }

badRow :: Table -> Record -> Restore a
badRow table row = fail $ "Invalid row for " ++ tableName table ++ ": " ++ show row

-- | Text goes into the CSV files as UTF-8.
textField :: Text.Text -> BS8.ByteString
textField = Text.encodeUtf8

stringField :: String -> BS8.ByteString
stringField = textField . Text.pack

fieldText :: BS8.ByteString -> Text.Text
fieldText = Text.decodeUtf8With Text.lenientDecode

fieldString :: BS8.ByteString -> String
fieldString = Text.unpack . fieldText

-- | A @BYTEA@ value
byteaField :: BS8.ByteString -> BS8.ByteString
byteaField bs = BS8.pack "\\x" <> Base16.encode bs

parseBytea :: MonadFail m => String -> BS8.ByteString -> m BS8.ByteString
parseBytea label field = case Base16.decode (BS8.drop 2 field) of
    Right bs | BS8.take 2 field == BS8.pack "\\x" -> return bs
    _ -> fail $ "Unable to parse " ++ label

-- | A value that can be @NULL@, which is written @\N@
nullable :: (a -> BS8.ByteString) -> Maybe a -> BS8.ByteString
nullable = maybe (BS8.pack "\\N")

parseNullable :: Monad m => (BS8.ByteString -> m a) -> BS8.ByteString -> m (Maybe a)
parseNullable p field
  | field == BS8.pack "\\N" = return Nothing
  | otherwise               = Just <$> p field

-- | Parse CSV using cassava, returning rows as @[[ByteString]]@.
-- This is a transitional function; callers should migrate to typed
-- cassava decoding.
importCSV :: (Monad m, MonadFail m) => FilePath -> ByteString -> m [[BS8.ByteString]]
importCSV filename inp =
    case Csv.decode Csv.NoHeader inp :: Either String (Vector.Vector (Vector.Vector BS8.ByteString)) of
      Left err  -> fail $ "Error parsing CSV " ++ filename ++ ": " ++ err
      Right rows -> return
        [ Vector.toList row
        | row <- Vector.toList rows
        , not (isBlankRow row)
        ]
  where
    isBlankRow row = Vector.length row == 1 && Vector.head row == BS8.empty

parseRead :: forall a m. (Read a, Monad m, MonadFail m, Typeable a) => String -> BS8.ByteString -> m a
parseRead label bs = case readConsume reads (BS8.unpack bs) of
    [value] -> return value
    _       -> fail $ "Unable to 'read' " ++ label ++ " "
                   ++ show bs
                   ++ " as type " ++ show (typeOf (undefined :: a))

parseUTCTime :: (Monad m, MonadFail m, MonadError String m) => String -> BS8.ByteString -> m UTCTime
parseUTCTime label bs =
    case parseTimeMaybe timeFormatSpec (BS8.unpack bs) of
      Nothing -> throwError $ "Unable to parse UTC timestamp " ++ label ++ ": " ++ show bs
      Just x  -> return x

formatUTCTime :: UTCTime -> BS8.ByteString
formatUTCTime = BS8.pack . Time.formatTime defaultTimeLocale timeFormatSpec

timeFormatSpec :: String
timeFormatSpec = "%Y-%m-%d %H:%M:%S%Q %z"

parseText :: forall a m. (Parsec a, Monad m, MonadFail m, Typeable a) => String -> BS8.ByteString -> m a
parseText label bs = case simpleParse (BS8.unpack bs) of
    Nothing -> fail $ "Unable to 'simpleParse' " ++ label ++ " "
                   ++ show bs
                   ++ " as type " ++ show (typeOf (undefined :: a))
    Just a -> return a

parseVersion :: (Monad m, MonadFail m) => String -> BS8.ByteString -> m Version
parseVersion label bs = case readConsume (readP_to_S Version.parseVersion) (BS8.unpack bs) of
    [value] -> return value
    _       -> fail $ "Unable to parse " ++ label ++ " " ++ show bs

parseBlobId :: (Monad m, MonadFail m) => String -> BS8.ByteString -> m BlobId
parseBlobId label bs = case Blob.readBlobId (stripByteaHex (BS8.unpack bs)) of
    Right blobId -> return blobId
    Left  err    -> fail $ "Unable to parse " ++ label ++ show bs ++ ": " ++ err

parseSHA :: (Monad m, MonadFail m) => String -> BS8.ByteString -> m SHA256Digest
parseSHA label bs = case readDigest (stripByteaHex (BS8.unpack bs)) of
    Right digest -> return digest
    Left  err    -> fail $ "Unable to parse " ++ label ++ show bs ++ ": " ++ err

parseMD5 :: (Monad m, MonadFail m) => String -> BS8.ByteString -> m MD5Digest
parseMD5 label bs = case readDigest (stripByteaHex (BS8.unpack bs)) of
    Right digest -> return digest
    Left  err    -> fail $ "Unable to parse " ++ label ++ show bs ++ ": " ++ err

-- | Strip the @\\x@ prefix used by PostgreSQL BYTEA hex format.
stripByteaHex :: String -> String
stripByteaHex ('\\':'x':rest) = rest
stripByteaHex s               = s

-- | Variation on 'read' that only returns matches that consume entire input.
readConsume :: ReadS a -> String -> [a]
readConsume p = map fst . filter (null . snd) . p

-- | Serialize a list of 'ByteString's as a PostgreSQL array literal,
-- e.g. @{"foo","bar,baz"}@, with backslash escaping.
toPgArray :: [BS8.ByteString] -> BS8.ByteString
toPgArray xs = BS8.concat
  [ BS8.singleton '{'
  , BS8.intercalate (BS8.singleton ',') (map pgQuote xs)
  , BS8.singleton '}'
  ]
  where
    pgQuote s = BS8.concat [BS8.singleton '"', BS8.concatMap esc s, BS8.singleton '"']
    esc '"'  = BS8.pack "\\\""
    esc '\\' = BS8.pack "\\\\"
    esc c    = BS8.singleton c

-- | Parse a PostgreSQL array literal back to a list of 'ByteString's.
parsePgArray :: BS8.ByteString -> [BS8.ByteString]
parsePgArray bs = case BS8.unpack bs of
    "{}" -> []
    '{':rest -> go rest
    _ -> []
  where
    go ('"':xs) = let (el, after) = parseQuoted xs in BS8.pack el : cont after
    go xs       = let (el, after) = break (\c -> c == ',' || c == '}') xs
                   in BS8.pack el : cont after
    cont (',':xs) = go xs
    cont _        = []
    parseQuoted ('\\':c:cs) = let (r, a) = parseQuoted cs in (c:r, a)
    parseQuoted ('"':cs)    = ([], cs)
    parseQuoted (c:cs)      = let (r, a) = parseQuoted cs in (c:r, a)
    parseQuoted []          = ([], [])

{-------------------------------------------------------------------------------
  Restore Monad

  This is a free monad. Monad laws:

  LEFT IDENTITY

    return x >>= f
  = RestoreDone x >>= f
  = f x

  RIGHT IDENTITY

    m >>= return
  = m >>= RestoreDone

  Induction on m:

    1.   RestoreDone x >>= RestoreDone
       = RestoreDone x
    2.   RestoreFail err >>= RestoreDone
       = RestoreFail err
    3.   RestoreAddBLob bs f >>= RestoreDone
       = RestoreAddBlob bs $ \bid -> f bid >>= RestoreDone
           { by induction }
       = RestoreAddBlob bs $ \bid -> f bid
           { eta reduction }
       = RestoreAddBlob bs f
    4. Analogous to (3).

  ASSOCIATIVITY

    You'll have to take my word for it :-)
-------------------------------------------------------------------------------}


data Restore a = RestoreDone a
               | RestoreFail String
               | RestoreAddBlob ByteString (BlobId -> Restore a)
               | RestoreGetBlob BlobId (ByteString -> Restore a)
               | RestoreFindBlob BlobId (Bool -> Restore a)

instance Monad Restore where
  return = pure
  RestoreDone x         >>= g = g x
  RestoreFail err       >>= _ = RestoreFail err
  RestoreAddBlob  bs  f >>= g = RestoreAddBlob  bs  $ \bid -> f bid >>= g
  RestoreGetBlob  bid f >>= g = RestoreGetBlob  bid $ \bs  -> f bs  >>= g
  RestoreFindBlob bid f >>= g = RestoreFindBlob bid $ \b   -> f b   >>= g

instance MonadFail Restore where
    fail   = RestoreFail

instance MonadError [Char] Restore where
  throwError = RestoreFail
  catchError (RestoreFail s) h = h s
  catchError x _ = x

instance Functor Restore where
  fmap = liftM

instance Applicative Restore where
  pure      = RestoreDone
  mf <*> mx = do f <- mf ; x <- mx ; return (f x)

runRestore :: BlobStores -> Restore a -> IO (Either String a)
runRestore stores = go
  where
    go :: forall a. Restore a -> IO (Either String a)
    go (RestoreDone a)        = return (Right a)
    go (RestoreFail err)      = return (Left err)
    go (RestoreAddBlob  bs  f) = Blob.add   (blobStoresMain stores) bs  >>= go . f
    go (RestoreGetBlob  bid f) = Blob.fetch (blobStoresMain stores) bid >>= go . f
    go (RestoreFindBlob bid f) = Blob.find                  stores  bid >>= go . f

restoreAddBlob :: ByteString -> Restore BlobId
restoreAddBlob = (`RestoreAddBlob` RestoreDone)

restoreGetBlob :: BlobId -> Restore ByteString
restoreGetBlob = (`RestoreGetBlob` RestoreDone)

-- | Do we have a blob with the specified ID?
restoreFindBlob :: BlobId -> Restore Bool
restoreFindBlob = (`RestoreFindBlob` RestoreDone)

--------------------------------------------------------------------------------
-- Import a backup                                                            --
--------------------------------------------------------------------------------

-- featureBackups must contain a SINGLE entry for each feature
restoreServerBackup :: BlobStores -> FilePath -> Bool
                    -> [(String, AbstractRestoreBackup)] -> IO (Maybe String)
restoreServerBackup store tarFile consumeBlobs featureBackups = do
    checkBlobDirExists
    tar <- BS.readFile tarFile
    finalizers <- evalImport store blobdir consumeBlobs featureBackups $ do
        fromEntries . Tar.read . decompressNamed tarFile $ tar
        finalizeBackups store (map fst featureBackups)
    completeBackups finalizers
  where
    blobdir = takeDirectory tarFile </> "blobs"
    checkBlobDirExists = do
      exists <- doesDirectoryExist blobdir
      when (not exists) $ fail $
           "Expected to find the blobs directory in the same location as the "
        ++ "tar file " ++ tarFile

-- A variant of importTar that finalizes immediately.
importBlank :: BlobStores -> [(String, AbstractRestoreBackup)] -> IO (Maybe String)
importBlank store featureBackups = do
    finalizers <- evalImport store "not-used" False featureBackups $
        finalizeBackups store (map fst featureBackups)
    completeBackups finalizers

-- | Call restoreFinalize for every backup. Caller must ensure that every
-- feature name is in the map.
finalizeBackups :: BlobStores -> [String] -> Import [IO ()]
finalizeBackups store list = forM list $ \name -> do
    features <- gets importStates
    liftIO $ putStrLn $ "finalising data for feature " ++ name
    mbackup  <- liftIO $ abstractRestoreFinalize (features Map.! name) store
    case mbackup of
        Left err       -> throwError $ "Error restoring data for feature " ++ name
                              ++ ":" ++ err
        Right finalize -> return finalize

completeBackups :: Either String [IO ()] -> IO (Maybe String)
completeBackups res = case res of
    Left err -> return $ Just err
    Right putSt -> sequence_ putSt >> return Nothing

-- internal import utils

newtype Import a = Import { unImp :: StateT ImportState (ExceptT String IO) a }
  deriving (Functor, Applicative, Monad, MonadIO, MonadState ImportState, MonadError String)

evalImport :: BlobStores -> FilePath -> Bool
           -> [(String, AbstractRestoreBackup)]
           -> Import a -> IO (Either String a)
evalImport store blobdir consumeBlobs featureBackups imp =
    runExceptT (evalStateT (unImp imp) initState)
  where
    initState = initialImportState store blobdir consumeBlobs featureBackups

data ImportState = ImportState {
    -- | The 'RestoreBackup' of each state
    importStates    :: !(Map String AbstractRestoreBackup),

    -- | The blob storage we are writing to
    importBlobStore :: BlobStores,

    -- | The backup blob dir we are reading from
    importBlobDir   :: FilePath,

    -- | If we should work in a mode where we destructively consume the blobs
    -- from the blob dir when adding them into the blob store. You might want
    -- to do this is to reduce the amount of disk I\/O, but you obviously have
    -- to be rather careful with it.
    importConsumeBlobs :: Bool,

    -- | We often read the same blob more than once, so this caches
    -- the blobs we've written as a map from blobid-string to blobid.
    importBlobsWritten :: Map String BlobId
  }

initialImportState :: BlobStores -> FilePath -> Bool
                   -> [(String, AbstractRestoreBackup)]
                   -> ImportState
initialImportState store blobdir consumeBlobs featureBackups = ImportState {
    importStates    = Map.fromList featureBackups,
    importBlobStore = store,
    importBlobDir   = blobdir,
    importConsumeBlobs = consumeBlobs,
    importBlobsWritten = Map.empty
  }

updateImportState :: String -> AbstractRestoreBackup -> Import ()
updateImportState feature !backup = do
  st <- get
  put $! st { importStates = Map.insert feature backup (importStates st) }

lookupBlobWritten :: String -> Import (Maybe BlobId)
lookupBlobWritten blobidstr = gets (Map.lookup blobidstr . importBlobsWritten)

addBlobsWritten :: String -> BlobId -> Import ()
addBlobsWritten blobidstr !blobid = do
  st <- get
  put $! st {
    importBlobsWritten = Map.insert blobidstr blobid (importBlobsWritten st)
  }


fromEntries :: Tar.Entries Tar.FormatError -> Import ()
fromEntries Tar.Done        = return ()
fromEntries (Tar.Fail err)  = throwError $ "Problem in backup tarball: " ++ show err
fromEntries (Tar.Next x xs) = fromEntry x >> fromEntries xs

fromEntry :: Tar.Entry -> Import ()
fromEntry entry =
    case Tar.entryContent entry of
      Tar.NormalFile bytes _  -> fromFile (Tar.entryPath entry) bytes
      Tar.Directory {}        -> return () -- ignore directory entries
      Tar.SymbolicLink target -> fromLink (Tar.entryPath entry) (Tar.fromLinkTarget target)
      _ -> throwError $ "Unexpected entry in backup tarball: " ++ Tar.entryPath entry

fromFile :: FilePath -> ByteString -> Import ()
fromFile path contents = fromBackupEntry path (`BackupByteString` contents)

fromLink :: FilePath -> FilePath -> Import ()
fromLink path linkTarget
  -- links have format "../../../blobs/${blobId}" (for some number of "../"s)
  | (blobIdStr : "blobs" : _) <- reverse (splitDirectories linkTarget) = do
      blobdir <- gets importBlobDir
      let blobFile = blobdir </> blobIdStr
      blobId <- checkBlobWrittenCache blobIdStr
                  (checkBlobFileExists blobFile >> importBlobFile blobFile)
      checkBlobIdAsExpected blobId blobIdStr blobFile
      fromBackupEntry path (`BackupBlob` blobId)

  | otherwise = throwError $ "Unexpected tar link entry: " ++ path
                                           ++ " -> " ++ linkTarget
  where
    checkBlobWrittenCache :: String -> Import BlobId -> Import BlobId
    checkBlobWrittenCache blobIdStr getBlobId = do
      mblobId <- lookupBlobWritten blobIdStr
      case mblobId of
        Just blobId -> return blobId
        Nothing     -> do
          blobId <- getBlobId
          addBlobsWritten blobIdStr blobId
          return blobId

    importBlobFile :: FilePath -> Import BlobId
    importBlobFile blobFile = do
      stores       <- gets importBlobStore
      consumeBlobs <- gets importConsumeBlobs
      if consumeBlobs
        then liftIO $ Blob.consumeFile (blobStoresMain stores) blobFile
        else liftIO $ Blob.add (blobStoresMain stores) =<< BS.readFile blobFile

    checkBlobFileExists :: FilePath -> Import ()
    checkBlobFileExists blobFile = do
      exists <- liftIO $ doesFileExist blobFile
      when (not exists) $ throwError $ "Missing blob file " ++ blobFile
                       ++ "\nneeded by backup entry " ++ path

    checkBlobIdAsExpected :: BlobId -> String -> FilePath -> Import ()
    checkBlobIdAsExpected blobId blobIdStr blobFile =
      when (Blob.blobMd5 blobId /= blobIdStr) $
        throwError $ "Incorrect blob file " ++ blobFile
            ++ "\nit actually has an md5sum of " ++ Blob.blobMd5 blobId


fromBackupEntry :: FilePath -> ([FilePath] -> BackupEntry) -> Import ()
fromBackupEntry path mkEntry
  | (_rootdir:featureName:pathEnd) <- splitDirectories path = do
  store         <- gets importBlobStore
  featureStates <- gets importStates
  case Map.lookup featureName featureStates of
    Just restorer -> do
      res <- liftIO $ abstractRestoreEntry restorer store (mkEntry pathEnd)
      case res of
        Left e          -> throwError $ "Error importing '" ++ path ++ "' :" ++ e
        Right restorer' -> updateImportState featureName restorer'
    Nothing -> throwError $ "Backup tarball contains file for unknown feature: " ++ featureName
fromBackupEntry path _ = throwError $ "Backup tarball contains unexpected file: " ++ path


--------------------------------------------------------------------------------
-- Compare tarballs                                                           --
--------------------------------------------------------------------------------

-- Used to compare export/import tarballs for equality by the backup/restore test:
equalTarBall :: ByteString -- ^ "Before" tarball
             -> ByteString -- ^ "After" tarball
             -> [String]
equalTarBall tar1 tar2 = do
  let entries :: Either String ([Tar.Entry], [Tar.Entry])
      entries = do
        entries1 <- sortBy (comparing Tar.entryTarPath) <$> readTar "before" tar1
        entries2 <- sortBy (comparing Tar.entryTarPath) <$> readTar "after"  tar2
        return (entries1, entries2)
  case entries of
    Left err -> [err]
    Right (entries1, entries2) ->
      flip concatMap (mergeBy (comparing Tar.entryTarPath) entries1 entries2) $ \mr -> case mr of
          OnlyInLeft  entry -> [Tar.entryPath entry ++ " only in 'before' tarball"]
          OnlyInRight entry -> [Tar.entryPath entry ++ " only in 'after' tarball"]
          InBoth entry1 entry2 -> concat [
                checkEq "content" Tar.entryContent,
                checkEq "permissions" Tar.entryPermissions,
                checkEq "ownership" Tar.entryOwnership
                -- Don't particularly care about modification time/tar format
              ]
            where
              tarPath = Tar.entryPath entry1
              checkEq :: Eq a => String -> (Tar.Entry -> a) -> [String]
              checkEq what f = if (f entry1 /= f entry2)
                                 then [tarPath ++ ": " ++ what ++ " did not match"]
                                 else []
  where
    readTar :: (Monad m, MonadError String m) => String -> ByteString -> m [Tar.Entry]
    readTar err = entriesToList err . Tar.read

    entriesToList :: (Monad m, MonadError String m, Show a) => String -> Tar.Entries a -> m [Tar.Entry]
    entriesToList err (Tar.Next entry entries) = liftM (entry :) $ entriesToList err entries
    entriesToList _   Tar.Done                 = return []
    entriesToList err (Tar.Fail s)             = throwError ("Could not read '" ++ err ++ "' tarball: " ++ show s)

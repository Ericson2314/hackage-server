{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NamedFieldPuns  #-}
{-# LANGUAGE OverloadedStrings  #-}
module Distribution.Server.Features.Security.Backup (
    securityBackup
  , securityRestore
  ) where

-- stdlib
import Data.Time
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BS.Lazy

-- hackage
import Distribution.Server.Features.Security.FileInfo
import Distribution.Server.Features.Security.State
import Distribution.Server.Features.Security.Types
import Distribution.Server.Features.Security.ResponseContentTypes
import Distribution.Server.Framework.BackupRestore

-- hackage-security
import Hackage.Security.Util.Some
import qualified Hackage.Security.Server as Sec
import qualified Hackage.Security.Util.Pretty as Sec

{-------------------------------------------------------------------------------
  Backup
-------------------------------------------------------------------------------}

-- | Backup the security state
--
-- We do not backup the actual keys; we re-load those from disk.
securityBackup :: SecurityState -> [BackupEntry]
securityBackup st =
    [ exportSecurityState st ]
 ++ case securityStateFiles st of
      Nothing -> []
      Just SecurityStateFiles{..} ->
        [ BackupByteString ["root.json"]    (tufFileContent securityRoot)
        , BackupByteString ["mirrors.json"] (tufFileContent securityMirrors)
        , BackupByteString ["snapshot.private"]  (showKey securitySnapshotKey)
        , BackupByteString ["timestamp.private"] (showKey securityTimestampKey)
        ]
  where
    showKey = Sec.renderJSON_NoLayout

securityStateTable :: Table
securityStateTable = Table "security_state"
    [ "tar_gz_length", "tar_gz_sha256", "tar_gz_md5"
    , "tar_length", "tar_sha256", "tar_md5"
    , "snapshot_version", "timestamp_version", "timestamp_time" ]

exportSecurityState :: SecurityState -> BackupEntry
exportSecurityState SecurityState{..} = tableToBackup securityStateTable
    [ fileInfoFields securityTarGzFileInfo
   ++ fileInfoFields securityTarFileInfo
   ++ [ BS8.pack (show securitySnapshotVersion)
      , BS8.pack (show securityTimestampVersion)
      , formatUTCTime securityTimestampTime ]
    ]
  where
    fileInfoFields FileInfo{..} =
      [ BS8.pack (show fileInfoLength)
      , BS8.pack ("\\x" ++ show fileInfoSHA256)
      , nullable (\md5 -> BS8.pack ("\\x" ++ show md5)) fileInfoMD5 ]

{-------------------------------------------------------------------------------
  Restore
-------------------------------------------------------------------------------}

data PartialState = PartialState {
    partialRoot              :: Maybe Root
  , partialMirrors           :: Maybe Mirrors
  , partialSnapshotKey       :: Maybe (Some Sec.Key)
  , partialTimestampKey      :: Maybe (Some Sec.Key)
  , partialTarGzFileInfo     :: Maybe FileInfo
  , partialTarFileInfo       :: Maybe FileInfo
  , partialTimestampVersion  :: Maybe Sec.FileVersion
  , partialSnapshotVersion   :: Maybe Sec.FileVersion
  , partialTimestampTime     :: Maybe UTCTime
  }

emptyPartialState :: PartialState
emptyPartialState = PartialState Nothing Nothing Nothing Nothing
                                 Nothing Nothing Nothing Nothing
                                 Nothing

securityRestore :: RestoreBackup SecurityState
securityRestore =
    aux emptyPartialState
  where
    aux :: PartialState -> RestoreBackup SecurityState
    aux st = RestoreBackup {
        restoreEntry    = restore st
      , restoreFinalize = finalize st
      }

    finalize :: PartialState -> Restore SecurityState
    finalize PartialState {
               partialRoot,
               partialMirrors,
               partialSnapshotKey,
               partialTimestampKey,
               partialTarGzFileInfo    = Just tarGzFileInfo,
               partialTarFileInfo      = Just tarFileInfo,
               partialSnapshotVersion  = Just snapshotVersion,
               partialTimestampVersion = Just timestampVersion,
               partialTimestampTime    = Just timestampTime
             } =
      return SecurityState {
        securityStateFiles = do
          root         <- partialRoot
          mirrors      <- partialMirrors
          snapshotKey  <- partialSnapshotKey
          timestampKey <- partialTimestampKey
          let (snapshot, timestamp) = signSnapshotAndTimestamp
                                        root          mirrors
                                        tarGzFileInfo tarFileInfo
                                        snapshotKey   snapshotVersion
                                        timestampKey  timestampVersion
                                        timestampTime
          return SecurityStateFiles {
            securityRoot            = root,
            securityMirrors         = mirrors,
            securitySnapshotKey     = snapshotKey,
            securityTimestampKey    = timestampKey,
            securitySnapshot        = snapshot,
            securityTimestamp       = timestamp
          },
        securityTarGzFileInfo    = tarGzFileInfo,
        securityTarFileInfo      = tarFileInfo,
        securitySnapshotVersion  = snapshotVersion,
        securityTimestampVersion = timestampVersion,
        securityTimestampTime    = timestampTime
      }
    finalize _ = fail "missing required security state entries"

    restore :: PartialState -> BackupEntry -> Restore (RestoreBackup SecurityState)
    restore st (BackupByteString ["root.json"] bs) =
      return $ aux st { partialRoot = Just (Root (mkTUFFile bs)) }
    restore st (BackupByteString ["mirrors.json"] bs) =
      return $ aux st { partialMirrors = Just (Mirrors (mkTUFFile bs)) }
    restore st (BackupByteString ["snapshot.private"] bs) = do
      snapshotKey <- importKey "snapshot.private" bs
      return $ aux st { partialSnapshotKey = Just snapshotKey }
    restore st (BackupByteString ["timestamp.private"] bs) = do
      timestampKey <- importKey "timestamp.private" bs
      return $ aux st { partialTimestampKey = Just timestampKey }
    restore st otherEntry =
      aux <$> restoreTablesEntry [(securityStateTable, importSecurityState)] otherEntry st

importKey :: FilePath -> BS.Lazy.ByteString -> Restore (Some Sec.Key)
importKey keyfile content =
    case Sec.parseJSON_NoKeys_NoLayout content of
      Left  err -> fail $ keyfile ++ ": " ++ Sec.pretty err
      Right key -> return key

importSecurityState :: Record -> PartialState -> Restore PartialState
importSecurityState [ tarGzLen, tarGzSHA256, tarGzMD5, tarLen, tarSHA256, tarMD5
                    , snapshotVersion, timestampVersion, timestampTime ] st = do
    tarGz     <- fileInfoFromFields tarGzLen tarGzSHA256 tarGzMD5
    tar       <- fileInfoFromFields tarLen tarSHA256 tarMD5
    snapshot  <- parseRead "snapshot version" snapshotVersion
    timestamp <- parseRead "timestamp version" timestampVersion
    time      <- parseUTCTime "last update time" timestampTime
    return st {
        partialTarGzFileInfo    = Just tarGz
      , partialTarFileInfo      = Just tar
      , partialSnapshotVersion  = Just snapshot
      , partialTimestampVersion = Just timestamp
      , partialTimestampTime    = Just time
      }
  where
    fileInfoFromFields len sha256 md5 = do
      fileInfoLength <- parseRead "file length" len
      fileInfoSHA256 <- parseSHA "file SHA256" sha256
      fileInfoMD5    <- parseNullable (parseMD5 "file MD5") md5
      return FileInfo{..}
importSecurityState row _ = badRow securityStateTable row

{-# LANGUAGE OverloadedStrings, MultiParamTypeClasses, FlexibleInstances, DeriveAnyClass, DeriveGeneric, DerivingStrategies, DeriveDataTypeable   #-}
{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE RecordWildCards      #-}
{-# LANGUAGE TemplateHaskell      #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE BangPatterns         #-}
-- | The part of the security state that the server signs itself, and when it
-- has to do so again.
module Distribution.Server.Features.Security.Signing where

-- stdlib
import Data.Time
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.ByteString.Lazy as BS.Lazy

import qualified Codec.Archive.Tar      as Tar
import qualified Codec.Compression.GZip as GZip

-- hackage
import Distribution.Server.Features.Security.FileInfo
import Distribution.Server.Features.Security.Orphans ()
import Distribution.Server.Features.Security.ResponseContentTypes
import Distribution.Server.Features.Security.Types
import Distribution.Server.Framework.MemSize
import qualified Distribution.Server.Features.Security.MD5 as MD5
import qualified Distribution.Server.Features.Security.SHA256 as SHA

-- hackage-security
import Hackage.Security.Util.Some
import qualified Hackage.Security.Server as Sec


-- | TUF specific state
--
-- The security state as a whole uniquely determines the TUF timestamp and
-- snapshot files.
--
data SecurityState =
     SecurityState {
       -- | The files from disk (root, mirrors plus operational keys). This is
       -- optional, but if not present then security is not in use.
       securityStateFiles       :: !(Maybe SecurityStateFiles)
     , securityTarGzFileInfo    :: !FileInfo        -- ^ 01-index.tar.gz size and hashes
     , securityTarFileInfo      :: !FileInfo        -- ^ 01-index.tar    size and hashes
     , securitySnapshotVersion  :: !Sec.FileVersion -- ^ version of snapshot.json
     , securityTimestampVersion :: !Sec.FileVersion -- ^ version of timestamp.json
     , securityTimestampTime    :: !UTCTime  -- ^ when the snapshot.json and
                                             -- timestamp.json last got updated
    }
  deriving (Show, Eq)

instance MemSize SecurityState where
  memSize (SecurityState a b c d e f) = memSize6 a b c d e f

initialSecurityState :: SecurityState
initialSecurityState =
    SecurityState {
      securityStateFiles       = Nothing,
      securityTarGzFileInfo    = tarGzFileInfo,
      securityTarFileInfo      = tarFileInfo,
      securitySnapshotVersion  = Sec.versionInitial,
      securityTimestampVersion = Sec.versionInitial,
      securityTimestampTime    = epoch1970
    }
  where
    emptyTar      = Tar.write []
    emptyTarGz    = GZip.compress emptyTar
    tarGzFileInfo = infoOf emptyTarGz
    tarFileInfo   = infoOf emptyTar
    infoOf bytes  = FileInfo (fromIntegral (BS.Lazy.length bytes)) (SHA.sha256 bytes) (Just (MD5.md5 bytes))
    epoch1970     = posixSecondsToUTCTime 0

{-------------------------------------------------------------------------------
  Updates
-------------------------------------------------------------------------------}

-- | This is used whenever any of the external files change
setRootMirrorsAndKeys :: Root -> Mirrors
                      -> Some Sec.Key -> Some Sec.Key
                      -> UTCTime
                      -> SecurityState -> SecurityState
setRootMirrorsAndKeys root mirrors snapshotKey timestampKey now st =
    updateSnapshotAndTimestamp now $
      st {
        securityStateFiles =
          Just SecurityStateFiles {
            securityRoot            = root,
            securityMirrors         = mirrors,
            securitySnapshotKey     = snapshotKey,
            securityTimestampKey    = timestampKey,
            -- these two get filled in by updateSnapshotAndTimestamp
            securitySnapshot        = error "snapshot cache not set",
            securityTimestamp       = error "timestamp cache not set"
          }
      }

-- | Like 'setRootMirrorsAndKeys', but does nothing if the external files are
-- the same as the stored ones. Returns whether they changed.
setRootMirrorsAndKeysIfChanged :: Root -> Mirrors
                               -> Some Sec.Key -> Some Sec.Key
                               -> UTCTime
                               -> SecurityState -> (Bool, SecurityState)
setRootMirrorsAndKeysIfChanged root mirrors snapshotKey timestampKey now st
    | changed   = (True, setRootMirrorsAndKeys root mirrors snapshotKey timestampKey now st)
    | otherwise = (False, st)
  where
    changed = case securityStateFiles st of
          Nothing -> True
          Just SecurityStateFiles{..} ->
               securityRoot         /= root
            || securityMirrors      /= mirrors
            || securitySnapshotKey  /= snapshotKey
            || securityTimestampKey /= timestampKey


-- | This is used whenever the main index is updated
setTarGzFileInfo :: FileInfo -> FileInfo -> UTCTime
                 -> SecurityState -> SecurityState
setTarGzFileInfo tarGzFileInfo tarFileInfo now st@SecurityState{..}
    | securityTarGzFileInfo == tarGzFileInfo
   && securityTarFileInfo   == tarFileInfo = st
    | otherwise =
        updateSnapshotAndTimestamp now $
          st { securityTarGzFileInfo = tarGzFileInfo
             , securityTarFileInfo   = tarFileInfo
             }


-- | This is used by a cron job to resign the snapshot and timestamp if they
-- are too old.
resignSnapshotAndTimestamp :: Int -> UTCTime -> SecurityState -> SecurityState
resignSnapshotAndTimestamp maxAge now st
    | tooOld    = updateSnapshotAndTimestamp now st
    | otherwise = st
  where
    -- Is the existing update too old?
    tooOld = (now `diffUTCTime` securityTimestampTime st)
          >= fromIntegral maxAge


-- | Increment the snapshot and timestamp versions and resign them both.
updateSnapshotAndTimestamp :: UTCTime -> SecurityState -> SecurityState
updateSnapshotAndTimestamp now st@SecurityState{..} =
    case securityStateFiles of
      Nothing -> st
      Just files@SecurityStateFiles{..} ->
        let !snapshotVersion  = Sec.versionIncrement securitySnapshotVersion
            !timestampVersion = Sec.versionIncrement securityTimestampVersion
            (snapshot, timestamp) =
              signSnapshotAndTimestamp
                securityRoot          securityMirrors
                securityTarGzFileInfo securityTarFileInfo
                securitySnapshotKey   snapshotVersion
                securityTimestampKey  timestampVersion
                now
        in st {
          securityStateFiles       = Just files {
            securitySnapshot       = snapshot,
            securityTimestamp      = timestamp
          },
          securitySnapshotVersion  = snapshotVersion,
          securityTimestampVersion = timestampVersion,
          securityTimestampTime    = now
        }

-- | Construct the TUF snapshot and timestamp files
--
signSnapshotAndTimestamp :: Root -> Mirrors
                         -> FileInfo -> FileInfo
                         -> Some Sec.Key -> Sec.FileVersion
                         -> Some Sec.Key -> Sec.FileVersion
                         -> UTCTime
                         -> (Snapshot, Timestamp)
signSnapshotAndTimestamp root mirrors
                         tarGzFileInfo tarFileInfo
                         snapshotKey snapshotVersion
                         timestampKey timestampVersion
                         now =
    (ssFile, ttFile)
  where
    -- Construct new snapshot
    snapshot = Sec.Snapshot {
        Sec.snapshotVersion     = snapshotVersion
      , Sec.snapshotExpires     = Sec.expiresInDays now 3
      , Sec.snapshotInfoRoot    = toSecFileInfo (fileInfo root)
      , Sec.snapshotInfoMirrors = toSecFileInfo (fileInfo mirrors)
      , Sec.snapshotInfoTarGz   = toSecFileInfo tarGzFileInfo
      , Sec.snapshotInfoTar     = Just (toSecFileInfo tarFileInfo)
      }
    ssSigned = Sec.withSignatures layout [snapshotKey] snapshot
    ssRaw    = Sec.renderJSON layout ssSigned
    ssMD5    = MD5.md5     ssRaw
    ssSHA256 = SHA.sha256  ssRaw
    ssFile   = Snapshot TUFFile {
                 _tufFileContent    = ssRaw
               , _tufFileLength     = fromIntegral $ BS.Lazy.length ssRaw
               , _tufFileHashMD5    = ssMD5
               , _tufFileHashSHA256 = ssSHA256
               }

    -- Construct timestamp
    -- We don't actually use the SHA256 of the timestamp for anything; we
    -- compute it just for uniformity's sake.
    timestamp = Sec.Timestamp {
        timestampVersion      = timestampVersion
      , timestampExpires      = Sec.expiresInDays now 3
      , timestampInfoSnapshot = secFileInfo ssFile
      }
    ttSigned = Sec.withSignatures layout [timestampKey] timestamp
    ttRaw    = Sec.renderJSON layout ttSigned
    ttMD5    = MD5.md5     ttRaw
    ttSHA256 = SHA.sha256  ttRaw
    ttFile   = Timestamp TUFFile {
                 _tufFileContent    = ttRaw
               , _tufFileLength     = fromIntegral $ BS.Lazy.length ttRaw
               , _tufFileHashMD5    = ttMD5
               , _tufFileHashSHA256 = ttSHA256
               }

    layout = Sec.hackageRepoLayout


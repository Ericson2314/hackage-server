-- | The acid-state implementation of the download count store.
--
-- We maintain
--
-- 1. In-memory (ACID): today's download counts per package version
--
-- 2. In-memory (cache): total download count over the last 30 days per package
--    (across all versions). This is computed once per day from the on-disk
--    statistics (3).
--
-- 3. On-disk: total download per package per version per day. These are stored
--    in safe-copy format, one file per package; this allows to quickly load
--    the statistics for a given package to compute custom reports.
--
-- 4. On-disk: total download per package per version per day, stored as a single
--    CSV file that we append (1) to once per day. Strictly speaking this is
--    redundant, as this information is also stored in (3).
module Distribution.Server.Features.DownloadCount.Acid
  ( acidStore
  ) where

import Distribution.Server.Features.DownloadCount.Backup
import qualified Distribution.Server.Features.DownloadCount.State as State
import Distribution.Server.Features.DownloadCount.State
         ( InMemStats(..), OnDiskStats, RecentDownloads, TotalDownloads )
import qualified Distribution.Server.Features.DownloadCount.Store as Store
import Distribution.Server.Framework
import Distribution.Server.Framework.BackupRestore
import Distribution.Server.Util.CountingMap (cmFromCSV)

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (IOException, evaluate, try)
import Data.Time.Calendar (Day, addDays)
import Data.Time.Clock (getCurrentTime, utctDay)

acidStore :: FilePath -> IO Store.Backend
acidStore stateDir = do
  inMemState <- inMemStateComponent stateDir
  let onDiskState = onDiskStateComponent stateDir
  (recent, total) <- computeRecentAndTotalDownloads =<< getState onDiskState
  recentCache <- newMemStateWHNF recent
  totalCache  <- newMemStateWHNF total
  -- Starting a new day updates the files and caches below as well as the
  -- acid state, so registrations are serialised.
  lock <- newMVar ()

  let -- Replace the history, and everything computed from it.
      setHistory :: OnDiskStats -> IO ()
      setHistory onDiskStats = do
        State.writeOnDiskStats (dcPath stateDir </> "ondisk") onDiskStats
        (recent', total') <- computeRecentAndTotalDownloads onDiskStats
        writeMemState recentCache recent'
        writeMemState totalCache total'
        State.reconstructLog (dcPath stateDir) onDiskStats

      -- Fold a finished day into the history, and everything computed from it.
      finishDay :: InMemStats -> IO ()
      finishDay inMemStats = do
        -- we can discard the large eventlog by writing a small checkpoint
        createCheckpoint (stateHandle inMemState)

        -- Write the day's downloads to the log
        State.appendToLog (dcPath stateDir) inMemStats

        -- Update the on-disk statistics and recompute recent downloads.
        -- Only the packages downloaded that day need writing out.
        (onDiskStats', changedPkgs) <- State.updateHistory inMemStats <$> getState onDiskState
        State.writeOnDiskStatsFor (dcPath stateDir </> "ondisk") changedPkgs onDiskStats'
        --TODO: we still recompute these from the whole history rather than
        -- updating them with the day's downloads
        (recent', total') <- computeRecentAndTotalDownloads onDiskStats'
        writeMemState recentCache recent'
        writeMemState totalCache total'

  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.registerDownloads = \today pkgs -> liftIO $ withMVar lock $ \() -> do
            --TODO: starting a new day should be a daily cron job rather than
            -- done by the next registration: it does a lot of I/O (it
            -- rewrites the whole on-disk history) and holds up registration
            -- while it runs.
            today' <- query (stateHandle inMemState) State.RecordedToday
            -- Nothing to record, so avoid logging an event.
            unless (null pkgs && today == today') $ do
              mPrevious <- updateState inMemState (State.RegisterDownloadsOn today pkgs)
              mapM_ finishDay mPrevious
        , Store.getRecentDownloads = readMemState recentCache
        , Store.getTotalDownloads = readMemState totalCache
        , Store.exportDownloadCounts = liftIO $ do
            onDiskStats <- getState onDiskState
            let [BackupByteString _ bs] = onDiskBackup onDiskStats
            return bs
        , Store.importDownloadCounts = \csv -> liftIO $ do
            parsed <- try (evaluate =<< cmFromCSV csv)
            case parsed of
              Left err -> return (Left (show (err :: IOException)))
              Right onDiskStats -> withMVar lock $ \() -> Right <$> setHistory onDiskStats
        }
    , Store.backendState = [ abstractAcidStateComponent inMemState
                           , abstractOnDiskStateComponent onDiskState
                           ]
    , Store.backendCaches = [
          CacheComponent {
            cacheDesc       = "recent package downloads cache",
            getCacheMemSize = memSize <$> readMemState recentCache
          },
          CacheComponent {
            cacheDesc       = "total package downloads cache",
            getCacheMemSize = memSize <$> readMemState totalCache
          }
        ]
    }

inMemStateComponent :: FilePath -> IO (StateComponent AcidState State.InMemStats)
inMemStateComponent stateDir = do
  initSt <- State.initInMemStats . utctDay <$> getCurrentTime
  st <- openLocalStateFrom (dcPath stateDir </> "inmem") initSt
  return StateComponent {
      stateDesc    = "Today's download counts"
    , stateHandle  = st
    , getState     = query st State.GetInMemStats
    , putState     = update st . State.ReplaceInMemStats
    , backupState  = \_ -> inMemBackup
    , restoreState = inMemRestore
    , resetState   = inMemStateComponent
    }

onDiskStateComponent :: FilePath -> StateComponent OnDiskState OnDiskStats
onDiskStateComponent stateDir = StateComponent {
      stateDesc    = "All time download counts"
    , stateHandle  = OnDiskState
    , getState     = State.readOnDiskStats (dcPath stateDir </> "ondisk")
    , putState     = \onDiskStats -> do
                       --TODO: we should extend the backup system so we can
                       -- write these files out incrementally
                       State.writeOnDiskStats (dcPath stateDir </> "ondisk") onDiskStats
                       State.reconstructLog (dcPath stateDir) onDiskStats
    , backupState  = \_ -> onDiskBackup
    , restoreState = onDiskRestore
    , resetState   = return . onDiskStateComponent
    }

getRecentDayRange :: Integer -> IO (Day, Day)
getRecentDayRange numDays = do
  lastDay <- utctDay <$> getCurrentTime
  let firstDay = addDays (negate numDays) lastDay
  return (firstDay, lastDay)

computeRecentAndTotalDownloads :: OnDiskStats -> IO (RecentDownloads, TotalDownloads)
computeRecentAndTotalDownloads onDiskStats = do
  recentRange <- getRecentDayRange 30
  return $ State.initRecentAndTotalDownloads recentRange onDiskStats

dcPath :: FilePath -> FilePath
dcPath stateDir = stateDir </> "db" </> "DownloadCount"

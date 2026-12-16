{-# LANGUAGE RankNTypes, NamedFieldPuns, RecordWildCards #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE NumericUnderscores #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- | Download counts
--
-- Downloads that arrive are accumulated in memory and registered with the
-- store as a single batch once per flush interval, so that a busy server does
-- not write to the store once per download. A hard crash loses at most one
-- flush interval worth of counts. How the store keeps them is up to its
-- backend; see "Distribution.Server.Features.DownloadCount.Acid".
module Distribution.Server.Features.DownloadCount (
    DownloadFeature(..)
  , DownloadResource(..)
  , initDownloadFeature
  , RecentDownloads
  , TotalDownloads
  ) where

import Distribution.Server.Framework
import Distribution.Server.Framework.BackupRestore (importCSV)

import Distribution.Server.Features.DownloadCount.Types
import Distribution.Server.Features.DownloadCount.Acid (acidStore)
import qualified Distribution.Server.Features.DownloadCount.Store as Store
import Distribution.Server.Features.Core
import Distribution.Server.Features.Users

import Distribution.Package
import Distribution.Server.Util.CountingMap (cmToList)

import Data.Time.Calendar (Day)
import Data.Time.Clock (getCurrentTime, utctDay)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, swapTVar)
import Control.Exception (SomeException, try)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)
import Data.Aeson (ToJSON)
import qualified Data.Aeson as Aeson
import Data.List (sortBy)
import Data.Function (on)

data DownloadFeature = DownloadFeature {
    downloadFeatureInterface :: HackageFeature
  , downloadResource         :: DownloadResource
  , totalPackageDownloads    :: forall m. MonadIO m => m TotalDownloads
  , recentPackageDownloads   :: forall m. MonadIO m => m RecentDownloads
  }

instance IsHackageFeature DownloadFeature where
    getFeatureInterface = downloadFeatureInterface

data DownloadResource = DownloadResource {
    topDownloads :: Resource
  }

data PackageDownloads = PackageDownloads {
    packageName :: !String
  , downloads   :: !Int
  }
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (ToJSON)


initDownloadFeature :: ServerEnv
                    -> IO (CoreFeature -> UserFeature -> IO DownloadFeature)
initDownloadFeature serverEnv@ServerEnv{serverStateDir} = do
    backend          <- acidStore serverStateDir
    pendingDownloads <- newTVarIO Map.empty

    return $ \core users -> do
      let feature = downloadFeature core users serverEnv backend pendingDownloads

      registerHook (packageDownloadHook core) $ \pkgid ->
        atomically $ modifyTVar' pendingDownloads (Map.insertWith (+) pkgid 1)
      return feature

downloadFeature :: CoreFeature
                -> UserFeature
                -> ServerEnv
                -> Store.Backend
                -> TVar (Map.Map PackageId Int)
                -> DownloadFeature

downloadFeature CoreFeature{}
                UserFeature{..}
                ServerEnv{serverVerbosity, serverFlushDownloadsPeriod}
                backend
                pendingDownloads
  = DownloadFeature{..}
  where
    store = Store.backendStore backend
    -- Writing a checkpoint is part of the backend's lifecycle, not the store
    -- interface; it does nothing for backends without one.
    checkpoint = mapM_ abstractStateCheckpoint (Store.backendState backend)

    downloadFeatureInterface = (emptyHackageFeature "download") {
        featureResources = [ topDownloads downloadResource
                           , downloadCSV
                           ]
      , featureRunHook   = void $ forkIO (flushDownloadsLoop serverFlushDownloadsPeriod)
      , featureState     = Store.backendState backend
      , featurePreShutdown = shutdownFlush
      , featureCaches    = Store.backendCaches backend
      }

    recentPackageDownloads :: MonadIO m => m RecentDownloads
    recentPackageDownloads = Store.getRecentDownloads store

    totalPackageDownloads :: MonadIO m => m TotalDownloads
    totalPackageDownloads = Store.getTotalDownloads store

    flushDownloadsLoop :: Int -> IO ()
    flushDownloadsLoop flushInterval = forever $ do
        threadDelay flushInterval
        flushDownloadsSafe

    logErrors :: String -> IO () -> IO ()
    logErrors what action = do
        outcome <- try action
        case outcome of
          Right () -> return ()
          Left err -> lognotice serverVerbosity $
            what ++ ": " ++ show (err :: SomeException)

    flushDownloadsSafe :: IO ()
    flushDownloadsSafe =
        logErrors "Error recording download counts" flushDownloads

    shutdownFlush :: IO ()
    shutdownFlush = do
        flushDownloadsSafe
        logErrors "Error checkpointing download counts" checkpoint

    flushDownloads :: IO ()
    flushDownloads = do
        today  <- getToday
        counts <- atomically $ swapTVar pendingDownloads Map.empty
        -- Registered even if empty, so that the store learns of a new day.
        Store.registerDownloads store today (Map.toList counts)

    downloadResource = DownloadResource {
      topDownloads = (resourceAt "/packages/top.:format")
        { resourceDesc = [ (GET, "Get top downloaded packages for the last 30 days")]
        , resourceGet  = [ ("json", serveDownloadTopJSON) ]
        }
      }

    serveDownloadTopJSON :: DynamicPath -> ServerPartE Response
    serveDownloadTopJSON _ = do
      pkgList <- sortedPackages <$> recentPackageDownloads
      pure $ toResponse $ Aeson.toJSON pkgList

    sortedPackages :: RecentDownloads -> [PackageDownloads]
    sortedPackages = fmap (\(p, c) -> PackageDownloads (unPackageName p) c) . sortBy (flip compare `on` snd) . cmToList

    downloadCSV = (resourceAt "/packages/downloads.:format") {
        resourceDesc = [ (GET, "Get download counts")
                       , (PUT, "Upload download counts (for import)")
                       ]
      , resourceGet  = [ ("csv", getDownloadCounts) ]
      , resourcePut  = [ ("csv", putDownloadCounts) ]
      }

    getDownloadCounts :: DynamicPath -> ServerPartE Response
    getDownloadCounts _path = do
      guardAuthorised_ [InGroup adminGroup]
      toResponse <$> Store.exportDownloadCounts store

    putDownloadCounts :: DynamicPath -> ServerPartE Response
    putDownloadCounts _path = do
      guardAuthorised_ [InGroup adminGroup]
      fileContents <- expectCSV
      csv          <- importCSV "PUT input" fileContents
      --TODO: if the counts are large, can we stream them?
      imported     <- Store.importDownloadCounts store csv
      either fail return imported

      ok $ toResponse $ "Imported " ++ show (length csv) ++ " records\n"

{------------------------------------------------------------------------------
  Auxiliary
------------------------------------------------------------------------------}

getToday :: IO Day
getToday = utctDay <$> getCurrentTime

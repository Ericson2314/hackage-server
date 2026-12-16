{-# LANGUAGE RankNTypes #-}

module Distribution.Server.Features.DownloadCount.Store
  ( Backend(..)
  , Store(..)
  ) where

import Distribution.Server.Features.DownloadCount.Types
import Distribution.Server.Framework (AbstractStateComponent, CacheComponent)

import Distribution.Package (PackageId)

import Control.Monad.Trans (MonadIO)
import qualified Data.ByteString.Lazy as BSL
import Data.Time.Calendar (Day)
import Text.CSV (CSV)

data Backend = Backend {
    backendStore  :: Store
  , backendState  :: [AbstractStateComponent]
  , backendCaches :: [CacheComponent]
  }

data Store = Store {
    -- | Record a batch of downloads made on the given day:
    -- @(package, number of downloads)@ pairs. Possibly empty, which still
    -- tells the backend what day it is.
    registerDownloads     :: forall m. MonadIO m => Day -> [(PackageId, Int)] -> m ()
    -- | Downloads per package over the last 30 days, up to the last day
    -- before the one downloads are now being registered for.
  , getRecentDownloads    :: forall m. MonadIO m => m RecentDownloads
    -- | Downloads per package over all time, up to the same day.
  , getTotalDownloads     :: forall m. MonadIO m => m TotalDownloads
    -- | All the daily download counts, as CSV.
  , exportDownloadCounts  :: forall m. MonadIO m => m BSL.ByteString
    -- | Replace all the daily download counts with the given CSV, in the
    -- format of 'exportDownloadCounts'.
  , importDownloadCounts  :: forall m. MonadIO m => CSV -> m (Either String ())
  }

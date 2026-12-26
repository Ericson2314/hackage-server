{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
module Distribution.Server.Features.DownloadCount.Postgres
  ( postgresStore
  ) where

import Distribution.Server.Features.DownloadCount.Types (RecentDownloads, TotalDownloads)
import qualified Distribution.Server.Features.DownloadCount.Store as Store
import Distribution.Server.Framework

import Distribution.Package
import Distribution.Text (display, simpleParse)
import Distribution.Server.Util.CountingMap (cmEmpty, cmInsert)

import Data.Int (Int32, Int64)
import qualified Data.Map as Map
import Data.Time.Calendar (Day)
import Data.Time.Clock (getCurrentTime, utctDay)
import Database.PostgreSQL.Simple (Only(..))

postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool = do
  today <- utctDay <$> getCurrentTime
  runPgStatement pool $ void $
    pgExecute "INSERT INTO downloads_today_meta (id, today) VALUES (1, ?) ON CONFLICT DO NOTHING" (Only today)
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.rollOverDay = liftIO . dbRollOverDay pool
        , Store.registerDownloads = liftIO . dbRegisterDownloads pool
        , Store.recentAndTotalDownloads = \firstDay lastDay -> liftIO $
            dbRecentAndTotalDownloads pool firstDay lastDay
        }
    }

-- | Start counting downloads for the given day, unless already counting for
-- it. If the day changed, moves the counts so far to the history.
dbRollOverDay :: PgConnection -> Day -> IO Bool
dbRollOverDay pool today = runPgTx pool $ do
  previous <- pgQuery "SELECT today FROM downloads_today_meta WHERE today <> ? FOR UPDATE" (Only today)
  case previous of
    [] -> return False
    Only day : _ -> do
      void $ pgExecute
        "INSERT INTO download_history AS history (pkg_name, pkg_version, day, count)\
        \ SELECT pkg_name, pkg_version, ?, count FROM downloads_today\
        \ ON CONFLICT (pkg_name, pkg_version, day) DO UPDATE SET count = history.count + excluded.count"
        (Only (day :: Day))
      void $ pgExecute "DELETE FROM downloads_today" ()
      void $ pgExecute "UPDATE downloads_today_meta SET today = ?" (Only today)
      return True

-- | Add to today's counts.
dbRegisterDownloads :: PgConnection -> [(PackageId, Int)] -> IO ()
dbRegisterDownloads pool downloads = runPgTx pool $ do
  -- A statement can only change a row once
  let counts = Map.toList (Map.fromListWith (+) downloads)
  registerPackageIds (map fst counts)
  pgExecuteMany
    "INSERT INTO downloads_today AS today (pkg_name, pkg_version, count) VALUES (?, ?, ?)\
    \ ON CONFLICT (pkg_name, pkg_version) DO UPDATE SET count = today.count + excluded.count"
    [ (display (packageName pkgid), display (packageVersion pkgid), fromIntegral count :: Int32)
    | (pkgid, count) <- counts ]

-- | The downloads of each package in the history, between two days (both
-- included) and in total.
dbRecentAndTotalDownloads :: PgConnection -> Day -> Day -> IO (RecentDownloads, TotalDownloads)
dbRecentAndTotalDownloads pool firstDay lastDay = do
  rows <- runPgStatement pool $ pgQuery
    "SELECT pkg_name, coalesce(sum(count) FILTER (WHERE day BETWEEN ? AND ?), 0), sum(count)\
    \ FROM download_history GROUP BY pkg_name" (firstDay, lastDay)
  let add (recents, totals) (name, recent, total) =
        case simpleParse name of
          Nothing      -> (recents, totals)
          Just pkgname ->
            let !recents' = if recent > 0 then cmInsert pkgname (fromIntegral recent) recents else recents
                !totals'  = cmInsert pkgname (fromIntegral total) totals
            in (recents', totals')
  return $ foldl' add (cmEmpty, cmEmpty) (rows :: [(String, Int64, Int64)])

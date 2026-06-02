{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.AnalyticsPixels.Backup (
    analyticsPixelsBackup,
    analyticsPixelsRestore
  ) where

import Distribution.Server.Features.AnalyticsPixels.Types (AnalyticsPixel(..))
import qualified Distribution.Server.Features.AnalyticsPixels.State as Acid
import Distribution.Server.Framework.BackupRestore

import qualified Data.Set as Set
import qualified Data.Map as Map
import qualified Data.ByteString.Char8 as BS8

import Distribution.Text (display)

analyticsPixelsTable :: Table
analyticsPixelsTable = Table "analytics_pixels" ["pkg_name", "pixel_url"]

analyticsPixelsBackup :: Acid.AnalyticsPixelsState -> [BackupEntry]
analyticsPixelsBackup (Acid.AnalyticsPixelsState m) =
    [ tableToBackup analyticsPixelsTable
        [ [BS8.pack (display pkgname), textField (analyticsPixelUrl pixel)]
        | (pkgname, pixels) <- Map.toList m
        , pixel             <- Set.toList pixels ]
    ]

analyticsPixelsRestore :: RestoreBackup Acid.AnalyticsPixelsState
analyticsPixelsRestore =
    Acid.AnalyticsPixelsState <$> restoreTables Map.empty [(analyticsPixelsTable, addRow)]
  where
    addRow [pkgStr, urlStr] m = do
      pkgname <- parseText "package name" pkgStr
      return (Map.insertWith Set.union pkgname (Set.singleton (AnalyticsPixel (fieldText urlStr))) m)
    addRow row _ = badRow analyticsPixelsTable row

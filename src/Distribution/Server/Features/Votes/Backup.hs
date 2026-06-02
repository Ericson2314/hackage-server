{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Votes.Backup (
    votesBackup,
    votesRestore
  ) where

import qualified Distribution.Server.Features.Votes.State as Acid
import Distribution.Server.Framework.BackupRestore

import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8

import qualified Data.Map as Map

votesTable :: Table
votesTable = Table "votes" ["pkg_name", "user_id", "score"]

votesBackup :: Acid.VotesState -> [BackupEntry]
votesBackup (Acid.VotesState m) =
    [ tableToBackup votesTable
        [ [BS8.pack (display pkgname), BS8.pack (display uid), BS8.pack (show score)]
        | (pkgname, userMap) <- Map.toList m
        , (uid, score)       <- Map.toList userMap ]
    ]

votesRestore :: RestoreBackup Acid.VotesState
votesRestore = Acid.VotesState <$> restoreTables Map.empty [(votesTable, addRow)]
  where
    addRow [pkgStr, uidStr, scoreStr] m = do
      pkgname <- parseText "package name" pkgStr
      uid     <- parseText "user id" uidStr
      score   <- parseRead "score" scoreStr
      return (Map.insertWith Map.union pkgname (Map.singleton uid score) m)
    addRow row _ = badRow votesTable row

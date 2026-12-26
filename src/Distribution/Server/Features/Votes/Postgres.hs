{-# LANGUAGE DeriveAnyClass, FlexibleContexts #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
module Distribution.Server.Features.Votes.Postgres
  ( postgresStore
  ) where

import Distribution.Server.Features.Votes.Store

import Distribution.Server.Framework
import Distribution.Server.Users.Types (UserId(..))

import Distribution.Text
import Distribution.Package (PackageName)
import Distribution.Server.Features.Votes.Types (Score)

import qualified Data.Map as Map
import qualified Data.Text as T

import GHC.Generics (Generic)
import Database.Beam
import Database.Beam.Backend.SQL.BeamExtensions (conflictingFields, insertOnConflict, onConflictUpdateAll, runDeleteReturningList)
import Database.Beam.Postgres
import Data.List (foldl')
import Data.Maybe (isJust)
import Data.Int (Int32)

postgresStore :: PgConnection -> IO Backend
postgresStore pool =
  return Backend {
    backendStore = Store {
        getAllPackageVoteScores = liftIO $ Map.map votesScore <$> dbGetAllVotes pool
      , addVote               = \pkgname uid score -> liftIO $ dbAddVote pool pkgname uid score
      , removeVote            = \pkgname uid -> liftIO $ dbRemoveVote pool pkgname uid
      , getPackageVoteCount   = \pkgname -> liftIO $ dbPkgNumVotes pool pkgname
      , getPackageVoteScore   = \pkgname -> liftIO $ runPgStatement pool $ pkgScoreTx pkgname
      , getPackageUserVoted   = \pkgname uid -> liftIO $ isJust <$> dbPkgUserVote pool pkgname uid
      , getPackageUserVote    = \pkgname uid -> liftIO $ dbPkgUserVote pool pkgname uid
      }
    }

------------------------------------------------------------------------
-- Beam table
--

data VoteRowT f = VoteRow
  { _vrPkgName :: C f T.Text
  , _vrUserId  :: C f Int32
  , _vrScore   :: C f Int32
  } deriving (Generic, Beamable)

instance Table VoteRowT where
  data PrimaryKey VoteRowT f =
    VoteRowId (C f T.Text) (C f Int32)
    deriving (Generic, Beamable)
  primaryKey r = VoteRowId (_vrPkgName r) (_vrUserId r)

deriving instance Show (VoteRowT Identity)

data VotesDb f = VotesDb
  { _votesRows :: f (TableEntity VoteRowT)
  } deriving (Generic, Database Postgres)

votesDb :: DatabaseSettings Postgres VotesDb
votesDb = defaultDbSettings `withDbModification`
  VotesDb (setEntityName "votes" <>
           modifyTableFields tableModification
             { _vrPkgName = "pkg_name"
             , _vrUserId  = "user_id"
             , _vrScore   = "score"
             })

votesTable :: DatabaseEntity Postgres VotesDb (TableEntity VoteRowT)
votesTable = _votesRows votesDb

------------------------------------------------------------------------
-- Direct database operations (no MVar, no event sourcing)
--

-- | Get all votes as a map (for backup or bulk queries)
dbGetAllVotes :: PgConnection -> IO (Map.Map PackageName (Map.Map UserId Score))
dbGetAllVotes pool = runBeamPg pool $ do
  rows <- runSelectReturningList $ select $ all_ votesTable
  return $ foldl' addRow Map.empty rows
  where
    addRow m (VoteRow name uid score) =
      case simpleParse (T.unpack name) of
        Just pkgName ->
          Map.insertWith Map.union pkgName
            (Map.singleton (UserId (fromIntegral uid)) (fromIntegral score)) m
        Nothing -> m

-- | Get score for a package
pkgScoreTx :: PackageName -> PgTx Float
pkgScoreTx pkgname = do
    rows <- beamTx $
      runSelectReturningList $ select $
        filter_ (\v -> _vrPkgName v ==. val_ (T.pack $ display pkgname)) $
        all_ votesTable
    let userScores = Map.fromList
          [ (UserId (fromIntegral uid), fromIntegral score)
          | VoteRow _ uid score <- rows ]
    return $ if Map.null userScores then 0 else votesScore userScores

-- | Get a user's vote for a package
dbPkgUserVote :: PgConnection -> PackageName -> UserId -> IO (Maybe Score)
dbPkgUserVote pool pkgname (UserId uid) = do
    rows <- runBeamPg pool $
      runSelectReturningList $ select $
        filter_ (\v -> _vrPkgName v ==. val_ (T.pack $ display pkgname)
                   &&. _vrUserId v  ==. val_ (fromIntegral uid)) $
        all_ votesTable
    return $ case rows of
      (VoteRow _ _ score : _) -> Just (fromIntegral score)
      [] -> Nothing

------------------------------------------------------------------------

-- | Add or update a vote
dbAddVote :: PgConnection -> PackageName -> UserId -> Score -> IO Float
dbAddVote pool pkgname (UserId uid) score =
  runPgTx pool $ do
    registerPackageNames [pkgname]
    beamTx $ runInsert $ insertOnConflict votesTable
      (insertValues [VoteRow (T.pack $ display pkgname) (fromIntegral uid) (fromIntegral score)])
      (conflictingFields primaryKey)
      onConflictUpdateAll
    pkgScoreTx pkgname

-- | Remove a vote, returns True if it existed
dbRemoveVote :: PgConnection -> PackageName -> UserId -> IO Bool
dbRemoveVote pool pkgname (UserId uid) = do
  removed <- runBeamPg pool $ runDeleteReturningList $ delete votesTable
    (\v -> _vrPkgName v ==. val_ (T.pack $ display pkgname)
       &&. _vrUserId v  ==. val_ (fromIntegral uid))
  return (not (null removed))

-- | Get number of votes for a package
dbPkgNumVotes :: PgConnection -> PackageName -> IO Int
dbPkgNumVotes pool pkgname = do
  count <- runBeamPg pool $ runSelectReturningOne $ select $
    aggregate_ (\_ -> as_ @Int32 countAll_) $
    filter_ (\v -> _vrPkgName v ==. val_ (T.pack $ display pkgname)) $
    all_ votesTable
  return (maybe 0 fromIntegral count)

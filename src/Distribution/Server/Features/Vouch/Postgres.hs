{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
module Distribution.Server.Features.Vouch.Postgres
  ( postgresStore
  ) where

import qualified Distribution.Server.Features.Vouch.Store as Store
import Distribution.Server.Framework
import Distribution.Server.Framework.PgTx (PgTx, beamTx)
import Distribution.Server.Users.Types (UserId(..))

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (foldl')
import Data.Time (UTCTime)

import GHC.Generics (Generic)
import Data.Int (Int32)
import Database.Beam
import Database.Beam.Postgres
import Distribution.Server.Features.Vouch.Types (VouchError, VouchSuccess(..), judgeVouchWith)

postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.getVouchesFor = \uid -> liftIO $ Map.fromList <$> dbGetVouchesFor pool uid
        , Store.addVouchIfAllowed = \vouchee voucher now voucherIsUploader voucheeIsUploader ->
            liftIO $ dbAddVouchIfAllowed pool vouchee voucher now voucherIsUploader voucheeIsUploader
        , Store.drainQueuedNotifications = liftIO $ dbDrainNotNotified pool
        }
    }

------------------------------------------------------------------------
-- Beam tables for Vouch state

data VouchEntryT f = VouchEntryRow
  { _veVoucheeId :: C f Int32
  , _veVoucherId :: C f Int32
  , _veVouchedAt :: C f UTCTime
  } deriving (Generic, Beamable)

instance Table VouchEntryT where
  data PrimaryKey VouchEntryT f =
    VouchEntryId (C f Int32) (C f Int32)
    deriving (Generic, Beamable)
  primaryKey r = VouchEntryId (_veVoucheeId r) (_veVoucherId r)

deriving instance Show (VouchEntryT Identity)

data VouchNotNotifiedT f = VouchNotNotifiedRow
  { _vnnUserId :: C f Int32
  } deriving (Generic, Beamable)

instance Table VouchNotNotifiedT where
  data PrimaryKey VouchNotNotifiedT f =
    VouchNotNotifiedId (C f Int32)
    deriving (Generic, Beamable)
  primaryKey r = VouchNotNotifiedId (_vnnUserId r)

deriving instance Show (VouchNotNotifiedT Identity)

data VouchDb f = VouchDb
  { _vouchVouches     :: f (TableEntity VouchEntryT)
  , _vouchNotNotified :: f (TableEntity VouchNotNotifiedT)
  } deriving (Generic, Database Postgres)

vouchDb :: DatabaseSettings Postgres VouchDb
vouchDb = defaultDbSettings `withDbModification`
  VouchDb
    (setEntityName "vouches" <>
     modifyTableFields tableModification
       { _veVoucheeId = "vouchee_id"
       , _veVoucherId = "voucher_id"
       , _veVouchedAt = "vouched_at"
       })
    (setEntityName "vouch_not_notified" <>
     modifyTableFields tableModification
       { _vnnUserId = "user_id"
       })

vouchesTable :: DatabaseEntity Postgres VouchDb (TableEntity VouchEntryT)
vouchesTable = _vouchVouches vouchDb

notNotifiedTable :: DatabaseEntity Postgres VouchDb (TableEntity VouchNotNotifiedT)
notNotifiedTable = _vouchNotNotified vouchDb

------------------------------------------------------------------------
-- Direct database operations (no MVar, no event sourcing)
--

-- | Get vouches for a specific user
dbGetVouchesFor :: PgConnection -> UserId -> IO [(UserId, UTCTime)]
dbGetVouchesFor pool (UserId uid) = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $
      filter_ (\r -> _veVoucheeId r ==. val_ (fromIntegral uid)) $
      all_ vouchesTable
  return [ (UserId (fromIntegral vid), ts) | VouchEntryRow _ vid ts <- rows ]

-- | Drain queued notifications: return users and clear the set
dbDrainNotNotified :: PgConnection -> IO [UserId]
dbDrainNotNotified pool =
  runPgTx pool $ do
    rows <- beamTx $
      runSelectReturningList $ select $ all_ notNotifiedTable
    beamTx $
      runDelete $ delete notNotifiedTable (\_ -> val_ True)
    return [ UserId (fromIntegral uid) | VouchNotNotifiedRow uid <- rows ]

-- | Record a vouch if 'judgeVouchWith' allows it, and queue the vouchee's
-- notification if this completes their vouches. Returns the result and the
-- vouchee's vouches from before this one.
--
-- The check and the writes are one serializable transaction, so concurrent
-- vouches are judged as if one at a time, as acid-state's updates were.
dbAddVouchIfAllowed :: PgConnection -> UserId -> UserId -> UTCTime -> Bool -> Bool
                    -> IO (Either VouchError (VouchSuccess, Map.Map UserId UTCTime))
dbAddVouchIfAllowed pool vouchee@(UserId voucheeId) voucher@(UserId voucherId) now voucherIsUploader voucheeIsUploader =
  runPgTx pool $ do
    existing <- vouchesForTx vouchee
    forVoucher <- vouchesForTx voucher
    case judgeVouchWith voucherIsUploader voucheeIsUploader now forVoucher existing voucher of
      Left err -> pure (Left err)
      Right result -> do
        beamTx $
          runInsert $ insert vouchesTable $ insertValues
            [VouchEntryRow (fromIntegral voucheeId) (fromIntegral voucherId) now]
        case result of
          AddVouchComplete ->
            beamTx $
              runInsert $ insert notNotifiedTable $ insertValues
                [VouchNotNotifiedRow (fromIntegral voucheeId)]
          AddVouchIncomplete _ -> pure ()
        pure (Right (result, existing))
  where
    vouchesForTx (UserId uid) = do
      rows <- beamTx $
        runSelectReturningList $ select $
          filter_ (\r -> _veVoucheeId r ==. val_ (fromIntegral uid)) $
          all_ vouchesTable
      pure $ Map.fromList [ (UserId (fromIntegral vid), ts) | VouchEntryRow _ vid ts <- rows ]

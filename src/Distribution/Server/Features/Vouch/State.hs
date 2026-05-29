{-# LANGUAGE OverloadedStrings, MultiParamTypeClasses, FlexibleInstances, DeriveAnyClass, DeriveGeneric, DerivingStrategies, TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
-- The SafeCopy instances of the result types from `Vouch.Types` are orphans
-- on purpose: they exist only because acid-state needs event results to be
-- serialisable, so they belong with the events, not the types.
{-# OPTIONS_GHC -Wno-orphans #-}

module Distribution.Server.Features.Vouch.State where

import Control.Monad.Reader (ask)
import Control.Monad.State (get, put)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime(..))

import Distribution.Server.Framework.EventSourcing (Query, Update, makeAcidic)
import Distribution.Server.Framework.BeamInstances ()
import Distribution.Server.Framework (MemSize(..), memSize2)
import Distribution.Server.Features.Vouch.Types
import Data.SafeCopy (base, deriveSafeCopy)
import Distribution.Server.Users.Types (UserId(..))

deriveSafeCopy 0 'base ''VouchError
deriveSafeCopy 0 'base ''VouchSuccess

data VouchData =
  VouchData
    { vouches :: Map.Map UserId [(UserId, UTCTime)]
    , notNotified :: Set.Set UserId
    }
  deriving (Show, Eq)

instance MemSize VouchData where
  memSize (VouchData vouches notified) = memSize2 vouches notified

putVouch :: UserId -> (UserId, UTCTime) -> Update VouchData ()
putVouch vouchee (voucher, now) = do
  VouchData tbl notNotified <- get
  let oldMap = fromMaybe [] (Map.lookup vouchee tbl)
      newMap = (voucher, now) : oldMap
  put $ VouchData (Map.insert vouchee newMap tbl) notNotified

getVouchesFor :: UserId -> Query VouchData [(UserId, UTCTime)]
getVouchesFor needle = do
  VouchData tbl _notNotified <- ask
  pure . fromMaybe [] $ Map.lookup needle tbl

getVouchesData :: Query VouchData VouchData
getVouchesData = ask

replaceVouchesData :: VouchData -> Update VouchData ()
replaceVouchesData = put

-- | Record a vouch if 'judgeVouchWith' allows it. If this completes the
-- vouchee's vouches, also queue their notification. Returns the result and
-- the vouchee's vouches from before this one.
addVouchIfAllowed :: UserId -> UserId -> UTCTime -> Bool -> Bool
                  -> Update VouchData (Either VouchError (VouchSuccess, Map.Map UserId UTCTime))
addVouchIfAllowed vouchee voucher now voucherIsUploader voucheeIsUploader = do
  VouchData tbl queued <- get
  let stored uid = fromMaybe [] (Map.lookup uid tbl)
      vouchesFor = Map.fromList . stored
      existing = vouchesFor vouchee
  case judgeVouchWith voucherIsUploader voucheeIsUploader now (vouchesFor voucher) existing voucher of
    Left err -> pure (Left err)
    Right result -> do
      let queued' = case result of
            AddVouchComplete -> Set.insert vouchee queued
            AddVouchIncomplete _ -> queued
      put $ VouchData (Map.insert vouchee ((voucher, now) : stored vouchee) tbl) queued'
      pure (Right (result, existing))

-- | Return the users whose completion notifications are queued, and empty
-- the queue.
drainQueuedNotifications :: Update VouchData [UserId]
drainQueuedNotifications = do
  VouchData tbl queued <- get
  put $ VouchData tbl mempty
  pure (Set.toList queued)

$(deriveSafeCopy 0 'base ''VouchData)

$(makeAcidic ''VouchData
  [ 'putVouch
  , 'getVouchesFor
  , 'getVouchesData
  , 'replaceVouchesData
  , 'addVouchIfAllowed
  , 'drainQueuedNotifications
  ])

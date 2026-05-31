{-# LANGUAGE OverloadedStrings, MultiParamTypeClasses, FlexibleInstances, DeriveAnyClass, DeriveGeneric, DerivingStrategies, TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
-- The SafeCopy instances of the result types from `Vouch.Types` are orphans
-- on purpose: they exist only because acid-state needs event results to be
-- serialisable, so they belong with the events, not the types.
{-# OPTIONS_GHC -Wno-orphans #-}

module Distribution.Server.Features.Vouch.State where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time (UTCTime)

import Distribution.Server.Framework (MemSize(..), memSize2)
import Distribution.Server.Features.Vouch.Types
import Data.SafeCopy (base, deriveSafeCopy)
import Distribution.Server.Users.Types (UserId)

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

$(deriveSafeCopy 0 'base ''VouchData)

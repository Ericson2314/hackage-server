{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
module Distribution.Server.Features.UserNotify.Acid where

import Distribution.Server.Features.UserNotify.Types

import Distribution.Server.Users.Types (UserId)

import Distribution.Server.Framework.MemSize

import qualified Data.Map as Map

import Data.Time (UTCTime, getCurrentTime)
import qualified Data.Text as T
import Database.Beam.Backend.SQL (HasSqlValueSyntax(..))
import Database.Beam.Postgres.Syntax (PgValueSyntax)
import Data.SafeCopy (Migrate(..), base, extension, deriveSafeCopy)


-------------------------
-- Types of stored data
--

-- | The previous version of 'NotifyPref', kept to migrate old state.
data NotifyPref_v0 = NotifyPref_v0
                  {
                    v0notifyOptOut :: Bool,
                    v0notifyRevisionRange :: NotifyRevisionRange,
                    v0notifyUpload :: Bool,
                    v0notifyMaintainerGroup :: Bool,
                    v0notifyDocBuilderReport :: Bool,
                    v0notifyPendingTags :: Bool
                  }
                  deriving (Eq, Read, Show)

instance MemSize NotifyPref_v0 where memSize _ = memSize ((True,True,True),(True,True, True))

-- The SafeCopy instances of 'NotifyPref' are orphans: its serialisation
-- format is part of the acid-state backend, not of the type.
$(deriveSafeCopy 0 'base ''NotifyPref_v0)

instance Migrate NotifyPref where
  type MigrateFrom NotifyPref = NotifyPref_v0
  migrate (NotifyPref_v0 f0 f1 f2 f3 f4 f5) =
    NotifyPref f0 f1 f2 f3 f4 f5
      False -- Users that already have opted in to notifications
            -- did so at at a time when it did not include
            -- reverse dependency emails.
            -- So let's assume they don't want these.
            -- Note that this differs from defaultNotifyPrefs.
      NewIncompatibility

$(deriveSafeCopy 1 'extension ''NotifyPref)

data NotifyData = NotifyData {unNotifyData :: (Map.Map UserId NotifyPref, UTCTime)} deriving (Eq, Show)

instance MemSize NotifyData where memSize (NotifyData x) = memSize x

emptyNotifyData :: IO NotifyData
emptyNotifyData = getCurrentTime >>= \x-> return (NotifyData (Map.empty, x))

$(deriveSafeCopy 0 'base ''NotifyData)

instance HasSqlValueSyntax PgValueSyntax NotifyPref where sqlValueSyntax = sqlValueSyntax . T.pack . show

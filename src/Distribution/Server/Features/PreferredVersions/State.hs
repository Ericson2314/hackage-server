{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module Distribution.Server.Features.PreferredVersions.State where

import Distribution.Server.Framework.Instances ()
import Distribution.Server.Framework.MemSize
import Distribution.Server.Features.PreferredVersions.Types (PreferredInfo(PreferredInfo))

import Distribution.Package
import Distribution.Version

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.SafeCopy (Migrate(..), base, extension, deriveSafeCopy)

data PreferredVersions = PreferredVersions {
    preferredMap  :: Map PackageName StoredPreferredInfo,
    deprecatedMap :: Map PackageName [PackageName],
    migratedEphemeralPrefs :: Bool
} deriving (Show, Eq)


-- | How acid-state stores a package's 'PreferredInfo'.
--
-- NOTE: preferred versions no longer exist; this structure is actually only
-- used to keep around 'deprecatedVersions'.
--
-- The unused fields are kept around so as to not change the
-- automatically-derived serialization format.
data StoredPreferredInfo = StoredPreferredInfo {
    unused_preferredRanges :: [VersionRange],
    deprecatedVersions :: [Version],
    -- | Use 'sumRange' instead.
    unused_sumRange :: Maybe VersionRange
} deriving (Show, Eq)

{-# DEPRECATED
      unused_preferredRanges
      "This field is completely unused, but is kept around to not change the automatically derived serialization format." #-}
{-# DEPRECATED
      unused_sumRange
      "This field is completely unused, but is kept around to not change the automatically derived serialization format." #-}

emptyStoredPreferredInfo :: StoredPreferredInfo
emptyStoredPreferredInfo = StoredPreferredInfo [] [] Nothing

fromStoredPreferredInfo :: StoredPreferredInfo -> PreferredInfo
fromStoredPreferredInfo (StoredPreferredInfo ranges depr _) = PreferredInfo ranges depr


data PreferredVersions_v0
   = PreferredVersions_v0 (Map PackageName StoredPreferredInfo)
                          (Map PackageName [PackageName])

$(deriveSafeCopy 0 'base ''StoredPreferredInfo)
$(deriveSafeCopy 0 'base ''PreferredVersions_v0)

instance Migrate PreferredVersions where
    type MigrateFrom PreferredVersions = PreferredVersions_v0
    migrate (PreferredVersions_v0 prefs deprs) =
      PreferredVersions {
        preferredMap  = prefs,
        deprecatedMap = deprs,
        migratedEphemeralPrefs = False
      }

------------------------------------------
$(deriveSafeCopy 1 'extension ''PreferredVersions)

instance MemSize PreferredVersions where
    memSize (PreferredVersions a b c) = memSize3 a b c

instance MemSize StoredPreferredInfo where
    memSize (StoredPreferredInfo a b c) = memSize3 a b c

-- | Initial PreferredVersions
--
-- NOTE: If we are starting from a fresh DB, obviously migration is not needed.
-- However, if we are not, but we _are_ starting from an initial DB value, this
-- must mean we are starting a server with an existing DB but no checkpoint. In
-- this case we might have old transactions to replay, so we might have to
-- migrate.
--
-- If we failed to migrate these old transactions, we would end up with a
-- 'packageUpdateLog' without entries for @preferred-versions@.
initialPreferredVersions :: Bool -> PreferredVersions
initialPreferredVersions freshDB = PreferredVersions {
    preferredMap           = Map.empty
  , deprecatedMap          = Map.empty
  , migratedEphemeralPrefs = freshDB
  }


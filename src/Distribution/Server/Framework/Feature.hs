-- | This module defines a plugin interface for Hackage features.
--
{-# LANGUAGE ExistentialQuantification, FlexibleContexts, RankNTypes, NoMonomorphismRestriction #-}
module Distribution.Server.Framework.Feature
  ( -- * Main datatypes
    HackageFeature(..)
  , IsHackageFeature(..)
  , emptyHackageFeature
    -- * Cache components
  , CacheComponent(..)
    -- * Re-exports
  , BlobStorage
  ) where

import Distribution.Server.Prelude

import Distribution.Server.Framework.Resource      (Resource, ServerErrorResponse)
import Distribution.Server.Framework.BlobStorage   (BlobStorage)


-- | We compose the overall Hackage server featureset from a bunch of these
-- features. The intention is to make the Hackage server reasonably modular
-- by allowing distinct features to be designed independently.
--
-- Features can hold their own canonical state and caches, and can provide a
-- set of resources.
--
data HackageFeature = HackageFeature {
    featureName        :: String
  , featureDesc        :: String
  , featureResources   :: [Resource]
  , featureErrHandlers :: [(String, ServerErrorResponse)]

  , featurePostInit    :: IO ()
    -- | Run just before the server starts accepting HTTP connections, which is
    -- useful to start background worker threads.
  , featureRunHook     :: IO ()
    -- | Run when the server is shutting down, before the feature's state
    -- components are closed. Must not throw.
  , featurePreShutdown :: IO ()
  , featureReloadFiles :: IO ()

  , featureCaches      :: [CacheComponent]
  }

-- | A feature with no state and no resources, just a name.
--
-- Define your new feature by extending this one, e.g.
--
-- > myHackageFeature = emptyHackageFeature "wizzo" {
-- >     featureResources = [wizzo]
-- >   }
--
emptyHackageFeature :: String -> HackageFeature
emptyHackageFeature name = HackageFeature {
    featureName      = name,
    featureDesc      = "",
    featureResources = [],
    featureErrHandlers= [],

    featurePostInit  = return (),
    featureRunHook   = return (),
    featurePreShutdown = return (),
    featureReloadFiles = return (),

    featureCaches    = []
  }

class IsHackageFeature feature where
  getFeatureInterface :: feature -> HackageFeature

--------------------------------------------------------------------------------

-- Note [Store abstraction]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
--
-- We want to move away from acid-state, but do so carefully. In order to do
-- this, the goal is for each feature that keeps persistent data to reach it
-- only through a feature-local abstraction layer. (This was first introduced
-- in #1524.)
--
-- * @X.Store@ defines @Store@, a record of the operations on the feature's
--   data, and @Backend@, a @Store@ together with what the server needs to
--   manage it, such as start-up migrations for some features.
--
-- * @X.Acid@ defines @acidStore@, which instantiates the @Backend@ from the
--   existing acid-state implementation.
--
-- * @X.State@ defines the acid-state data and its 'Update' and 'Query' events,
--   and @X.Backup@ its backup format. Both are as acid-specific as @X.Acid@,
--   and we would like to call them @X.Acid.State@ and @X.Acid.Backup@. But
--   renaming a module that calls 'makeAcidic' changes its event tags (see
--   Note [Acid Migration] in "Data.Acid.Compat"), so this is too cumbersome a
--   rename to do for now. (UserNotify, whose instances were already moved by
--   hand, has its events in @UserNotify.Acid@ and its store in
--   @UserNotify.Acid.Component@.)
--
-- * @X.Types@, where present, defines plain data types shared by the above.
--
-- So for each feature, perhaps separately, acid-state can be swapped out
-- and replaced with, for example, PostgreSQL by defining an appropriate
-- value of type @Backend@.
--
-- For that to work well, a @Store@ follows some rules:
--
-- * A method returns only the subset of the data actually required for its
--   purpose, such as the versions of one package, not a whole state such as
--   the entire package index. A backend then never needs to load more into
--   memory than that.
--
--   This is important because while acid-state already keeps everything in
--   memory, with SQL you want to keep most things in the database.
--
-- * Each method is at most one transaction, and methods are never composed
--   into a larger one. A backend may run several statements in its one
--   transaction, but callers must not rely on two @Store@ calls being
--   atomic together.
--
--   The thinking here is that acid-state and SQL approach atomicity in fairly
--   different ways, and so more complicated rules about transactionality than
--   this would have a poor chance of working with multiple types of backends.
--
-- * As an instance of the above: reads that must be consistent with each other
--   are bundled into one method. The documentation should say so too ("read
--   from the same state").
--
-- * Updates are described by data, such as sets to add and remove, or a
--   compare-and-set against what the caller checked. In particular they cannot
--   be an arbitrary Haskell function applied to the stored state, as this is
--   not going to work with SQL. They also can never be a read in one call
--   followed by a write that depends on it in another (without some sort of
--   extra precondition check) per the transactionality rules above.
--
-- * Sometimes abiding by these rules will cause the interface to feel
--   non-orthogonal. For example, a backend's implementation of multiple
--   methods might share code, even one implementation calling another. That's
--   fine; that's just the cost of not having a transaction primitive as part
--   of the interface.

-- Cache components                                                           --
--------------------------------------------------------------------------------

data CacheComponent = CacheComponent {
    cacheDesc       :: String,
    getCacheMemSize :: IO Int
  }

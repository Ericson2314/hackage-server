{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
module Distribution.Server.Features.Tags.Postgres
  ( postgresStore
  ) where

import qualified Distribution.Server.Features.Tags.Store as Store
import Distribution.Server.Features.Tags.Types
import Distribution.Server.Framework

import Distribution.Package (PackageName)
import Distribution.Text (display, simpleParse)

import Data.List (sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Int (Int32)
import qualified Database.PostgreSQL.Simple.Types as PG

import GHC.Generics (Generic)
import Database.Beam
import Database.Beam.Backend.SQL.BeamExtensions (insertOnConflict, conflictingFields, onConflictDoNothing)
import Database.Beam.Postgres

postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.getTagCounts = liftIO $ dbGetTagCounts pool
        , Store.getTagsForPackage = liftIO . dbTagsForPackage pool
        , Store.getReviewTagsForPackage = liftIO . dbLookupReviewTags pool
        , Store.getTagAlias = liftIO . dbGetTagAlias pool
        , Store.getPackagesForTag = liftIO . dbPackagesForTag pool
        , Store.getTagsForPackages = liftIO . dbGetTagsForPackages pool
        , Store.addRemovePackageTags = \pkgname add del -> liftIO $ dbAddRemovePackageTags pool pkgname add del
        , Store.editPackageTags = \pkgname add del handledAdds handledDels ->
            liftIO $ dbEditPackageTags pool pkgname add del handledAdds handledDels
        , Store.proposePackageTags = \pkgname add del -> liftIO $ dbProposePackageTags pool pkgname add del
        , Store.mergePackageTag = \depr orig -> liftIO $ dbMergePackageTag pool depr orig
        , Store.setTagPackages = \tag pkgs -> liftIO $ dbSetTagPackages pool tag pkgs
        , Store.setPackageTag = \pkgname tag on -> liftIO $ dbSetPackageTag pool pkgname tag on
        , Store.addTagAlias = \tag alias -> liftIO $ dbAddTagAlias pool tag alias
        }
    }

------------------------------------------------------------------------
-- Beam tables
--

-- Tag assignments: (pkg_name, tag)
data TagAssignmentT f = TagAssignmentRow
  { _taPkgName :: C f T.Text
  , _taTag     :: C f T.Text
  } deriving (Generic, Beamable)

instance Table TagAssignmentT where
  data PrimaryKey TagAssignmentT f =
    TagAssignmentId (C f T.Text) (C f T.Text)
    deriving (Generic, Beamable)
  primaryKey r = TagAssignmentId (_taPkgName r) (_taTag r)

deriving instance Show (TagAssignmentT Identity)

-- Tag reviews: (pkg_name, tag, is_addition)
data TagReviewT f = TagReviewRow
  { _trPkgName    :: C f T.Text
  , _trTag        :: C f T.Text
  , _trIsAddition :: C f Bool
  } deriving (Generic, Beamable)

instance Table TagReviewT where
  data PrimaryKey TagReviewT f =
    TagReviewId (C f T.Text) (C f T.Text) (C f Bool)
    deriving (Generic, Beamable)
  primaryKey r = TagReviewId (_trPkgName r) (_trTag r) (_trIsAddition r)

deriving instance Show (TagReviewT Identity)

-- Tag aliases: (canonical_tag, alias_tag)
data TagAliasRowT f = TagAliasRow
  { _talCanonical :: C f T.Text
  , _talAlias     :: C f T.Text
  } deriving (Generic, Beamable)

instance Table TagAliasRowT where
  data PrimaryKey TagAliasRowT f =
    TagAliasRowId (C f T.Text) (C f T.Text)
    deriving (Generic, Beamable)
  primaryKey r = TagAliasRowId (_talCanonical r) (_talAlias r)

deriving instance Show (TagAliasRowT Identity)

-- Database definitions

data TagsDbAll f = TagsDbAll
  { _tagAssignments :: f (TableEntity TagAssignmentT)
  , _tagReviews     :: f (TableEntity TagReviewT)
  , _tagAliases     :: f (TableEntity TagAliasRowT)
  } deriving (Generic, Database Postgres)

tagsDbAll :: DatabaseSettings Postgres TagsDbAll
tagsDbAll = defaultDbSettings `withDbModification`
  TagsDbAll
    (setEntityName "tags" <>
     modifyTableFields tableModification
       { _taPkgName = "pkg_name"
       , _taTag     = "tag"
       })
    (setEntityName "tag_reviews" <>
     modifyTableFields tableModification
       { _trPkgName    = "pkg_name"
       , _trTag        = "tag"
       , _trIsAddition = "is_addition"
       })
    (setEntityName "tag_aliases" <>
     modifyTableFields tableModification
       { _talCanonical = "canonical_tag"
       , _talAlias     = "alias_tag"
       })

tagAssignmentsTable :: DatabaseEntity Postgres TagsDbAll (TableEntity TagAssignmentT)
tagAssignmentsTable = _tagAssignments tagsDbAll

tagReviewsTable :: DatabaseEntity Postgres TagsDbAll (TableEntity TagReviewT)
tagReviewsTable = _tagReviews tagsDbAll

tagAliasesTable :: DatabaseEntity Postgres TagsDbAll (TableEntity TagAliasRowT)
tagAliasesTable = _tagAliases tagsDbAll

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (h, t) = splitAt n xs in h : chunksOf n t

------------------------------------------------------------------------


------------------------------------------------------------------------
-- Direct database operations (no MVar, no event sourcing)
--

-- | Get tags for a single package
dbTagsForPackage :: PgConnection -> PackageName -> IO (Set Tag)
dbTagsForPackage pool pkgname = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $
      filter_ (\r -> _taPkgName r ==. val_ (T.pack $ display pkgname)) $
      all_ tagAssignmentsTable
  return $ Set.fromList [ Tag (T.unpack tag) | TagAssignmentRow _ tag <- rows ]

-- | Get packages for a tag
dbPackagesForTag :: PgConnection -> Tag -> IO (Set PackageName)
dbPackagesForTag pool (Tag tagStr) = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $
      filter_ (\r -> _taTag r ==. val_ (T.pack tagStr)) $
      all_ tagAssignmentsTable
  return $ Set.fromList [ pkgName | TagAssignmentRow name _ <- rows
                                  , Just pkgName <- [simpleParse (T.unpack name)] ]

-- | A package's tags
tagsForPackageTx :: PackageName -> PgTx (Set Tag)
tagsForPackageTx pkgname = do
  rows <- beamTx $
    runSelectReturningList $ select $
      filter_ (\r -> _taPkgName r ==. val_ (T.pack $ display pkgname)) $
      all_ tagAssignmentsTable
  return $ Set.fromList [ Tag (T.unpack tag) | TagAssignmentRow _ tag <- rows ]

-- | A package's proposed additions and removals
reviewTagsTx :: PackageName -> PgTx (Set Tag, Set Tag)
reviewTagsTx pkgname = do
  rows <- beamTx $
    runSelectReturningList $ select $
      filter_ (\r -> _trPkgName r ==. val_ (T.pack $ display pkgname)) $
      all_ tagReviewsTable
  return ( Set.fromList [ Tag (T.unpack tag) | TagReviewRow _ tag True <- rows ]
         , Set.fromList [ Tag (T.unpack tag) | TagReviewRow _ tag False <- rows ] )

-- | Give packages tags, leaving alone those that already have them
insertAssignments :: [(PackageName, Tag)] -> PgTx ()
insertAssignments assigns = do
  registerPackageNames (map fst assigns)
  mapM_ (\chunk -> beamTx $
    runInsert $ insertOnConflict tagAssignmentsTable (insertValues chunk)
      (conflictingFields primaryKey) onConflictDoNothing)
    (chunksOf 1000 [ TagAssignmentRow (T.pack $ display pkgname) (T.pack tagStr)
                   | (pkgname, Tag tagStr) <- assigns ])

tagTexts :: Set Tag -> [T.Text]
tagTexts tags = [ T.pack tagStr | Tag tagStr <- Set.toList tags ]

addRemovePackageTagsTx :: PackageName -> Set Tag -> Set Tag -> PgTx (Set Tag)
addRemovePackageTagsTx pkgname add del = do
  insertAssignments [ (pkgname, tag) | tag <- Set.toList (add `Set.difference` del) ]
  beamTx $ runDelete $ delete tagAssignmentsTable
    (\r -> _taPkgName r ==. val_ (T.pack $ display pkgname)
       &&. _taTag r `in_` map val_ (tagTexts del))
  tagsForPackageTx pkgname

-- | Add and remove tags of a package. Returns the resulting tags.
dbAddRemovePackageTags :: PgConnection -> PackageName -> Set Tag -> Set Tag -> IO (Set Tag)
dbAddRemovePackageTags pool pkgname add del =
  runPgTx pool $ addRemovePackageTagsTx pkgname add del

-- | Add and remove tags, and drop the given proposals from the package's
-- review tags. Returns the resulting tags and review tags.
dbEditPackageTags :: PgConnection -> PackageName -> Set Tag -> Set Tag -> Set Tag -> Set Tag
                  -> IO (Set Tag, (Set Tag, Set Tag))
dbEditPackageTags pool pkgname add del handledAdds handledDels =
  runPgTx pool $ do
    tags <- addRemovePackageTagsTx pkgname add del
    dropReviews True handledAdds
    dropReviews False handledDels
    review <- reviewTagsTx pkgname
    return (tags, review)
  where
    dropReviews isAddition handled =
      beamTx $ runDelete $ delete tagReviewsTable
        (\r -> _trPkgName r ==. val_ (T.pack $ display pkgname)
           &&. _trIsAddition r ==. val_ isAddition
           &&. _trTag r `in_` map val_ (tagTexts handled))

-- | Propose adding the given tags the package does not have and removing
-- those it has. Returns what was proposed.
dbProposePackageTags :: PgConnection -> PackageName -> Set Tag -> Set Tag -> IO (Set Tag, Set Tag)
dbProposePackageTags pool pkgname add del =
  runPgTx pool $ do
    registerPackageNames [pkgname]
    current <- tagsForPackageTx pkgname
    let adds = add `Set.difference` current
        dels = del `Set.intersection` current
        rows = [ TagReviewRow (T.pack $ display pkgname) tag isAddition
               | (isAddition, tags) <- [(True, adds), (False, dels)]
               , tag <- tagTexts tags ]
    mapM_ (\chunk -> beamTx $
      runInsert $ insertOnConflict tagReviewsTable (insertValues chunk)
        (conflictingFields primaryKey) onConflictDoNothing) (chunksOf 1000 rows)
    return (adds, dels)

-- | Replace the first tag with the second on every package that has it.
-- Returns the changed packages with their resulting tags.
dbMergePackageTag :: PgConnection -> Tag -> Tag -> IO [(PackageName, Set Tag)]
dbMergePackageTag pool (Tag depr) orig =
  runPgTx pool $ do
    rows <- beamTx $
      runSelectReturningList $ select $
        filter_ (\r -> _taTag r ==. val_ (T.pack depr)) $
        all_ tagAssignmentsTable
    let pkgnames = [ pkgname | TagAssignmentRow name _ <- rows
                             , Just pkgname <- [simpleParse (T.unpack name)] ]
    beamTx $ runDelete $ delete tagAssignmentsTable
      (\r -> _taTag r ==. val_ (T.pack depr))
    insertAssignments [ (pkgname, orig) | pkgname <- pkgnames ]
    forM pkgnames $ \pkgname -> (,) pkgname <$> tagsForPackageTx pkgname

-- | Give a package a tag, or take it away (when False)
dbSetPackageTag :: PgConnection -> PackageName -> Tag -> Bool -> IO ()
dbSetPackageTag pool pkgname tag@(Tag tagStr) on =
  runPgTx pool $
    if on
      then insertAssignments [(pkgname, tag)]
      else beamTx $ runDelete $ delete tagAssignmentsTable
             (\r -> _taPkgName r ==. val_ (T.pack $ display pkgname)
                &&. _taTag r ==. val_ (T.pack tagStr))

-- | Set packages for a tag (replace)
dbSetTagPackages :: PgConnection -> Tag -> Set PackageName -> IO ()
dbSetTagPackages pool (Tag tagStr) pkgs =
  runPgTx pool $ do
    registerPackageNames (Set.toList pkgs)
    beamTx $ runDelete $ delete tagAssignmentsTable
      (\r -> _taTag r ==. val_ (T.pack tagStr))
    let rows = [ TagAssignmentRow (T.pack $ display pkgName) (T.pack tagStr)
               | pkgName <- Set.toList pkgs ]
    mapM_ (\chunk -> beamTx $
      runInsert $ insert tagAssignmentsTable $ insertValues chunk) (chunksOf 1000 rows)

-- | Get review tags for a package
dbLookupReviewTags :: PgConnection -> PackageName -> IO (Set Tag, Set Tag)
dbLookupReviewTags pool pkgname = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $
      filter_ (\r -> _trPkgName r ==. val_ (T.pack $ display pkgname)) $
      all_ tagReviewsTable
  let adds = Set.fromList [ Tag (T.unpack tag) | TagReviewRow _ tag True <- rows ]
      dels = Set.fromList [ Tag (T.unpack tag) | TagReviewRow _ tag False <- rows ]
  return (adds, dels)

-- | The number of packages that have each tag
dbGetTagCounts :: PgConnection -> IO [(Tag, Int)]
dbGetTagCounts pool = do
  rows <- runBeamPg pool $ runSelectReturningList $ select $
    aggregate_ (\r -> (group_ (_taTag r), as_ @Int32 countAll_)) $
    all_ tagAssignmentsTable
  return $ sortOn fst [ (Tag (T.unpack tag), fromIntegral count) | (tag, count) <- rows ]

-- | Get the tags of several packages
dbGetTagsForPackages :: PgConnection -> [PackageName] -> IO (Map PackageName (Set Tag))
dbGetTagsForPackages pool pkgnames = do
  rows <- runPgStatement pool $
    pgQuery "SELECT pkg_name, tag FROM tags WHERE pkg_name = ANY (?)"
      (PG.Only (PG.PGArray (map (T.pack . display) pkgnames)))
  let tagsOf = Map.fromListWith Set.union
        [ (name, Set.singleton (Tag (T.unpack tag))) | (name, tag) <- rows :: [(T.Text, T.Text)] ]
  return $ Map.fromList
    [ (pkgname, Map.findWithDefault Set.empty (T.pack (display pkgname)) tagsOf) | pkgname <- pkgnames ]

-- | The tag that a tag is an alias of, or the tag itself. A tag that others
-- are aliases of is not an alias.
dbGetTagAlias :: PgConnection -> Tag -> IO Tag
dbGetTagAlias pool (Tag tagStr) = do
  rows <- runPgStatement pool $
    pgQuery "SELECT min(canonical_tag) FROM tag_aliases WHERE alias_tag = ?\
            \ AND NOT EXISTS (SELECT FROM tag_aliases WHERE canonical_tag = ?)" (tagStr, tagStr)
  return $ case rows of
    PG.Only (Just canonical) : _ -> Tag canonical
    _                            -> Tag tagStr

-- | Add a tag alias
dbAddTagAlias :: PgConnection -> Tag -> Tag -> IO ()
dbAddTagAlias pool (Tag canonical) (Tag alias) =
  runBeamPg pool $
    runInsert $ insertOnConflict tagAliasesTable
      (insertValues [TagAliasRow (T.pack canonical) (T.pack alias)])
      (conflictingFields primaryKey) onConflictDoNothing

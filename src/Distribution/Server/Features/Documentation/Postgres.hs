{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DeriveGeneric         #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE StandaloneDeriving    #-}
{-# LANGUAGE TypeFamilies          #-}

module Distribution.Server.Features.Documentation.Postgres
  ( postgresStore
  ) where

import qualified Distribution.Server.Features.Documentation.Store as Store
import Distribution.Server.Framework
import Distribution.Server.Framework.BlobStorage (BlobId, blobMd5, readBlobId)

import Distribution.Package (PackageIdentifier(..), PackageId)
import Distribution.Text (display, simpleParse)
import Data.List (foldl')
import Data.Maybe (isJust)
import qualified Data.Map as Map
import qualified Data.Text as T
import GHC.Generics (Generic)
import Database.Beam
import Database.Beam.Backend.SQL.BeamExtensions (insertOnConflict, conflictingFields, onConflictUpdateAll)
import Database.Beam.Postgres

postgresStore :: String -> PgConnection -> IO Store.Backend
postgresStore name pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.hasDocumentation = liftIO . dbHasDocumentation docs pool
        , Store.lookupDocumentation = liftIO . dbLookupDocumentation docs pool
        , Store.getDocumentationIndex = liftIO $ dbGetDocumentationIndex docs pool
        , Store.insertDocumentation = \pkgid blobid -> liftIO $ dbInsertDocumentation docs pool pkgid blobid
        , Store.removeDocumentation = liftIO . dbRemoveDocumentation docs pool
        }
    }
  where
    -- candidates have their own documentation
    docs | name == "documentation-candidates" = docTable "candidate_"
         | otherwise                          = docTable ""

------------------------------------------------------------------------
-- Beam table
--

data DocRowT f = DocRow
  { _drPkgName    :: C f T.Text
  , _drPkgVersion :: C f T.Text
  , _drBlobId     :: C f T.Text
  } deriving (Generic, Beamable)

instance Table DocRowT where
  data PrimaryKey DocRowT f =
    DocRowId (C f T.Text) (C f T.Text)
    deriving (Generic, Beamable)
  primaryKey r = DocRowId (_drPkgName r) (_drPkgVersion r)

deriving instance Show (DocRowT Identity)

data DocDb f = DocDb
  { _docRows :: f (TableEntity DocRowT)
  } deriving (Generic, Database Postgres)

docDb :: T.Text -> DatabaseSettings Postgres DocDb
docDb prefix = defaultDbSettings `withDbModification`
  DocDb (setEntityName (prefix <> "documentation") <>
         modifyTableFields tableModification
           { _drPkgName    = "pkg_name"
           , _drPkgVersion = "pkg_version"
           , _drBlobId     = "blob_id"
           })

type DocTable = DatabaseEntity Postgres DocDb (TableEntity DocRowT)

docTable :: T.Text -> DocTable
docTable prefix = _docRows (docDb prefix)

------------------------------------------------------------------------
-- Direct database operations (no MVar, no event sourcing)
--

-- | Lookup documentation blob for a package
dbLookupDocumentation :: DocTable -> PgConnection -> PackageIdentifier -> IO (Maybe BlobId)
dbLookupDocumentation docs pool pkgid = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $
      filter_ (\r -> _drPkgName r ==. val_ (T.pack $ display (pkgName pkgid))
                 &&. _drPkgVersion r ==. val_ (T.pack $ display (pkgVersion pkgid))) $
      all_ docs
  return $ case rows of
    (DocRow _ _ blobHex : _) ->
      case readBlobId (T.unpack blobHex) of
        Right blobId -> Just blobId
        Left _       -> Nothing
    [] -> Nothing

-- | Check if documentation exists for a package
dbHasDocumentation :: DocTable -> PgConnection -> PackageIdentifier -> IO Bool
dbHasDocumentation docs pool pkgid = isJust <$> dbLookupDocumentation docs pool pkgid

-- | Get all documentation as a map
dbGetDocumentationIndex :: DocTable -> PgConnection -> IO (Map.Map PackageId BlobId)
dbGetDocumentationIndex docs pool = do
  rows <- runBeamPg pool $
    runSelectReturningList $ select $ all_ docs
  let addRow m (DocRow name ver blobHex) =
        case (simpleParse (T.unpack name), simpleParse (T.unpack ver), readBlobId (T.unpack blobHex)) of
          (Just pkgName, Just pkgVer, Right blobId) ->
            Map.insert (PackageIdentifier pkgName pkgVer) blobId m
          _ -> m
  return $ foldl' addRow Map.empty rows

-- | Insert or replace documentation for a package
dbInsertDocumentation :: DocTable -> PgConnection -> PackageIdentifier -> BlobId -> IO ()
dbInsertDocumentation docs pool pkgid blobid =
  runPgTx pool $ do
    registerPackageIds [pkgid]
    beamTx $ runInsert $ insertOnConflict docs
      (insertValues
        [DocRow (T.pack $ display (pkgName pkgid))
                (T.pack $ display (pkgVersion pkgid))
                (T.pack $ blobMd5 blobid)])
      (conflictingFields primaryKey)
      onConflictUpdateAll

-- | Remove documentation for a package
dbRemoveDocumentation :: DocTable -> PgConnection -> PackageIdentifier -> IO ()
dbRemoveDocumentation docs pool pkgid =
  runBeamPg pool $
    runDelete $ delete docs
      (\r -> _drPkgName r ==. val_ (T.pack $ display (pkgName pkgid))
         &&. _drPkgVersion r ==. val_ (T.pack $ display (pkgVersion pkgid)))

{-# LANGUAGE DeriveAnyClass        #-}
{-# LANGUAGE DeriveGeneric         #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE RankNTypes            #-}
{-# LANGUAGE StandaloneDeriving    #-}
{-# LANGUAGE TypeFamilies          #-}

module Distribution.Server.Features.BuildReports.Postgres
  ( postgresStore
  ) where

import Distribution.Server.Features.BuildReports.BuildReports (BuildReportId(..), BuildCovg(..), BuildLog(..), TestLog(..), TestReportLog(..))
import qualified Distribution.Server.Features.BuildReports.BuildReport as BuildReport
import Distribution.Server.Features.BuildReports.BuildReport (BuildReport(..))
import qualified Distribution.Server.Features.BuildReports.Store as Store
import Distribution.Server.Framework hiding (BuildLog, TestLog, TestReportLog, BuildCovg)
import Distribution.Server.Framework.BeamInstances (PgFlagAssignment(..), PgPackageIdentifier(..))
import qualified Distribution.Server.Framework.BlobStorage as BlobStorage
import Distribution.Server.Features.Security.MD5 (md5DigestBytes, md5digestFromBS)

import Distribution.Text
import Distribution.Package
import Distribution.Compiler ( CompilerId(..) )
import Distribution.Types.Flag ( unFlagName, mkFlagName )
import Distribution.Pretty ( prettyShow )
import qualified Distribution.Parsec as P

import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Vector as Vec
import GHC.Generics (Generic)
import Data.Int (Int32)
import Data.Time.Clock (UTCTime)
import Database.Beam hiding (time)
import Database.Beam.Backend.SQL.BeamExtensions
    ( conflictingFields, insertOnConflict, onConflictDoNothing, onConflictUpdateSet
    , runDeleteReturningList, runUpdateReturningList )
import Database.Beam.Postgres

postgresStore :: String -> PgConnection -> IO Store.Backend
postgresStore name pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.lookupReportCovg = \pkgid reportId -> statement $
            listToMaybe . map (snd . rowToReport) <$> selectReports (isReport pkgid reportId)
        , Store.lookupPackageReports = \pkgid -> statement $
            map (\row -> let (reportId, (report, _, _, _, _)) = rowToReport row in (reportId, report))
              . sortOn _brrReportId <$> selectReports (isOf pkgid)
        , Store.reportsBetween = \earlier later -> statement $
            map (\row -> let (_, (report, _, _, _, _)) = rowToReport row in (package report, report))
              . sortOn (\row -> (rowPackageId row, _brrReportId row))
              <$> selectReports (\r -> _brrReportTime r >. just_ (val_ earlier)
                                   &&. _brrReportTime r <=. just_ (val_ later))
        , Store.lookupFailCount = \pkgid -> statement $
            fmap (maybe BuildReport.BuildOK (BuildReport.BuildFailCnt . fromIntegral) . _brmFailCount)
              <$> selectMeta pkgid
        , Store.lookupLatestReport = \pkgid -> statement $ do
            rows <- beamTx $ runSelectReturningList $ select $
              limit_ 1 $ orderBy_ (desc_ . _brrReportId) $
              filter_ (isOf pkgid) $ all_ (reportTable tables)
            pure $ listToMaybe
              [ (reportId, report, buildLog, testLog, covg, testReportLog)
              | (reportId, (report, buildLog, testLog, covg, testReportLog)) <- map rowToReport rows ]
        , Store.lookupRunTests = \pkgid -> statement $ maybe True _brmRunTests <$> selectMeta pkgid
        , Store.addReport = \pkgid (report, buildLog) ->
            insertReport pkgid (report, buildLog, Nothing, Nothing, Nothing)
        , Store.deleteReport = \pkgid reportId -> statement $ not . null <$>
            beamTx (runDeleteReturningList $ delete (reportTable tables) (isReport pkgid reportId))
        , Store.setBuildLog = \pkgid reportId buildLog -> statement $ not . null <$>
            beamTx (runUpdateReturningList $ update (reportTable tables)
              (\r -> _brrBuildLogBlobId r <-. val_ (fmap (\(BuildLog blob) -> blobIdToBytes blob) buildLog))
              (isReport pkgid reportId))
        , Store.setTestLog = \pkgid reportId testLog -> statement $ not . null <$>
            beamTx (runUpdateReturningList $ update (reportTable tables)
              (\r -> _brrTestLogBlobId r <-. val_ (fmap (\(TestLog blob) -> blobIdToBytes blob) testLog))
              (isReport pkgid reportId))
        , Store.resetFailCount = \pkgid -> statement $ not . null <$>
            beamTx (runUpdateReturningList $ update (metaTable tables)
              (\m -> _brmFailCount m <-. val_ (Just 0)) (isMetaOf pkgid))
        , Store.setRunTests = \pkgid enabled -> do
            upsertMeta pkgid (Just 0) enabled $ \m -> _brmRunTests m <-. val_ enabled
            pure True
          -- A package whose build succeeded once stays that way, and in SQL
          -- too adding one to no fail count is no fail count.
        , Store.setFailStatus = \pkgid failed ->
            if failed
              then upsertMeta pkgid (Just 1) True $ \m ->
                     _brmFailCount m <-. maybe_ nothing_ (just_ . (+ 1)) (current_ (_brmFailCount m))
              else upsertMeta pkgid Nothing True $ \m -> _brmFailCount m <-. val_ Nothing
        , Store.addRptAllLogsCovg = insertReport
        }
    }
  where
    -- candidates have their own reports
    tables | name == "reports-candidates" = buildReportsTables "candidate_"
           | otherwise                    = buildReportsTables ""

    statement :: MonadIO m => PgTx a -> m a
    statement = liftIO . runPgStatement pool

    selectReports condition = beamTx $
      runSelectReturningList $ select $ filter_ condition $ all_ (reportTable tables)

    selectMeta pkgid = fmap listToMaybe $ beamTx $
      runSelectReturningList $ select $ filter_ (isMetaOf pkgid) $ all_ (metaTable tables)

    -- Add a report with the next id
    insertReport :: MonadIO m => PackageId -> ReportEntry -> m BuildReportId
    insertReport pkgid entry = liftIO $ runPgTx pool $ do
      registerPackageIds [pkgid]
      latest <- beamTx $ runSelectReturningOne $ select $
        aggregate_ (max_ . _brrReportId) $ filter_ (isOf pkgid) $ all_ (reportTable tables)
      let reportId = BuildReportId (maybe 1 (+ 1) (join latest))
      beamTx $ runInsert $ insert (reportTable tables) $ insertValues [reportToRow pkgid reportId entry]
      beamTx $ runInsert $ insertOnConflict (metaTable tables)
        (insertValues [metaRow pkgid (Just 0) True]) (conflictingFields primaryKey) onConflictDoNothing
      return reportId

    -- Set the given columns of a package that has a row already
    upsertMeta :: MonadIO m => PackageId -> Maybe Int32 -> Bool
               -> (forall s. BuildReportsMetaT (QField s) -> QAssignment Postgres s) -> m ()
    upsertMeta pkgid failCount enabled assignment = liftIO $ runPgTx pool $ do
      registerPackageIds [pkgid]
      beamTx $ runInsert $ insertOnConflict (metaTable tables)
        (insertValues [metaRow pkgid failCount enabled]) (conflictingFields primaryKey)
        (onConflictUpdateSet (\fields _excluded -> assignment fields))

isOf :: PackageId -> BuildReportsReportT (QExpr Postgres s) -> QExpr Postgres s Bool
isOf pkgid r = _brrPkgName r ==. val_ (nameText pkgid) &&. _brrPkgVersion r ==. val_ (versionText pkgid)

isReport :: PackageId -> BuildReportId -> BuildReportsReportT (QExpr Postgres s) -> QExpr Postgres s Bool
isReport pkgid (BuildReportId reportId) r = isOf pkgid r &&. _brrReportId r ==. val_ reportId

isMetaOf :: PackageId -> BuildReportsMetaT (QExpr Postgres s) -> QExpr Postgres s Bool
isMetaOf pkgid m = _brmPkgName m ==. val_ (nameText pkgid) &&. _brmPkgVersion m ==. val_ (versionText pkgid)

nameText, versionText :: PackageId -> T.Text
nameText = T.pack . display . packageName
versionText = T.pack . display . packageVersion

metaRow :: PackageId -> Maybe Int32 -> Bool -> BuildReportsMetaT Identity
metaRow pkgid = BuildReportsMetaRow (nameText pkgid) (versionText pkgid)

------------------------------------------------------------------------
-- Beam tables for build reports (structured columns)
--

-- | Individual build reports — matches the base schema with parsed columns
data BuildReportsReportT f = BuildReportsReportRow
  { _brrPkgName          :: C f T.Text
  , _brrPkgVersion       :: C f T.Text
  , _brrReportId         :: C f Int32
  , _brrReportTime       :: C f (Maybe UTCTime)
  , _brrDocBuilder       :: C f Bool
  , _brrOs               :: C f T.Text
  , _brrArch             :: C f T.Text
  , _brrCompilerFlavor   :: C f T.Text
  , _brrCompilerVersion  :: C f T.Text
  , _brrClientName       :: C f T.Text
  , _brrClientVersion    :: C f T.Text
  , _brrFlags            :: C f (Vec.Vector PgFlagAssignment)
  , _brrDependencies     :: C f (Vec.Vector PgPackageIdentifier)
  , _brrInstallOutcome   :: C f T.Text
  , _brrDependencyFailedPkg :: C f (Maybe T.Text) -- set exactly when the outcome is DependencyFailed
  , _brrDocsOutcome      :: C f T.Text
  , _brrTestsOutcome     :: C f T.Text
  , _brrBuildLogBlobId   :: C f (Maybe BS.ByteString)   -- MD5, nullable
  , _brrTestLogBlobId    :: C f (Maybe BS.ByteString)   -- MD5, nullable
  , _brrBuildCovgText    :: C f (Maybe T.Text)   -- BuildCovg rendered via Show, nullable
  , _brrTestReportLogBlobId :: C f (Maybe BS.ByteString) -- MD5, nullable
  } deriving (Generic, Beamable)

instance Table BuildReportsReportT where
  data PrimaryKey BuildReportsReportT f =
    BuildReportsReportId (C f T.Text) (C f T.Text) (C f Int32)
    deriving (Generic, Beamable)
  primaryKey r = BuildReportsReportId (_brrPkgName r) (_brrPkgVersion r) (_brrReportId r)

deriving instance Show (BuildReportsReportT Identity)

-- | Per-package build metadata (fail count, run tests)
data BuildReportsMetaT f = BuildReportsMetaRow
  { _brmPkgName    :: C f T.Text
  , _brmPkgVersion :: C f T.Text
  , _brmFailCount  :: C f (Maybe Int32)  -- NULL means BuildOK, non-null is BuildFailCnt
  , _brmRunTests   :: C f Bool
  } deriving (Generic, Beamable)

instance Table BuildReportsMetaT where
  data PrimaryKey BuildReportsMetaT f =
    BuildReportsMetaId (C f T.Text) (C f T.Text)
    deriving (Generic, Beamable)
  primaryKey r = BuildReportsMetaId (_brmPkgName r) (_brmPkgVersion r)

deriving instance Show (BuildReportsMetaT Identity)

data BuildReportsDb f = BuildReportsDb
  { _buildReportsReports :: f (TableEntity BuildReportsReportT)
  , _buildReportsMeta    :: f (TableEntity BuildReportsMetaT)
  } deriving (Generic, Database Postgres)

buildReportsDb :: T.Text -> DatabaseSettings Postgres BuildReportsDb
buildReportsDb prefix = defaultDbSettings `withDbModification`
  BuildReportsDb
    (setEntityName (prefix <> "build_reports") <>
     modifyTableFields tableModification
       { _brrPkgName         = "pkg_name"
       , _brrPkgVersion      = "pkg_version"
       , _brrReportId        = "report_id"
       , _brrReportTime      = "report_time"
       , _brrDocBuilder      = "doc_builder"
       , _brrOs              = "os"
       , _brrArch            = "arch"
       , _brrCompilerFlavor  = "compiler_flavor"
       , _brrCompilerVersion = "compiler_version"
       , _brrClientName      = "client_name"
       , _brrClientVersion   = "client_version"
       , _brrFlags           = "flags"
       , _brrDependencies    = "dependencies"
       , _brrInstallOutcome  = "install_outcome"
       , _brrDependencyFailedPkg = "dependency_failed_pkg"
       , _brrDocsOutcome     = "docs_outcome"
       , _brrTestsOutcome    = "tests_outcome"
       , _brrBuildLogBlobId  = "build_log_blob_id"
       , _brrTestLogBlobId   = "test_log_blob_id"
       , _brrBuildCovgText   = "build_covg_text"
       , _brrTestReportLogBlobId = "test_report_log_blob_id"
       })
    (setEntityName (prefix <> "build_report_package_meta") <>
     modifyTableFields tableModification
       { _brmPkgName    = "pkg_name"
       , _brmPkgVersion = "pkg_version"
       , _brmFailCount  = "fail_count"
       , _brmRunTests   = "run_tests"
       })

data BuildReportsTables = BuildReportsTables
  { reportTable :: DatabaseEntity Postgres BuildReportsDb (TableEntity BuildReportsReportT)
  , metaTable   :: DatabaseEntity Postgres BuildReportsDb (TableEntity BuildReportsMetaT)
  }

buildReportsTables :: T.Text -> BuildReportsTables
buildReportsTables prefix = BuildReportsTables (_buildReportsReports db) (_buildReportsMeta db)
  where
    db = buildReportsDb prefix

blobIdFromBytes :: BS.ByteString -> BlobStorage.BlobId
blobIdFromBytes = BlobStorage.blobIdFromMd5Digest . md5digestFromBS

blobIdToBytes :: BlobStorage.BlobId -> BS.ByteString
blobIdToBytes = md5DigestBytes . BlobStorage.blobMd5Digest

type ReportEntry = (BuildReport, Maybe BuildLog, Maybe TestLog, Maybe BuildCovg, Maybe TestReportLog)

rowPackageId :: BuildReportsReportT Identity -> PackageId
rowPackageId row =
  PackageIdentifier (parseText "pkg_name" (_brrPkgName row)) (parseText "pkg_version" (_brrPkgVersion row))

rowToReport :: BuildReportsReportT Identity -> (BuildReportId, ReportEntry)
rowToReport row = (BuildReportId (_brrReportId row), (report, buildLog, testLog, covg, testReportLog))
  where
    report = BuildReport
      { package        = rowPackageId row
      , time           = _brrReportTime row
      , docBuilder     = _brrDocBuilder row
      , os             = parseText "os" (_brrOs row)
      , arch           = parseText "arch" (_brrArch row)
      , compiler       = CompilerId
                           (parseText "compiler_flavor" (_brrCompilerFlavor row))
                           (parseText "compiler_version" (_brrCompilerVersion row))
      , client         = PackageIdentifier
                           (parseText "client_name" (_brrClientName row))
                           (parseText "client_version" (_brrClientVersion row))
      , flagAssignment = [ (mkFlagName (T.unpack (pgFlagName fa)), pgFlagValue fa)
                         | fa <- Vec.toList (_brrFlags row) ]
      , dependencies   = [ parseText "dependency" (pgPkgName dep <> "-" <> pgPkgVersion dep)
                         | dep <- Vec.toList (_brrDependencies row) ]
      , installOutcome = parseText "install_outcome"
                           (T.unwords (_brrInstallOutcome row : maybe [] pure (_brrDependencyFailedPkg row)))
      , docsOutcome    = parseText "docs_outcome" (_brrDocsOutcome row)
      , testsOutcome   = parseText "tests_outcome" (_brrTestsOutcome row)
      }
    buildLog      = BuildLog . blobIdFromBytes <$> _brrBuildLogBlobId row
    testLog       = TestLog . blobIdFromBytes <$> _brrTestLogBlobId row
    covg          = read . T.unpack <$> _brrBuildCovgText row
    testReportLog = TestReportLog . blobIdFromBytes <$> _brrTestReportLogBlobId row

parseText :: P.Parsec a => String -> T.Text -> a
parseText label t = case P.simpleParsec (T.unpack t) of
  Just v  -> v
  Nothing -> error $ "Failed to parse " ++ label ++ ": " ++ T.unpack t

reportToRow :: PackageId -> BuildReportId -> ReportEntry -> BuildReportsReportT Identity
reportToRow pkgid (BuildReportId reportId) (report, buildLog, testLog, covg, testReportLog) =
  let CompilerId flavor version = compiler report
  in BuildReportsReportRow
    { _brrPkgName         = nameText pkgid
    , _brrPkgVersion      = versionText pkgid
    , _brrReportId        = reportId
    , _brrReportTime      = time report
    , _brrDocBuilder      = docBuilder report
    , _brrOs              = T.pack (prettyShow (os report))
    , _brrArch            = T.pack (prettyShow (arch report))
    , _brrCompilerFlavor  = T.pack (prettyShow flavor)
    , _brrCompilerVersion = T.pack (prettyShow version)
    , _brrClientName      = nameText (client report)
    , _brrClientVersion   = versionText (client report)
    , _brrFlags           = Vec.fromList
        [ PgFlagAssignment (T.pack (unFlagName flag)) value | (flag, value) <- flagAssignment report ]
    , _brrDependencies    = Vec.fromList
        [ PgPackageIdentifier (nameText dep) (versionText dep) | dep <- dependencies report ]
    , _brrInstallOutcome  = case installOutcome report of
        BuildReport.DependencyFailed _ -> "DependencyFailed"
        outcome -> T.pack (prettyShow outcome)
    , _brrDependencyFailedPkg = case installOutcome report of
        BuildReport.DependencyFailed dep -> Just (T.pack (prettyShow dep))
        _ -> Nothing
    , _brrDocsOutcome     = T.pack (prettyShow (docsOutcome report))
    , _brrTestsOutcome    = T.pack (prettyShow (testsOutcome report))
    , _brrBuildLogBlobId  = (\(BuildLog blob) -> blobIdToBytes blob) <$> buildLog
    , _brrTestLogBlobId   = (\(TestLog blob) -> blobIdToBytes blob) <$> testLog
    , _brrBuildCovgText   = T.pack . show <$> covg
    , _brrTestReportLogBlobId = (\(TestReportLog blob) -> blobIdToBytes blob) <$> testReportLog
    }

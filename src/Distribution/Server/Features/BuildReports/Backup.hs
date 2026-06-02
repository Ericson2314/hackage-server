{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.BuildReports.Backup (
    dumpBackup,
    restoreBackup
  ) where

import Distribution.Server.Features.BuildReports.BuildReport (BuildReport(..), InstallOutcome(..))
import qualified Distribution.Server.Features.BuildReports.BuildReport as Report
import Distribution.Server.Features.BuildReports.BuildReports (BuildReports(..), BuildCovg(..), PkgBuildReports(..), BuildReportId(..), BuildLog(..), TestLog(..), TestReportLog(..), BuildStatus(..))
import qualified Distribution.Server.Features.BuildReports.BuildReports as Reports

import qualified Distribution.Server.Framework.BlobStorage as BlobStorage
import Distribution.Server.Framework.BackupDump
import Distribution.Server.Framework.BackupRestore

import Distribution.Compiler (CompilerId(..))
import Distribution.Package
import Distribution.Text (display)

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map
import Distribution.Types.Flag (FlagName, unFlagName, mkFlagName)

-- | The tables for build reports of published packages and of candidates,
-- which are kept apart.
reportsTable, metaTable :: String -> Table
reportsTable name = Table (tablePrefix name ++ "build_reports")
    [ "pkg_name", "pkg_version", "report_id", "report_time"
    , "doc_builder", "os", "arch"
    , "compiler_flavor", "compiler_version", "client_name", "client_version"
    , "flags", "dependencies"
    , "install_outcome", "dependency_failed_pkg"
    , "docs_outcome", "tests_outcome"
    , "build_log_blob_id", "test_log_blob_id", "build_covg_text"
    , "test_report_log_blob_id" ]
metaTable name = Table (tablePrefix name ++ "build_report_package_meta")
    ["pkg_name", "pkg_version", "fail_count", "run_tests"]

tablePrefix :: String -> String
tablePrefix name | name == "reports-candidates" = "candidate_"
                 | otherwise                    = ""

restoreBackup :: String -> RestoreBackup BuildReports
restoreBackup name = restoreTables Reports.emptyReports
    [ (reportsTable name, addReportRow)
    , (metaTable name, addMetaRow)
    ]
  where
    addReportRow :: Record -> BuildReports -> Restore BuildReports
    addReportRow [pkgNameStr, pkgVerStr, repIdStr, timeStr, docBuilderStr,
                osStr, archStr, compilerFlavorStr, compilerVersionStr,
                clientNameStr, clientVersionStr,
                flagsStr, depsStr,
                installStr, depFailedStr, docsStr, testsStr,
                buildLogStr, testLogStr, covgStr, testReportLogStr] buildReps = do
      pkgName  <- parseText "package name" pkgNameStr
      pkgVer   <- parseText "package version" pkgVerStr
      reportId <- parseText "report id" repIdStr
      mtime    <- parseNullable (parseUTCTime "time") timeStr
      docB     <- parseRead "doc-builder" docBuilderStr
      os_      <- parseText "os" osStr
      arch_    <- parseText "arch" archStr
      comp     <- CompilerId <$> parseText "compiler flavor" compilerFlavorStr
                             <*> parseText "compiler version" compilerVersionStr
      client_  <- PackageIdentifier <$> parseText "client name" clientNameStr
                                    <*> parseText "client version" clientVersionStr
      flags    <- mapM parseFlag (parsePgArray flagsStr)
      deps     <- mapM parseDep (parsePgArray depsStr)
      install  <- parseInstallOutcome installStr =<< parseNullable (parseText "dependency-failed-pkg") depFailedStr
      docs     <- parseText "docs-outcome" docsStr
      tests    <- parseText "tests-outcome" testsStr
      let pkgId = PackageIdentifier pkgName pkgVer
          report = BuildReport pkgId mtime docB os_ arch_ comp client_ flags deps install docs tests
      mBuildLog <- parseNullable (fmap BuildLog . parseBlobId "build-log") buildLogStr
      mTestLog  <- parseNullable (fmap TestLog . parseBlobId "test-log") testLogStr
      mCovg     <- parseNullable (parseRead "build-covg") covgStr
      mTestReportLog <- parseNullable (fmap TestReportLog . parseBlobId "test-report-log") testReportLogStr
      return $ Reports.unsafeSetReportFull pkgId reportId (report, mBuildLog, mTestLog, mCovg, mTestReportLog) buildReps
    addReportRow row _ = badRow (reportsTable name) row

    addMetaRow :: Record -> BuildReports -> Restore BuildReports
    addMetaRow [pkgNameStr, pkgVerStr, failCountStr, runTestsStr] buildReps = do
      pkgName   <- parseText "package name" pkgNameStr
      pkgVer    <- parseText "package version" pkgVerStr
      failCount <- parseNullable (parseRead "fail-count") failCountStr
      runTests_ <- parseRead "run-tests" runTestsStr
      let pkgId = PackageIdentifier pkgName pkgVer
          pkgReports = Map.findWithDefault Reports.emptyPkgReports pkgId (reportsIndex buildReps)
          pkgReports' = pkgReports { buildStatus = maybe BuildOK BuildFailCnt failCount
                                   , runTests = runTests_ }
      return buildReps { reportsIndex = Map.insert pkgId pkgReports' (reportsIndex buildReps) }
    addMetaRow row _ = badRow (metaTable name) row

    -- Parse @flag_assignment[]@ composite array: @{"(name,t)","(name,f)"}@
    parseFlag el = case BS8.unpack el of
      '(':rest -> case break (== ',') rest of
        (name, ',':'t':_) -> return (mkFlagName name, True)
        (name, ',':'f':_) -> return (mkFlagName name, False)
        _ -> fail $ "Invalid flag_assignment: " ++ show el
      _ -> fail $ "Invalid flag_assignment: " ++ show el

    -- Parse @package_identifier[]@ composite array: @{"(base,4.18)"}@
    parseDep el = case BS8.unpack el of
      '(':rest -> case break (== ')') rest of
        (inner, _) -> case break (== ',') inner of
          (name, ',':ver) -> do
            pkgName <- parseText "dep-name" (BS8.pack name)
            pkgVer  <- parseText "dep-version" (BS8.pack ver)
            return (PackageIdentifier pkgName pkgVer)
          _ -> fail $ "Invalid package_identifier: " ++ show el
      _ -> fail $ "Invalid package_identifier: " ++ show el

    parseInstallOutcome :: BS8.ByteString -> Maybe PackageIdentifier -> Restore InstallOutcome
    parseInstallOutcome "DependencyFailed" (Just depPkg) = return (DependencyFailed depPkg)
    parseInstallOutcome tag _ = parseText "install-outcome" tag


dumpBackup :: String -> BuildReports -> [BackupEntry]
dumpBackup name buildReports =
    -- in this order: the restore needs the reports first
    [ tableToBackup (reportsTable name) (map reportRow allReports)
    , tableToBackup (metaTable name)
        [ [ BS8.pack (display (packageName pkgId))
          , BS8.pack (display (packageVersion pkgId))
          , nullable (BS8.pack . show) $ case buildStatus pkgReps of
              BuildOK        -> Nothing
              BuildFailCnt n -> Just n
          , BS8.pack (show (runTests pkgReps))
          ]
        | (pkgId, pkgReps) <- Map.toList (reportsIndex buildReports) ]
    ] ++ logEntries
  where
    allReports = [ (pkgId, repId, report, mlog, mtestlog, mcovg, mtestreportlog)
                 | (pkgId, pkgReps) <- Map.toList (reportsIndex buildReports)
                 , (repId, (report, mlog, mtestlog, mcovg, mtestreportlog)) <- Map.toList (Reports.reports pkgReps)
                 ]

    reportRow (pkgId, repId, r, mlog, mtestlog, mcovg, mtestreportlog) =
        [ BS8.pack (display (packageName pkgId))
        , BS8.pack (display (packageVersion pkgId))
        , BS8.pack (display repId)
        , nullable formatUTCTime (Report.time r)
        , BS8.pack (show (Report.docBuilder r))
        , BS8.pack (display (Report.os r))
        , BS8.pack (display (Report.arch r))
        , BS8.pack (display compilerFlavor)
        , BS8.pack (display compilerVersion)
        , BS8.pack (display (packageName (Report.client r)))
        , BS8.pack (display (packageVersion (Report.client r)))
        , flagsToCSV (Report.flagAssignment r)
        , depsToCSV (Report.dependencies r)
        ] ++ installOutcomeFields (Report.installOutcome r) ++
        [ BS8.pack (display (Report.docsOutcome r))
        , BS8.pack (display (Report.testsOutcome r))
        , nullable (\(BuildLog b) -> blobField b) mlog
        , nullable (\(TestLog b) -> blobField b) mtestlog
        , nullable (BS8.pack . show) mcovg
        , nullable (\(TestReportLog b) -> blobField b) mtestreportlog
        ]
      where
        CompilerId compilerFlavor compilerVersion = Report.compiler r

    blobField b = BS8.pack ("\\x" ++ BlobStorage.blobMd5 b)

    logEntries =
      [ blobToBackup ["package", display pkgId, display repId ++ ".log"] blobId
      | (pkgId, repId, _, Just (BuildLog blobId), _, _, _) <- allReports
      ]
      ++
      [ blobToBackup ["package", display pkgId, display repId ++ ".testlog"] blobId
      | (pkgId, repId, _, _, Just (TestLog blobId), _, _) <- allReports
      ]
      ++
      [ blobToBackup ["package", display pkgId, display repId ++ ".testreportlog"] blobId
      | (pkgId, repId, _, _, _, _, Just (TestReportLog blobId)) <- allReports
      ]

-- | The @ and @ columns
installOutcomeFields :: InstallOutcome -> [BS8.ByteString]
installOutcomeFields outcome = case outcome of
    DependencyFailed pkgid -> ["DependencyFailed", BS8.pack (display pkgid)]
    _                      -> [BS8.pack (display outcome), nullable id Nothing]

-- | Serialize flag assignments as a PostgreSQL @flag_assignment[]@ literal,
-- e.g. @{"(flag1,t)","(flag2,f)"}@.
flagsToCSV :: [(FlagName, Bool)] -> BS8.ByteString
flagsToCSV [] = "{}"
flagsToCSV flags = toPgArray (map flagToComposite flags)
  where
    flagToComposite (name, val) =
      BS8.pack $ "(" ++ unFlagName name ++ "," ++ (if val then "t" else "f") ++ ")"

-- | Serialize dependencies as a PostgreSQL @package_identifier[]@ literal,
-- e.g. @{"(base,4.18.0.0)","(text,2.0.1)"}@.
depsToCSV :: [PackageIdentifier] -> BS8.ByteString
depsToCSV [] = "{}"
depsToCSV deps = toPgArray (map depToComposite deps)
  where
    depToComposite d = BS8.pack $
      "(" ++ display (packageName d) ++ "," ++ display (packageVersion d) ++ ")"


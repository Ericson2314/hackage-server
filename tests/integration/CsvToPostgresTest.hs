{-
  Test that a backup can be loaded into PostgreSQL exactly as it is.

  This fills every table of @datafiles/schema.sql@, makes a backup, loads it
  with @datafiles/import-backup.sh@, and compares the database to the backup.

  This test is built as a normal Haskell test but should be *run* in an
  environment with PostgreSQL available (e.g. a Nix derivation).
-}

module Main (main) where

import Control.Exception (finally)
import Control.Monad
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Csv as Csv
import Data.List (sort)
import qualified Data.Map as Map
import qualified Data.Vector as Vector
import System.Directory
import System.Exit (ExitCode(..), die)
import System.FilePath
import System.IO
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, (@?=))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess, readProcessWithExitCode)

import Util
import HackageClientUtils
import TestSetup


main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  info "CsvToPostgresTest: Initialising"

  ts <- initTestServer
  info $ "Using port " ++ show (testServerPort ts)
  root <- getCurrentDirectory

  withSystemTempDirectory "hackage-csv-pg-test" $ \workDir -> do
    info $ "Using test directory " ++ workDir
    let extractDir = workDir </> "extracted"
        pgDir      = workDir </> "pgdata"
        conn       = "host=" ++ workDir ++ " dbname=hackage_csv_test"
    createDirectoryIfMissing True (workDir </> "tmp")
    createDirectoryIfMissing True extractDir

    -- Fill the database and make a backup
    runServerChecked root ["init", "--state-dir", workDir </> "state"]
    withoutMail $ withServerRunning ts workDir $ do
      setupBaseData ts
      setupFeatures ts
      setupFullData ts
    tarGz <- createBackup root workDir "backup"
    run_ "tar" ["xzf", tarGz, "-C", extractDir]
    backupRoot <- listDirectory extractDir >>= \contents -> case contents of
      [d] -> return (extractDir </> d)
      _   -> die "Expected single directory in backup tarball"

    info "Starting PostgreSQL"
    run_ "initdb" ["--no-locale", "--encoding=UTF8", "-A", "trust", "-D", pgDir]
    run_ "pg_ctl" ["start", "-D", pgDir, "-o", "-k " ++ workDir ++ " -h ''", "-l", workDir </> "pg.log", "-w"]
    flip finally (run_ "pg_ctl" ["stop", "-D", pgDir, "-m", "immediate"]) $ do
      run_ "createdb" ["-h", workDir, "hackage_csv_test"]
      info "Importing the backup"
      script <- findDatafile root "import-backup.sh"
      run_ "sh" [script, backupRoot, conn]

      tables <- lines <$> query conn
        "SELECT relname FROM pg_class WHERE relkind = 'r' AND relnamespace = 'public'::regnamespace"
      csvs <- findCsvs backupRoot
      defaultMain $ testGroup "CsvToPostgresTest"
        [ testGroup "tables" [ checkTable conn csvs table | table <- sort tables ]
        , checkValues conn
        ]


-- | Tables that stay empty in this test, and why
emptyTables :: Map.Map String String
emptyTables = Map.fromList
  [ ("security_files",    "the server loads the keys from disk when it starts")
  , ("tar_index_cache",   "the server recreates it")
  , ("download_history",  "counts only move there at midnight; see DownloadCountTest")
  , ("platform_packages", "there is no way to change it")
  ]

-- | Tables that the import fills from the others
derivedTables :: [String]
derivedTables = ["packages", "package_versions"]

checkTable :: String -> Map.Map String FilePath -> String -> TestTree
checkTable conn csvs table = testCase table $ do
    count <- read <$> query conn ("SELECT count(*) FROM " ++ table)
    case Map.lookup table csvs of
      Just file -> do
        rows <- csvRows file
        count @?= rows
      Nothing ->
        assertBool "There is no CSV file for this table" $
          table `elem` derivedTables || table `Map.member` emptyTables
    assertBool "The test data should have something for this table" $
      count > (0 :: Int) || table `Map.member` emptyTables

-- | Not counting the header
csvRows :: FilePath -> IO Int
csvRows file = do
    contents <- LBS.readFile file
    case Csv.decode Csv.HasHeader contents of
      Left err   -> die $ file ++ ": " ++ err
      Right rows -> return (Vector.length (rows :: Vector.Vector Csv.Record))

-- | Values which are easy to mangle on the way
checkValues :: String -> TestTree
checkValues conn = testGroup "values"
    [ value "non-ASCII name"
        "SELECT real_name FROM user_details JOIN users USING (user_id) WHERE user_name = 'UnicodeUser'"
        "Zo\235 \26481\20140 \"Q\", \128512"
    , value "newline in notes"
        "SELECT admin_notes = E'two\\nlines, \\u00fc' FROM user_details JOIN users USING (user_id) WHERE user_name = 'UnicodeUser'"
        "t"
    , value "deleted user has no password"
        "SELECT count(*) FROM users WHERE user_name = 'ReusedName' AND (status = 'deleted') = (auth_info IS NULL)"
        "2"
    , value "admin log reason"
        "SELECT count(*) FROM admin_log WHERE reason LIKE '%said \"please\"%'"
        "1"
    , value "last build was OK"
        "SELECT fail_count IS NULL FROM build_report_package_meta WHERE pkg_name = 'fullpkg'"
        "t"
    , value "failed dependency"
        "SELECT dependency_failed_pkg FROM build_reports WHERE install_outcome = 'DependencyFailed'"
        "base-4.21"
    , value "flags"
        "SELECT DISTINCT flags FROM build_reports WHERE pkg_name = 'fullpkg'"
        "{\"(some-flag,t)\",\"(other,f)\"}"
    , value "candidate warnings"
        "SELECT cardinality(warnings) > 0 FROM candidates"
        "t"
    , value "cabal file revision"
        "SELECT convert_from(cabal_file, 'UTF8') LIKE 'x-revision: 1%' FROM package_uploads WHERE pkg_name = 'fullpkg' AND revision = 1"
        "t"
    , value "candidate documentation is separate"
        "SELECT (SELECT string_agg(pkg_name, ',') FROM documentation), (SELECT string_agg(pkg_name, ',') FROM candidate_documentation)"
        "featurepkg|candidatepkg"
    ]
  where
    value name sql expected = testCase name $ query conn sql >>= (@?= expected)

-- | The CSV file of each table in the backup
findCsvs :: FilePath -> IO (Map.Map String FilePath)
findCsvs backupRoot = do
    features <- listDirectory backupRoot
    files <- forM features $ \feature -> do
      isDir <- doesDirectoryExist (backupRoot </> feature)
      if isDir then map ((backupRoot </> feature) </>) <$> listDirectory (backupRoot </> feature)
               else return []
    return $ Map.fromList [ (takeBaseName file, file) | file <- concat files, takeExtension file == ".csv" ]

-- | The Nix check puts these in the current directory.
findDatafile :: FilePath -> FilePath -> IO FilePath
findDatafile root name = do
    found <- filterM doesFileExist [root </> "datafiles" </> name, name]
    case found of
      f : _ -> return f
      []    -> die $ "Cannot find " ++ name

run_ :: FilePath -> [String] -> IO ()
run_ cmd args = do
    (ec, out, err) <- readProcessWithExitCode cmd args ""
    when (ec /= ExitSuccess) $
      die $ cmd ++ " failed: " ++ out ++ err

-- | The output, without the final newline
query :: String -> String -> IO String
query conn sql =
    reverse . dropWhile (== '\n') . reverse <$>
      readProcess "psql" ["--no-psqlrc", conn, "-At", "-c", sql] ""

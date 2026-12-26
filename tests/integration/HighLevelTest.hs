{-
  This is a very high-level test of the hackage server. It forks a fresh server
  instance, and then uses HTTP to run various requests on that server.

  The test picks a random free port and uses a system temp directory,
  so multiple instances can run concurrently without interference.
-}
{-# LANGUAGE MultilineStrings #-}

module Main (main) where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Exception (catch, throwIO)
import Control.Monad
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.List (isInfixOf)
import Data.String ()
import System.Directory
import System.Exit (ExitCode(..))

import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, (@?=))
import System.FilePath
import System.IO
import System.IO.Temp (withSystemTempDirectory)

import Package
import Util
import HttpUtils ( isOk
                 , isNoContent
                 , isForbidden
                 , isSeeOther
                 , isNotFound
                 , Authorization(..)
                 )
import HackageClientUtils


main :: IO ()
main = do hSetBuffering stdout LineBuffering
          info "Initialising"
          ts <- initTestServer
          info $ "Using port " ++ show (testServerPort ts)
          root <- getCurrentDirectory
          withSystemTempDirectory "hackage-test" $ \workDir -> do
            info $ "Using test directory " ++ workDir
            doit ts root workDir

doit :: TestServer -> FilePath -> FilePath -> IO ()
doit ts root workDir
    = do info "initialising hackage database"
         createDirectoryIfMissing True (workDir </> "tmp")
         runServerChecked root ["init", "--state-dir", workDir </> "state"]
         withServerRunning ts workDir $ do
           void $ validate ts NoAuth "/"
           void $ validate ts NoAuth "/accounts"
           void $ validate ts (Auth "admin" "admin") "/admin"
           void $ validate ts NoAuth "/upload"
           runUserTests ts
           runPackageUploadTests ts
           setupFeatureData ts
           checkAll ts BeforeRevisions
         withServerRunning ts workDir $ do
           checkAll ts BeforeRevisions
         info "Making database backup"
         tarGz1 <- createBackup root workDir "1"
         info "Removing old state"
         removeDirectoryRecursive (workDir </> "state")
         info "Checking server doesn't work without state"
         let p = testServerPort ts
         mec <- runServer root
           ["run", "--port", show p, "--state-dir", workDir </> "state"
           , "--base-uri", "http://127.0.0.1:" <> show p
           , "--user-content-uri", "http://localhost:" <> show p
           , "--required-base-host-header", "127.0.0.1:" <> show p
           ]
         case mec of
             Just (ExitFailure 1) -> return ()
             Just (ExitFailure _) -> fail "Server failed with wrong exit code"
             Just ExitSuccess     -> fail "Server worked unexpectedly"
             Nothing              -> fail "Got a signal?"
         info $ "Restoring database from " ++ tarGz1
         runServerChecked root ["restore", "--state-dir", workDir </> "state", tarGz1]
         info "Making another database backup"
         tarGz2 <- createBackup root workDir "2"
         info "Checking databases match"
         db1 <- LBS.readFile tarGz1
         db2 <- LBS.readFile tarGz2
         unless (db1 == db2) $ fail "Databases don't match"
         info "Checking server still works, and data is intact"
         withServerRunning ts workDir $ do
           checkAll ts BeforeRevisions
         withServerRunning ts workDir $ do
           runRevisionTests ts
           checkAll ts AfterRevisions


runUserTests :: TestServer -> IO ()
runUserTests ts = do
    do info "Getting user list"
       xs <- fmap (map userName) $ getUsers ts
       unless (xs == ["admin"]) $
           fail ("Bad user list: " ++ show xs)
    do info "Getting admin user list"
       xs <- getAdmins ts
       unless (map userName (groupMembers xs) == ["admin"]) $
           fail ("Bad admin user list: " ++ show xs)
    do -- For this test we just create the users directly using the admin
       -- interface, there's a separate test that tests the self-signup.
       createUserDirect ts (Auth "admin" "admin") "HackageTestUser1" "testpass1"
       createUserDirect ts (Auth "admin" "admin") "HackageTestUser2" "testpass2"
    do info "Checking new users are now in user list"
       xs <- fmap (map userName) $ getUsers ts
       unless (xs == ["admin","HackageTestUser1","HackageTestUser2"]) $
           fail ("Bad user list: " ++ show xs)
    do info "Checking new users are not in admin list"
       xs <- getAdmins ts
       unless (map userName (groupMembers xs) == ["admin"]) $
           fail ("Bad admin user list: " ++ show xs)
    do info "Getting password change page for HackageTestUser1"
       void $ validate ts (Auth "HackageTestUser1" "testpass1") "/user/HackageTestUser1/password"
    do info "Getting password change page for HackageTestUser1 as an admin"
       void $ validate ts (Auth "admin" "admin") "/user/HackageTestUser1/password"
    do info "Getting password change page for HackageTestUser1 as another user"
       checkIsForbidden ts (Auth "HackageTestUser2" "testpass2") "/user/HackageTestUser1/password"
    do info "Getting password change page for HackageTestUser1 with bad password"
       checkIsUnauthorized ts (Auth "HackageTestUser1" "badpass") "/user/HackageTestUser1/password"
    do info "Getting password change page for HackageTestUser1 with bad username"
       checkIsUnauthorized ts (Auth "baduser" "testpass1") "/user/HackageTestUser1/password"
    do info "Changing password for HackageTestUser2"
       post ts (Auth "HackageTestUser2" "testpass2") "/user/HackageTestUser2/password" [
           ("password",        "newtestpass2")
         , ("repeat-password", "newtestpass2")
         , ("_method",         "PUT")
         ]
    do info "Checking password has changed"
       void $ validate ts (Auth "HackageTestUser2" "newtestpass2") "/user/HackageTestUser2/password"
       checkIsUnauthorized ts (Auth "HackageTestUser2" "testpass2") "/user/HackageTestUser2/password"
    do info "Trying to delete HackageTestUser2 as HackageTestUser2"
       delete ts isForbidden (Auth "HackageTestUser2" "newtestpass2") "/user/HackageTestUser2"
       xs <- fmap (map userName) $ getUsers ts
       unless (xs == ["admin","HackageTestUser1","HackageTestUser2"]) $
           fail ("Bad user list: " ++ show xs)
    do info "Deleting HackageTestUser2 as admin"
       delete ts isNoContent (Auth "admin" "admin") "/user/HackageTestUser2"
       xs <- fmap (map userName) $ getUsers ts
       unless (xs == ["admin","HackageTestUser1"]) $
           fail ("Bad user list: " ++ show xs)
    do info "Getting user info for HackageTestUser1"
       xs <- validate ts NoAuth "/user/HackageTestUser1"
       --TODO: set the user's real name, and then look for that here
       unless ("HackageTestUser1" `isInfixOf` xs) $
           fail ("Bad user info: " ++ show xs)

runPackageUploadTests :: TestServer -> IO ()
runPackageUploadTests ts = do
    do info "Getting package list"
       xs <- map packageName `liftM` getPackages ts
       unless (xs == []) $
           fail ("Bad package list: " ++ show xs)
    do info "Trying to upload testpackage"
       postFile ts isForbidden
                (Auth "HackageTestUser1" "testpass1")
                "/packages/" "package"
                (testpackageTarFilename, testpackageTarFileContent)
    do info "Adding HackageTestUser1 to uploaders"
       post ts (Auth "admin" "admin") "/packages/uploaders/" [
           ("user", "HackageTestUser1")
         ]
    do info "Uploading testpackage candidate"
       postFile ts isSeeOther
                (Auth "HackageTestUser1" "testpass1")
                "/packages/candidates" "package"
                (testpackageTarFilename, testpackageTarFileContent)
    do info "Checking Package Candidate Exists"
       xs <- validate ts NoAuth "/package/testpackage-1.0.0.0/candidate"
       unless (">testpackage: <small>test package testpackage</small></h1>" `isInfixOf` xs) $
           fail ("Bad package candidate info: " ++ show xs)
    do info "Uploading testpackage"
       postFile ts isOk
                (Auth "HackageTestUser1" "testpass1")
                "/packages/" "package"
                (testpackageTarFilename, testpackageTarFileContent)
    do info "Adding HackageTestUser1 to mirrorers"
       post ts (Auth "admin" "admin") "/packages/mirrorers/" [
           ("user", "HackageTestUser1")
         ]
    do info "Checking Package Exists"
       xs <- validate ts NoAuth "/package/testpackage-1.0.0.0"
       unless (">testpackage</a>: <small>test package testpackage</small></h1>" `isInfixOf` xs) $
           fail ("Bad package info: " ++ show xs)
    do info "Checking Package Candidate no longer exists after package upload"
       checkIsExpectedCode ts isNotFound NoAuth "/package/testpackage-1.0.0.0/candidate"
    do info "Setting upload time"
       putText ts (Auth "HackageTestUser1" "testpass1")
           "/package/testpackage-1.0.0.0/upload-time"
           uploadTime
       xs <- getUrl ts NoAuth "/package/testpackage-1.0.0.0/upload-time"
       unless (xs == uploadTimeISO) $
            fail ("Bad upload time: " ++ show xs)
    do info "Setting upload time (ISO)"
       putText ts (Auth "HackageTestUser1" "testpass1")
           "/package/testpackage-1.0.0.0/upload-time"
           uploadTimeISO2
       xs <- getUrl ts NoAuth "/package/testpackage-1.0.0.0/upload-time"
       unless (xs == uploadTimeISO2) $
            fail ("Bad upload time: " ++ show xs)
    do info "Trying to upload existing testpackage as candidate"
       postFile ts isForbidden
                (Auth "HackageTestUser1" "testpass1")
                "/packages/candidates/" "package"
                (testpackageTarFilename, testpackageTarFileContent)
    do info "Trying to upload testPackage case-variant as candidate"
       -- Upload as another user as maintainers of an existing package are
       -- allowed to upload case-variants of it.
       createUserDirect ts (Auth "admin" "admin") "HackageTestUser2" "testpass2"
       post ts (Auth "admin" "admin") "/packages/uploaders/" [
           ("user", "HackageTestUser2")
         ]
       postFile ts isForbidden
                (Auth "HackageTestUser2" "testpass2")
                "/packages/candidates/" "package"
                (testpackageTarFilenameVariant, testpackageTarFileContentVariant)
  where
    (testpackageTarFilename, testpackageTarFileContent, _, _, _, _) =
      testpackage
    (testpackageTarFilenameVariant, testpackageTarFileContentVariant, _, _, _, _) =
      mkPackage "testPackage" Nothing
    uploadTime = "Tue Oct 18 20:54:28 UTC 2010"
    uploadTimeISO = "2010-10-18T20:54:28Z"
    uploadTimeISO2 = "2020-10-18T20:54:28Z"

runRevisionTests :: TestServer -> IO ()
runRevisionTests ts = do
    do info "Revising testpackage"
       post ts (Auth "HackageTestUser1" "testpass1") "/package/testpackage-1.0.0.0/testpackage.cabal/edit"
         [ ("cabalfile", revisedCabalFileContent)
         , ("publish", "Publish new revision")
         ]
    do info "Checking revision exists"
       xs <- getUrl ts NoAuth "/package/testpackage-1.0.0.0/revision/1.cabal"
       unless (xs == revisedCabalFileContent) $
           fail "Bad revised cabal file content"
    do info "Uploading testpackage with flags"
       postFile ts isOk
                (Auth "HackageTestUser1" "testpass1")
                "/packages/" "package"
                (testpackageFlagsTarFilename, testpackageFlagsTarFileContent)
    do info "Revising default for automatic flag"
       post ts (Auth "HackageTestUser1" "testpass1") "/package/testpackageFlags-1.0.0.0/testpackageFlags.cabal/edit"
         [ ("cabalfile", revisedCabalFileContentDefaultAutomaticFlag)
         , ("publish", "Publish new revision")
         ]
    do info "Checking automatic default flag revision exists"
       xs <- getUrl ts NoAuth "/package/testpackageFlags-1.0.0.0/revision/1.cabal"
       unless (xs == revisedCabalFileContentDefaultAutomaticFlag) $
           fail "Bad revised cabal file content"
    do info "Revising flag to manual"
       post ts (Auth "HackageTestUser1" "testpass1") "/package/testpackageFlags-1.0.0.0/testpackageFlags.cabal/edit"
         [ ("cabalfile", revisedCabalFileContentToManualFlag)
         , ("publish", "Publish new revision")
         ]
    do info "Checking automatic -> manual flag revision exists"
       xs <- getUrl ts NoAuth "/package/testpackageFlags-1.0.0.0/revision/2.cabal"
       unless (xs == revisedCabalFileContentToManualFlag) $
           fail "Bad revised cabal file content"
    do info "Revising default for manual flag"
       post ts (Auth "HackageTestUser1" "testpass1") "/package/testpackageFlags-1.0.0.0/testpackageFlags.cabal/edit"
         [ ("cabalfile", revisedCabalFileContentDefaultManualFlag)
         , ("publish", "Publish new revision")
         ]
    do info "Checking manual default flag revision exists"
       xs <- getUrl ts NoAuth "/package/testpackageFlags-1.0.0.0/revision/3.cabal"
       unless (xs == revisedCabalFileContentDefaultManualFlag) $
           fail "Bad revised cabal file content"
    do info "Revising flag to automatic"
       post ts (Auth "HackageTestUser1" "testpass1") "/package/testpackageFlags-1.0.0.0/testpackageFlags.cabal/edit"
         [ ("cabalfile", revisedCabalFileContentToAutomaticFlag)
         , ("publish", "Publish new revision")
         ]
    do info "Checking manual -> automatic flag revision exists"
       xs <- getUrl ts NoAuth "/package/testpackageFlags-1.0.0.0/revision/4.cabal"
       unless (xs == revisedCabalFileContentToAutomaticFlag) $
           fail "Bad revised cabal file content"
  where
    (_, _, _, testpackageCabalFileContent, _, _) = testpackage
    revisedCabalFileContent =
      "x-revision: 1\ndescription: a description added by revision\n"
         ++ testpackageCabalFileContent
    (testpackageFlagsTarFilename, testpackageFlagsTarFileContent, _, _, _, _) = mkPackage "testpackageFlags" $ Just $ flagDefaultManual False False
    revisedCabalFileContentDefaultAutomaticFlag = mkTestPackageRevisionFlagDefaultManual True False 1
    revisedCabalFileContentToManualFlag = mkTestPackageRevisionFlagDefaultManual True True 2
    revisedCabalFileContentDefaultManualFlag = mkTestPackageRevisionFlagDefaultManual False True 3
    revisedCabalFileContentToAutomaticFlag = mkTestPackageRevisionFlagDefaultManual False False 4
    flagDefaultManual flagDefault manual = unlines [
                                                "flag isTest",
                                                "  default: " ++ show flagDefault,
                                                "  manual: " ++ show manual]

    mkTestPackageRevisionFlagDefaultManual :: Bool -> Bool -> Int -> String
    mkTestPackageRevisionFlagDefaultManual flagDefault manual revision =
      let (_, _, _, testpackageCabalFlagsFileContent, _, _) = mkPackage "testpackageFlags" $ Just $ flagDefaultManual flagDefault manual
      in  "x-revision: " ++ show revision ++ "\n" ++ testpackageCabalFlagsFileContent

-- | Whether 'runRevisionTests' has run yet
data Stage = BeforeRevisions | AfterRevisions
  deriving (Eq)

-- | Check everything, at any point after 'setupFeatureData'. Every failure is
-- reported, not just the first.
checkAll :: TestServer -> Stage -> IO ()
checkAll ts stage =
    defaultMain (testGroup "HighLevelTest" [packageTests ts stage, featureDataTests ts])
      `catch` \e -> case e of
        ExitSuccess -> return ()
        _           -> throwIO e

packageTests :: TestServer -> Stage -> TestTree
packageTests ts stage = testGroup "Package content"
    [ testCase "package list" $ do
        xs <- map packageName `liftM` getPackages ts
        xs @?= case stage of
          BeforeRevisions -> ["testpackage"]
          AfterRevisions  -> ["testpackage", "testpackageFlags"]
    , testCase "package index" $ do
        targz <- getUrl ts NoAuth "/packages/index.tar.gz"
        let tar = GZip.decompress $ LBS.pack targz
            entries = Tar.foldEntries (:) [] (error . show) $ Tar.read tar
        case stage of
          BeforeRevisions -> do
            map Tar.entryPath entries @?= [indexFilename]
            [ LBS.unpack bs | Tar.NormalFile bs _ <- map Tar.entryContent entries ] @?= [cabalFile]
          AfterRevisions ->
            assertBool "Index should contain testpackage"
              (indexFilename `elem` map Tar.entryPath entries)
    , testCase "package index etag" $
        validateETagHandling ts "/packages/index.tar.gz"
    , testCase "unversioned package HTML" $ checkHtml "/package/testpackage.html"
    , testCase "package HTML" $ checkHtml "/package/testpackage-1.0.0.0"
    , testCase "package JSON" $ do
        xs <- validate ts NoAuth "/package/testpackage-1.0.0.0.json"
        assertBool ("Bad package JSON: " ++ take 200 xs)
          ("\"synopsis\":\"test package testpackage\"" `isInfixOf` xs)
    , testCase "package versions JSON" $ do
        xs <- validate ts NoAuth "/package/testpackage.json"
        assertBool ("Bad package version info: " ++ take 200 xs)
          ("\"1.0.0.0\":\"normal\"" `isInfixOf` xs)
    , testCase "cabal file" $ do
        got <- getUrl ts NoAuth "/package/testpackage-1.0.0.0/testpackage.cabal"
        case stage of
          BeforeRevisions -> got @?= cabalFile
          AfterRevisions  ->
            assertBool ("Bad cabal file: " ++ take 200 got) ("x-revision: 1" `isInfixOf` got)
    , testCase "tar file" $ do
        got <- getUrl ts NoAuth "/package/testpackage/testpackage-1.0.0.0.tar.gz"
        assertBool "Bad tar file" (got == tarFileContent)
    , testCase "source file" $ do
        got <- getUserContentUrl ts NoAuth ("/package/testpackage/src" </> hsFilename)
        got @?= hsFileContent
    , testCase "source file etag" $
        validateETagHandlingUserContent ts ("/package/testpackage/src" </> hsFilename)
    , testCase "maintainers" $ do
        xs <- getGroup ts "/package/testpackage/maintainers/.json"
        map userName (groupMembers xs) @?= ["HackageTestUser1"]
    ]
  where
    (_, tarFileContent, indexFilename, cabalFile, hsFilename, hsFileContent) = testpackage
    checkHtml url = do
        xs <- validate ts NoAuth url
        assertBool ("Bad package info: " ++ take 200 xs)
          (">testpackage</a>: <small>test package testpackage</small></h1>" `isInfixOf` xs)

-- | Set up additional feature data during Phase 1.
-- This data should survive backup/restore and be verified by
-- 'featureDataTests'.
setupFeatureData :: TestServer -> IO ()
setupFeatureData ts = do
    do info "Setting user details for HackageTestUser1"
       putJSON ts (Auth "HackageTestUser1" "testpass1")
               "/user/HackageTestUser1/name-contact.json"
               """{"name":"Test User One","contactEmailAddress":"test1@example.com"}"""
    do info "Deprecating testpackage"
       putJSON ts (Auth "HackageTestUser1" "testpass1")
               "/package/testpackage/deprecated.json"
               """{"is-deprecated":true,"in-favour-of":[]}"""
    do info "Submitting a build report for testpackage"
       postText ts (Auth "HackageTestUser1" "testpass1")
               "/package/testpackage-1.0.0.0/reports/"
               buildReport
    do info "Creating a distro"
       put ts (Auth "admin" "admin") "/distro/TestDistro" []

buildReport :: String
buildReport = unlines
  [ "package: testpackage-1.0.0.0"
  , "time: 2020-01-01 00:00:00 UTC"
  , "os: Linux"
  , "arch: X86_64"
  , "compiler: ghc-9.12.3"
  , "client: cabal-install-3.16.0.0"
  , "install-outcome: InstallOk"
  , "docs-outcome: NotTried"
  , "tests-outcome: NotTried"
  ]

testpackage :: (FilePath, String, FilePath, String, FilePath, String)
testpackage = mkPackage "testpackage" Nothing


-- | Verify that the feature data set up by 'setupFeatureData' (and
-- implicitly by 'runPackageUploadTests') is there.
featureDataTests :: TestServer -> TestTree
featureDataTests ts = testGroup "Feature data"
    [ testCase "uploaders group" $ do
        xs <- getGroup ts "/packages/uploaders/.json"
        assertBool ("HackageTestUser1 missing from uploaders") ("HackageTestUser1" `elem` map userName (groupMembers xs))
    , testCase "mirrorers group" $ do
        xs <- getGroup ts "/packages/mirrorers/.json"
        map userName (groupMembers xs) @?= ["HackageTestUser1"]
    , testCase "user details" $ do
        nci <- getNameContactInfo ts (Auth "HackageTestUser1" "testpass1") "/user/HackageTestUser1/name-contact.json"
        realName nci @?= "Test User One"
        contactEmailAddress nci @?= "test1@example.com"
    , testCase "deprecated" $ do
        dep <- getDeprecatedInfo ts "testpackage"
        assertBool "testpackage should be deprecated" (isDeprecated dep)
    , testCase "tags" $ do
        tags <- getJSONStrings ts "/package/testpackage/tags.json"
        assertBool ("Missing tags: " ++ show tags) (all (`elem` tags) ["bsd3", "library", "mycategory"])
    , testCase "admin log" $ do
        logInfo <- getUrl ts (Auth "admin" "admin") "/admin/log.json"
        assertBool ("Bad admin log: " ++ take 200 logInfo) ("totalEntries" `isInfixOf` logInfo)
    , testCase "download counts" $ void $ getUrl ts NoAuth "/packages/top.json"
    , testCase "build reports" $ do
        reports <- getUrl ts NoAuth "/package/testpackage-1.0.0.0/reports/"
        assertBool ("Build report missing: " ++ take 200 reports) ("InstallOk" `isInfixOf` reports)
    , testCase "distro list" $ do
        distros <- getUrl ts NoAuth "/distros/"
        assertBool ("TestDistro missing: " ++ take 200 distros) ("TestDistro" `isInfixOf` distros)
    ]

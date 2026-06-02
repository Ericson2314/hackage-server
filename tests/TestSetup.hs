{-
  Shared test setup and verification for integration tests.

  Provides functions to create users, upload packages, set up feature data
  (tags, deprecation, build reports, distros, notifications, docs), and
  verify that everything persists correctly.
-}
{-# LANGUAGE MultilineStrings #-}

module TestSetup
  ( -- * Test packages
    featureTestPackage
  , candidatePackage
  , tarFilename
  , tarFileContent
  , candidateTarFilename
  , candidateTarFileContent
    -- * Test data
  , buildReport
  , docsTarball
    -- * Setup
  , setupBaseData
  , setupFeatures
  , setupFullData
  , withoutMail
  , requestSignup
  ) where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Exception (bracket_)
import Control.Monad
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Char (toUpper)
import Data.String ()
import Data.Time (getCurrentTime)
import System.Directory (findExecutable)
import System.Environment (setEnv, unsetEnv)
import System.Exit (die)
import System.FilePath

import Util
import HttpUtils ( isOk
                 , isNoContent
                 , isSeeOther
                 , Authorization(..)
                 )
import HackageClientUtils
import Package


-- | The test packages used by this test suite.
featureTestPackage :: (FilePath, String, FilePath, String, FilePath, String)
featureTestPackage = mkPackage "featurepkg" Nothing

-- | A second package, uploaded as a candidate (not published).
candidatePackage :: (FilePath, String, FilePath, String, FilePath, String)
candidatePackage = mkPackage "candidatepkg" Nothing

tarFilename, tarFileContent :: String
(tarFilename, tarFileContent, _, _, _, _) = featureTestPackage

candidateTarFilename, candidateTarFileContent :: String
(candidateTarFilename, candidateTarFileContent, _, _, _, _) = candidatePackage


-- | Create users, upload packages — needed before feature setup.
setupBaseData :: TestServer -> IO ()
setupBaseData ts = do
    createUserDirect ts (Auth "admin" "admin") "FeatureUser" "featurepass"
    post ts (Auth "admin" "admin") "/packages/uploaders/" [("user", "FeatureUser")]
    postFile ts isOk
             (Auth "FeatureUser" "featurepass")
             "/packages/" "package"
             (tarFilename, tarFileContent)
    post ts (Auth "admin" "admin") "/packages/mirrorers/" [("user", "FeatureUser")]
    post ts (Auth "admin" "admin") "/packages/trustees/" [("user", "FeatureUser")]
    do info "Uploading candidatepkg as candidate"
       postFile ts isSeeOther
                (Auth "FeatureUser" "featurepass")
                "/packages/candidates" "package"
                (candidateTarFilename, candidateTarFileContent)

setupFeatures :: TestServer -> IO ()
setupFeatures ts = do
    -- UserDetails
    do info "Setting user details"
       putJSON ts (Auth "FeatureUser" "featurepass")
               "/user/FeatureUser/name-contact.json"
               """{"name":"Feature Tester","contactEmailAddress":"feature@example.com"}"""

    -- PreferredVersions: deprecate package
    do info "Deprecating featurepkg"
       putJSON ts (Auth "FeatureUser" "featurepass")
               "/package/featurepkg/deprecated.json"
               """{"is-deprecated":true,"in-favour-of":[]}"""

    -- BuildReports
    do info "Submitting build report"
       postText ts (Auth "FeatureUser" "featurepass")
                "/package/featurepkg-1.0.0.0/reports/"
                buildReport

    -- Distro
    do info "Creating distro"
       put ts (Auth "admin" "admin") "/distro/FeatureDistro" []

    -- Tag alias: merge "mycategory" into "bsd3"
    -- Note: PUT endpoint has no auth check (pre-existing bug)
    do info "Creating tag alias"
       put ts NoAuth "/packages/tag/mycategory/alias" [("tags", "bsd3")]

    -- UserNotify: set notification preferences
    do info "Setting notification preferences"
       putJSON ts (Auth "FeatureUser" "featurepass")
               "/user/FeatureUser/notify.json"
               """{"notifyEnabled":true,"notifyRevisionRange":"NotifyAllVersions","notifyUpload":true,"notifyMaintainerGroup":true,"notifyDocBuilderReport":false,"notifyPendingTags":false,"notifyDependencyForMaintained":false,"notifyDependencyTriggerBounds":"Always"}"""

    -- Documentation: upload docs for the published package
    do info "Uploading documentation for featurepkg"
       putTarGz ts (Auth "FeatureUser" "featurepass")
              "/package/featurepkg-1.0.0.0/docs.tar"
              (LBS.unpack docsTarball)

    -- Votes: vote for featurepkg
    do info "Voting for featurepkg"
       post ts (Auth "FeatureUser" "featurepass")
            "/package/featurepkg/votes" [("score", "3")]

    -- Distro: add a package to FeatureDistro and a maintainer
    do info "Adding distro maintainer"
       put ts (Auth "admin" "admin")
           "/distro/FeatureDistro/maintainers/user/admin" []
    do info "Adding package to distro"
       put ts (Auth "admin" "admin")
           "/distro/FeatureDistro/package/featurepkg"
           [("version", "1.0.0.0"), ("uri", "https://example.com/featurepkg")]

    -- Tag reviews: propose adding a tag (goes to review queue)
    -- Must use a non-trustee/non-maintainer user so it goes to review, not applied directly
    do info "Creating tag reviewer user"
       createUserDirect ts (Auth "admin" "admin") "TagReviewer" "tagpass"
    do info "Proposing tag review"
       put ts (Auth "TagReviewer" "tagpass")
           "/package/featurepkg/tags.html"
           [("addns", "newtag"), ("delns", "")]

    -- Analytics pixels: add a tracking pixel via JSON API
    do info "Adding analytics pixel"
       post ts (Auth "FeatureUser" "featurepass")
            "/package/featurepkg/analytics-pixels.json"
            [("analytics-pixel", "https://example.com/pixel.gif")]


-- | Put something in every table of @datafiles/schema.sql@ that 'setupBaseData'
-- and 'setupFeatures' leave empty, and cover the values that are easy to get
-- wrong in an export: other than ASCII text, quotes, absent values, reused
-- user names. @CsvToPostgresTest@ checks that no table is left out.
--
-- Nothing listens to the mail this makes the server send, so run the server
-- with 'withoutMail'.
setupFullData :: TestServer -> IO ()
setupFullData ts = do
    let admin = Auth "admin" "admin"
        user = Auth "FeatureUser" "featurepass"
        fullPkg = "/package/fullpkg-1.0.0.0"
        candidate = "/package/candidatepkg-1.0.0.0/candidate"

    -- Users
    do info "Creating an auth token"
       post ts user "/user/FeatureUser/manage"
            [("action", "new-auth-token"), ("description", "for \"CI\", mostly")]
    do info "Deleting a user and reusing the name"
       createUserDirect ts admin "ReusedName" "firstpass"
       delete ts isNoContent admin "/user/ReusedName"
       createUserDirect ts admin "ReusedName" "secondpass"
    do info "Disabling a user"
       createUserDirect ts admin "DisabledUser" "disabledpass"
       putJSON ts admin "/user/DisabledUser/enabled.json" """{"enabled":false}"""
    do info "Setting user details that are not ASCII"
       createUserDirect ts admin "UnicodeUser" "unicodepass"
       putJSON ts admin "/user/UnicodeUser/name-contact.json"
               """{"name":"Zo\\u00eb \\u6771\\u4eac \\"Q\\", \\ud83d\\ude00","contactEmailAddress":"unicode@example.com"}"""
       putJSON ts admin "/user/UnicodeUser/admin-info.json"
               """{"accountKind":{"AccountKindRealUser":[]},"notes":"two\\nlines, \\u00fc"}"""

    -- Signups and password resets
    do info "Requesting a new account"
       requestSignup ts "WaitingUser" "Waiting \"W\" User" "waiting@example.com"
    do info "Requesting a password reset"
       post ts NoAuth "/users/password-reset"
            [("username", "UnicodeUser"), ("email", "unicode@example.com")]

    -- Endorsements: one user with some, and one with enough
    do info "Endorsing users"
       createUserDirect ts admin "SecondUploader" "secondpass"
       post ts admin "/packages/uploaders/" [("user", "SecondUploader"), ("reason", "said \"please\"")]
       createUserDirect ts admin "EndorsedOnce" "oncepass"
       createUserDirect ts admin "EndorsedTwice" "twicepass"
       post ts user "/user/EndorsedOnce/endorse" []
       post ts user "/user/EndorsedTwice/endorse" []
       post ts (Auth "SecondUploader" "secondpass") "/user/EndorsedTwice/endorse" []

    -- Packages
    do info "Uploading fullpkg and revising it"
       let (tarName, tarContent, _, cabalContent, _, _) = mkPackage "fullpkg" Nothing
       postFile ts isOk user "/packages/" "package" (tarName, tarContent)
       post ts user (fullPkg </> "fullpkg.cabal/edit")
            [ ("cabalfile", "x-revision: 1\ndescription: a description added by revision\n" ++ cabalContent)
            , ("publish", "Publish new revision") ]
    do info "Deprecating the version of fullpkg, and fullpkg in favour of featurepkg"
       put ts user "/package/fullpkg/preferred.html" [("preferred", ""), ("deprecated", "1.0.0.0")]
       putJSON ts user "/package/fullpkg/deprecated.json"
               """{"is-deprecated":true,"in-favour-of":["featurepkg"]}"""
    do info "Downloading fullpkg"
       void $ getUrl ts NoAuth (fullPkg </> "fullpkg-1.0.0.0.tar.gz")

    -- Build reports with all their optional parts
    do info "Submitting build reports with logs, flags and dependencies"
       putJSON ts user (fullPkg </> "reports/") $
         """{"report":""" ++ show (fullReport "InstallOk") ++ ""","log":"the log","test":"the test log","testReport":"the test report","coverage":" 86% expressions used (270/312)\\n","buildFail":false}"""
       postText ts user (fullPkg </> "reports/") (fullReport "DependencyFailed base-4.21")

    -- Candidates have their own documentation and build reports
    do info "Uploading documentation and a build report for the candidate"
       putTarGz ts user (candidate </> "docs")
                (LBS.unpack (docsTarballFor "candidatepkg-1.0.0.0"))
       postText ts user (candidate </> "reports/") $
         unlines ("package: candidatepkg-1.0.0.0" : drop 1 (lines buildReport))

-- | A build report for fullpkg with the given install outcome
fullReport :: String -> String
fullReport outcome = unlines
  [ "package: fullpkg-1.0.0.0"
  , "time: 2020-01-02 03:04:05 UTC"
  , "doc-builder: True"
  , "os: Linux"
  , "arch: X86_64"
  , "compiler: ghc-9.12.3"
  , "client: cabal-install-3.16.0.0"
  , "flags: some-flag -other"
  , "dependencies: base-4.21.0.0"
  , "              text-2.1.2"
  , "install-outcome: " ++ outcome
  , "docs-outcome: Ok"
  , "tests-outcome: Failed"
  ]

-- | Run the action with a server that throws its mail away
withoutMail :: IO a -> IO a
withoutMail action = do
    sink <- findExecutable "true" >>= maybe (die "No executable `true`") return
    bracket_ (setEnv "SENDMAIL_PATH" sink) (unsetEnv "SENDMAIL_PATH") action

-- | Ask for a new account. The server only checks that the captcha's answer
-- matches the hash, so we can pick both.
requestSignup :: TestServer -> String -> String -> String -> IO ()
requestSignup ts username realname email = do
    timestamp <- getCurrentTime
    let captcha = "testcaptcha"
        hash = BS8.unpack $ Base64.encode $ SHA256.hash $ BS8.pack $
                 show timestamp ++ map toUpper captcha
    post ts NoAuth "/users/register-request"
      [ ("username",  username)
      , ("realname",  realname)
      , ("email",     email)
      , ("captcha",   captcha)
      , ("timestamp", show timestamp)
      , ("hash",      hash)
      ]

buildReport :: String
buildReport = unlines
  [ "package: featurepkg-1.0.0.0"
  , "time: 2020-01-01 00:00:00 UTC"
  , "os: Linux"
  , "arch: X86_64"
  , "compiler: ghc-9.12.3"
  , "client: cabal-install-3.16.0.0"
  , "install-outcome: InstallOk"
  , "docs-outcome: NotTried"
  , "tests-outcome: NotTried"
  ]

-- | A minimal gzipped doc tarball for featurepkg-1.0.0.0.
-- Contains a single HTML file under the expected directory prefix.
docsTarball :: LBS.ByteString
docsTarball = docsTarballFor "featurepkg-1.0.0.0"

-- | The same for another package
docsTarballFor :: String -> LBS.ByteString
docsTarballFor pkgid = GZip.compress . Tar.write $
    [ Tar.directoryEntry dirPath
    , Tar.fileEntry filePath
                    (LBS.pack "<html><body>" <> LBS.pack pkgid <> LBS.pack " docs</body></html>")
    ]
  where
    docsDir  = pkgid ++ "-docs"
    dirPath  = either error id $ Tar.toTarPath True  docsDir
    filePath = either error id $ Tar.toTarPath False (docsDir </> "index.html")

{-
  Integration test for user management: CRUD operations, authentication,
  password changes, and server restart persistence.

  Runs its own server instance on a random port, independent of other
  integration tests, so all can run in parallel.
-}

module Main (main) where

import Control.Exception (catch, throwIO)
import Control.Monad
import Data.List (isInfixOf)
import Data.String ()
import System.Directory (createDirectoryIfMissing, getCurrentDirectory)
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.IO.Temp (withSystemTempDirectory)

import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, (@?=))

import Util
import HttpUtils ( isNoContent
                 , isForbidden
                 , Authorization(..)
                 )
import HackageClientUtils


main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  info "UserTest: Initialising"
  ts <- initTestServer
  info $ "Using port " ++ show (testServerPort ts)
  case ts of
    ExternalServer _ _ -> externalTest ts
    LocalServer _ _    -> localTest ts

externalTest :: TestServer -> IO ()
externalTest ts = do
    waitForServer ts
    runUserCreateTests ts
    runPasswordChangeTests ts
    runUserDeleteTests ts
    runTests
      [ runUserAuthTests ts
      , verifyUsers ts
      ]
    info "UserTest: PASSED"

localTest :: TestServer -> IO ()
localTest ts = do
  root <- getCurrentDirectory
  withSystemTempDirectory "hackage-user-test" $ \workDir ->
    withTempPostgres $ \cluster ->
      withFreshDb cluster "hackage_user_test" $ \connStr -> do
        info $ "Using test directory " ++ workDir
        createDirectoryIfMissing True (workDir </> "tmp")

        -- Init and start server
        runServerChecked root ["init", "--state-dir", workDir </> "state"
                              , "--db-conn-str", connStr]
        withServerRunning ts workDir connStr $ do
          runUserCreateTests ts
          runPasswordChangeTests ts
          runUserDeleteTests ts

        -- Verify users survive server restart
        info "Verifying users after server restart"
        withServerRunning ts workDir connStr $
          runTests
            [ runUserAuthTests ts
            , verifyUsers ts
            ]


-- | Run the tests, and only stop here if some failed
runTests :: [TestTree] -> IO ()
runTests tests = defaultMain (testGroup "UserTest" tests) `catch` \e -> case e of
    ExitSuccess -> return ()
    _           -> throwIO e


-- | Create test users and verify they appear in the user list.
runUserCreateTests :: TestServer -> IO ()
runUserCreateTests ts = do
    do info "Getting initial user list"
       xs <- fmap (map userName) $ getUsers ts
       unless (xs == ["admin"]) $
           fail ("Bad initial user list: " ++ show xs)

    do info "Getting initial admin list"
       xs <- getAdmins ts
       unless (map userName (groupMembers xs) == ["admin"]) $
           fail ("Bad initial admin list: " ++ show xs)

    do createUserDirect ts (Auth "admin" "admin") "UserTestAlice" "alicepass"
       createUserDirect ts (Auth "admin" "admin") "UserTestBob" "bobpass"
       createUserDirect ts (Auth "admin" "admin") "UserTestCarol" "carolpass"

    do info "Checking new users are in user list"
       xs <- fmap (map userName) $ getUsers ts
       unless (xs == ["admin", "UserTestAlice", "UserTestBob", "UserTestCarol"]) $
           fail ("Bad user list after creation: " ++ show xs)

    do info "Checking new users are not in admin list"
       xs <- getAdmins ts
       unless (map userName (groupMembers xs) == ["admin"]) $
           fail ("Non-admin users appeared in admin list: " ++ show xs)

    do info "Getting user info for UserTestAlice"
       xs <- validate ts NoAuth "/user/UserTestAlice"
       unless ("UserTestAlice" `isInfixOf` xs) $
           fail ("Bad user info: " ++ show xs)


-- | Test authentication: correct credentials, wrong password, wrong username.
runUserAuthTests :: TestServer -> TestTree
runUserAuthTests ts = testGroup "Authentication"
    [ testCase "correct password" $
        void $ validate ts (Auth "UserTestAlice" "alicepass") "/user/UserTestAlice/password"

    , testCase "admin access" $
        void $ validate ts (Auth "admin" "admin") "/user/UserTestAlice/password"

    , testCase "cross-user forbidden" $
        checkIsForbidden ts (Auth "UserTestBob" "newbobpass") "/user/UserTestAlice/password"

    , testCase "bad password unauthorized" $
        checkIsUnauthorized ts (Auth "UserTestAlice" "wrongpass") "/user/UserTestAlice/password"

    , testCase "bad username unauthorized" $
        checkIsUnauthorized ts (Auth "nosuchuser" "alicepass") "/user/UserTestAlice/password"
    ]


-- | Test password changes and verify the new password works.
runPasswordChangeTests :: TestServer -> IO ()
runPasswordChangeTests ts = do
    do info "Changing password for UserTestBob"
       post ts (Auth "UserTestBob" "bobpass") "/user/UserTestBob/password" [
           ("password",        "newbobpass")
         , ("repeat-password", "newbobpass")
         , ("_method",         "PUT")
         ]

    do info "Checking new password works"
       void $ validate ts (Auth "UserTestBob" "newbobpass") "/user/UserTestBob/password"

    do info "Checking old password no longer works"
       checkIsUnauthorized ts (Auth "UserTestBob" "bobpass") "/user/UserTestBob/password"


-- | Test user deletion: non-admin cannot delete, admin can.
runUserDeleteTests :: TestServer -> IO ()
runUserDeleteTests ts = do
    do info "UserTestCarol trying to delete herself (should be forbidden)"
       delete ts isForbidden (Auth "UserTestCarol" "carolpass") "/user/UserTestCarol"
       xs <- fmap (map userName) $ getUsers ts
       unless ("UserTestCarol" `elem` xs) $
           fail ("UserTestCarol should still exist: " ++ show xs)

    do info "Admin deleting UserTestCarol"
       delete ts isNoContent (Auth "admin" "admin") "/user/UserTestCarol"
       xs <- fmap (map userName) $ getUsers ts
       when ("UserTestCarol" `elem` xs) $
           fail ("UserTestCarol should be deleted: " ++ show xs)


-- | Verify the expected user state after all mutations.
-- Called after restart and after backup/restore to confirm persistence.
verifyUsers :: TestServer -> TestTree
verifyUsers ts = testGroup "User verification"
    [ testCase "user list" $ do
        xs <- fmap (map userName) $ getUsers ts
        xs @?= ["admin", "UserTestAlice", "UserTestBob"]

    , testCase "admin list" $ do
        xs <- getAdmins ts
        map userName (groupMembers xs) @?= ["admin"]

    , testCase "UserTestAlice info" $ do
        xs <- validate ts NoAuth "/user/UserTestAlice"
        assertBool ("Bad user info for UserTestAlice: " ++ take 200 xs)
          ("UserTestAlice" `isInfixOf` xs)

    , testCase "UserTestBob changed password" $
        void $ validate ts (Auth "UserTestBob" "newbobpass") "/user/UserTestBob/password"
    ]

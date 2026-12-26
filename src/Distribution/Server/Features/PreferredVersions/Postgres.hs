{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.PreferredVersions.Postgres
  ( postgresStore
  ) where

import Distribution.Server.Features.PreferredVersions.Types
import qualified Distribution.Server.Features.PreferredVersions.Store as Store
import Distribution.Server.Framework

import Distribution.Package (PackageName)
import Distribution.Text (display, simpleParse)
import Distribution.Version (Version, VersionRange)

import Data.List (sort)
import qualified Data.Map as Map
import qualified Database.PostgreSQL.Simple as PG
import qualified Database.PostgreSQL.Simple.Types as PG

postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.getPreferredInfo = \name -> liftIO $
            Map.findWithDefault emptyPreferredInfo name <$>
              dbSelectPreferredInfos pool "pkg_name = ?" (PG.Only (display name))
        , Store.getDeprecatedFor = \name -> liftIO $
            Map.lookup name <$> dbSelectDeprecated pool "pkg_name = ?" (PG.Only (display name))
        , Store.getAllPreferredInfo = liftIO $
            dbSelectPreferredInfos pool "TRUE" ()
        , Store.lookupPreferredInfos = \names -> liftIO $
            dbSelectPreferredInfos pool "pkg_name = ANY (?::TEXT[])" (PG.Only (PG.PGArray (map display names)))
        , Store.getAllDeprecated = liftIO $ dbSelectDeprecated pool "TRUE" ()
        , Store.isMigratedEphemeralPrefs = liftIO $ dbIsMigratedEphemeralPrefs pool
        , Store.setDeprecatedFor = \name deprs -> liftIO $ dbSetDeprecatedFor pool name deprs
        , Store.setPreferredInfo = \name ranges versions -> liftIO $
            dbSetPreferredInfo pool name ranges versions
        , Store.setMigratedEphemeralPrefs = liftIO $ dbSetMigratedEphemeralPrefs pool
        }
    }

-- | Whether 'dbSetMigratedEphemeralPrefs' has been done
dbIsMigratedEphemeralPrefs :: PgConnection -> IO Bool
dbIsMigratedEphemeralPrefs pool = runPgStatement pool $
  any PG.fromOnly <$> pgQuery "SELECT migrated_ephemeral_prefs FROM preferred_versions_meta" ()

dbSetMigratedEphemeralPrefs :: PgConnection -> IO ()
dbSetMigratedEphemeralPrefs pool = runPgTx pool $ do
  void $ pgExecute "DELETE FROM preferred_versions_meta" ()
  void $ pgExecute "INSERT INTO preferred_versions_meta (migrated_ephemeral_prefs) VALUES (TRUE)" ()

-- | Preferred info of the packages that have any, among those that satisfy a
-- condition on @pkg_name@
dbSelectPreferredInfos :: PG.ToRow q => PgConnection -> PG.Query -> q
                       -> IO (Map.Map PackageName PreferredInfo)
dbSelectPreferredInfos pool condition params = do
  rows <- runPgStatement pool $
    pgQuery ("SELECT pkg_name, version FROM deprecated_versions WHERE " <> condition) params
  return $ Map.map (\versions -> emptyPreferredInfo { deprecatedVersions = sort versions }) $
    Map.fromListWith (++)
      [ (pkgname, [version])
      | (nameText, versionText) <- rows
      , Just pkgname <- [simpleParse nameText]
      , Just version <- [simpleParse versionText] ]

-- | Deprecated packages and their replacements, among those that satisfy a
-- condition on @pkg_name@
dbSelectDeprecated :: PG.ToRow q => PgConnection -> PG.Query -> q
                   -> IO (Map.Map PackageName [PackageName])
dbSelectDeprecated pool condition params = do
  rows <- runPgStatement pool $
    pgQuery ("SELECT pkg_name, replacement\
             \ FROM package_deprecations LEFT JOIN deprecated_packages USING (pkg_name) WHERE " <> condition) params
  return $ Map.map sort $ Map.fromListWith (++)
    [ (pkgname, [ replacement | Just text <- [mreplacement], Just replacement <- [simpleParse text] ])
    | (nameText, mreplacement) <- rows
    , Just pkgname <- [simpleParse nameText] ]

-- | Set preferred info for a package, returns the new info
dbSetPreferredInfo :: PgConnection -> PackageName -> [VersionRange] -> [Version] -> IO PreferredInfo
dbSetPreferredInfo pool pkgname ranges versions = do
  runPgTx pool $ do
    registerPackageNames [pkgname]
    void $ pgExecute "DELETE FROM deprecated_versions WHERE pkg_name = ?" (PG.Only (display pkgname))
    pgExecuteMany "INSERT INTO deprecated_versions (pkg_name, version) VALUES (?, ?) ON CONFLICT DO NOTHING"
      [ (display pkgname, display version) | version <- versions ]
  return (PreferredInfo ranges versions)

-- | Set deprecated-for info for a package
dbSetDeprecatedFor :: PgConnection -> PackageName -> Maybe [PackageName] -> IO ()
dbSetDeprecatedFor pool pkgname mreplacements = runPgTx pool $ do
  void $ pgExecute "DELETE FROM package_deprecations WHERE pkg_name = ?" (PG.Only (display pkgname))
  void $ pgExecute "DELETE FROM deprecated_packages WHERE pkg_name = ?" (PG.Only (display pkgname))
  forM_ mreplacements $ \replacements -> do
    registerPackageNames [pkgname]
    void $ pgExecute "INSERT INTO package_deprecations (pkg_name) VALUES (?)" (PG.Only (display pkgname))
    pgExecuteMany "INSERT INTO deprecated_packages (pkg_name, replacement) VALUES (?, ?) ON CONFLICT DO NOTHING"
      [ (display pkgname, display replacement) | replacement <- replacements ]

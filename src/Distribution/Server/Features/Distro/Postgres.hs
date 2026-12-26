{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Distro.Postgres
  ( postgresStore
  ) where

import qualified Distribution.Server.Features.Distro.Store as Store
import Distribution.Server.Features.Distro.Types
import Distribution.Server.Features.Distro.Distributions (DistroPackageInfo(..))
import qualified Distribution.Server.Users.Group as Group
import Distribution.Server.Users.Types (UserId(..))
import Distribution.Server.Framework

import Distribution.Package (PackageName)
import Distribution.Text (display, simpleParse)

import Data.Int (Int32)
import Data.List (sortOn)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Database.PostgreSQL.Simple (Only(..))
import qualified Database.PostgreSQL.Simple as PG

postgresStore :: PgConnection -> IO Store.Backend
postgresStore pool =
  pure Store.Backend {
      Store.backendStore = Store.Store {
          Store.queryDistroMaintainers = \name -> statement $ do
            rows <- pgQuery "SELECT user_id FROM distro_maintainers WHERE distro_name = ?" (Only (distroText name))
            pure $ Group.fromList [ UserId (fromIntegral uid) | Only uid <- rows :: [Only Int32] ]
        , Store.addDistroMaintainer = \name uid -> statement $ void $ pgExecute
            "INSERT INTO distro_maintainers (distro_name, user_id) VALUES (?, ?) ON CONFLICT DO NOTHING"
            (distroText name, userIdToInt uid)
        , Store.removeDistroMaintainer = \name uid -> statement $ void $ pgExecute
            "DELETE FROM distro_maintainers WHERE distro_name = ? AND user_id = ?"
            (distroText name, userIdToInt uid)
        , Store.enumerateDistros = statement $
            sortOn distroText . map (toDistroName . fromOnly) <$> pgQuery "SELECT name FROM distros" ()
        , Store.queryPackageStatus = \pkgname -> statement $ do
            rows <- selectDistroPackages "pkg_name = ?" (Only (nameText pkgname))
            pure $ Map.toList $ Map.fromList [ (distro, info) | (distro, _, info) <- rows ]
        , Store.queryDistroStatus = \name -> statement $ do
            rows <- selectDistroPackages "distro_name = ?" (Only (distroText name))
            pure $ Map.toList $ Map.fromList [ (pkgname, info) | (_, pkgname, info) <- rows ]
        , Store.isDistribution = \name -> statement $
            any fromOnly <$> pgQuery "SELECT EXISTS (SELECT FROM distros WHERE name = ?)" (Only (distroText name))
        , Store.queryDistroPackageStatus = \name pkgname -> statement $ do
            rows <- selectDistroPackages "distro_name = ? AND pkg_name = ?" (distroText name, nameText pkgname)
            pure $ listToMaybe [ info | (_, _, info) <- rows ]
        , Store.removeDistro = \name -> transaction $
            forM_ [ "DELETE FROM distro_packages WHERE distro_name = ?"
                  , "DELETE FROM distro_maintainers WHERE distro_name = ?"
                  , "DELETE FROM distros WHERE name = ?" ] $ \delete ->
              pgExecute delete (Only (distroText name))
        , Store.dropDistroPackage = \name pkgname -> statement $ void $ pgExecute
            "DELETE FROM distro_packages WHERE distro_name = ? AND pkg_name = ?"
            (distroText name, nameText pkgname)
        , Store.addDistroPackage = \name pkgname info -> transaction $
            putDistroPackages name [(pkgname, info)]
        , Store.addDistro = \name -> statement $ (> 0) <$>
            pgExecute "INSERT INTO distros (name) VALUES (?) ON CONFLICT DO NOTHING" (Only (distroText name))
        , Store.putDistroPackageList = \name pkgs -> transaction $ do
            void $ pgExecute "DELETE FROM distro_packages WHERE distro_name = ?" (Only (distroText name))
            -- the first one counts if a package is listed twice
            putDistroPackages name (Map.toList (Map.fromListWith (\_later earlier -> earlier) pkgs))
        }
    }
  where
    statement, transaction :: MonadIO m => PgTx a -> m a
    statement = liftIO . runPgStatement pool
    transaction = liftIO . runPgTx pool

distroText :: DistroName -> Text
distroText = T.pack . display

toDistroName :: Text -> DistroName
toDistroName = DistroName . T.unpack

nameText :: PackageName -> Text
nameText = T.pack . display

userIdToInt :: UserId -> Int32
userIdToInt (UserId uid) = fromIntegral uid

-- | The packages in distributions that satisfy a condition on @distro_name@
-- and @pkg_name@.
selectDistroPackages :: PG.ToRow q => PG.Query -> q -> PgTx [(DistroName, PackageName, DistroPackageInfo)]
selectDistroPackages condition params = do
  rows <- pgQuery
    ("SELECT distro_name, pkg_name, version, url FROM distro_packages WHERE " <> condition) params
  return
    [ (toDistroName distro, pkgname, DistroPackageInfo version (T.unpack url))
    | (distro, name, versionText, url) <- rows
    , Just pkgname <- [simpleParse (T.unpack name)]
    , Just version <- [simpleParse (T.unpack versionText)] ]

-- | Set the version and URL of different packages in a distribution.
putDistroPackages :: DistroName -> [(PackageName, DistroPackageInfo)] -> PgTx ()
putDistroPackages distro pkgs = do
  registerPackageNames (map fst pkgs)
  pgExecuteMany
    "INSERT INTO distro_packages (distro_name, pkg_name, version, url) VALUES (?, ?, ?, ?)\
    \ ON CONFLICT (distro_name, pkg_name) DO UPDATE SET version = excluded.version, url = excluded.url"
    [ (distroText distro, nameText pkgname, T.pack (display (distroVersion info)), T.pack (distroUrl info))
    | (pkgname, info) <- pkgs ]

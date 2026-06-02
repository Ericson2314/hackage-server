{-# LANGUAGE NamedFieldPuns, OverloadedStrings #-}

module Distribution.Server.Features.HaskellPlatform.Acid
  ( acidStore
  ) where

import Distribution.Server.Framework
import Distribution.Server.Framework.BackupRestore

import qualified Distribution.Server.Features.HaskellPlatform.State as Acid
import Distribution.Server.Features.HaskellPlatform.Store

import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map
import qualified Data.Set as Set

acidStore :: FilePath -> IO Backend
acidStore stateDir = do
  platformState <- platformStateComponent stateDir
  pure Backend
    { backendStore = Store
        { platformVersions = \pkgname -> fmap Set.toList $ queryState platformState $ Acid.GetPlatformPackage pkgname
        , platformPackageLatest = fmap (Map.toList . Map.map Set.findMax . Acid.blessedPackages) $ queryState platformState Acid.GetPlatformPackages
        , setPlatform = \pkgname versions -> updateState platformState $ Acid.SetPlatformPackage pkgname (Set.fromList versions)
        , removePlatform = \pkgname -> updateState platformState $ Acid.SetPlatformPackage pkgname Set.empty
        }
    , backendState = [abstractAcidStateComponent platformState]
    }

platformStateComponent :: FilePath -> IO (StateComponent AcidState Acid.PlatformPackages)
platformStateComponent stateDir = do
  st <- openLocalStateFrom (stateDir </> "db" </> "Acid.PlatformPackages") Acid.initialPlatformPackages
  return StateComponent {
      stateDesc    = "Platform packages"
    , stateHandle  = st
    , getState     = query st Acid.GetPlatformPackages
    , putState     = update st . Acid.ReplacePlatformPackages
    , resetState   = platformStateComponent
    , backupState  = \_ (Acid.PlatformPackages pkgs) ->
        [ tableToBackup platformPackagesTable
            [ [BS8.pack (display pkgname), BS8.pack (display version)]
            | (pkgname, versions) <- Map.toList pkgs
            , version <- Set.toList versions ]
        ]
    , restoreState = Acid.PlatformPackages <$> restoreTables Map.empty [(platformPackagesTable, addRow)]
    }
  where
    platformPackagesTable = Table "platform_packages" ["pkg_name", "version"]

    addRow [nameStr, versionStr] pkgs = do
      pkgname <- parseText "package name" nameStr
      version <- parseText "version" versionStr
      return (Map.insertWith Set.union pkgname (Set.singleton version) pkgs)
    addRow row _ = badRow platformPackagesTable row

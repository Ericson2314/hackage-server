{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Distro.Backup (
    dumpBackup,
    restoreBackup
  ) where

import qualified Distribution.Server.Features.Distro.Distributions as Distros
import Distribution.Server.Features.Distro.Distributions (DistroName, DistroPackageInfo(..))
import Distribution.Server.Features.Distro.State
import qualified Distribution.Server.Users.UserIdSet as UserIdSet
import Distribution.Server.Framework.BackupRestore

import Distribution.Text

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map

distrosTable, distroMaintainersTable, distroPackagesTable :: Table
distrosTable           = Table "distros" ["name"]
distroMaintainersTable = Table "distro_maintainers" ["distro_name", "user_id"]
distroPackagesTable    = Table "distro_packages" ["distro_name", "pkg_name", "version", "url"]

dumpBackup :: Distros -> [BackupEntry]
dumpBackup (Distros distros versions) =
    -- in this order: the restore needs to know the distros first
    [ tableToBackup distrosTable
        [ [nameField distro] | distro <- Distros.enumerate distros ]
    , tableToBackup distroMaintainersTable
        [ [nameField distro, BS8.pack (display uid)]
        | (distro, uids) <- Map.toList (Distros.nameMap distros)
        , uid <- UserIdSet.toList uids ]
    , tableToBackup distroPackagesTable
        [ [nameField distro, BS8.pack (display pkgname), BS8.pack (display version), stringField url]
        | distro <- Distros.enumerate distros
        , (pkgname, DistroPackageInfo version url) <- Distros.distroStatus distro versions ]
    ]
  where
    nameField :: DistroName -> BS8.ByteString
    nameField = stringField . display

restoreBackup :: RestoreBackup Distros
restoreBackup = restoreTables (Distros Distros.emptyDistributions Distros.emptyDistroVersions)
    [ (distrosTable, addDistro)
    , (distroMaintainersTable, addMaintainer)
    , (distroPackagesTable, addPackage)
    ]
  where
    addDistro [nameStr] (Distros distros versions) = do
      distro <- parseText "distribution name" nameStr
      case Distros.addDistro distro distros of
        Just distros' -> return (Distros distros' versions)
        Nothing       -> fail $ "Could not add distro: " ++ display distro
    addDistro row _ = badRow distrosTable row

    addMaintainer [nameStr, idStr] (Distros distros versions) = do
      distro <- parseText "distribution name" nameStr
      uid    <- parseText "user id" idStr
      return (Distros (Distros.modifyDistroMaintainers distro (UserIdSet.insert uid) distros) versions)
    addMaintainer row _ = badRow distroMaintainersTable row

    addPackage [nameStr, packageStr, versionStr, url] (Distros distros versions) = do
      distro  <- parseText "distribution name" nameStr
      package <- parseText "package name" packageStr
      version <- parseText "version" versionStr
      return (Distros distros (Distros.addPackage distro package (DistroPackageInfo version (fieldString url)) versions))
    addPackage row _ = badRow distroPackagesTable row

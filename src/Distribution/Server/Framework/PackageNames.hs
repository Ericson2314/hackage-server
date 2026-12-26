{-# LANGUAGE OverloadedStrings #-}
-- | The @packages@ and @package_versions@ tables, which every table that
-- mentions a package has a foreign key to.
--
-- They hold the names and versions the server knows of, not the ones that
-- have been uploaded: a package can have maintainers, candidates or a distro
-- version without any upload. So whatever writes a row that mentions a
-- package registers it first, in the same transaction, and nothing is ever
-- unregistered.
module Distribution.Server.Framework.PackageNames
  ( registerPackageNames
  , registerPackageIds
  ) where

import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Database.PostgreSQL.Simple as PG

import Distribution.Package (PackageId, PackageName, packageName, packageVersion)
import Distribution.Text (display)

import Distribution.Server.Framework.PgTx (PgTx, pgExecuteMany)

-- | Make sure these package names can be referred to.
registerPackageNames :: [PackageName] -> PgTx ()
registerPackageNames names =
  pgExecuteMany
    "INSERT INTO packages (pkg_name) VALUES (?) ON CONFLICT DO NOTHING"
    [ PG.Only (T.pack (display name)) | name <- nubOrd names ]

-- | Make sure these package versions, and their names, can be referred to.
registerPackageIds :: [PackageId] -> PgTx ()
registerPackageIds pkgids = do
  registerPackageNames (map packageName pkgids)
  pgExecuteMany
    "INSERT INTO package_versions (pkg_name, pkg_version) VALUES (?, ?) ON CONFLICT DO NOTHING"
    [ (T.pack (display (packageName pkgid)), T.pack (display (packageVersion pkgid)))
    | pkgid <- nubOrd pkgids ]

nubOrd :: Ord a => [a] -> [a]
nubOrd = Set.toList . Set.fromList

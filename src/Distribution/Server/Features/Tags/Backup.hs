{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Tags.Backup (
    tagsBackup,
    aliasBackup,
    tagsToExport,
    aliasToExport
  ) where

import Distribution.Server.Features.Tags.State
import Distribution.Server.Features.Tags.Types
import Distribution.Server.Framework.BackupRestore

import Distribution.Package
import Distribution.Text (display)
import qualified Data.ByteString.Char8 as BS8

import qualified Data.Map as Map
import qualified Data.Set as Set

tagsTable, tagReviewsTable, tagAliasesTable :: Table
tagsTable       = Table "tags" ["pkg_name", "tag"]
tagReviewsTable = Table "tag_reviews" ["pkg_name", "tag", "is_addition"]
tagAliasesTable = Table "tag_aliases" ["canonical_tag", "alias_tag"]

tagsBackup :: RestoreBackup PackageTags
tagsBackup = restoreTables emptyPackageTags
    [ (tagsTable, addTagRow)
    , (tagReviewsTable, addReviewRow)
    ]
  where
    addTagRow :: Record -> PackageTags -> Restore PackageTags
    addTagRow [packageField, tagField] tagsState = do
      pkgname <- parseText "package name" packageField
      tag <- parseText "tag" tagField
      let existing = Map.findWithDefault Set.empty pkgname (packageTags tagsState)
      return (setTags pkgname (Set.insert tag existing) tagsState)
    addTagRow row _ = badRow tagsTable row

    addReviewRow :: Record -> PackageTags -> Restore PackageTags
    addReviewRow [packageField, tagField, isAddField] tagsState = do
      pkgname <- parseText "package name" packageField
      tag <- parseText "tag" tagField
      isAdd <- parseRead "is_addition" isAddField
      let (adds, dels) = Map.findWithDefault (Set.empty, Set.empty) pkgname (reviewTags tagsState)
          review | isAdd     = (Set.insert tag adds, dels)
                 | otherwise = (adds, Set.insert tag dels)
      return tagsState { reviewTags = Map.insert pkgname review (reviewTags tagsState) }
    addReviewRow row _ = badRow tagReviewsTable row

aliasBackup :: RestoreBackup TagAlias
aliasBackup = restoreTables emptyTagAlias [(tagAliasesTable, addRow)]
  where
    addRow [canonical, alias] tagsAlias = do
      tag      <- parseText "tag" canonical
      aliasTag <- parseText "tag" alias
      return (setAliases tag (Set.singleton aliasTag) tagsAlias)
    addRow row _ = badRow tagAliasesTable row

------------------------------------------------------------------------------

tagsToExport :: PackageTags -> [BackupEntry]
tagsToExport st =
    [ tableToBackup tagsTable
        [ [pkgField pkgname, tagField tag]
        | (pkgname, tags) <- Map.toList (packageTags st)
        , tag <- Set.toList tags ]
    , tableToBackup tagReviewsTable
        [ [pkgField pkgname, tagField tag, isAddition]
        | (pkgname, (additions, deletions)) <- Map.toList (reviewTags st)
        , (isAddition, tags) <- [("True", additions), ("False", deletions)]
        , tag <- Set.toList tags ]
    ]

aliasToExport :: TagAlias -> [BackupEntry]
aliasToExport (TagAlias aliases) =
    [ tableToBackup tagAliasesTable
        [ [tagField canonical, tagField alias]
        | (canonical, as) <- Map.toList aliases
        , alias <- Set.toList as ]
    ]

pkgField :: PackageName -> BS8.ByteString
pkgField = BS8.pack . display

tagField :: Tag -> BS8.ByteString
tagField = stringField . display

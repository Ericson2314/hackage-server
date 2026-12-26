{-# LANGUAGE OverloadedStrings, MultiParamTypeClasses, DeriveDataTypeable, TypeFamilies, TemplateHaskell #-}

module Distribution.Server.Features.AdminLog.Types where

import Database.Beam.Backend.SQL (HasSqlValueSyntax(..))
import Database.Beam.Postgres.Syntax (PgValueSyntax)
import qualified Data.Text as T
import Distribution.Server.Users.Types (UserId)
import Distribution.Server.Framework

import Distribution.Server.Util.Parse (packUTF8, unpackUTF8)

import Data.SafeCopy (base, deriveSafeCopy)
import qualified Data.ByteString.Lazy.Char8 as BS

data GroupDesc = MaintainerGroup BS.ByteString | AdminGroup | TrusteeGroup | OtherGroup BS.ByteString deriving (Eq, Ord, Read, Show)

deriveSafeCopy 0 'base ''GroupDesc

instance MemSize GroupDesc where
    memSize (MaintainerGroup x) = memSize x
    memSize _ = 0

data AdminAction = Admin_GroupAddUser UserId GroupDesc | Admin_GroupDelUser UserId GroupDesc deriving (Eq, Ord, Read, Show)

instance MemSize AdminAction where
    memSize (Admin_GroupAddUser x y) = memSize2 x y
    memSize (Admin_GroupDelUser x y) = memSize2 x y

deriveSafeCopy 0 'base ''AdminAction

-- | The @action_type@, @target_user_id@ and @group_description@ of an action
-- in the @admin_log@ table.
actionToFields :: AdminAction -> (T.Text, UserId, T.Text)
actionToFields action = case action of
    Admin_GroupAddUser uid group -> ("add", uid, groupToText group)
    Admin_GroupDelUser uid group -> ("delete", uid, groupToText group)
  where
    groupToText AdminGroup             = "admin"
    groupToText TrusteeGroup           = "trustee"
    groupToText (MaintainerGroup name) = "maintainer:" <> T.pack (unpackUTF8 name)
    groupToText (OtherGroup name)      = "other:" <> T.pack (unpackUTF8 name)

actionFromFields :: T.Text -> UserId -> T.Text -> Maybe AdminAction
actionFromFields actionType uid groupText = action <*> pure uid <*> group
  where
    action = case actionType of
      "add"    -> Just Admin_GroupAddUser
      "delete" -> Just Admin_GroupDelUser
      _        -> Nothing
    group = case T.breakOn ":" groupText of
      ("admin", "")        -> Just AdminGroup
      ("trustee", "")      -> Just TrusteeGroup
      ("maintainer", name) -> Just (MaintainerGroup (nameBytes name))
      ("other", name)      -> Just (OtherGroup (nameBytes name))
      _                    -> Nothing
    nameBytes = packUTF8 . T.unpack . T.drop 1

instance HasSqlValueSyntax PgValueSyntax AdminAction where sqlValueSyntax = sqlValueSyntax . T.pack . show

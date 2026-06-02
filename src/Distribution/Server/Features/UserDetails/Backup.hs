{-# LANGUAGE OverloadedStrings #-}

module Distribution.Server.Features.UserDetails.Backup where

import qualified Distribution.Server.Features.UserDetails.State as State
import Distribution.Server.Features.UserDetails.Types
import Distribution.Server.Framework.BackupDump
import Distribution.Server.Framework.BackupRestore

import Distribution.Server.Users.Types

import qualified Data.ByteString.Char8 as BS8
import qualified Data.IntMap as IntMap

import Distribution.Text (display)

userDetailsTable :: Table
userDetailsTable = Table "user_details"
    ["user_id", "real_name", "contact_email", "account_kind", "admin_notes"]

userDetailsBackup :: RestoreBackup State.UserDetailsTable
userDetailsBackup = restoreTables State.emptyUserDetailsTable [(userDetailsTable, addRow)]
  where
    addRow [idStr, nameStr, emailStr, kindStr, notesStr] (State.UserDetailsTable tbl) = do
        UserId uid <- parseText "user id" idStr
        akind      <- parseNullable parseKind kindStr
        let udetails = AccountDetails {
                        accountName         = fieldText nameStr,
                        accountContactEmail = fieldText emailStr,
                        accountKind         = akind,
                        accountAdminNotes   = fieldText notesStr
                      }
        return $! State.UserDetailsTable (IntMap.insert uid udetails tbl)
    addRow row _ = badRow userDetailsTable row

    parseKind "real"    = return AccountKindRealUser
    parseKind "special" = return AccountKindSpecial
    parseKind sts       = fail $ "unable to parse account kind: " ++ show sts

userDetailsToExport :: BackupType -> State.UserDetailsTable -> [BackupEntry]
userDetailsToExport backuptype (State.UserDetailsTable tbl) =
  [ tableToBackup userDetailsTable
      [ [ BS8.pack (display (UserId uid))
        , textField (accountName udetails)
        , if backuptype == FullBackup
          then textField (accountContactEmail udetails)
          else "hidden-email@nowhere.org"
        , nullable kindField (accountKind udetails)
        , textField (accountAdminNotes udetails)
        ]
      | (uid, udetails) <- IntMap.toList tbl ]
  ]
  where
    kindField AccountKindRealUser = "real"
    kindField AccountKindSpecial  = "special"

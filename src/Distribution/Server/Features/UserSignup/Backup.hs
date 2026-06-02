{-# LANGUAGE OverloadedStrings #-}

module Distribution.Server.Features.UserSignup.Backup where

import Distribution.Server.Features.UserSignup.Types
import qualified Distribution.Server.Features.UserSignup.State as State

import Distribution.Server.Framework.BackupDump
import Distribution.Server.Framework.BackupRestore

import Distribution.Server.Util.Nonce

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map

import Distribution.Text (display)

signupEntriesTable :: Table
signupEntriesTable = Table "signup_entries"
    [ "nonce", "entry_type"
    , "signup_user_name", "signup_real_name", "signup_contact_email"
    , "reset_user_id"
    , "timestamp" ]

signupResetBackup :: RestoreBackup State.SignupResetTable
signupResetBackup = State.SignupResetTable <$> restoreTables Map.empty [(signupEntriesTable, addRow)]
  where
    addRow [nonceStr, entryType, usernameStr, realnameStr, emailStr, useridStr, timestampStr] tbl = do
        nonce     <- parseNonceM (BS8.unpack nonceStr)
        timestamp <- parseUTCTime "timestamp" timestampStr
        info <- case entryType of
          "signup" -> return SignupInfo {
              signupUserName     = fieldText usernameStr,
              signupRealName     = fieldText realnameStr,
              signupContactEmail = fieldText emailStr,
              nonceTimestamp     = timestamp
            }
          "reset" -> do
            userid <- parseText "user id" useridStr
            return ResetInfo {
              resetUserId    = userid,
              nonceTimestamp = timestamp
            }
          _ -> fail $ "Unknown signup entry type: " ++ show entryType
        return (Map.insert nonce info tbl)
    addRow row _ = badRow signupEntriesTable row

-- | The nonces are secrets, and an entry is nothing without its nonce. So a
-- scrubbed backup has no entries.
signupResetToExport :: BackupType -> State.SignupResetTable -> [BackupEntry]
signupResetToExport backuptype (State.SignupResetTable tbl) =
    [ tableToBackup signupEntriesTable
        [ BS8.pack (renderNonce nonce) : infoFields info ++ [formatUTCTime (nonceTimestamp info)]
        | backuptype == FullBackup
        , (nonce, info) <- Map.toList tbl ]
    ]
  where
    null_ = nullable id Nothing
    infoFields (SignupInfo username realname email _) =
      ["signup", textField username, textField realname, textField email, null_]
    infoFields (ResetInfo userid _) =
      ["reset", null_, null_, null_, BS8.pack (display userid)]

{-# LANGUAGE OverloadedStrings #-}
module Distribution.Server.Features.Vouch.Backup (
    vouchBackup,
    vouchRestore
  ) where

import qualified Distribution.Server.Features.Vouch.State as Acid
import Distribution.Server.Framework.BackupRestore

import Distribution.Text (display)

import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map as Map
import qualified Data.Set as Set

vouchesTable, vouchNotNotifiedTable :: Table
vouchesTable          = Table "vouches" ["vouchee_id", "voucher_id", "vouched_at"]
vouchNotNotifiedTable = Table "vouch_not_notified" ["user_id"]

vouchBackup :: Acid.VouchData -> [BackupEntry]
vouchBackup (Acid.VouchData vouches notNotified) =
    [ tableToBackup vouchesTable
        [ [BS8.pack (display vouchee), BS8.pack (display voucher), formatUTCTime time]
        | (vouchee, endorsements) <- Map.toList vouches
        , (voucher, time)         <- endorsements ]
    , tableToBackup vouchNotNotifiedTable
        [ [BS8.pack (display uid)] | uid <- Set.toList notNotified ]
    ]

vouchRestore :: RestoreBackup Acid.VouchData
vouchRestore = restoreTables (Acid.VouchData Map.empty Set.empty)
    [ (vouchesTable, addVouch)
    , (vouchNotNotifiedTable, addNotNotified)
    ]
  where
    addVouch [voucheeStr, voucherStr, timeStr] (Acid.VouchData vouches notNotified) = do
      vouchee <- parseText "vouchee id" voucheeStr
      voucher <- parseText "voucher id" voucherStr
      time    <- parseUTCTime "vouched at" timeStr
      return $ Acid.VouchData (Map.insertWith (flip (++)) vouchee [(voucher, time)] vouches) notNotified
    addVouch row _ = badRow vouchesTable row

    addNotNotified [uidStr] (Acid.VouchData vouches notNotified) = do
      uid <- parseText "user id" uidStr
      return $ Acid.VouchData vouches (Set.insert uid notNotified)
    addNotNotified row _ = badRow vouchNotNotifiedTable row

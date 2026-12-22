module PlutusScripts.Guard.Common (mkGuardRedeemerV4, mkRequireGuardSpendV4) where

import PlutusLedgerApi.V4 qualified as V4
import PlutusLedgerApi.V4.Contexts qualified as V4
import PlutusTx.Builtins qualified as B
import PlutusTx.Builtins.Internal qualified as BI (unitval)
import PlutusTx.Prelude qualified as P

-- | Accept the integer redeemer 42 when run as a transaction guard.
{-# INLINEABLE mkGuardRedeemerV4 #-}
mkGuardRedeemerV4 :: P.BuiltinData -> P.BuiltinUnit
mkGuardRedeemerV4 arg =
  case V4.scriptContextScriptInfo context of
    V4.GuardingScript _ _
      | P.not (V4.txGuardedBy txInfo ownCredential) -> P.traceError "missing own guard"
      | B.equalsData redeemer (P.toBuiltinData (42 :: Integer)) -> BI.unitval
      | P.otherwise -> P.traceError "wrong guard redeemer"
    _ -> P.traceError "expected guarding purpose"
 where
  context = V4.unsafeFromBuiltinData arg
  txInfo = V4.scriptContextTxInfo context
  ownCredential = V4.ScriptCredential (V4.scriptContextScriptHash context)
  V4.Redeemer redeemer = V4.scriptContextRedeemer context

-- | Require the script hash fixed by the spent output's datum as a local guard.
{-# INLINEABLE mkRequireGuardSpendV4 #-}
mkRequireGuardSpendV4 :: P.BuiltinData -> P.BuiltinUnit
mkRequireGuardSpendV4 arg =
  case V4.scriptContextScriptInfo context of
    V4.SpendingScript _ (P.Just (V4.Datum datum)) ->
      if V4.txGuardedBy txInfo (V4.ScriptCredential (V4.unsafeFromBuiltinData datum))
        then BI.unitval
        else P.traceError "missing required guard"
    V4.SpendingScript _ P.Nothing -> P.traceError "missing guard hash datum"
    _ -> P.traceError "expected spending purpose"
 where
  context = V4.unsafeFromBuiltinData arg
  txInfo = V4.scriptContextTxInfo context

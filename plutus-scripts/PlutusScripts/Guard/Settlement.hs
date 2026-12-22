module PlutusScripts.Guard.Settlement (SettlementTerms (..), Payout (..), mkSettlementGuardV4) where

import PlutusLedgerApi.Data.V4 qualified as V4
import PlutusTx (makeIsDataIndexed)
import PlutusTx.Builtins.Internal qualified as BI (unitval)
import PlutusTx.Data.AssocMap qualified as Map
import PlutusTx.Data.List qualified as DataList
import PlutusTx.List qualified as List
import PlutusTx.Prelude qualified as P

-- The child signs these terms as its required top-level guard datum.
data SettlementTerms = SettlementTerms
  { expectedChildCount :: Integer
  , requiredInputs :: [V4.TxOutRef]
  , allowedInputs :: [V4.TxOutRef]
  , payouts :: [Payout]
  }

-- The exact amount of one asset paid to a full address across all batch outputs.
data Payout = Payout V4.Address V4.CurrencySymbol V4.TokenName Integer

$(makeIsDataIndexed ''Payout [('Payout, 0)])
$(makeIsDataIndexed ''SettlementTerms [('SettlementTerms, 0)])

{-# INLINEABLE mkSettlementGuardV4 #-}
mkSettlementGuardV4 :: P.BuiltinData -> P.BuiltinUnit
mkSettlementGuardV4 arg = case V4.scriptContextScriptInfo context of
  V4.GuardingScript _ (P.Just top) ->
    let children = V4.topTxInfoSubTransactions top
        arguments = V4.topTxInfoDatums top
        childTerms = DataList.mapMaybe (\child -> Map.lookup (V4.txInfoId child) arguments) children
        batch = V4.topTxInfoSimplified top
        spent = DataList.map V4.txInInfoOutRef (V4.ttisInputs batch)
        outputs = V4.ttisOutputs batch
        childCount = DataList.length children
     in if DataList.null childTerms
          then P.traceError "missing signed settlement terms"
          else
            if DataList.all (checkTerms childCount spent outputs) childTerms
              then BI.unitval
              else P.traceError "invalid settlement terms"
  _ -> P.traceError "expected top-level guarding purpose"
 where
  context = V4.unsafeFromBuiltinData arg

{-# INLINEABLE checkTerms #-}
checkTerms :: Integer -> DataList.List V4.TxOutRef -> DataList.List V4.TxOut -> V4.Datum -> Bool
checkTerms childCount spent outputs (V4.Datum datum)
  | List.null requiredInputs P.|| List.null payouts = P.False
  | P.not (List.all (`DataList.elem` spent) requiredInputs) =
      P.traceError "missing counterparty input"
  | P.not (DataList.all (`List.elem` allowedInputs) spent) =
      P.traceError "prohibited settlement input"
  | childCount P./= expectedChildCount = P.traceError "unexpected settlement child count"
  | P.not (List.all (checkPayout outputs) payouts) =
      P.traceError "unexpected settlement payout"
  | P.otherwise = P.True
 where
  SettlementTerms{..} = P.unsafeFromBuiltinData datum

{-# INLINEABLE checkPayout #-}
checkPayout :: DataList.List V4.TxOut -> Payout -> Bool
checkPayout outputs (Payout address symbol name expected) =
  expected P.> 0 P.&& DataList.foldl addPayout 0 outputs P.== expected
 where
  addPayout total output
    | V4.txOutAddress output P.== address =
        total P.+ V4.valueOf (V4.txOutValue output) symbol name
    | P.otherwise = total

{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:target-version=1.1.0 #-}

module PlutusScripts.Guard.V4_110 (
  guardRedeemerCompiled_V4_110,
  requireGuardSpendCompiled_V4_110,
  checkContextCompiled_V4_110,
  settlementGuardCompiled_V4_110,
) where

import PlutusScripts.Guard.Common (mkGuardRedeemerV4, mkRequireGuardSpendV4)
import PlutusScripts.Guard.Context (mkCheckContextV4)
import PlutusScripts.Guard.Settlement (mkSettlementGuardV4)
import PlutusTx (CompiledCode, compile)
import PlutusTx.Prelude qualified as P

guardRedeemerCompiled_V4_110 :: CompiledCode (P.BuiltinData -> P.BuiltinUnit)
guardRedeemerCompiled_V4_110 = $$(compile [||mkGuardRedeemerV4||])

requireGuardSpendCompiled_V4_110 :: CompiledCode (P.BuiltinData -> P.BuiltinUnit)
requireGuardSpendCompiled_V4_110 = $$(compile [||mkRequireGuardSpendV4||])

checkContextCompiled_V4_110 :: CompiledCode (P.BuiltinData -> P.BuiltinUnit)
checkContextCompiled_V4_110 = $$(compile [||mkCheckContextV4||])

settlementGuardCompiled_V4_110 :: CompiledCode (P.BuiltinData -> P.BuiltinUnit)
settlementGuardCompiled_V4_110 = $$(compile [||mkSettlementGuardV4||])

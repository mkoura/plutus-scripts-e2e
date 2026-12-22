{-# OPTIONS_GHC -fplugin-opt Plinth.Plugin:target-version=1.1.0 #-}

module PlutusScripts.Guard.V4_110 (
  guardRedeemerCompiled_V4_110,
  requireGuardSpendCompiled_V4_110,
) where

import PlutusScripts.Guard.Common (mkGuardRedeemerV4, mkRequireGuardSpendV4)
import PlutusTx (CompiledCode, compile)
import PlutusTx.Prelude qualified as P

guardRedeemerCompiled_V4_110 :: CompiledCode (P.BuiltinData -> P.BuiltinUnit)
guardRedeemerCompiled_V4_110 = $$(compile [||mkGuardRedeemerV4||])

requireGuardSpendCompiled_V4_110 :: CompiledCode (P.BuiltinData -> P.BuiltinUnit)
requireGuardSpendCompiled_V4_110 = $$(compile [||mkRequireGuardSpendV4||])

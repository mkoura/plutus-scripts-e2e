module PlutusScripts.Guard.Context (
  ContextExpectation (..),
  ExpectedPurpose (..),
  LocalExpectation (..),
  BatchExpectation (..),
  mkCheckContextV4,
) where

import PlutusLedgerApi.Data.V4 qualified as V4
import PlutusLedgerApi.V4.Data.Contexts qualified as V4
import PlutusTx (makeIsDataIndexed)
import PlutusTx.Builtins.Internal qualified as BI (unitval)
import PlutusTx.Data.AssocMap qualified as Map
import PlutusTx.Data.List qualified as DataList
import PlutusTx.List qualified as List
import PlutusTx.Prelude qualified as P

-- One script can be witnessed at multiple purposes and levels with different expectations.
data ContextExpectation = ContextExpectation ExpectedPurpose [LocalExpectation]

data ExpectedPurpose
  = ExpectMinting
  | ExpectSpending
  | ExpectWithdrawing
  | ExpectCertifying
  | ExpectVoting
  | ExpectProposing
  | ExpectChildGuard Integer
  | ExpectTopLevelGuard Integer [BatchExpectation]

data LocalExpectation
  = LocalChildIndex (Maybe Integer)
  | LocalInputs (DataList.List V4.TxOutRef)
  | LocalReferenceInputs (DataList.List V4.TxOutRef)
  | LocalOutputs [V4.TxOut]
  | LocalDatum V4.DatumHash (Maybe V4.Datum)
  | LocalVote V4.Voter V4.GovernanceActionId (Maybe V4.Vote)
  | LocalMint V4.CurrencySymbol V4.TokenName Integer
  | LocalGuard V4.Credential Bool
  | LocalSpendingDatum (Maybe V4.Datum)
  | LocalValidityRange V4.POSIXTimeRange

data BatchExpectation
  = OrderedChildIds (DataList.List V4.TxId)
  | GuardArguments (Map.Map V4.TxId V4.Datum)
  | BatchInputs (DataList.List V4.TxOutRef)
  | BatchReferenceInputs (DataList.List V4.TxOutRef)
  | BatchOutputs [V4.TxOut]
  | BatchMintAndBurn V4.CurrencySymbol V4.TokenName Integer Integer
  | BatchVote V4.Voter V4.GovernanceActionId (Maybe V4.Vote)
  | BatchValidityRange V4.POSIXTimeRange
  | BatchTreasury (Maybe V4.Lovelace) V4.Lovelace
  | ParentGuardArgument (Maybe V4.Datum)

$( makeIsDataIndexed
     ''LocalExpectation
     [ ('LocalChildIndex, 0)
     , ('LocalInputs, 1)
     , ('LocalReferenceInputs, 2)
     , ('LocalOutputs, 3)
     , ('LocalDatum, 4)
     , ('LocalVote, 5)
     , ('LocalMint, 6)
     , ('LocalGuard, 7)
     , ('LocalSpendingDatum, 8)
     , ('LocalValidityRange, 9)
     ]
 )

$( makeIsDataIndexed
     ''BatchExpectation
     [ ('OrderedChildIds, 0)
     , ('GuardArguments, 1)
     , ('BatchInputs, 2)
     , ('BatchReferenceInputs, 3)
     , ('BatchOutputs, 4)
     , ('BatchMintAndBurn, 5)
     , ('BatchVote, 6)
     , ('BatchValidityRange, 7)
     , ('BatchTreasury, 8)
     , ('ParentGuardArgument, 9)
     ]
 )

$( makeIsDataIndexed
     ''ExpectedPurpose
     [ ('ExpectMinting, 0)
     , ('ExpectSpending, 1)
     , ('ExpectWithdrawing, 2)
     , ('ExpectCertifying, 3)
     , ('ExpectVoting, 4)
     , ('ExpectProposing, 5)
     , ('ExpectChildGuard, 6)
     , ('ExpectTopLevelGuard, 7)
     ]
 )

$(makeIsDataIndexed ''ContextExpectation [('ContextExpectation, 0)])

{-# INLINEABLE mkCheckContextV4 #-}
mkCheckContextV4 :: P.BuiltinData -> P.BuiltinUnit
mkCheckContextV4 arg
  | P.not (checkPurpose txInfo scriptInfo purpose) =
      P.traceError "unexpected script purpose or batch context"
  | P.not (List.all (checkLocal txInfo scriptInfo) local) = P.traceError "unexpected local context"
  | P.otherwise = BI.unitval
 where
  context = V4.unsafeFromBuiltinData arg
  txInfo = V4.scriptContextTxInfo context
  scriptInfo = V4.scriptContextScriptInfo context
  V4.Redeemer redeemer = V4.scriptContextRedeemer context
  ContextExpectation purpose local = P.unsafeFromBuiltinData redeemer

{-# INLINEABLE checkPurpose #-}
checkPurpose :: V4.TxInfo -> V4.ScriptInfo -> ExpectedPurpose -> Bool
checkPurpose txInfo scriptInfo expected = case (expected, scriptInfo) of
  (ExpectMinting, V4.MintingScript _) -> P.True
  (ExpectSpending, V4.SpendingScript _ _) -> P.True
  (ExpectWithdrawing, V4.WithdrawingScript _) -> P.True
  (ExpectCertifying, V4.CertifyingScript _ _) -> P.True
  (ExpectVoting, V4.VotingScript _) -> P.True
  (ExpectProposing, V4.ProposingScript _ _) -> P.True
  (ExpectChildGuard expectedIndex, V4.GuardingScript index P.Nothing) ->
    index P.== expectedIndex
  (ExpectTopLevelGuard expectedIndex expectations, V4.GuardingScript index (P.Just top)) ->
    index P.== expectedIndex P.&& List.all (checkBatch txInfo top) expectations
  _ -> P.False

{-# INLINEABLE checkLocal #-}
checkLocal :: V4.TxInfo -> V4.ScriptInfo -> LocalExpectation -> Bool
checkLocal txInfo scriptInfo = \case
  LocalChildIndex expected -> V4.txInfoSubTxIx txInfo P.== expected
  LocalInputs expected -> DataList.map V4.txInInfoOutRef (V4.txInfoInputs txInfo) P.== expected
  LocalReferenceInputs expected ->
    DataList.map V4.txInInfoOutRef (V4.txInfoReferenceInputs txInfo) P.== expected
  LocalOutputs expected -> DataList.toSOP (V4.txInfoOutputs txInfo) P.== expected
  LocalDatum hash expected -> Map.lookup hash (V4.txInfoData txInfo) P.== expected
  LocalVote voter action expected -> lookupNested voter action (V4.txInfoVotes txInfo) P.== expected
  LocalMint symbol name expected ->
    P.fromMaybe 0 (lookupNested symbol name (V4.mintValueToMap (V4.txInfoMint txInfo)))
      P.== expected
  LocalGuard credential expected -> V4.txGuardedBy txInfo credential P.== expected
  LocalSpendingDatum expected -> case scriptInfo of
    V4.SpendingScript _ datum -> datum P.== expected
    _ -> P.False
  LocalValidityRange expected -> V4.txInfoValidRange txInfo P.== expected

{-# INLINEABLE checkBatch #-}
checkBatch :: V4.TxInfo -> V4.TopTxInfo -> BatchExpectation -> Bool
checkBatch txInfo top expectation =
  let batch = V4.topTxInfoSimplified top
   in case expectation of
        OrderedChildIds expected ->
          DataList.map V4.txInfoId (V4.topTxInfoSubTransactions top)
            P.== expected
            P.&& V4.ttisIds batch
            P.== DataList.append expected (DataList.singleton (V4.txInfoId txInfo))
        GuardArguments expected ->
          let actualEntries =
                List.filter
                  (\(txId, _) -> txId P./= V4.txInfoId txInfo)
                  (Map.toSOPList (V4.topTxInfoDatums top))
           in List.length actualEntries
                P.== List.length (Map.toSOPList expected)
                P.&& List.all (\(txId, datum) -> Map.lookup txId expected P.== P.Just datum) actualEntries
        BatchInputs expected -> DataList.map V4.txInInfoOutRef (V4.ttisInputs batch) P.== expected
        BatchReferenceInputs expected ->
          DataList.map V4.txInInfoOutRef (V4.ttisReferenceInputs batch) P.== expected
        BatchOutputs expected -> DataList.toSOP (V4.ttisOutputs batch) P.== expected
        BatchMintAndBurn symbol name minted burned ->
          V4.valueOf (V4.mintValueMinted (V4.ttisMints batch)) symbol name
            P.== minted
            P.&& V4.valueOf (V4.mintValueBurned (V4.ttisBurns batch)) symbol name
            P.== burned
        BatchVote voter action expected -> lookupNested voter action (V4.ttisVotes batch) P.== expected
        BatchValidityRange expected -> V4.ttisValidRange batch P.== expected
        BatchTreasury current donations ->
          V4.ttisCurrentTreasuryAmount batch
            P.== current
            P.&& V4.ttisTreasuryDonations batch
            P.== donations
        ParentGuardArgument expected ->
          Map.lookup (V4.txInfoId txInfo) (V4.topTxInfoDatums top) P.== expected

{-# INLINEABLE lookupNested #-}
lookupNested
  :: (P.ToData k1, P.ToData k2, P.UnsafeFromData a)
  => k1
  -> k2
  -> Map.Map k1 (Map.Map k2 a)
  -> Maybe a
lookupNested outerKey innerKey values = case Map.lookup outerKey values of
  P.Nothing -> P.Nothing
  P.Just entries -> Map.lookup innerKey entries

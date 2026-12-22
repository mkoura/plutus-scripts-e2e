# Dijkstra nested-transaction fixtures

`cabal run envelopes` writes the scripts below to `serialised-plutus-scripts/`.
They use PlutusV4 and Plutus Core 1.1.0.

## Context checker (`checkContextScript_V4_110.plutus`)

Use the same script hash for different purposes or levels in a batch. Each
execution takes its own `Constr 0 [purpose, localChecks]` redeemer. It requires
the selected purpose and all listed checks. For example, child 0 spending with
no datum can use:

```json
{
  "constructor": 0,
  "fields": [
    {"constructor": 1, "fields": []},
    {"list": [
      {"constructor": 0, "fields": [{"constructor": 0, "fields": [{"int": 0}]}]},
      {"constructor": 8, "fields": [{"constructor": 1, "fields": []}]}
    ]}
  ]
}
```

### `purpose`

| Constructor | Fields | Meaning |
|---|---|---|
| 0-5 | None | Minting, spending, withdrawing, certifying, voting, proposing, respectively |
| 6 | `guardIndex` | Child guarding. Requires no top-level batch view. |
| 7 | `guardIndex, batchChecks` | Top-level guarding. Requires the batch view and checks its contents. |

`guardIndex` is the index in the executing body's guard list, including any
preceding key and native-script guards. It is separate from the child index.

### `localChecks`

| Constructor | Fields |
|---|---|
| 0 | `Maybe childIndex` (`Nothing` at the top level) |
| 1 | Ordered list of spending input references |
| 2 | Ordered list of reference input references |
| 3 | Ordered list of complete outputs |
| 4 | Datum hash, `Maybe datum` in the local datum map |
| 5 | Voter, governance action ID, `Maybe vote` |
| 6 | Policy ID, token name, signed mint quantity (zero for absent assets) |
| 7 | Guard credential, expected presence (`Bool`) |
| 8 | `Maybe datum` for the currently spent output |
| 9 | Local validity range |

### `batchChecks`

| Constructor | Fields |
|---|---|
| 0 | Ordered list of child transaction IDs. Also checks the aggregate IDs, deriving the parent ID from the context. |
| 1 | Exact map of child IDs to their required guard arguments for this script |
| 2 | Ordered list of batch spending input references |
| 3 | Ordered list of batch reference input references |
| 4 | Ordered list of complete batch outputs |
| 5 | Policy ID, token name, minted quantity, burned quantity (both nonnegative) |
| 6 | Voter, governance action ID, `Maybe` aggregate vote |
| 7 | Aggregate validity range |
| 8 | `Maybe` declared treasury balance, total donations |
| 9 | `Maybe` required guard argument supplied by the parent for this script |

Use Plutus Data lists and maps for list and map fields. `Just x` is `Constr 0
[x]`, `Nothing` is `Constr 1 []`, and `False`/`True` are `Constr 0 []`/`Constr 1
[]`. Transaction IDs, policy IDs, token names and hashes are bytestrings.
An output reference is the V4 data list `[txId, outputIndex]`; addresses,
outputs, voters, action IDs and votes use their PlutusV4 ledger encodings.
A V4 validity range is `[Maybe inclusiveLowerTime, Maybe exclusiveUpperTime]`
in POSIX milliseconds. Batch inputs, reference inputs and outputs are in
child order, with the parent's entries last. Use each body's ledger order for
its input and reference input lists.

The fixture can check only the fields listed in its redeemer. For NT-17 and
NT-20, include local expectations for the fields under test. For NT-21 and
NT-31, use contrasting purpose constructors or local expectations at each
execution. For NT-22, NT-25, NT-30, NT-37 and NT-38, select the argument, index,
validity or treasury checks appropriate to the scenario. The top-level
redeemer can contain child IDs, which are known before assembling the parent.

## Signed settlement guard (`settlementGuardScript_V4_110.plutus`)

For NT-07, have a child require this script as a top-level guard and sign its
required guard datum. Pass the script with `--top-level-guard-script-file` and
the terms with `--top-level-guard-datum-file` when building the child. Use
`Constr 0 [expectedChildCount, requiredInputs, allowedInputs, payouts]`.
Each list of inputs contains original spending output references. Each
payout is `Constr 0 [address, policyId, tokenName, exactQuantity]`;
use empty policy ID and token name bytestrings for lovelace.

The fixture checks every child-supplied datum for this guard, and requires at
least one such datum. For each set of terms:

- The batch must spend every required input. Use an input owned by the required
  counterparty so ordinary ledger authorization proves that party contributed.
- Every spending input must be allowed, including sponsor inputs. Allowlist
  both assemblers' candidate inputs if either should be able to wrap the same
  signed child. The exact child count also rules out extra input-free children.
- Payouts must match the exact quantities summed over all outputs to each
  specified full Plutus address. Each quantity must be positive, and the
  required-input and payout lists must be nonempty.

Supply a unit redeemer at the parent; the guard ignores it and uses the signed
child terms. A parent datum does not substitute for a child datum. These are
fixture policies for the test plan; they assert only the properties above.

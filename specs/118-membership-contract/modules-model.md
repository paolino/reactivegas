# Modules (#118)

| module | responsibility | may import |
|---|---|---|
| `KelGroups.Sovereign.*` (kelgroups, pinned) | log, admission, roster, last-admin guard | not ours; read only |
| `GroupContract.View` | read-only view of a roster for money and vote rules | `KelGroups.Sovereign.Membership` |
| `GroupContract.Vote.*` | the vote machine, unchanged | `GroupContract.View` |
| `GroupContract.Integration` | the interpretation of an admitted chain and its typed contracts | `GroupContract.View`, `KelGroups.Sovereign.Admission` |
| `GroupContract.Invariants` | generic laws of the interpretation, and its agreement with kelgroups admission | `GroupContract.Integration`, `KelGroups.Sovereign.Theorems` |
| `Reactivegas.Step` | money rules, the total consequences, the Reactivegas instance | `GroupContract.Integration`, `GroupContract.Vote.Fold` |

`GroupContract` never imports `Reactivegas`. Deleted: the historical fold, its
events, validators, proposal vocabulary, pending stores, their theorems, tests and
mirrors, and the Reactivegas proposal type with its digest and mutation reading.

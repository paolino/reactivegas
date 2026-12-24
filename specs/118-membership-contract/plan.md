# Plan: the membership contract (#118)

## Strategy

The kelgroups model is a pinned Lake dependency (`abe3648`, subdirectory `lean`),
with a committed manifest. It builds under this repository's Lean 4.25.0; the
toolchain does not move. Lake resolves a module by its root name, so this
repository's own `KelGroups` module root is renamed to `GroupContract`; declaration
names keep the `KelGroups` namespace, which does not meet `KelGroups.Sovereign`.

The contract is an interpretation of the admitted chain. kelgroups decides
admission; the application state is a function of the chain. A consequence is a
total function, so a refusal to let a member go cannot be written.

The single-group engine (proposals, approvals, pending stores, its validators and
their theorems) is deleted, not kept beside the new contract.

## Constraints

- One pull request. Slices are commits; the pull request head is what master receives.
- Intermediate commits build in Lean. The simulator, the design record and the
  mutant ledger may lag until their own slice.
- The hosted mutant ledger job took 97 minutes on the base and must stay below 110.
  Deleting the old engine should shorten it. Measure before pushing; if it would
  reach 110, stop and ask.
- Haskell sources and tests do not change; the hosted Haskell suite stays green.

## Slices

1. **bind-kelgroups**: the dependency, the manifest, the renamed module root. No
   declaration changes.
2. **membership-contract**: the new contract, the money and vote consequences, the
   deletion of the old engine, theorems, witnesses, corpora, mirrors and trace drivers.
3. **simulator**: the page, its core, scenarios and gates follow the trace drivers.
4. **record-and-ledger**: the design record, its citations, the mutant ledger.

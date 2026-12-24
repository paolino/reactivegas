import Lake
open Lake DSL

package reactivegas where
  leanOptions := #[
    ⟨`autoImplicit, false⟩
  ]

-- The membership model: kelgroups at a pinned revision, resolved to an exact
-- commit by the committed lake-manifest.json. It is imported, never copied.
require kelgroups from git
  "https://github.com/paolino/kelgroups" @ "937f2bbf55f9045e705028b8b6b5a7cb0381fa7c" / "lean"

@[default_target]
lean_lib Reactivegas where
  srcDir := "."

@[default_target]
lean_lib GroupContract where
  srcDir := "."

/-- Executed witnesses of the membership contract, outside the `Reactivegas`
umbrella, whose export set is frozen. -/
@[default_target]
lean_lib ReactivegasContract where
  srcDir := "."
  -- While the witnesses move to the group rules, only the ported ones are
  -- built. To restore: Digest, PolicyCheck, Mirrors are ported; FiniteHistory,
  -- Lifecycle, CompositionRoot, CompositionRefund, CompositionRetention,
  -- CompositionTests and VoteWitnesses are not.
  roots := #[`Reactivegas.ContractTests, `Reactivegas.Digest, `Reactivegas.PolicyCheck,
    `Reactivegas.CompositionRoot, `Reactivegas.CompositionRefund,
    `Reactivegas.Mirrors]

lean_exe corpusExport where
  root := `Reactivegas.CorpusExport

lean_lib TraceDriverV1 where
  srcDir := "."

lean_lib KelTraceDriverV1 where
  srcDir := "."

lean_lib MoneyTraces where
  srcDir := "."

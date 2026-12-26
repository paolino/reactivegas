import Lake
open Lake DSL

package reactivegas where
  leanOptions := #[
    ⟨`autoImplicit, false⟩
  ]

-- The membership model: kelgroups at a pinned revision, resolved to an exact
-- commit by the committed lake-manifest.json. It is imported, never copied.
require kelgroups from git
  "https://github.com/paolino/kelgroups" @ "1170d8d51da5486172a0287cef7996b7db41ba23" / "lean"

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
  roots := #[`Reactivegas.ContractTests, `Reactivegas.Digest,
    `Reactivegas.FiniteHistory, `Reactivegas.Lifecycle,
    `Reactivegas.CompositionRoot, `Reactivegas.CompositionRefund,
    `Reactivegas.CompositionRetention, `Reactivegas.CompositionTests,
    `Reactivegas.Mirrors, `Reactivegas.VoteWitnesses]

lean_exe corpusExport where
  root := `Reactivegas.CorpusExport

lean_lib TraceDriverV1 where
  srcDir := "."

lean_lib KelTraceDriverV1 where
  srcDir := "."

lean_lib MoneyTraces where
  srcDir := "."

lean_lib MoneyRecorded where
  srcDir := "."

import Lake
open Lake DSL

package reactivegas where
  leanOptions := #[
    ⟨`autoImplicit, false⟩
  ]

-- The membership model: kelgroups at a pinned revision, resolved to an exact
-- commit by the committed lake-manifest.json. It is imported, never copied.
require kelgroups from git
  "https://github.com/paolino/kelgroups" @ "abe36481137aa0635c8415962603a0f1e2163193" / "lean"

@[default_target]
lean_lib Reactivegas where
  srcDir := "."

@[default_target]
lean_lib GroupContract where
  srcDir := "."

lean_exe corpusExport where
  root := `Reactivegas.CorpusExport

/-- Vote-derived economic effects at the production root: the theorems and
the executable oracle, and the refusals the root returns. Outside the
`Reactivegas` umbrella; `lake build` elaborates all of them. -/
@[default_target]
lean_lib ReactivegasComposition where
  srcDir := "."
  roots := #[`Reactivegas.CompositionRoot, `Reactivegas.CompositionRefund, `Reactivegas.CompositionRetention,
    `Reactivegas.CompositionTests,
    `Reactivegas.Refusals.Invariants]

/-- Executed witnesses of the membership contract, outside the `Reactivegas`
umbrella, whose export set is frozen. -/
@[default_target]
lean_lib ReactivegasContract where
  srcDir := "."
  roots := #[`Reactivegas.ContractTests]

lean_lib TraceDriverV1 where
  srcDir := "."

lean_lib KelTraceDriverV1 where
  srcDir := "."

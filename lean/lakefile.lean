import Lake
open Lake DSL

package reactivegas where
  leanOptions := #[
    ⟨`autoImplicit, false⟩
  ]

@[default_target]
lean_lib Reactivegas where
  srcDir := "."

@[default_target]
lean_lib KelGroups where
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

lean_lib TraceDriverV1 where
  srcDir := "."

lean_lib KelTraceDriverV1 where
  srcDir := "."

lean_lib MoneyTraces where
  srcDir := "."

import Lake
open Lake DSL

package reactivegas where
  leanOptions := #[
    ⟨`autoImplicit, false⟩
  ]

-- The membership model: kelgroups at a pinned revision, resolved to an exact
-- commit by the committed lake-manifest.json. It is imported, never copied.
require kelgroups from git
  "https://github.com/paolino/kelgroups" @ "f39adebb96dd131bdae1e891c78a072d338868be" / "lean"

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
    `Reactivegas.Mirrors, `Reactivegas.VoteWitnesses, `Reactivegas.Departed,
    `Reactivegas.Adoption, `Reactivegas.AdoptionTests,
    `Reactivegas.Settling, `Reactivegas.SettlingTests,
    `Reactivegas.Sharing, `Reactivegas.SharingTests,
    `Reactivegas.Opinions, `Reactivegas.OpinionsTests,
    `Reactivegas.DiskAccounts, `Reactivegas.DiskPurchases,
    `Reactivegas.DiskSteps, `Reactivegas.DiskVotes, `Reactivegas.DiskMembers]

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

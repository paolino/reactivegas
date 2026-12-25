import Lean
import Reactivegas.FiniteHistory
import Reactivegas.VoteCorpus
import Reactivegas.ReplayContext

/-!
# Validation of the vote corpus bytes (`reactivegas#66`, slice S5-C)

`REACTIVEGAS_VOTE_CORPUS=<vote.json> REACTIVEGAS_VOTE_CONTEXT=<vote.context.json> lake env lean Reactivegas/CorpusHistory.lean`
reads the committed bytes of the vote corpus and its replay context, decodes the
corpus into a supplied history of a writer's steps, and validates that history
with the validator `writerHistoryRefusal` of `Reactivegas.FiniteHistory`:

* the side file is checked by `parseContext` (schema, version, corpus digest,
  authorization token); the voting threshold is the one the corpus's founding
  action sets;
* the authorization is the always-refuse authorization the side file names;
* three kinds of defect are then planted in that same decoded history and each
  must be refused for its own reason at the step it was planted in: a planted
  post-state, a flipped `accepted`, and an initial aggregate that is not that of
  the empty chain.

Each check prints one line `HISTORY-VERIFY <name> PASS|FAIL <detail>`. This is a
validation of one supplied history; it decides nothing about reachability.
Outside the import closure of the corpus exporter, so the source-input digest
does not cover it.
-/

namespace Reactivegas.CorpusHistory

/-- The corpus steps the validator reads, each after the state before it. -/
def ofVoteSteps (prior : KelGroups.GroupState State) :
    List VoteTraceStep → List HistoryStep
  | [] => []
  | st :: rest =>
      corpusHistoryStep voteKeys prior st.signer st.event st.accepted st.state st.changes
        :: ofVoteSteps st.state rest

def validate (h : History) : Option HistoryRefusal :=
  writerHistoryRefusal (Fixtures.names voteKeys) probeAuth KelGroups.Sovereign.concrete
    Fixtures.skew h

def report (name : String) (pass : Bool) (detail : String) : IO Bool := do
  IO.println s!"HISTORY-VERIFY {name} {if pass then "PASS" else "FAIL"} {detail}"
  return pass

/-- A control passes when the validator refuses the planted history with
exactly the expected reason. -/
def control (name : String) (planted : History) (expected : HistoryRefusal) :
    IO Bool := do
  let got := validate planted
  report name (got == some expected) s!"expected {repr expected}, got {repr got}"

def setAt {α : Type} (i : Nat) (f : α → α) : List α → List α
  | [] => []
  | x :: xs => if i = 0 then f x :: xs else x :: setAt (i - 1) f xs

def run (corpusBytes sidecarBytes : String) : IO Bool := do
  match parseContext corpusBytes sidecarBytes with
  | .error r => report "validated-vote-corpus" false s!"sidecar refused: {r.1} {r.2}"
  | .ok () =>
    match decodeVoteFile corpusBytes with
    | .error e => report "validated-vote-corpus" false s!"corpus does not decode: {e}"
    | .ok (initial, voteSteps) =>
      let h : History := { initial, steps := ofVoteSteps initial voteSteps }
      let accepted := h.steps.filter (·.accepted)
      let refused := h.steps.filter (fun st => !st.accepted)
      let verdict := validate h
      let mut ok ← report "validated-vote-corpus"
        (verdict.isNone && !accepted.isEmpty && !refused.isEmpty)
        s!"steps={h.steps.length} accepted={accepted.length} refused={refused.length} refusal={repr verdict}"
      match h.steps.findIdx? (·.accepted), h.steps.findIdx? (fun st => !st.accepted) with
      | some a, some r =>
        ok := (← control "control-planted-post-state"
          { h with steps := setAt a (fun st =>
              { st with state := { st.state with chain := st.state.chain.tail } }) h.steps }
          (.postStateDiffers a)) && ok
        ok := (← control "control-flipped-accepted-true"
          { h with steps := setAt a (fun st => { st with accepted := false }) h.steps }
          (.appliedButStoredRefused a)) && ok
        ok := (← control "control-flipped-accepted-false"
          { h with steps := setAt r (fun st => { st with accepted := true }) h.steps }
          (.refusedButStoredAccepted r)) && ok
      | _, _ =>
        ok ← report "control-planted-steps" false "the corpus has no accepted or no refused step to plant into"
      ok := (← control "control-non-genesis-chain"
        { h with initial := { h.initial with
            chain := [Fixtures.genesis (identityOf voteKeys "anna") Fixtures.config] } }
        .initialNotEmpty) && ok
      ok := (← control "control-non-genesis-live"
        { h with initial := { h.initial with appFold := { h.initial.appFold with
            live := [{ questionId := "forged", target := .permission 1, verdict := .positive }] } } }
        .initialNotEmpty) && ok
      ok := (← control "control-non-genesis-fund"
        { h with initial := { h.initial with appFold := { h.initial.appFold with
            conti := [(comuneId, 1)] } } }
        .initialNotEmpty) && ok
      return ok

end Reactivegas.CorpusHistory

/-- The entry of the verification step: when both paths are given in the
environment, validate; any failed check is an error, so the elaboration of this
file fails. With no path given it does nothing, so a build that elaborates this
module reads no corpus. -/
def Reactivegas.CorpusHistory.runFromEnvironment : IO Unit := do
  match ← IO.getEnv "REACTIVEGAS_VOTE_CORPUS", ← IO.getEnv "REACTIVEGAS_VOTE_CONTEXT" with
  | some corpus, some context =>
    let ok ← Reactivegas.CorpusHistory.run (← IO.FS.readFile corpus) (← IO.FS.readFile context)
    unless ok do throw (IO.userError "vote corpus history validation failed")
  | _, _ => pure ()

#eval Reactivegas.CorpusHistory.runFromEnvironment

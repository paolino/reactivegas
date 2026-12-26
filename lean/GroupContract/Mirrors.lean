import GroupContract.Invariants
import GroupContract.Vote.Invariants
import GroupContract.Vote.BallotCast

/-!
# Executable Bool mirrors for the vote invariants

For each finite `Prop` in `KelGroups.Vote.Invariants` (except the named
exceptions below) this module ships an independently implemented `Bool` mirror
and proves the exact correspondence `P … ↔ B … = true`.

Rules honoured throughout:
* equality is decided with `decide` over `DecidableEq` instances, never with
  bare `BEq`;
* the threshold `θ` is a callable policy parameter carried explicitly by the
  counterpart and statement. No default is chosen and no equality on `θ` is
  ever needed;
* finite reductions over association lists preserve lookup semantics on
  arbitrary states: the open-question carrier is read through `assocLookup` at
  the occurring keys, so duplicate keys give redundant identical checks and no
  duplicate-free premise appears in any statement;
* no original definition or theorem is touched.

Named exceptions (covered by `scripts/check-lean-mirrors`, not here):
* `PreservesQuestionSemantics` — definitionally the `= true` equation of
  `preservesQuestionDecide`;
* `Reach` — not executable, bounded (see `Reactivegas.Mirrors`).
-/

namespace KelGroups

/-- Membership in an association list yields a lookup hit (no `Nodup` needed). -/
private theorem assocLookup_some_mem_nodupfree {κ ν : Type} [BEq κ] [LawfulBEq κ]
    (key : κ) (value : ν) (entries : List (κ × ν))
    (h : assocLookup key entries = some value) : (key, value) ∈ entries := by
  induction entries with
  | nil => simp [assocLookup] at h
  | cons entry rest ih =>
      obtain ⟨candidate, current⟩ := entry
      simp only [assocLookup] at h
      split at h
      · next equal =>
          have keyEq : candidate = key := beq_iff_eq.mp equal
          subst keyEq
          simp only [Option.some.injEq] at h
          subst h
          exact List.mem_cons_self
      · exact List.mem_cons_of_mem _ (ih h)

namespace Vote

/-- V1 mirror: duplicate-free disjoint tallies. -/
def questionCleanB (q : Question) : Bool :=
  decide (q.assents.Nodup) && (decide (q.dissents.Nodup) &&
    q.assents.all (fun k => decide (k ∉ q.dissents)))

/-- V1 correspondence (only keys are compared). -/
theorem questionClean_corr (q : Question) :
    QuestionClean q ↔ questionCleanB q = true := by
  simp only [QuestionClean, questionCleanB, Bool.and_eq_true, List.all_eq_true,
    decide_eq_true_eq]

/-- The open-question cleanliness obligation, finitised through `assocLookup`
at the occurring keys: for a fixed key the lookup returns at most one
question, so the check is exact on arbitrary open-question lists, including
ones with duplicate keys. -/
private theorem openCleanIff (gs : VoteState) :
    (∀ qid q, assocLookup qid gs.openQuestions = some q → QuestionClean q) ↔
      ∀ qid ∈ gs.openQuestions.map Prod.fst,
        (match assocLookup qid gs.openQuestions with
        | some q => questionCleanB q
        | none => true) = true := by
  constructor
  · intro h qid hmem
    cases hm : assocLookup qid gs.openQuestions with
    | none => rfl
    | some q => exact (questionClean_corr q).mp (h qid q hm)
  · intro h qid q hq
    have hmem : qid ∈ gs.openQuestions.map Prod.fst := by
      obtain hm := assocLookup_some_mem_nodupfree qid q gs.openQuestions hq
      exact List.mem_map.mpr ⟨(qid, q), hm, rfl⟩
    have he := h qid hmem
    simp only [hq] at he
    exact (questionClean_corr q).mpr he

/-- V2 mirror: key uniqueness, open/closed disjointness, per-question
cleanliness through lookup, closed cleanliness, no open verdict in `closed`.
`view` is phantom here (as in `SweepReady` itself): the franchise enters only
at V3 through the threshold. -/
def sweepReadyB (_view : GroupView) (gs : VoteState) : Bool :=
  decide ((gs.openQuestions.map Prod.fst).Nodup) &&
  (decide ((gs.closed.map (·.questionId)).Nodup) &&
  ((gs.openQuestions.map Prod.fst).all
    (fun qid => decide (qid ∉ gs.closed.map (·.questionId))) &&
  ((gs.openQuestions.map Prod.fst).all (fun qid =>
    match assocLookup qid gs.openQuestions with
    | some q => questionCleanB q
    | none => true) &&
  (gs.closed.all (fun c => questionCleanB c.question) &&
  gs.closed.all (fun c => decide (c.verdict ≠ Verdict.open))))))

/-- V2 correspondence (no threshold, no `α`: only keys and verdicts). -/
theorem sweepReady_corr (view : GroupView) (gs : VoteState) :
    SweepReady view gs ↔ sweepReadyB view gs = true := by
  unfold sweepReadyB
  simp only [Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq]
  constructor
  · intro h
    obtain ⟨oN, cN, dj, oC, cC, cO⟩ := h
    refine ⟨oN, cN, dj, (openCleanIff gs).mp oC, ?_, ?_⟩
    · intro c hc
      exact (questionClean_corr c.question).mp (cC c hc)
    · intro c hc
      exact cO c hc
  · intro h
    obtain ⟨oN, cN, dj, oC, cC, cO⟩ := h
    refine ⟨oN, cN, dj, (openCleanIff gs).mpr oC, ?_, ?_⟩
    · intro c hc
      exact (questionClean_corr c.question).mpr (cC c hc)
    · intro c hc
      exact cO c hc

/-- The no-stale-open obligation, finitised like `openCleanIff`: the threshold
`θ` is applied as a callable policy, never compared (R6). -/
private theorem opensOpenIff (θ : Threshold) (view : GroupView) (gs : VoteState) :
    (∀ qid q, assocLookup qid gs.openQuestions = some q →
      verdictOf θ view q = Verdict.open) ↔
      ∀ qid ∈ gs.openQuestions.map Prod.fst,
        (match assocLookup qid gs.openQuestions with
        | some q => decide (verdictOf θ view q = Verdict.open)
        | none => true) = true := by
  constructor
  · intro h qid hmem
    cases hm : assocLookup qid gs.openQuestions with
    | none => rfl
    | some q =>
        show decide (verdictOf θ view q = Verdict.open) = true
        rw [decide_eq_true_eq]
        exact h qid q hm
  · intro h qid q hq
    have hmem : qid ∈ gs.openQuestions.map Prod.fst := by
      obtain hm := assocLookup_some_mem_nodupfree qid q gs.openQuestions hq
      exact List.mem_map.mpr ⟨(qid, q), hm, rfl⟩
    have he := h qid hmem
    simp only [hq] at he
    exact of_decide_eq_true he

/-- V3 mirror: the sweep shape plus the per-question open verdict. -/
def voteWellFormedB (θ : Threshold) (view : GroupView) (gs : VoteState) : Bool :=
  sweepReadyB view gs &&
  (gs.openQuestions.map Prod.fst).all (fun qid =>
    match assocLookup qid gs.openQuestions with
    | some q => decide (verdictOf θ view q = Verdict.open)
    | none => true)

/-- V3 correspondence. -/
theorem voteWellFormed_corr (θ : Threshold) (view : GroupView) (gs : VoteState) :
    VoteWellFormed θ view gs ↔ voteWellFormedB θ view gs = true := by
  unfold voteWellFormedB
  simp only [Bool.and_eq_true, List.all_eq_true]
  constructor
  · intro h
    exact ⟨(sweepReady_corr view gs).mp h.toSweepReady,
      (opensOpenIff θ view gs).mp h.opensOpen⟩
  · intro ⟨hs, ho⟩
    exact ⟨(sweepReady_corr view gs).mpr hs, (opensOpenIff θ view gs).mpr ho⟩

/-- Silence mirror: the same members and admins, and nobody present who was
not. -/
def quieterB (view quieter : GroupView) : Bool :=
  decide (quieter.members = view.members) && decide (quieter.adminKeys = view.adminKeys)
    && quieter.presentKeys.all (fun key => decide (key ∈ view.presentKeys))

/-- Silence correspondence. -/
theorem quieter_corr (view quieter : GroupView) :
    Quieter view quieter ↔ quieterB view quieter = true := by
  simp only [Quieter, quieterB, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, and_assoc]

end Vote

end KelGroups

import Reactivegas.Trace

/-!
# Finite-history correspondence

A finite replay and reachability are not the same object. Nothing here decides
whether a state is reachable. Every definition validates **one supplied
history**; validating a history of a state never stands for deciding that no
other history of it exists, or that a state without a validated history is
unreachable.

Two validators, over two histories, with the starting premises checked by the
validator rather than assumed by a theorem:

* the integrated validator `historyRefusal` validates a supplied history of
  `Reactivegas.apply` steps: it starts from the empty chain, so the founding is
  a step like any other;
* the fixed-view validator `traceRefusal` validates a supplied `Trace` of
  `stepEvent` steps under one view: its initial state must be `State.empty` and
  its view must not contain `comuneId`.

An integrated history can change the view, so no bridge from the first to
`Reach` is claimed.

The corpora are histories of a writer who does not send what the rules refuse:
`writerHistoryRefusal` judges a stored step against `Reactivegas.written`, and
a history it validates is one of production states.
-/

namespace Reactivegas

open KelGroups.Sovereign (Action Assumptions Ident)

/-! ## Integrated histories -/

/-- One stored step of a supplied integrated history: the action, whether the
log of an identity it adds is hosted, what the server's clock read, whether it
counted (`accepted`), the complete aggregate stored after it and the membership
changes stored with it. Counting is not recording: what the server records is
told by the chain of the stored aggregate, which also grows with an action that
is recorded and counts for nothing. -/
structure HistoryStep where
  action : Action
  hosted : Bool
  now : Nat
  accepted : Bool
  state : KelGroups.GroupState State
  changes : List KelGroups.BaseChange
deriving DecidableEq

/-- A supplied integrated history: an initial aggregate and the steps. -/
structure History where
  initial : KelGroups.GroupState State
  steps : List HistoryStep
deriving DecidableEq

/-- The first reason the validator refuses a supplied integrated history. -/
inductive HistoryRefusal where
  | initialNotEmpty
  | appliedButStoredRefused (step : Nat)
  | refusedButStoredAccepted (step : Nat)
  | postStateDiffers (step : Nat)
  | changesDiffer (step : Nat)
deriving DecidableEq, Repr

/-- What an action brings to the group, as the changes the money is told: those
that fell due before it, then those it causes. -/
def changesOf (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (gs : KelGroups.GroupState State)
    (action : Action) : List KelGroups.BaseChange :=
  let brought := KelGroups.stepped (integration name auth C skew) gs.chain action
  (brought.passed ++ brought.caused).map
    (fun h => KelGroups.keyedChange name h.change)

/-- What one production step leaves: the aggregate, whether the action counted,
and the changes it brought. Every recorded action brings its changes, counted or
not; one kelgroups does not admit leaves the aggregate as it was and brings
none. -/
def stepResult (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (hosted : Ident → Bool) (now : Nat)
    (gs : KelGroups.GroupState State) (action : Action) :
    KelGroups.GroupState State × Bool × List KelGroups.BaseChange :=
  match Reactivegas.apply name auth C skew hosted now gs action with
  | some (next, .changed) => (next, true, changesOf name auth C skew gs action)
  | some (next, .applied) => (next, true, changesOf name auth C skew gs action)
  | some (next, .refused _) => (next, false, changesOf name auth C skew gs action)
  | some (next, .unreadable) => (next, false, changesOf name auth C skew gs action)
  | none => (gs, false, [])

/-- The hosting of the one identity an action can ask about. -/
def hostedBit (hosted : Ident → Bool) (action : Action) : Bool :=
  match action.payload with
  | .add x => hosted x
  | _ => true

/-- The step asks about no other identity than the one it adds. -/
theorem apply_hostedBit (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (hosted : Ident → Bool) (now : Nat)
    (gs : KelGroups.GroupState State) (action : Action) :
    Reactivegas.apply name auth C skew (fun _ => hostedBit hosted action) now
        gs action =
      Reactivegas.apply name auth C skew hosted now gs action := by
  have hmembership : ∀ (g : KelGroups.Sovereign.Group),
      KelGroups.Sovereign.membershipOk skew (fun _ => hostedBit hosted action) g
          action =
        KelGroups.Sovereign.membershipOk skew hosted g action := by
    intro g
    unfold KelGroups.Sovereign.membershipOk hostedBit
    cases action.payload <;> rfl
  have hadmits : KelGroups.Admits (integration name auth C skew)
        (fun _ => hostedBit hosted action) now gs.chain action ↔
      KelGroups.Admits (integration name auth C skew) hosted now gs.chain
        action := by
    unfold KelGroups.Admits KelGroups.Sovereign.groupOk
    simp only [integration, hmembership]
  unfold Reactivegas.apply KelGroups.admitAction
  simp only [hadmits]

/-- Why the supplied initial aggregate is not that of the empty chain; `none`
when it is. -/
def genesisRefusal (gs : KelGroups.GroupState State) : Option HistoryRefusal :=
  if gs = { chain := [], appFold := State.empty } then none else some .initialNotEmpty

/-- Why a stored step disagrees with what is expected of it; `none` when it
agrees. -/
def storedRefusal (i : Nat) (st : HistoryStep) (next : KelGroups.GroupState State)
    (accepted : Bool) (changes : List KelGroups.BaseChange) :
    Option HistoryRefusal :=
  if accepted && !st.accepted then some (.appliedButStoredRefused i)
  else if !accepted && st.accepted then some (.refusedButStoredAccepted i)
  else if st.state ≠ next then some (.postStateDiffers i)
  else if st.changes ≠ changes then some (.changesDiffer i)
  else none

/-- Nothing is refused exactly when the three stored values are the expected
ones. -/
theorem storedRefusal_none_iff (i : Nat) (st : HistoryStep)
    (next : KelGroups.GroupState State) (accepted : Bool)
    (changes : List KelGroups.BaseChange) :
    storedRefusal i st next accepted changes = none ↔
      st.state = next ∧ st.accepted = accepted ∧ st.changes = changes := by
  unfold storedRefusal
  cases accepted <;> cases st.accepted <;>
    by_cases h1 : st.state = next <;> by_cases h2 : st.changes = changes <;>
    simp [h1, h2]

/-- Validation of one stored step of a supplied history: why it disagrees with
`Reactivegas.apply` from the stored state before it; `none` when it agrees.
What each outcome of the production step asks to be stored is written here, not
taken from the function the corpora record with. -/
def stepRefusal (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (i : Nat)
    (gs : KelGroups.GroupState State) (st : HistoryStep) :
    Option HistoryRefusal :=
  match Reactivegas.apply name auth C skew (fun _ => st.hosted) st.now gs
      st.action with
  | some (next, .changed) =>
      storedRefusal i st next true (changesOf name auth C skew gs st.action)
  | some (next, .applied) =>
      storedRefusal i st next true (changesOf name auth C skew gs st.action)
  | some (next, .refused _) =>
      storedRefusal i st next false (changesOf name auth C skew gs st.action)
  | some (next, .unreadable) =>
      storedRefusal i st next false (changesOf name auth C skew gs st.action)
  | none => storedRefusal i st gs false []

/-- Validation of the steps of a supplied history: the first step that disagrees
with `Reactivegas.apply` when each is recomputed from the state before it. -/
def stepsRefusal (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) :
    Nat → KelGroups.GroupState State → List HistoryStep → Option HistoryRefusal
  | _, _, [] => none
  | i, gs, st :: rest =>
      match stepRefusal name auth C skew i gs st with
      | some r => some r
      | none => stepsRefusal name auth C skew (i + 1) st.state rest

/-- Validation of a supplied integrated history: the starting check, then every
step recomputed. `none` means the supplied history was validated; it says
nothing about any state that has no supplied history. -/
def historyRefusal (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (h : History) : Option HistoryRefusal :=
  match genesisRefusal h.initial with
  | some r => some r
  | none => stepsRefusal name auth C skew 0 h.initial h.steps

/-! ## A writer's history -/

/-- Why a stored step is not what a writer leaves who does not send what the
rules refuse; `none` when it is. -/
def writerStepRefusal (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (i : Nat)
    (gs : KelGroups.GroupState State) (st : HistoryStep) :
    Option HistoryRefusal :=
  match Reactivegas.written name auth C skew (fun _ => st.hosted) st.now gs
      st.action with
  | some (next, _) =>
      storedRefusal i st next true (changesOf name auth C skew gs st.action)
  | none => storedRefusal i st gs false []

/-- The first step a writer would not leave as stored. -/
def writerStepsRefusal (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) :
    Nat → KelGroups.GroupState State → List HistoryStep → Option HistoryRefusal
  | _, _, [] => none
  | i, gs, st :: rest =>
      match writerStepRefusal name auth C skew i gs st with
      | some r => some r
      | none => writerStepsRefusal name auth C skew (i + 1) st.state rest

/-- Validation of a supplied writer's history. -/
def writerHistoryRefusal (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (h : History) : Option HistoryRefusal :=
  match genesisRefusal h.initial with
  | some r => some r
  | none => writerStepsRefusal name auth C skew 0 h.initial h.steps

/-- The stored aggregates of a supplied history: the initial one, then each
step's stored post-state. -/
def storedStates (h : History) : List (KelGroups.GroupState State) :=
  h.initial :: h.steps.map (·.state)

/-- Every step with the stored aggregate before it. -/
def stepPairs : KelGroups.GroupState State → List HistoryStep →
    List (KelGroups.GroupState State × HistoryStep)
  | _, [] => []
  | gs, st :: rest => (gs, st) :: stepPairs st.state rest

/-- The aggregate a history ends on, given the aggregate it starts from. -/
def finalFrom : KelGroups.GroupState State → List HistoryStep →
    KelGroups.GroupState State
  | gs, [] => gs
  | _, st :: rest => finalFrom st.state rest

/-- The always-refuse authorization the replay sidecar names refuses every
backdonate. -/
theorem probeAuth_refuses (s : State) (w : Int) : probeAuth s w = false := rfl

/-- The start is checked, not assumed. -/
theorem genesisRefusal_none_iff (gs : KelGroups.GroupState State) :
    genesisRefusal gs = none ↔ gs = { chain := [], appFold := State.empty } := by
  unfold genesisRefusal
  split <;> simp [*]

section

variable (name : Ident → KelGroups.Key)
  (auth : BackdonateAuth) (C : Assumptions) (skew : Nat)

/-- One step the validator does not refuse says of the production step what it
did: a membership change and an applied event are stored as counted, a refused
or unreadable event as not counted, each with the chain it extended and the
changes it brought, and an action kelgroups does not admit as not counted, with
the state kept and no change. -/
theorem stepRefusal_none_outcome (i : Nat) (gs : KelGroups.GroupState State)
    (st : HistoryStep) (h : stepRefusal name auth C skew i gs st = none) :
    match Reactivegas.apply name auth C skew (fun _ => st.hosted) st.now gs st.action with
      | some (next, .changed) =>
          st.state = next ∧ st.accepted = true
            ∧ st.changes = changesOf name auth C skew gs st.action
      | some (next, .applied) =>
          st.state = next ∧ st.accepted = true
            ∧ st.changes = changesOf name auth C skew gs st.action
      | some (next, .refused _) =>
          st.state = next ∧ st.accepted = false
            ∧ st.changes = changesOf name auth C skew gs st.action
      | some (next, .unreadable) =>
          st.state = next ∧ st.accepted = false
            ∧ st.changes = changesOf name auth C skew gs st.action
      | none => st.state = gs ∧ st.accepted = false ∧ st.changes = [] := by
  unfold stepRefusal at h
  cases happ : Reactivegas.apply name auth C skew (fun _ => st.hosted) st.now gs st.action with
  | none =>
    rw [happ] at h
    exact (storedRefusal_none_iff ..).mp h
  | some pair =>
    obtain ⟨next, out⟩ := pair
    rw [happ] at h
    cases out <;> exact (storedRefusal_none_iff ..).mp h

/-- A step recorded from the production step itself is not refused. -/
theorem stepRefusal_of_apply_ok (i : Nat) (gs : KelGroups.GroupState State)
    (action : Action) (hosted : Bool) (now : Nat) :
    let res := stepResult name auth C skew (fun _ => hosted) now gs action
    stepRefusal name auth C skew i gs
      { action, hosted, now, accepted := res.2.1, state := res.1,
        changes := res.2.2 } = none := by
  intro res
  unfold stepRefusal
  simp only [res, stepResult]
  cases happ : Reactivegas.apply name auth C skew (fun _ => hosted) now gs action with
  | none => exact (storedRefusal_none_iff ..).mpr ⟨rfl, rfl, rfl⟩
  | some pair =>
    obtain ⟨next, out⟩ := pair
    cases out <;> exact (storedRefusal_none_iff ..).mpr ⟨rfl, rfl, rfl⟩

theorem historyRefusal_none (h : History) (hv : historyRefusal name auth C skew h = none) :
    genesisRefusal h.initial = none ∧
      stepsRefusal name auth C skew 0 h.initial h.steps = none := by
  unfold historyRefusal at hv
  cases hg : genesisRefusal h.initial with
  | some r => rw [hg] at hv; simp at hv
  | none => rw [hg] at hv; exact ⟨rfl, hv⟩

/-- A validated history starts from the empty chain. -/
theorem validated_genesis (h : History) (hv : historyRefusal name auth C skew h = none) :
    h.initial = { chain := [], appFold := State.empty } :=
  (genesisRefusal_none_iff h.initial).mp (historyRefusal_none name auth C skew h hv).1

theorem stepsRefusal_production :
    ∀ (steps : List HistoryStep) (i : Nat) (gs : KelGroups.GroupState State),
      ProductionHistory name auth C skew gs →
      stepsRefusal name auth C skew i gs steps = none →
      ∀ s ∈ steps.map (·.state), ProductionHistory name auth C skew s := by
  intro steps
  induction steps with
  | nil => intro i gs _ _ s hs; simp at hs
  | cons st rest ih =>
    intro i gs hp hr s hs
    unfold stepsRefusal at hr
    cases hst : stepRefusal name auth C skew i gs st with
    | some r => rw [hst] at hr; simp at hr
    | none =>
      rw [hst] at hr
      have hout := stepRefusal_none_outcome name auth C skew i gs st hst
      have hnext : ProductionHistory name auth C skew st.state := by
        cases happ : Reactivegas.apply name auth C skew (fun _ => st.hosted) st.now gs st.action with
        | none =>
          rw [happ] at hout
          rw [hout.1]
          exact hp
        | some pair =>
          obtain ⟨next, out⟩ := pair
          rw [happ] at hout
          have hadmit : ProductionHistory name auth C skew next :=
            KelGroups.History.admit hp _ _ _ happ
          cases out <;> (rw [hout.1]; exact hadmit)
      simp only [List.map_cons, List.mem_cons] at hs
      rcases hs with rfl | hs
      · exact hnext
      · exact ih (i + 1) st.state hnext hr s hs

theorem writerStepsRefusal_production :
    ∀ (steps : List HistoryStep) (i : Nat) (gs : KelGroups.GroupState State),
      ProductionHistory name auth C skew gs →
      writerStepsRefusal name auth C skew i gs steps = none →
      ∀ s ∈ steps.map (·.state), ProductionHistory name auth C skew s := by
  intro steps
  induction steps with
  | nil => intro i gs _ _ s hs; simp at hs
  | cons st rest ih =>
    intro i gs hp hr s hs
    unfold writerStepsRefusal at hr
    cases hst : writerStepRefusal name auth C skew i gs st with
    | some r => rw [hst] at hr; simp at hr
    | none =>
      rw [hst] at hr
      have hnext : ProductionHistory name auth C skew st.state := by
        unfold writerStepRefusal at hst
        cases happ : Reactivegas.written name auth C skew (fun _ => st.hosted)
            st.now gs st.action with
        | none =>
          rw [happ] at hst
          rw [((storedRefusal_none_iff ..).mp hst).1]
          exact hp
        | some pair =>
          obtain ⟨next, out⟩ := pair
          rw [happ] at hst
          rw [((storedRefusal_none_iff ..).mp hst).1]
          exact KelGroups.History.admit hp _ _ _ (written_is_apply happ)
      simp only [List.map_cons, List.mem_cons] at hs
      rcases hs with rfl | hs
      · exact hnext
      · exact ih (i + 1) st.state hnext hr s hs

/-- Every aggregate a validated writer's history stores is a production
history. -/
theorem writer_history_is_production (h : History)
    (hv : writerHistoryRefusal name auth C skew h = none) :
    ∀ gs ∈ storedStates h, ProductionHistory name auth C skew gs := by
  intro gs hgs
  unfold writerHistoryRefusal at hv
  cases hg : genesisRefusal h.initial with
  | some r => rw [hg] at hv; simp at hv
  | none =>
    rw [hg] at hv
    have hstart : ProductionHistory name auth C skew h.initial := by
      rw [(genesisRefusal_none_iff h.initial).mp hg]
      exact KelGroups.History.empty
    simp only [storedStates, List.mem_cons] at hgs
    rcases hgs with rfl | hgs
    · exact hstart
    · exact writerStepsRefusal_production name auth C skew h.steps 0 h.initial
        hstart hv gs hgs

/-- Every aggregate a validated history stores, the initial one included, is a
production history. -/
theorem validated_is_production (h : History)
    (hv : historyRefusal name auth C skew h = none) :
    ∀ gs ∈ storedStates h, ProductionHistory name auth C skew gs := by
  intro gs hgs
  have hstart : ProductionHistory name auth C skew h.initial := by
    rw [validated_genesis name auth C skew h hv]
    exact KelGroups.History.empty
  simp only [storedStates, List.mem_cons] at hgs
  rcases hgs with rfl | hgs
  · exact hstart
  · exact stepsRefusal_production name auth C skew h.steps 0 h.initial hstart
      (historyRefusal_none name auth C skew h hv).2 gs hgs

theorem stepsRefusal_outcome :
    ∀ (steps : List HistoryStep) (i : Nat) (gs : KelGroups.GroupState State),
      stepsRefusal name auth C skew i gs steps = none →
      ∀ p ∈ stepPairs gs steps,
        match Reactivegas.apply name auth C skew (fun _ => p.2.hosted) p.2.now p.1 p.2.action with
      | some (next, .changed) =>
          p.2.state = next ∧ p.2.accepted = true
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | some (next, .applied) =>
          p.2.state = next ∧ p.2.accepted = true
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | some (next, .refused _) =>
          p.2.state = next ∧ p.2.accepted = false
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | some (next, .unreadable) =>
          p.2.state = next ∧ p.2.accepted = false
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | none => p.2.state = p.1 ∧ p.2.accepted = false ∧ p.2.changes = [] := by
  intro steps
  induction steps with
  | nil => intro i gs _ p hp; simp [stepPairs] at hp
  | cons st rest ih =>
    intro i gs hr p hp
    unfold stepsRefusal at hr
    cases hst : stepRefusal name auth C skew i gs st with
    | some r => rw [hst] at hr; simp at hr
    | none =>
      rw [hst] at hr
      simp only [stepPairs, List.mem_cons] at hp
      rcases hp with rfl | hp
      · exact stepRefusal_none_outcome name auth C skew i gs st hst
      · exact ih (i + 1) st.state hr p hp

/-- In a validated history every step says of the production step, taken from
its stored predecessor, what that step did. -/
theorem validated_step_outcome (h : History)
    (hv : historyRefusal name auth C skew h = none) :
    ∀ p ∈ stepPairs h.initial h.steps,
      match Reactivegas.apply name auth C skew (fun _ => p.2.hosted) p.2.now p.1 p.2.action with
      | some (next, .changed) =>
          p.2.state = next ∧ p.2.accepted = true
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | some (next, .applied) =>
          p.2.state = next ∧ p.2.accepted = true
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | some (next, .refused _) =>
          p.2.state = next ∧ p.2.accepted = false
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | some (next, .unreadable) =>
          p.2.state = next ∧ p.2.accepted = false
            ∧ p.2.changes = changesOf name auth C skew p.1 p.2.action
      | none => p.2.state = p.1 ∧ p.2.accepted = false ∧ p.2.changes = [] :=
  stepsRefusal_outcome name auth C skew h.steps 0 h.initial
    (historyRefusal_none name auth C skew h hv).2

theorem finalFrom_append_singleton :
    ∀ (xs : List HistoryStep) (gs : KelGroups.GroupState State) (y : HistoryStep),
      finalFrom gs (xs ++ [y]) = y.state := by
  intro xs
  induction xs with
  | nil => intro gs y; simp [finalFrom]
  | cons x xs ih => intro gs y; simp [finalFrom, ih]

theorem stepsRefusal_append :
    ∀ (xs ys : List HistoryStep) (i : Nat) (gs : KelGroups.GroupState State),
      stepsRefusal name auth C skew i gs xs = none →
      stepsRefusal name auth C skew (i + xs.length) (finalFrom gs xs) ys = none →
      stepsRefusal name auth C skew i gs (xs ++ ys) = none := by
  intro xs
  induction xs with
  | nil => intro ys i gs _ h2; simpa [finalFrom] using h2
  | cons x xs ih =>
    intro ys i gs h1 h2
    unfold stepsRefusal at h1 ⊢
    cases hx : stepRefusal name auth C skew i gs x with
    | some r => rw [hx] at h1; simp at h1
    | none =>
      rw [hx] at h1
      simp only [List.cons_append]
      rw [hx]
      refine ih ys (i + 1) x.state h1 ?_
      have : i + (x :: xs).length = i + 1 + xs.length := by simp; omega
      rw [this] at h2
      simpa [finalFrom] using h2

/-- Every aggregate that is a production history is the final stored state of
some supplied history the validator accepts, under the same naming, threshold,
authorization and assumptions. -/
theorem production_has_validated_witness {gs : KelGroups.GroupState State}
    (hp : ProductionHistory name auth C skew gs) :
    ∃ h : History, historyRefusal name auth C skew h = none ∧
      finalFrom h.initial h.steps = gs := by
  induction hp with
  | empty =>
    refine ⟨{ initial := { chain := [], appFold := State.empty }, steps := [] }, ?_, rfl⟩
    simp [historyRefusal, genesisRefusal, stepsRefusal]
  | @admit prior next out _ hosted now action happ ih =>
    obtain ⟨h, hv, hfinal⟩ := ih
    obtain ⟨hg, hs⟩ := historyRefusal_none name auth C skew h hv
    have happ' : Reactivegas.apply name auth C skew
        (fun _ => hostedBit hosted action) now prior action = some (next, out) := by
      rw [apply_hostedBit]
      exact happ
    let res := stepResult name auth C skew (fun _ => hostedBit hosted action) now prior action
    have hres : res.1 = next := by
      simp only [res, stepResult, happ']
      cases out <;> rfl
    refine ⟨{ h with steps := h.steps ++
      [{ action, hosted := hostedBit hosted action, now,
         accepted := res.2.1, state := res.1, changes := res.2.2 }] }, ?_, ?_⟩
    · unfold historyRefusal
      simp only [hg]
      refine stepsRefusal_append name auth C skew h.steps _ 0 h.initial hs ?_
      rw [hfinal]
      have hstep := stepRefusal_of_apply_ok name auth C skew (0 + h.steps.length) prior action
        (hostedBit hosted action) now
      simp only at hstep
      simp only [stepsRefusal, res, hstep]
    · rw [finalFrom_append_singleton]
      exact hres

end

/-! ## Fixed-view histories -/

/-- The first reason the validator refuses a supplied fixed-view trace. -/
inductive TraceRefusal where
  | comuneInView
  | initialNotEmpty
  | inputDiffers (step : Nat)
  | storedAppliedButRefused (step : Nat)
  | storedRefusedButApplied (step : Nat)
  | postStateDiffers (step : Nat)
  | claimDiffers (step : Nat)
deriving DecidableEq, Repr

/-- The state after a stored step: the stored post-state of an applied step, the
unchanged predecessor of a refused one. -/
def traceNext (cur : State) (st : TraceStep) : State :=
  match st.result with
  | .applied s => s
  | .refused _ => cur

/-- Validation of one stored step of a supplied trace: why it disagrees with
`stepDetailed` under the view from the state before it; `none` when it agrees. -/
def traceStepRefusal (view : KelGroups.GroupView) (auth : BackdonateAuth) (i : Nat)
    (cur : State) (st : TraceStep) : Option TraceRefusal :=
  if st.input ≠ cur then some (.inputDiffers i)
  else
    match st.result, stepDetailed view cur st.event auth with
    | .applied stored, .applied actual =>
        if stored = actual then none else some (.postStateDiffers i)
    | .refused claim, .refused g =>
        if claim = guardClaim g then none else some (.claimDiffers i)
    | .applied _, .refused _ => some (.storedAppliedButRefused i)
    | .refused _, .applied _ => some (.storedRefusedButApplied i)

/-- Validation of the steps of a supplied trace: the first step that disagrees
with `stepDetailed` when each is recomputed from the state before it. -/
def traceStepsRefusal (view : KelGroups.GroupView) (auth : BackdonateAuth) :
    Nat → State → List TraceStep → Option TraceRefusal
  | _, _, [] => none
  | i, cur, st :: rest =>
      match traceStepRefusal view auth i cur st with
      | some r => some r
      | none => traceStepsRefusal view auth (i + 1) (traceNext cur st) rest

/-- Validation of a supplied fixed-view trace: the view must not contain
`comuneId`, the initial state must be `State.empty`, then every step is
recomputed. `Trace.initial` may be arbitrary, `Reach.boot` may not. -/
def traceRefusal (view : KelGroups.GroupView) (auth : BackdonateAuth)
    (t : Trace) : Option TraceRefusal :=
  if KelGroups.GroupView.isMember comuneId view then some .comuneInView
  else if t.initial ≠ State.empty then some .initialNotEmpty
  else traceStepsRefusal view auth 0 t.initial t.steps

/-- The states a supplied trace passes through: the initial one, then the state
after each step. -/
def traceStates : State → List TraceStep → List State
  | cur, [] => [cur]
  | cur, st :: rest => cur :: traceStates (traceNext cur st) rest

/-- Every step with the state before it. -/
def tracePairs : State → List TraceStep → List (State × TraceStep)
  | _, [] => []
  | cur, st :: rest => (cur, st) :: tracePairs (traceNext cur st) rest

/-- The state a trace ends on, given the state it starts from. -/
def traceFinal : State → List TraceStep → State
  | cur, [] => cur
  | cur, st :: rest => traceFinal (traceNext cur st) rest

theorem traceStepRefusal_none_outcome (view : KelGroups.GroupView) (auth : BackdonateAuth)
    (i : Nat) (cur : State) (st : TraceStep)
    (h : traceStepRefusal view auth i cur st = none) :
    st.input = cur ∧
    (match st.result with
      | .applied s' => stepEvent view cur st.event auth = some s'
      | .refused _ => stepEvent view cur st.event auth = none) := by
  unfold traceStepRefusal at h
  by_cases hin : st.input = cur
  · refine ⟨hin, ?_⟩
    simp only [hin, ne_eq, not_true_eq_false, if_false] at h
    unfold stepDetailed at h
    cases hse : stepEvent view cur st.event auth with
    | none =>
        rw [hse] at h
        cases hr : st.result <;> simp_all
    | some s' =>
        rw [hse] at h
        cases hr : st.result with
        | applied stored => simp_all
        | refused c => simp_all
  · simp [hin] at h

theorem traceStepsRefusal_reaches (view : KelGroups.GroupView) (auth : BackdonateAuth) :
    ∀ (steps : List TraceStep) (i : Nat) (cur : State),
      Reach view auth cur → traceStepsRefusal view auth i cur steps = none →
      ∀ s ∈ traceStates cur steps, Reach view auth s := by
  intro steps
  induction steps with
  | nil => intro i cur hr _ s hs; simp [traceStates] at hs; subst hs; exact hr
  | cons st rest ih =>
    intro i cur hr hv s hs
    unfold traceStepsRefusal at hv
    cases hst : traceStepRefusal view auth i cur st with
    | some r => rw [hst] at hv; simp at hv
    | none =>
      rw [hst] at hv
      have hout := traceStepRefusal_none_outcome view auth i cur st hst
      have hnext : Reach view auth (traceNext cur st) := by
        unfold traceNext
        cases hr' : st.result with
        | applied s' =>
            rw [hr'] at hout
            exact Reach.trans hr hout.2
        | refused _ => exact hr
      simp only [traceStates, List.mem_cons] at hs
      rcases hs with rfl | hs
      · exact hr
      · exact ih (i + 1) (traceNext cur st) hnext hv s hs

theorem traceStepsRefusal_outcome (view : KelGroups.GroupView) (auth : BackdonateAuth) :
    ∀ (steps : List TraceStep) (i : Nat) (cur : State),
      traceStepsRefusal view auth i cur steps = none →
      ∀ p ∈ tracePairs cur steps, p.2.input = p.1 ∧
        match p.2.result with
        | .applied s' => stepEvent view p.1 p.2.event auth = some s'
        | .refused _ => stepEvent view p.1 p.2.event auth = none := by
  intro steps
  induction steps with
  | nil => intro i cur _ p hp; simp [tracePairs] at hp
  | cons st rest ih =>
    intro i cur hv p hp
    unfold traceStepsRefusal at hv
    cases hst : traceStepRefusal view auth i cur st with
    | some r => rw [hst] at hv; simp at hv
    | none =>
      rw [hst] at hv
      simp only [tracePairs, List.mem_cons] at hp
      rcases hp with rfl | hp
      · exact traceStepRefusal_none_outcome view auth i cur st hst
      · exact ih (i + 1) (traceNext cur st) hv p hp

theorem traceRefusal_none (view : KelGroups.GroupView) (auth : BackdonateAuth) (t : Trace)
    (h : traceRefusal view auth t = none) :
    KelGroups.GroupView.isMember comuneId view = false ∧ t.initial = State.empty ∧
      traceStepsRefusal view auth 0 t.initial t.steps = none := by
  unfold traceRefusal at h
  by_cases hm : KelGroups.GroupView.isMember comuneId view = true
  · simp [hm] at h
  · by_cases hi : t.initial = State.empty
    · rw [if_neg hm, if_neg (fun hne => hne hi)] at h
      exact ⟨by simpa using hm, hi, h⟩
    · simp [hm, hi] at h

/-- For every view and authorization: a validated trace passes only through
states satisfying `Reach view auth`, and every step is the `stepEvent` outcome
from the state before it. -/
theorem fixedView_validated_reaches (view : KelGroups.GroupView)
    (auth : BackdonateAuth) (t : Trace) (hv : traceRefusal view auth t = none) :
    (∀ s ∈ traceStates t.initial t.steps, Reach view auth s) ∧
    (∀ p ∈ tracePairs t.initial t.steps, p.2.input = p.1 ∧
      match p.2.result with
      | .applied s' => stepEvent view p.1 p.2.event auth = some s'
      | .refused _ => stepEvent view p.1 p.2.event auth = none) := by
  obtain ⟨hm, hi, hs⟩ := traceRefusal_none view auth t hv
  have hboot : Reach view auth t.initial := by
    rw [hi]
    exact Reach.boot (by simp [comune_not_a_member, hm])
  exact ⟨traceStepsRefusal_reaches view auth t.steps 0 t.initial hboot hs,
    traceStepsRefusal_outcome view auth t.steps 0 t.initial hs⟩

theorem traceFinal_append_singleton :
    ∀ (xs : List TraceStep) (cur : State) (y : TraceStep),
      traceFinal cur (xs ++ [y]) = traceNext (traceFinal cur xs) y := by
  intro xs
  induction xs with
  | nil => intro cur y; simp [traceFinal]
  | cons x xs ih => intro cur y; simp [traceFinal, ih]

theorem traceStepsRefusal_append (view : KelGroups.GroupView) (auth : BackdonateAuth) :
    ∀ (xs ys : List TraceStep) (i : Nat) (cur : State),
      traceStepsRefusal view auth i cur xs = none →
      traceStepsRefusal view auth (i + xs.length) (traceFinal cur xs) ys = none →
      traceStepsRefusal view auth i cur (xs ++ ys) = none := by
  intro xs
  induction xs with
  | nil => intro ys i cur _ h2; simpa [traceFinal] using h2
  | cons x xs ih =>
    intro ys i cur h1 h2
    unfold traceStepsRefusal at h1 ⊢
    cases hx : traceStepRefusal view auth i cur x with
    | some r => rw [hx] at h1; simp at h1
    | none =>
      rw [hx] at h1
      simp only [List.cons_append]
      rw [hx]
      refine ih ys (i + 1) (traceNext cur x) h1 ?_
      have : i + (x :: xs).length = i + 1 + xs.length := by simp; omega
      rw [this] at h2
      simpa [traceFinal] using h2

/-- Every state satisfying `Reach view auth` is the final state of some supplied
trace the validator accepts under that view and authorization. -/
theorem reach_has_fixedView_witness (view : KelGroups.GroupView)
    (auth : BackdonateAuth) {s : State} (hr : Reach view auth s) :
    ∃ t : Trace, traceRefusal view auth t = none ∧ traceFinal t.initial t.steps = s := by
  induction hr with
  | boot h =>
    have hm : KelGroups.GroupView.isMember comuneId view = false := by
      simpa [comune_not_a_member] using h
    refine ⟨⟨"reactivegas.trace", 1, State.empty, []⟩, ?_, rfl⟩
    simp [traceRefusal, hm, traceStepsRefusal]
  | @trans s e s' _ hstep ih =>
    obtain ⟨t, hv, hfinal⟩ := ih
    obtain ⟨hm, hi, hs⟩ := traceRefusal_none view auth t hv
    refine ⟨{ t with steps := t.steps ++ [{ input := s, event := e, result := .applied s' }] }, ?_, ?_⟩
    · unfold traceRefusal
      simp only [hm, hi, ne_eq, not_true_eq_false, if_false, Bool.false_eq_true]
      rw [hi] at hs
      refine traceStepsRefusal_append view auth t.steps _ 0 State.empty hs ?_
      rw [← hi, hfinal]
      simp [traceStepsRefusal, traceStepRefusal, stepDetailed, hstep]
    · simp [traceFinal_append_singleton, traceNext]

/-- A trace whose initial state is not `State.empty` is refused. -/
theorem traceRefusal_initial_not_empty (view : KelGroups.GroupView)
    (auth : BackdonateAuth) (t : Trace) (h : t.initial ≠ State.empty) :
    traceRefusal view auth t ≠ none := by
  intro hv
  exact h (traceRefusal_none view auth t hv).2.1

/-- A trace under a view that contains `comuneId` is refused. -/
theorem traceRefusal_comune_in_view (view : KelGroups.GroupView)
    (auth : BackdonateAuth) (t : Trace)
    (h : KelGroups.GroupView.isMember comuneId view = true) :
    traceRefusal view auth t ≠ none := by
  intro hv
  have := (traceRefusal_none view auth t hv).1
  rw [h] at this
  exact Bool.noConfusion this

end Reactivegas

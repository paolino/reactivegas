import Lean
import Reactivegas.Predicates
import GroupContract.Invariants
import GroupContract.Vote.Invariants

variable {view : KelGroups.GroupView}
variable {auth : BackdonateAuth}

/-!
# Invariants and preservation theorems

The flagship is `conservation_preserved` (L6): every successful event
preserves `Σ casse − Σ conti − Σ open escrow = 0`. Each documented law
(L1–L8) gets at least one machine-checked theorem; L7 proves solvency:
the guards reject every overdrawing debit, so `insolvent` is
unreachable from boot (`reach_solvent`, `not_insolvent_of_reach`).
-/

/-! ### Proof helpers -/

/-- Inversion through one `do`-bind of the step function. -/
theorem option_bind_inv {α β : Type} {o : Option α} {f : α → Option β} {b : β}
    (h : o.bind f = some b) : ∃ x, o = some x ∧ f x = some b := by
  cases o with
  | none => cases h
  | some x => exact ⟨x, rfl, h⟩

/-- A passing demand forces its Boolean condition. -/
theorem demand_eq_true_of_some {b : Bool} (h : demand b = some ()) : b = true := by
  unfold demand at h
  split at h
  · next hb => exact hb
  · cases h

/-- A failing demand has a non-true condition. -/
theorem demand_none_of_ne_true {b : Bool} (h : ¬(b = true)) : demand b = none := by
  unfold demand
  split
  · next hb => exact absurd hb h
  · rfl

/-- From `(!b) = true` conclude `b = false`. -/
private theorem bool_not_true {b : Bool} (h : (!b) = true) : b = false := by
  cases b with
  | false => rfl
  | true => exact Bool.noConfusion h

/-- Left conjunct of a passing Boolean conjunction. -/
private theorem bool_and_left {b₁ b₂ : Bool} (h : (b₁ && b₂) = true) : b₁ = true := by
  cases hb : b₁ with
  | true => rfl
  | false => rw [hb] at h; exact Bool.noConfusion h

/-- Right conjunct of a passing Boolean conjunction. -/
private theorem bool_and_right {b₁ b₂ : Bool} (h : (b₁ && b₂) = true) : b₂ = true := by
  cases hb : b₂ with
  | true => rfl
  | false => cases b₁ <;> rw [hb] at h <;> exact Bool.noConfusion h

/-- An empty-flagged list is the empty list. -/
private theorem eq_nil_of_isEmpty {α : Type} {l : List α} (h : l.isEmpty = true) :
    l = [] := by
  cases l with
  | nil => rfl
  | cons a t => exact Bool.noConfusion h

/-- Collections left behind by stripping `u` never name `u` as referente. -/
theorem stripCollections_referente_ne (u : KelGroups.Key) (cols : List Collection) :
    ∀ c ∈ (stripCollections u cols).1, c.referente ≠ u := by
  induction cols with
  | nil => intro c hc; cases hc
  | cons x t ih =>
    simp only [stripCollections]
    split
    · next _ => dsimp only; intro c hc; exact ih c hc
    · next hx =>
      dsimp only
      intro c hc
      rcases List.mem_cons.mp hc with hc' | hc'
      · subst hc'; exact hx
      · exact ih c hc'

private theorem pullCollection_mem_lemma {c : CollId} :
    ∀ (cols : List Collection) (x : Collection) (rest : List Collection),
      pullCollection c cols = some (x, rest) → x ∈ cols := by
  intro cols
  induction cols with
  | nil => intro x rest h; cases h
  | cons z t ih =>
    intro x rest h
    rw [pullCollection] at h
    split at h
    · next hz =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact List.mem_cons_self ..
    · next hz =>
      cases hx : pullCollection c t with
      | none => rw [hx] at h; cases h
      | some w =>
        obtain ⟨y', rest'⟩ := w
        rw [hx] at h
        simp only [Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨hy, hr⟩ := h
        subst hy
        subst hr
        exact List.mem_cons_of_mem _ (ih y' rest' hx)

/-- The pulled collection was a member of the original list. -/
theorem pullCollection_mem {c : CollId} {cols : List Collection} {x : Collection}
    {rest : List Collection} (h : pullCollection c cols = some (x, rest)) :
    x ∈ cols :=
  pullCollection_mem_lemma cols x rest h

/-- `pullCollection` is deterministic: same input, same output pair. -/
private theorem pullCollection_det {c : CollId} {cols : List Collection}
    {p₁ p₂ : Collection × List Collection}
    (h1 : pullCollection c cols = some p₁) (h2 : pullCollection c cols = some p₂) :
    p₁ = p₂ := by
  rw [h1] at h2
  simpa using h2

/-- Pointwise user absence from a failed membership scan. -/
theorem user_absent_of_any_false {u : KelGroups.Key} {l : List Pledge}
    (h : l.any (fun p => p.user == u) = false) : ∀ p ∈ l, p.user ≠ u := by
  intro p hp
  intro hpu
  have ht : l.any (fun p => p.user == u) = true :=
    List.any_eq_true.mpr ⟨p, hp, by simp [hpu]⟩
  rw [h] at ht
  exact Bool.noConfusion ht

/-- Folding `bump _ _ w` over a user list raises the total by `w` per
user. -/
private theorem sumBal_foldl_bump :
    ∀ (l : List KelGroups.Key) (m : List (KelGroups.Key × Int)) (w : Int),
      sumBal (l.foldl (fun acc u => bump acc u w) m) =
        sumBal m + w * (l.length : Int) := by
  intro l
  induction l with
  | nil =>
    intro m w
    simp [sumBal]
  | cons x t ih =>
    intro m w
    simp [List.foldl]
    rw [ih, bump_sum]
    rw [Int.mul_add, Int.mul_one]
    omega

/-! ### Guard inversions -/

/-- Decompose the pledge guard into its conjuncts. -/
theorem pledge_guard_inv {s : State} {a u : KelGroups.Key} {col : Collection} {v : Int}
    (h : (a == u && KelGroups.GroupView.isMember u view &&
      !(col.accepted.any (fun p => p.user == u)) &&
      !(col.pending.any (fun p => p.user == u)) &&
      decide (0 < v) && decide (bal s.conti u ≥ v)) = true) :
    a = u ∧ KelGroups.GroupView.isMember u view = true ∧
      col.accepted.any (fun p => p.user == u) = false ∧
      col.pending.any (fun p => p.user == u) = false ∧
      0 < v ∧ bal s.conti u ≥ v := by
  have hv2 : decide (bal s.conti u ≥ v) = true := bool_and_right h
  have hv1 : decide (0 < v) = true := bool_and_right (bool_and_left h)
  have hn2 := bool_and_right (bool_and_left (bool_and_left h))
  have hn1 := bool_and_right (bool_and_left (bool_and_left (bool_and_left h)))
  have hAB := bool_and_left (bool_and_left (bool_and_left (bool_and_left h)))
  exact ⟨beq_iff_eq.mp (bool_and_left hAB), bool_and_right hAB, bool_not_true hn1, bool_not_true hn2,
    decide_eq_true_iff.mp hv1, decide_eq_true_iff.mp hv2⟩

/-- Decompose the accept/refuse/correct guard. -/
theorem auth_referente_guard_inv {a : KelGroups.Key} {col : Collection}
    (h : (isResponsabile view a && col.referente == a) = true) :
    isResponsabile view a = true ∧ col.referente = a :=
  ⟨bool_and_left h, beq_iff_eq.mp (bool_and_right h)⟩

/-- Decompose the positive-closure guard. -/
theorem close_guard_inv {a : KelGroups.Key} {col : Collection}
    (h : (isResponsabile view a && col.referente == a && col.permitted &&
      col.pending.isEmpty) = true) :
    isResponsabile view a = true ∧ col.referente = a ∧ col.permitted ∧ col.pending = [] :=
  ⟨bool_and_left (bool_and_left (bool_and_left h)),
    beq_iff_eq.mp (bool_and_right (bool_and_left (bool_and_left h))),
    bool_and_right (bool_and_left h),
    eq_nil_of_isEmpty (bool_and_right h)⟩

/-- Decompose the failure-closure guard. -/
theorem fail_guard_inv {a : KelGroups.Key} {col : Collection}
    (h : (isResponsabile view a && col.referente == a && col.pending.isEmpty) = true) :
    isResponsabile view a = true ∧ col.referente = a ∧ col.pending = [] :=
  ⟨bool_and_left (bool_and_left h),
    beq_iff_eq.mp (bool_and_right (bool_and_left h)),
    eq_nil_of_isEmpty (bool_and_right h)⟩

/-! ### Event inversions -/

theorem step_grant_inv {s s' : State} {a : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.grantPermission a c) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧
      isResponsabile view a = true ∧
      s' = { s with collections := { col with permitted := true } :: rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
  refine ⟨col, rest, hw1, ?_, ?_⟩
  · exact demand_eq_true_of_some hdem
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

theorem step_deny_inv {s s' : State} {a : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.denyPermission a c) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧
      isResponsabile view a = true ∧
      s' = { s with
        conti := refundAll s.conti (toPayees view (col.accepted ++ col.pending)),
        collections := rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
  refine ⟨col, rest, hw1, ?_, ?_⟩
  · exact demand_eq_true_of_some hdem
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

@[simp] theorem placePledge_id (col : Collection) (u : KelGroups.Key) (v : Int) :
    (placePledge col u v).id = col.id := by
  unfold placePledge; split <;> rfl

@[simp] theorem placePledge_referente (col : Collection) (u : KelGroups.Key) (v : Int) :
    (placePledge col u v).referente = col.referente := by
  unfold placePledge; split <;> rfl

/-- What the buyer pledges in their own purchase is accepted at once, and
nothing of it waits. -/
theorem placePledge_own {col : Collection} {u : KelGroups.Key} (own : col.referente = u)
    (v : Int) : (placePledge col u v).accepted = ⟨u, v⟩ :: col.accepted
      ∧ (placePledge col u v).pending = col.pending := by
  simp [placePledge, own]

/-- What anybody else pledges waits for the buyer. -/
theorem placePledge_other {col : Collection} {u : KelGroups.Key} (other : col.referente ≠ u)
    (v : Int) : (placePledge col u v).accepted = col.accepted
      ∧ (placePledge col u v).pending = ⟨u, v⟩ :: col.pending := by
  simp [placePledge, other]

/-- Wherever a new pledge goes, it is the only row that is added. -/
theorem placePledge_rows (col : Collection) (u : KelGroups.Key) (v : Int) :
    ((placePledge col u v).accepted ++ (placePledge col u v).pending).Perm
      (⟨u, v⟩ :: (col.accepted ++ col.pending)) := by
  unfold placePledge
  split
  · exact .refl _
  · exact List.perm_middle

theorem placePledge_escrow (col : Collection) (u : KelGroups.Key) (v : Int) :
    escrowOf (placePledge col u v) = escrowOf col + v := by
  unfold placePledge
  split <;> simp only [escrowOf, sumPledges] <;> omega

theorem step_pledge_inv {s s' : State} {a u : KelGroups.Key} {c : CollId} {v : Int}
    (hstep : stepEvent view s (.pledge a u c v) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧
      (a == u && KelGroups.GroupView.isMember u view &&
          !(col.accepted.any (fun p => p.user == u)) &&
          !(col.pending.any (fun p => p.user == u)) &&
          decide (0 < v) && decide (bal s.conti u ≥ v)) =
        true ∧
      ¬ stalled s ∧
      s' = { s with
        conti := bump s.conti u (-v),
        collections := placePledge col u v :: rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
  refine ⟨col, rest, hw1, ?_, ?_, ?_⟩
  · exact bool_and_left (demand_eq_true_of_some hdem)
  · simpa using bool_and_right (demand_eq_true_of_some hdem)
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

theorem step_accept_inv {s s' : State} {a u : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.acceptPledge a u c) auth = some s') :
    ∃ col rest v pend',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.pending = some (v, pend') ∧
      (isResponsabile view a && col.referente == a) = true ∧
      ¬ stalled s ∧
      s' = { s with collections :=
        { col with pending := pend', accepted := ⟨u, v⟩ :: col.accepted } :: rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨w2, hw3, hw4⟩ := option_bind_inv hw2
  obtain ⟨v, pend'⟩ := w2
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw4
  refine ⟨col, rest, v, pend', hw1, hw3, ?_, ?_, ?_⟩
  · exact bool_and_left (demand_eq_true_of_some hdem)
  · simpa using bool_and_right (demand_eq_true_of_some hdem)
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

/-- A successful refusal is in exactly one of two regimes: the pledge of `u` waits
and the buyer refuses it, or nothing of `u` waits and `u` is the buyer, who takes
their own accepted pledge out. -/
theorem step_refuse_cases {s s' : State} {a u : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.refusePledge a u c) auth = some s') :
    (∃ col rest v pend',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.pending = some (v, pend') ∧
      (isResponsabile view a && col.referente == a) = true ∧
      s' = { s with
        conti := bump s.conti (payee view u) v,
        collections := { col with pending := pend' } :: rest }) ∨
    (∃ col rest v acc',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.pending = none ∧
      splitUser u col.accepted = some (v, acc') ∧
      (isResponsabile view a && col.referente == a && a == u) = true ∧
      s' = { s with
        conti := bump s.conti (payee view u) v,
        collections := { col with accepted := acc' } :: rest }) := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  cases hsp : splitUser u col.pending with
  | some w =>
    obtain ⟨v, pend'⟩ := w
    simp only [hsp] at hw2
    obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
    refine Or.inl ⟨col, rest, v, pend', hw1, hsp, ?_, ?_⟩
    · exact demand_eq_true_of_some hdem
    · simp only [pure, Option.some.injEq] at hx
      exact hx.symm
  | none =>
    simp only [hsp] at hw2
    obtain ⟨w2, hw3, hw4⟩ := option_bind_inv hw2
    obtain ⟨v, acc'⟩ := w2
    obtain ⟨_, hdem, hx⟩ := option_bind_inv hw4
    refine Or.inr ⟨col, rest, v, acc', hw1, hsp, hw3, ?_, ?_⟩
    · exact demand_eq_true_of_some hdem
    · simp only [pure, Option.some.injEq] at hx
      exact hx.symm

/-- Inversion of a successful refusal of a pledge that waits (the regime the
hypothesis `hpend` names): the buyer refuses it, and the whole of it goes back. -/
theorem step_refuse_inv {s s' : State} {a u : KelGroups.Key} {c : CollId}
    (hpend : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      ∃ w, splitUser u col.pending = some w)
    (hstep : stepEvent view s (.refusePledge a u c) auth = some s') :
    ∃ col rest v pend',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.pending = some (v, pend') ∧
      (isResponsabile view a && col.referente == a) = true ∧
      s' = { s with
        conti := bump s.conti (payee view u) v,
        collections := { col with pending := pend' } :: rest } := by
  rcases step_refuse_cases hstep with h | ⟨col, rest, _, _, hpull, hsp, _⟩
  · exact h
  · obtain ⟨w, hw⟩ := hpend col rest hpull
    rw [hsp] at hw
    cases hw

/-- A successful correction is in exactly one of two regimes, decided by the
accepted list first: the pledge of `u` is accepted (the referente corrects it),
or `u` has no accepted row and the pending pledge of `u` is corrected by its
owner, a zero correction removing the row. -/
theorem step_correct_cases {s s' : State} {a u : KelGroups.Key} {c : CollId} {v' : Int}
    (hstep : stepEvent view s (.correctPledge a u c v') auth = some s') :
    (∃ col rest v acc',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.accepted = some (v, acc') ∧
      (isResponsabile view a && col.referente == a &&
          decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0)) =
        true ∧
      s' = { s with
        conti := bump s.conti (payee view u) (v - v'),
        collections := { col with accepted := ⟨u, v'⟩ :: acc' } :: rest }) ∨
    (∃ col rest v pend',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.accepted = none ∧
      splitUser u col.pending = some (v, pend') ∧
      (a == u && decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0)) = true ∧
      s' = { s with
        conti := bump s.conti (payee view u) (v - v'),
        collections :=
          { col with pending := if v' = 0 then pend' else ⟨u, v'⟩ :: pend' } :: rest }) := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  cases hsp : splitUser u col.accepted with
  | some w =>
    obtain ⟨v, acc'⟩ := w
    simp only [hsp] at hw2
    obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
    left
    refine ⟨col, rest, v, acc', hw1, hsp, ?_, ?_⟩
    · exact demand_eq_true_of_some hdem
    · simp only [pure, Option.some.injEq] at hx
      exact hx.symm
  | none =>
    simp only [hsp] at hw2
    obtain ⟨w2, hw3, hw4⟩ := option_bind_inv hw2
    obtain ⟨v, pend'⟩ := w2
    obtain ⟨_, hdem, hx⟩ := option_bind_inv hw4
    right
    refine ⟨col, rest, v, pend', hw1, hsp, hw3, ?_, ?_⟩
    · exact demand_eq_true_of_some hdem
    · simp only [pure, Option.some.injEq] at hx
      exact hx.symm

/-- Inversion of a successful correction of an accepted pledge (the regime the
hypothesis `hacc` names): the referente's correction, exactly the effect of
the base arm. -/
theorem step_correct_inv {s s' : State} {a u : KelGroups.Key} {c : CollId} {v' : Int}
    (hacc : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      ∃ w, splitUser u col.accepted = some w)
    (hstep : stepEvent view s (.correctPledge a u c v') auth = some s') :
    ∃ col rest v acc',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.accepted = some (v, acc') ∧
      (isResponsabile view a && col.referente == a &&
          decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0)) =
        true ∧
      s' = { s with
        conti := bump s.conti (payee view u) (v - v'),
        collections := { col with accepted := ⟨u, v'⟩ :: acc' } :: rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨⟨v, acc'⟩, hsp⟩ := hacc col rest hw1
  simp only [hsp] at hw2
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
  refine ⟨col, rest, v, acc', hw1, hsp, ?_, ?_⟩
  · exact demand_eq_true_of_some hdem
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

/-- Inversion of a successful correction of a pledge that is not accepted (the
regime the hypothesis `hno` names): the pledge is pending, its owner signs, and
the pending row is replaced, or removed by a zero correction; the accepted list
is untouched. -/
theorem pending_correction_effect {s s' : State} {a u : KelGroups.Key} {c : CollId}
    {v' : Int}
    (hno : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      splitUser u col.accepted = none)
    (hstep : stepEvent view s (.correctPledge a u c v') auth = some s') :
    ∃ col rest v pend',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.pending = some (v, pend') ∧
      (a == u && decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0)) = true ∧
      s' = { s with
        conti := bump s.conti (payee view u) (v - v'),
        collections :=
          { col with pending := if v' = 0 then pend' else ⟨u, v'⟩ :: pend' } :: rest } := by
  rcases step_correct_cases hstep with ⟨col, rest, v, acc', hpull, hsp, _⟩ | ⟨col, rest, v, pend', hpull, _, hsp, hg, hs'⟩
  · rw [hno col rest hpull] at hsp
    cases hsp
  · exact ⟨col, rest, v, pend', hpull, hsp, hg, hs'⟩

theorem step_close_inv {s s' : State} {a : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.closePurchase a c) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧
      (isResponsabile view a && col.referente == a && col.permitted &&
        col.pending.isEmpty) = true ∧
      ¬ stalled s ∧
      s' = { s with
        casse := bump s.casse col.referente (-(sumPledges col.accepted)),
        collections := rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
  refine ⟨col, rest, hw1, ?_, ?_, ?_⟩
  · exact bool_and_left (demand_eq_true_of_some hdem)
  · simpa using bool_and_right (demand_eq_true_of_some hdem)
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

theorem step_fail_inv {s s' : State} {a : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.failPurchase a c) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧
      (isResponsabile view a && col.referente == a && col.pending.isEmpty) = true ∧
      s' = { s with
        conti := refundAll s.conti (toPayees view (col.accepted ++ col.pending)),
        collections := rest } := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv hstep
  obtain ⟨col, rest⟩ := w1
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw2
  refine ⟨col, rest, hw1, ?_, ?_⟩
  · exact demand_eq_true_of_some hdem
  · simp only [pure, Option.some.injEq] at hx
    exact hx.symm

namespace Reactivegas

variable {view : KelGroups.GroupView}
variable {auth : BackdonateAuth}

theorem step_open_inv {s s' : State} {a : KelGroups.Key} {c : CollId}
    (hstep : stepEvent view s (.openPurchase a c) auth = some s') :
    (isResponsabile view a &&
        !(s.collections.any (fun x => x.id == c))) = true ∧
      s' = { s with
        collections := ⟨c, a, false, [], []⟩ :: s.collections } := by
  simp only [stepEvent, step] at hstep
  split at hstep
  · next g =>
    simp only [Option.some.injEq] at hstep
    exact ⟨g, hstep.symm⟩
  · cases hstep

theorem step_deposit_inv {s s' : State} {a u : KelGroups.Key} {v : Int}
    (hstep : stepEvent view s (.deposit a u v) auth = some s') :
    (isResponsabile view a && KelGroups.GroupView.isMember u view
        && a != u && decide (0 < v)) = true ∧
      s' = { s with
        conti := bump s.conti u v, casse := bump s.casse a v } := by
  simp only [stepEvent, step] at hstep
  split at hstep
  · next g =>
    simp only [Option.some.injEq] at hstep
    exact ⟨g, hstep.symm⟩
  · cases hstep

theorem step_withdraw_inv {s s' : State} {a u : KelGroups.Key} {v : Int}
    (hstep : stepEvent view s (.withdraw a u v) auth = some s') :
    (isResponsabile view a && KelGroups.GroupView.isMember u view
        && a != u && decide (0 < v) && decide (bal s.conti u ≥ v)
        && !(decide (stalled s))) = true ∧
      s' = { s with
        conti := bump s.conti u (-v),
        casse := bump s.casse a (-v) } := by
  simp only [stepEvent, step] at hstep
  split at hstep
  · next g =>
    simp only [Option.some.injEq] at hstep
    exact ⟨g, hstep.symm⟩
  · cases hstep

theorem step_transferCassa_inv {s s' : State} {a f : KelGroups.Key} {v : Int}
    (hstep : stepEvent view s (.transferCassa a f v) auth = some s') :
    (isResponsabile view a && KelGroups.GroupView.hasAdmin f view
        && a != f && v > 0) = true ∧
      s' = { s with
        casse := bump (bump s.casse f (-v)) a v } := by
  simp only [stepEvent, step] at hstep
  split at hstep
  · next g =>
    simp only [Option.some.injEq] at hstep
    exact ⟨g, hstep.symm⟩
  · cases hstep

theorem step_donate_inv {s s' : State} {a : KelGroups.Key} {v : Int}
    (hstep : stepEvent view s (.donate a v) auth = some s') :
    (KelGroups.GroupView.isMember a view && decide (0 < v)
        && decide (bal s.conti a ≥ v)) = true ∧
      s' = { s with
        conti := bump (bump s.conti a (-v)) comuneId v } := by
  simp only [stepEvent, step] at hstep
  split at hstep
  · next g =>
    simp only [Option.some.injEq] at hstep
    exact ⟨g, hstep.symm⟩
  · cases hstep

theorem step_backdonate_inv {s s' : State} {a : KelGroups.Key} {w : Int}
    (hstep : stepEvent view s (.backdonate a w) auth = some s') :
    (isResponsabile view a && decide (0 < w)
        && decide (comuneBal s ≥ ((memberKeys view).length : Int) * w)
        && auth s w) = true ∧
      s' = { s with
        conti := (memberKeys view).foldl (fun acc u => bump acc u w)
          (bump s.conti comuneId
            (-(((memberKeys view).length : Int) * w))) } := by
  simp only [stepEvent, step] at hstep
  split at hstep
  · next g =>
    simp only [Option.some.injEq] at hstep
    exact ⟨g, hstep.symm⟩
  · cases hstep

end Reactivegas

/-! ### L6 flagship: conservation preserved by every event -/

theorem conservation_preserved {s s' : State} {e : Event}
    (hcon : conservation s) (hstep : stepEvent view s e auth = some s') : conservation s' := by
  cases e with
  | openPurchase a c =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      simp only [conservation] at hcon ⊢
      rw [escrowSum_cons]
      simp only [escrowOf, sumPledges]
      omega
    · cases hstep
  | grantPermission a c =>
    obtain ⟨col, rest, hpull, _, hs'⟩ := step_grant_inv hstep
    subst hs'
    simp only [conservation] at hcon ⊢
    rw [escrowSum_cons]
    have hps := pullCollection_sum hpull
    simp only [escrowOf] at hps ⊢
    omega
  | denyPermission a c =>
    obtain ⟨col, rest, hpull, _, hs'⟩ := step_deny_inv hstep
    subst hs'
    simp only [conservation] at hcon ⊢
    rw [refundAll_sum, sumPledges_toPayees, sumPledges_append]
    have hps := pullCollection_sum hpull
    simp only [escrowOf] at hps
    omega
  | deposit a u v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      simp only [conservation] at hcon ⊢
      rw [bump_sum, bump_sum]
      omega
    · cases hstep
  | withdraw a u v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      simp only [conservation] at hcon ⊢
      rw [bump_sum, bump_sum]
      omega
    · cases hstep
  | transferCassa a f v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      simp only [conservation] at hcon ⊢
      rw [bump_sum, bump_sum]
      omega
    · cases hstep
  | pledge a u c v =>
    obtain ⟨col, rest, hpull, _, _, hs'⟩ := step_pledge_inv hstep
    subst hs'
    simp only [conservation] at hcon ⊢
    rw [bump_sum, escrowSum_cons, placePledge_escrow]
    have hps := pullCollection_sum hpull
    omega
  | acceptPledge a u c =>
    obtain ⟨col, rest, v, pend', hpull, hspl, _, _, hs'⟩ := step_accept_inv hstep
    subst hs'
    simp only [conservation] at hcon ⊢
    rw [escrowSum_cons]
    have hps := pullCollection_sum hpull
    have hsm := splitUser_sum hspl
    simp only [escrowOf, sumPledges] at hps ⊢
    omega
  | refusePledge a u c =>
    rcases step_refuse_cases hstep with
      ⟨col, rest, v, pend', hpull, hspl, _, hs'⟩ | ⟨col, rest, v, acc', hpull, _, hspl, _, hs'⟩ <;>
    · subst hs'
      simp only [conservation] at hcon ⊢
      rw [bump_sum, escrowSum_cons]
      have hps := pullCollection_sum hpull
      have hsm := splitUser_sum hspl
      simp only [escrowOf] at hps ⊢
      omega
  | correctPledge a u c v' =>
    rcases step_correct_cases hstep with
      ⟨col, rest, v, acc', hpull, hspl, _, hs'⟩ | ⟨col, rest, v, pend', hpull, _, hspl, _, hs'⟩
    · subst hs'
      simp only [conservation] at hcon ⊢
      rw [bump_sum, escrowSum_cons]
      have hps := pullCollection_sum hpull
      have hsm := splitUser_sum hspl
      simp only [escrowOf, sumPledges] at hps ⊢
      omega
    · subst hs'
      simp only [conservation] at hcon ⊢
      rw [bump_sum, escrowSum_cons]
      have hps := pullCollection_sum hpull
      have hsm := splitUser_sum hspl
      simp only [escrowOf, sumPledges] at hps ⊢
      split
      · omega
      · simp only [sumPledges]
        omega
  | closePurchase a c =>
    obtain ⟨col, rest, hpull, hg, _, hs'⟩ := step_close_inv hstep
    obtain ⟨_, _, _, hempty⟩ := close_guard_inv hg
    subst hs'
    simp only [conservation] at hcon ⊢
    rw [bump_sum]
    have hps := pullCollection_sum hpull
    simp only [escrowOf, sumPledges, hempty] at hps
    omega
  | failPurchase a c =>
    obtain ⟨col, rest, hpull, _, hs'⟩ := step_fail_inv hstep
    subst hs'
    simp only [conservation] at hcon ⊢
    rw [refundAll_sum, sumPledges_toPayees, sumPledges_append]
    have hps := pullCollection_sum hpull
    simp only [escrowOf] at hps
    omega
  | donate a v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      simp only [conservation] at hcon ⊢
      rw [bump_sum, bump_sum]
      omega
    · cases hstep
  | backdonate a w =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      simp only [conservation] at hcon ⊢
      rw [sumBal_foldl_bump, bump_sum]
      rw [Int.mul_comm w]
      omega
    · cases hstep

/-! ### AUTH -/

/-- **AUTH**: every successful declaration is authored by a responsabile. -/
theorem step_authorized {s s' : State} {e : Event} (h : stepEvent view s e auth = some s') :
    authorizedStep view s e s' := by
  cases e with
  | openPurchase a c =>
    simp only [stepEvent, step] at h
    show isResponsabile view a
    split at h
    · next g => exact bool_and_left g
    · cases h
  | grantPermission a c =>
    obtain ⟨_, _, _, hr, _⟩ := step_grant_inv h
    exact hr
  | denyPermission a c =>
    obtain ⟨_, _, _, hr, _⟩ := step_deny_inv h
    exact hr
  | deposit a u v =>
    simp only [stepEvent, step] at h
    show isResponsabile view a
    split at h
    · next g => exact bool_and_left (bool_and_left (bool_and_left g))
    · cases h
  | withdraw a u v =>
    simp only [stepEvent, step] at h
    show isResponsabile view a
    split at h
    · next g =>
        exact bool_and_left (bool_and_left (bool_and_left (bool_and_left (bool_and_left g))))
    · cases h
  | transferCassa a f v =>
    simp only [stepEvent, step] at h
    show isResponsabile view a
    split at h
    · next g =>
        exact bool_and_left (bool_and_left (bool_and_left g))
    · cases h
  | pledge a u c v =>
    obtain ⟨_, _, _, hg, _, _⟩ := step_pledge_inv h
    exact (pledge_guard_inv hg).1
  | acceptPledge a u c =>
    obtain ⟨_, _, _, _, _, _, hg, _, _⟩ := step_accept_inv h
    exact (auth_referente_guard_inv hg).1
  | refusePledge a u c =>
    rcases step_refuse_cases h with
      ⟨_, _, _, _, _, _, hg, _⟩ | ⟨_, _, _, _, _, _, _, hg, _⟩
    · exact (auth_referente_guard_inv hg).1
    · exact (auth_referente_guard_inv (bool_and_left hg)).1
  | correctPledge a u c v =>
    show isResponsabile view a = true ∨ a = u
    rcases step_correct_cases h with ⟨_, _, _, _, _, _, hg, _⟩ | ⟨_, _, _, _, _, _, _, hg, _⟩
    · exact Or.inl (bool_and_left (bool_and_left (bool_and_left hg)))
    · exact Or.inr (beq_iff_eq.mp (bool_and_left (bool_and_left hg)))
  | closePurchase a c =>
    obtain ⟨_, _, _, hg, _, _⟩ := step_close_inv h
    exact (close_guard_inv hg).1
  | failPurchase a c =>
    obtain ⟨_, _, _, hg, _⟩ := step_fail_inv h
    exact (fail_guard_inv hg).1
  | donate a v =>
    simp only [stepEvent, step] at h
    show KelGroups.GroupView.isMember a view = true
    split at h
    · next g => exact bool_and_left (bool_and_left g)
    · cases h
  | backdonate a w =>
    simp only [stepEvent, step] at h
    show isResponsabile view a
    split at h
    · next g => exact bool_and_left (bool_and_left (bool_and_left g))
    · cases h

/-! ### L1 governance enacts -/

/-- **L1 governance enacts**, discharged on the real transition. Whenever the
sealed hook winds up a key that has lost admin status, no collection left in
the resulting payload names that key as referente — the legacy
`EventoEliminazioneResponsabile` obligation, now a consequence of a base
transition rather than a separately signed event.

This is the general fact; `Reactivegas.ContractTests` executes it through
the production step. -/
theorem governance_enacts_windUpAdmin (view : KelGroups.GroupView) (s : State)
    (u : KelGroups.Key) :
    governanceEnacts u (Reactivegas.windUpAdmin view s u) := by
  intro c hc
  simp only [Reactivegas.windUpAdmin] at hc
  exact stripCollections_referente u s.collections c hc

/-! ### L2 closure permission -/

/-- A positive closure only happens on a collection that had group assent
(`permitted`) and zero pending pledges. -/
theorem close_permission_to_close {s s' : State} {a : KelGroups.Key} {c : CollId}
    (h : stepEvent view s (.closePurchase a c) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧ permissionToClose col := by
  obtain ⟨col, rest, hpull, hg, _, _⟩ := step_close_inv h
  obtain ⟨_, _, hperm, hempty⟩ := close_guard_inv hg
  exact ⟨col, rest, hpull, hperm, hempty⟩

/-! ### L3 escrow at pledge -/

/-- A successful pledge debits the pledger immediately and holds exactly
the pledged amount in the collection's escrow. -/
theorem pledge_escrow_debit {s s' : State} {a u : KelGroups.Key} {c : CollId} {v : Int}
    (h : stepEvent view s (.pledge a u c v) auth = some s') :
    bal s'.conti u = bal s.conti u - v ∧
      ∃ col ∈ s'.collections, col.id = c ∧ escrowHeld col u v := by
  obtain ⟨col, rest, hpull, _, _, hs'⟩ := step_pledge_inv h
  have hid : col.id = c := pullCollection_id hpull
  subst hs'
  refine ⟨?_, placePledge col u v,
    List.mem_cons_self .., (placePledge_id ..).trans hid, ?_⟩
  · show bal (bump s.conti u (-v)) u = bal s.conti u - v
    have hb := bal_bump s.conti u (-v)
    omega
  · by_cases own : col.referente = u
    · exact Or.inr ⟨col.accepted, by simp [placePledge, own, splitUser]⟩
    · exact Or.inl ⟨col.pending, by simp [placePledge, own, splitUser]⟩

/-! ### L4 closure spends the referente's cassa -/

/-- Positive closure moves the collected total out of the referente's
cash box. -/
theorem close_spends_referente {s s' : State} {a : KelGroups.Key} {c : CollId}
    (h : stepEvent view s (.closePurchase a c) auth = some s') :
    ∃ col rest,
      pullCollection c s.collections = some (col, rest) ∧
      bal s'.casse col.referente
        = bal s.casse col.referente - sumPledges col.accepted := by
  obtain ⟨col, rest, hpull, _, _, hs'⟩ := step_close_inv h
  subst hs'
  refine ⟨col, rest, hpull, ?_⟩
  show bal (bump s.casse col.referente (-(sumPledges col.accepted))) col.referente
    = bal s.casse col.referente - sumPledges col.accepted
  have hb := bal_bump s.casse col.referente (-(sumPledges col.accepted))
  omega

/-! ### L5 double entry -/

/-- Deposits move the user's conto and the acting cashier's cassa
together. -/
theorem deposit_double_entry {s s' : State} {a u : KelGroups.Key} {v : Int}
    (h : stepEvent view s (.deposit a u v) auth = some s') : doubleEntry s s' a u v := by
  simp only [stepEvent, step] at h
  split at h
  · simp only [Option.some.injEq] at h
    subst h
    exact ⟨bal_bump .., bal_bump ..⟩
  · cases h

/-- Withdrawals are symmetric to deposits. -/
theorem withdraw_double_entry {s s' : State} {a u : KelGroups.Key} {v : Int}
    (h : stepEvent view s (.withdraw a u v) auth = some s') : doubleEntry s s' a u (-v) := by
  simp only [stepEvent, step] at h
  split at h
  · simp only [Option.some.injEq] at h
    subst h
    exact ⟨bal_bump .., bal_bump ..⟩
  · cases h

/-! ### L7 solvency: overdrafts are rejected, insolvency unreachable -/

/-- `bump` leaves every other key's balance untouched. -/
private theorem bal_bump_ne_lemma {u : KelGroups.Key} {d : Int} :
    ∀ (m : List (KelGroups.Key × Int)) (k : KelGroups.Key), k ≠ u →
      bal (bump m u d) k = bal m k := by
  intro m
  induction m with
  | nil =>
    intro k hk
    show bal [(u, d)] k = bal [] k
    simp only [bal, if_neg (Ne.symm hk)]
  | cons kv t ih =>
    obtain ⟨k', v⟩ := kv
    intro k hk
    rw [bump]
    split
    · next h =>
      have hkk' : k' ≠ k := fun hc => hk (hc.symm.trans h)
      show bal ((k', v + d) :: t) k = bal ((k', v) :: t) k
      rw [bal_cons, bal_cons, if_neg hkk', if_neg hkk']
    · next h =>
      show bal ((k', v) :: bump t u d) k = bal ((k', v) :: t) k
      rw [bal_cons, bal_cons]
      split
      · rfl
      · exact ih k hk

/-- `bump` leaves every other key's balance untouched. -/
theorem bal_bump_ne {m : List (KelGroups.Key × Int)} {u : KelGroups.Key} {d : Int} {k : KelGroups.Key}
    (hk : k ≠ u) : bal (bump m u d) k = bal m k :=
  bal_bump_ne_lemma m k hk

/-- Folding a non-negative `bump` never lowers a key's balance. -/
private theorem bal_foldl_bump_ge :
    ∀ (l : List KelGroups.Key) (m : List (KelGroups.Key × Int)) (w : Int) (k : KelGroups.Key),
      0 ≤ w →
        bal (l.foldl (fun acc u => bump acc u w) m) k ≥ bal m k := by
  intro l
  induction l with
  | nil =>
    intro m w k hw
    simp
  | cons x t ih =>
    intro m w k hw
    simp [List.foldl]
    have htail := ih (bump m x w) w k hw
    by_cases hx : k = x
    · rw [hx] at htail ⊢
      have hb := bal_bump m x w
      omega
    · have hb : bal (bump m x w) k = bal m k := bal_bump_ne hx
      omega

/-- A successful split names the pledge it removed. -/
private theorem splitUser_amount_lemma {u : KelGroups.Key} :
    ∀ (l : List Pledge) (v : Int) (r : List Pledge),
      splitUser u l = some (v, r) → ∃ p ∈ l, p.user = u ∧ p.amount = v := by
  intro l
  induction l with
  | nil => intro v r h; cases h
  | cons p t ih =>
    intro v r h
    rw [splitUser] at h
    split at h
    · next hp =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact ⟨p, List.mem_cons_self .., hp, rfl⟩
    · next hp =>
      cases hx : splitUser u t with
      | none => rw [hx] at h; cases h
      | some w =>
        obtain ⟨wv, wr⟩ := w
        rw [hx] at h
        simp only [Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨hv, hr⟩ := h
        obtain ⟨q, hq, hqu, hqa⟩ := ih wv wr hx
        exact ⟨q, List.mem_cons_of_mem _ hq, hqu, hv ▸ hqa⟩

theorem splitUser_amount {u : KelGroups.Key} {l : List Pledge} {v : Int} {r : List Pledge}
    (h : splitUser u l = some (v, r)) : ∃ p ∈ l, p.user = u ∧ p.amount = v :=
  splitUser_amount_lemma l v r h

/-- A movement to the payee of `u` leaves every account but the fund's
non-negative when `u`'s own stays so: the fund is the only other payee. -/
private theorem bal_bump_payee_ge (view : KelGroups.GroupView)
    {m : List (KelGroups.Key × Int)} {u w : KelGroups.Key} {d : Int}
    (hw : w ≠ comuneId) (h0 : bal m w ≥ 0) (hu : w = u → bal m u + d ≥ 0) :
    bal (bump m (payee view u) d) w ≥ 0 := by
  unfold payee
  split
  · by_cases hc : w = u
    · subst hc
      rw [bal_bump]
      exact hu rfl
    · rw [bal_bump_ne hc]
      exact h0
  · rw [bal_bump_ne hw]
    exact h0

/-- Refunding only non-negative amounts never lowers a balance. -/
private theorem refundAll_bal_ge_lemma {l : List Pledge} :
    ∀ (m : List (KelGroups.Key × Int)) (w : KelGroups.Key),
      (∀ p ∈ l, 0 ≤ p.amount) → bal (refundAll m l) w ≥ bal m w := by
  induction l with
  | nil => intro m w _; show bal m w ≥ bal m w; omega
  | cons p t ih =>
    intro m w hamt
    have hamt' : ∀ q ∈ t, 0 ≤ q.amount := fun q hq => hamt q (List.mem_cons_of_mem _ hq)
    have ha := hamt p (List.mem_cons_self ..)
    have h2 : bal (List.foldl (fun acc q => bump acc q.user q.amount)
          (bump m p.user p.amount) t) w
        ≥ bal (bump m p.user p.amount) w :=
      ih (bump m p.user p.amount) w hamt'
    show bal (List.foldl (fun acc q => bump acc q.user q.amount)
          (bump m p.user p.amount) t) w ≥ bal m w
    by_cases hc : w = p.user
    · rw [hc] at h2 ⊢
      have hb := bal_bump m p.user p.amount
      omega
    · have hb : bal (bump m p.user p.amount) w = bal m w := bal_bump_ne hc
      omega

theorem refundAll_bal_ge {m : List (KelGroups.Key × Int)} {l : List Pledge} {w : KelGroups.Key}
    (hamt : ∀ p ∈ l, 0 ≤ p.amount) : bal (refundAll m l) w ≥ bal m w :=
  refundAll_bal_ge_lemma m w hamt

/-- Collections left behind by stripping `r` were in the original list. -/
private theorem stripCollections_sublist_lemma (r : KelGroups.Key) :
    ∀ (cols : List Collection) (y : Collection), y ∈ (stripCollections r cols).1 →
      y ∈ cols := by
  intro cols
  induction cols with
  | nil => intro y hy; cases hy
  | cons c t ih =>
    intro y hy
    simp only [stripCollections] at hy
    split at hy
    · next _ =>
      dsimp only at hy
      exact List.mem_cons_of_mem _ (ih y hy)
    · next _ =>
      dsimp only at hy
      rcases List.mem_cons.mp hy with hc | hc
      · exact List.mem_cons.mpr (Or.inl hc)
      · exact List.mem_cons_of_mem _ (ih y hc)

theorem stripCollections_sublist (r : KelGroups.Key) (cols : List Collection)
    {y : Collection} (hy : y ∈ (stripCollections r cols).1) : y ∈ cols :=
  stripCollections_sublist_lemma r cols y hy

/-- Every refunded pledge comes from some collection of the original list. -/
private theorem stripCollections_amount_lemma (r : KelGroups.Key) :
    ∀ (cols : List Collection) (p : Pledge),
      p ∈ (stripCollections r cols).2 →
        ∃ c ∈ cols, p ∈ c.accepted ++ c.pending := by
  intro cols
  induction cols with
  | nil => intro p hp; cases hp
  | cons c t ih =>
    intro p hp
    simp only [stripCollections] at hp
    split at hp
    · next _ =>
      dsimp only at hp
      rcases List.mem_append.mp hp with hm | hm
      · rcases List.mem_append.mp hm with hm1 | hm2
        · exact ⟨c, List.mem_cons_self .., List.mem_append.mpr (Or.inl hm1)⟩
        · exact ⟨c, List.mem_cons_self .., List.mem_append.mpr (Or.inr hm2)⟩
      · obtain ⟨c', hc', hp'⟩ := ih p hm
        exact ⟨c', List.mem_cons_of_mem _ hc', hp'⟩
    · next _ =>
      dsimp only at hp
      obtain ⟨c', hc', hp'⟩ := ih p hp
      exact ⟨c', List.mem_cons_of_mem _ hc', hp'⟩

/-- Empty payload is solvent: accounts start empty and there is no escrow. -/
theorem solvent_init : solvent view State.empty :=
  ⟨fun _ _ => by simp [State.empty, bal], by
    intro col hc
    cases hc⟩

/-- No event admits `comuneId` into `users`. -/
private theorem comune_not_a_member_step {s s' : State} {e : Event}
    (h : comune_not_a_member view) (_hstep : stepEvent view s e auth = some s') :
    comune_not_a_member view := h

/-- Non-comune credits and pledged amounts are preserved by a successful
step. Stronger than member-scoped `solvent`: a dormant non-member conto
cannot go negative, so a later admission cannot expose hidden debt. -/
private theorem credit_pledges_step {s s' : State} {e : Event}
    (hcred : ∀ u : KelGroups.Key, u ≠ comuneId → bal s.conti u ≥ 0)
    (hamt : ∀ col ∈ s.collections, ∀ p ∈ col.accepted ++ col.pending, 0 ≤ p.amount)
    (hstep : stepEvent view s e auth = some s') :
    (∀ u : KelGroups.Key, u ≠ comuneId → bal s'.conti u ≥ 0) ∧
      (∀ col ∈ s'.collections, ∀ p ∈ col.accepted ++ col.pending, 0 ≤ p.amount) := by
  cases e with
  | openPurchase a c =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      refine ⟨hcred, ?_⟩
      intro c0 hc0 p hp
      rcases List.mem_cons.mp hc0 with hc0 | hc0
      · subst hc0
        simp at hp
      · exact hamt c0 hc0 p hp
    · cases hstep
  | grantPermission a c =>
    obtain ⟨col, rest, hpull, _, hs'⟩ := step_grant_inv hstep
    subst hs'
    refine ⟨hcred, ?_⟩
    intro c0 hc0 p hp
    rcases List.mem_cons.mp hc0 with hc0 | hc0
    · subst hc0
      dsimp only at hp
      exact hamt col (pullCollection_mem hpull) p hp
    · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | denyPermission a c =>
    obtain ⟨col, rest, hpull, _, hs'⟩ := step_deny_inv hstep
    subst hs'
    refine ⟨?_, ?_⟩
    · intro w hwne
      show bal (refundAll s.conti (toPayees view (col.accepted ++ col.pending))) w ≥ 0
      have h1 : bal (refundAll s.conti (toPayees view (col.accepted ++ col.pending))) w
          ≥ bal s.conti w :=
        refundAll_bal_ge (fun p hp => by
          obtain ⟨q, hq, e⟩ := amount_of_mem_toPayees hp
          rw [e]; exact hamt col (pullCollection_mem hpull) q hq)
      have h2 := hcred w hwne
      omega
    · intro c0 hc0 p hp
      exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | deposit a u v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · next g =>
      simp only [Option.some.injEq] at hstep
      subst hstep
      have hv : 0 ≤ v :=
        Int.le_of_lt (decide_eq_true_iff.mp (bool_and_right g))
      refine ⟨fun w hwne => ?_, hamt⟩
      by_cases hc : w = u
      · rw [hc]
        show bal (bump s.conti u v) u ≥ 0
        have hb := bal_bump s.conti u v
        have h0 := hcred u (hc ▸ hwne)
        omega
      · show bal (bump s.conti u v) w ≥ 0
        rw [bal_bump_ne hc]
        exact hcred w hwne
    · cases hstep
  | withdraw a u v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · next g =>
      simp only [Option.some.injEq] at hstep
      subst hstep
      have hv : bal s.conti u ≥ v :=
        decide_eq_true_iff.mp (bool_and_right (bool_and_left g))
      refine ⟨fun w hwne => ?_, hamt⟩
      by_cases hc : w = u
      · rw [hc]
        show bal (bump s.conti u (-v)) u ≥ 0
        have hb := bal_bump s.conti u (-v)
        omega
      · show bal (bump s.conti u (-v)) w ≥ 0
        rw [bal_bump_ne hc]
        exact hcred w hwne
    · cases hstep
  | transferCassa a f v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · simp only [Option.some.injEq] at hstep
      subst hstep
      exact ⟨hcred, hamt⟩
    · cases hstep
  | pledge a u c v =>
    obtain ⟨col, rest, hpull, hg, _, hs'⟩ := step_pledge_inv hstep
    obtain ⟨_, _, _, _, hvpos, hfunds⟩ := pledge_guard_inv hg
    subst hs'
    refine ⟨fun w hwne => ?_, ?_⟩
    · by_cases hc : w = u
      · rw [hc]
        show bal (bump s.conti u (-v)) u ≥ 0
        have hb := bal_bump s.conti u (-v)
        omega
      · show bal (bump s.conti u (-v)) w ≥ 0
        rw [bal_bump_ne hc]
        exact hcred w hwne
    · intro c0 hc0 p hp
      rcases List.mem_cons.mp hc0 with hc0 | hc0
      · subst hc0
        rcases List.mem_cons.mp ((placePledge_rows col u v).mem_iff.mp hp) with heq | before
        · subst heq
          show 0 ≤ v
          omega
        · exact hamt col (pullCollection_mem hpull) p before
      · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | acceptPledge a u c =>
    obtain ⟨col, rest, v, pend', hpull, hspl, _, _, hs'⟩ := step_accept_inv hstep
    obtain ⟨q, hq, -, hqa⟩ := splitUser_amount hspl
    have hv : 0 ≤ v := by
      have h0 := hamt col (pullCollection_mem hpull) q
        (List.mem_append.mpr (Or.inr hq))
      omega
    subst hs'
    refine ⟨hcred, ?_⟩
    intro c0 hc0 p hp
    rcases List.mem_cons.mp hc0 with hc0 | hc0
    · subst hc0
      dsimp only at hp
      rcases List.mem_append.mp hp with hm | hm
      · rcases List.mem_cons.mp hm with heq | hinA
        · subst heq
          exact hv
        · exact hamt col (pullCollection_mem hpull) p
            (List.mem_append.mpr (Or.inl hinA))
      · exact hamt col (pullCollection_mem hpull) p
          (List.mem_append.mpr (Or.inr (splitUser_sublist hspl p hm)))
    · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | refusePledge a u c =>
    rcases step_refuse_cases hstep with
      ⟨col, rest, v, pend', hpull, hspl, _, hs'⟩ | ⟨col, rest, v, acc', hpull, _, hspl, _, hs'⟩
    · obtain ⟨q, hq, -, hqa⟩ := splitUser_amount hspl
      have hv : 0 ≤ v := by
        have h0 := hamt col (pullCollection_mem hpull) q
          (List.mem_append.mpr (Or.inr hq))
        omega
      subst hs'
      refine ⟨fun w hwne => ?_, ?_⟩
      · refine bal_bump_payee_ge view hwne (hcred w hwne) (fun e => ?_)
        have h0 := hcred u (e ▸ hwne)
        omega
      · intro c0 hc0 p hp
        rcases List.mem_cons.mp hc0 with hc0 | hc0
        · subst hc0
          dsimp only at hp
          rcases List.mem_append.mp hp with hm | hm
          · exact hamt col (pullCollection_mem hpull) p
              (List.mem_append.mpr (Or.inl hm))
          · exact hamt col (pullCollection_mem hpull) p
              (List.mem_append.mpr (Or.inr (splitUser_sublist hspl p hm)))
        · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
    · obtain ⟨q, hq, -, hqa⟩ := splitUser_amount hspl
      have hv : 0 ≤ v := by
        have h0 := hamt col (pullCollection_mem hpull) q
          (List.mem_append.mpr (Or.inl hq))
        omega
      subst hs'
      refine ⟨fun w hwne => ?_, ?_⟩
      · refine bal_bump_payee_ge view hwne (hcred w hwne) (fun e => ?_)
        have h0 := hcred u (e ▸ hwne)
        omega
      · intro c0 hc0 p hp
        rcases List.mem_cons.mp hc0 with hc0 | hc0
        · subst hc0
          dsimp only at hp
          rcases List.mem_append.mp hp with hm | hm
          · exact hamt col (pullCollection_mem hpull) p
              (List.mem_append.mpr (Or.inl (splitUser_sublist hspl p hm)))
          · exact hamt col (pullCollection_mem hpull) p
              (List.mem_append.mpr (Or.inr hm))
        · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | correctPledge a u c v' =>
    rcases step_correct_cases hstep with
      ⟨col, rest, v, acc', hpull, hspl, hg, hs'⟩ | ⟨col, rest, v, pend', hpull, _, hspl, hg, hs'⟩
    · have hv' : 0 ≤ v' :=
        decide_eq_true_iff.mp (bool_and_right (bool_and_left hg))
      have hfunds : bal s.conti u + (v - v') ≥ 0 :=
        decide_eq_true_iff.mp (bool_and_right hg)
      subst hs'
      refine ⟨fun w hwne => ?_, ?_⟩
      · exact bal_bump_payee_ge view hwne (hcred w hwne) (fun _ => hfunds)
      · intro c0 hc0 p hp
        rcases List.mem_cons.mp hc0 with hc0 | hc0
        · subst hc0
          dsimp only at hp
          rcases List.mem_append.mp hp with hm | hm
          · rcases List.mem_cons.mp hm with heq | hinA
            · subst heq
              show 0 ≤ v'
              omega
            · exact hamt col (pullCollection_mem hpull) p
                (List.mem_append.mpr (Or.inl (splitUser_sublist hspl p hinA)))
          · exact hamt col (pullCollection_mem hpull) p
              (List.mem_append.mpr (Or.inr hm))
        · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
    · have hv' : 0 ≤ v' :=
        decide_eq_true_iff.mp (bool_and_right (bool_and_left hg))
      have hfunds : bal s.conti u + (v - v') ≥ 0 :=
        decide_eq_true_iff.mp (bool_and_right hg)
      subst hs'
      refine ⟨fun w hwne => ?_, ?_⟩
      · exact bal_bump_payee_ge view hwne (hcred w hwne) (fun _ => hfunds)
      · intro c0 hc0 p hp
        rcases List.mem_cons.mp hc0 with hc0 | hc0
        · subst hc0
          dsimp only at hp
          rcases List.mem_append.mp hp with hm | hm
          · exact hamt col (pullCollection_mem hpull) p
              (List.mem_append.mpr (Or.inl hm))
          · split at hm
            · exact hamt col (pullCollection_mem hpull) p
                (List.mem_append.mpr (Or.inr (splitUser_sublist hspl p hm)))
            · rcases List.mem_cons.mp hm with heq | hinP
              · subst heq
                show 0 ≤ v'
                omega
              · exact hamt col (pullCollection_mem hpull) p
                  (List.mem_append.mpr (Or.inr (splitUser_sublist hspl p hinP)))
        · exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | closePurchase a c =>
    obtain ⟨col, rest, hpull, _, _, hs'⟩ := step_close_inv hstep
    subst hs'
    refine ⟨hcred, ?_⟩
    intro c0 hc0 p hp
    exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | failPurchase a c =>
    obtain ⟨col, rest, hpull, _, hs'⟩ := step_fail_inv hstep
    subst hs'
    refine ⟨?_, ?_⟩
    · intro w hwne
      show bal (refundAll s.conti (toPayees view (col.accepted ++ col.pending))) w ≥ 0
      have h1 : bal (refundAll s.conti (toPayees view (col.accepted ++ col.pending))) w
          ≥ bal s.conti w :=
        refundAll_bal_ge (fun p hp => by
          obtain ⟨q, hq, e⟩ := amount_of_mem_toPayees hp
          rw [e]; exact hamt col (pullCollection_mem hpull) q hq)
      have h2 := hcred w hwne
      omega
    · intro c0 hc0 p hp
      exact hamt c0 (pullCollection_sublist hpull c0 hc0) p hp
  | donate a v =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · next g =>
      simp only [Option.some.injEq] at hstep
      subst hstep
      refine ⟨?_, hamt⟩
      intro w hwne
      rw [bal_bump_ne hwne]
      have held : bal s.conti a ≥ v := of_decide_eq_true (bool_and_right g)
      by_cases same : w = a
      · subst same
        rw [bal_bump]
        omega
      · rw [bal_bump_ne same]
        exact hcred w hwne
    · cases hstep
  | backdonate a w =>
    simp only [stepEvent, step] at hstep
    split at hstep
    · next g =>
      simp only [Option.some.injEq] at hstep
      subst hstep
      have hwpos : 0 < w :=
        decide_eq_true_iff.mp
          (bool_and_right (bool_and_left (bool_and_left g)))
      refine ⟨?_, hamt⟩
      intro k hkne
      show bal
          ((memberKeys view).foldl (fun acc u => bump acc u w)
            (bump s.conti comuneId
              (-(((memberKeys view).length : Int) * w)))) k ≥ 0
      have hge :=
        bal_foldl_bump_ge (memberKeys view)
          (bump s.conti comuneId (-(((memberKeys view).length : Int) * w))) w k
          (Int.le_of_lt hwpos)
      have h0 : bal (bump s.conti comuneId
            (-(((memberKeys view).length : Int) * w))) k
          = bal s.conti k := bal_bump_ne hkne
      have hcredk := hcred k hkne
      omega
    · cases hstep

/-- The comune account is never a member of any state reachable from
boot: the guarded boot excludes `comuneId` and every event preserves
the exclusion: no app event inserts a member at all, and the one direct
admission route refuses the reserved key by identity. -/
theorem comune_not_a_member_of_reach {s : State} (hr : Reach view auth s) :
    comune_not_a_member view := by
  induction hr with
  | boot h => exact h
  | trans _ _ ih => exact ih

/-- Non-comune credits and pledged amounts on every reachable state. -/
private theorem credit_pledges_of_reach {s : State} (hr : Reach view auth s) :
    (∀ u : KelGroups.Key, u ≠ comuneId → bal s.conti u ≥ 0) ∧
      (∀ col ∈ s.collections, ∀ p ∈ col.accepted ++ col.pending, 0 ≤ p.amount) := by
  induction hr with
  | boot h =>
    refine ⟨?_, ?_⟩
    · intro u _
      simp [State.empty, bal]
    · intro col hc p hp
      cases hc
  | trans _ hstep ih =>
    exact credit_pledges_step ih.1 ih.2 hstep

/-- **L7 flagship**: every successful event preserves solvency — all
balances stay non-negative and all pledged amounts stay non-negative,
so refunds can never push an account below zero. -/
theorem solvent_preserved {s s' : State} {e : Event}
    (hr : Reach view auth s)
    (hsolv : solvent view s) (hstep : stepEvent view s e auth = some s') : solvent view s' := by
  have := hsolv
  have ⟨hcred, hamt⟩ := credit_pledges_step
    (credit_pledges_of_reach hr).1 (credit_pledges_of_reach hr).2 hstep
  have hcom : comune_not_a_member view :=
    comune_not_a_member_step (comune_not_a_member_of_reach hr) hstep
  refine ⟨?_, hamt⟩
  intro u hu
  exact hcred u (fun heq => hcom (heq ▸ hu))

/-- Solvency holds on every state reachable from boot. -/
theorem reach_solvent {s : State} (hr : Reach view auth s) : solvent view s := by
  induction hr with
  | boot h => exact solvent_init
  | trans hr hstep ih => exact solvent_preserved hr ih hstep

/-- Insolvency is impossible: no reachable state has a negative member
account. Group (comune) insolvency remains reachable by design. -/
theorem not_insolvent_of_reach {s : State} (hr : Reach view auth s) : ¬ insolvent view s := by
  intro ⟨u, hmem, hneg⟩
  have hs := (reach_solvent hr).1 u hmem
  omega

/-! ### L8 one pledge per user per collection -/

/-- Core 3×3 case table: uniqueness is preserved when one fresh pledge of
an absent user is consed onto the pending list. Stated over plain lists
to keep every membership syntactically aligned. -/
private theorem unique_mem_cons_inv {acc pend : List Pledge} {u : KelGroups.Key} {v : Int}
    {p q : Pledge}
    (hp : p ∈ acc ++ (⟨u, v⟩ :: pend)) (hq : q ∈ acc ++ (⟨u, v⟩ :: pend))
    (hus : p.user = q.user)
    (hu : ∀ w ∈ acc ++ pend, w.user ≠ u)
    (hun : ∀ a ∈ acc ++ pend, ∀ b ∈ acc ++ pend, a.user = b.user → a = b) :
    p = q := by
  rcases List.mem_append.mp hp with hpa | hpp
  · rcases List.mem_append.mp hq with hqa | hqp
    · exact hun p (List.mem_append.mpr (Or.inl hpa)) q
        (List.mem_append.mpr (Or.inl hqa)) hus
    · rcases List.mem_cons.mp hqp with heqq | hinP'
      · subst heqq
        exact absurd (hus.trans rfl) (hu p (List.mem_append.mpr (Or.inl hpa)))
      · exact hun p (List.mem_append.mpr (Or.inl hpa)) q
          (List.mem_append.mpr (Or.inr hinP')) hus
  · rcases List.mem_cons.mp hpp with heqp | hinP
    · subst heqp
      rcases List.mem_append.mp hq with hqa | hqp
      · exact absurd hus.symm (hu q (List.mem_append.mpr (Or.inl hqa)))
      · rcases List.mem_cons.mp hqp with heqq | hinP'
        · subst heqq; rfl
        · exact absurd hus.symm (hu q (List.mem_append.mpr (Or.inr hinP')))
    · rcases List.mem_append.mp hq with hqa | hqp
      · exact hun p (List.mem_append.mpr (Or.inr hinP)) q
          (List.mem_append.mpr (Or.inl hqa)) hus
      · rcases List.mem_cons.mp hqp with heqq | hinP'
        · subst heqq
          exact absurd (hus.trans rfl) (hu p (List.mem_append.mpr (Or.inr hinP)))
        · exact hun p (List.mem_append.mpr (Or.inr hinP)) q
            (List.mem_append.mpr (Or.inr hinP')) hus

/-- Uniqueness survives consing one new pledge of an absent user onto the
pending list. -/
theorem uniquePledges_pend_cons {col : Collection} {u : KelGroups.Key} {v : Int}
    (hu : ∀ p ∈ col.accepted ++ col.pending, p.user ≠ u)
    (hun : uniquePledges col) :
    uniquePledges { col with pending := ⟨u, v⟩ :: col.pending } := by
  unfold uniquePledges at hun
  intro p hp q hq hus
  have hp0 := hp
  have hq0 := hq
  dsimp only at hp0 hq0
  exact unique_mem_cons_inv hp0 hq0 hus hu hun

/-- And so wherever the new pledge goes. -/
theorem uniquePledges_place {col : Collection} {u : KelGroups.Key} {v : Int}
    (hu : ∀ p ∈ col.accepted ++ col.pending, p.user ≠ u)
    (hun : uniquePledges col) : uniquePledges (placePledge col u v) := by
  intro p hp q hq hus
  have old := uniquePledges_pend_cons (v := v) hu hun
  have rows := (placePledge_rows col u v).trans List.perm_middle.symm
  exact old p (rows.mem_iff.mp hp) q (rows.mem_iff.mp hq) hus

/-- A second pledge by the same user in the same collection is rejected:
the guard scans both pledge lists for the pledger. -/
theorem pledge_rejected_when_member {s : State} {a u : KelGroups.Key} {c : CollId}
    {v : Int} {col : Collection} {rest : List Collection}
    (hpull : pullCollection c s.collections = some (col, rest))
    (hdup : ∃ q, q ∈ col.accepted ++ col.pending ∧ q.user = u) :
    stepEvent view s (.pledge a u c v) auth = none := by
  by_cases hnone : stepEvent view s (.pledge a u c v) auth = none
  · exact hnone
  · cases hstep : stepEvent view s (.pledge a u c v) auth with
    | none => exact absurd hstep hnone
    | some s' =>
      obtain ⟨col₀, rest₀, hpull₀, hg, _, _⟩ := step_pledge_inv hstep
      obtain ⟨hdet, -⟩ : col₀ = col ∧ rest₀ = rest := by
        have hpair := pullCollection_det hpull₀ hpull
        simpa using hpair
      obtain ⟨_, _, hn1, hn2, _, _⟩ := pledge_guard_inv hg
      rw [hdet] at hn1 hn2
      obtain ⟨q, hq, hqu⟩ := hdup
      rcases List.mem_append.mp hq with hm | hm
      · have ht : col.accepted.any (fun p => p.user == u) = true :=
          List.any_eq_true.mpr ⟨q, hm, by simp [hqu]⟩
        rw [ht] at hn1
        exact Bool.noConfusion hn1
      · have ht : col.pending.any (fun p => p.user == u) = true :=
          List.any_eq_true.mpr ⟨q, hm, by simp [hqu]⟩
        rw [ht] at hn2
        exact Bool.noConfusion hn2

/-- Pledging preserves L8 across the whole state. -/
theorem pledge_preserves_allUnique {s s' : State} {a u : KelGroups.Key} {c : CollId}
    {v : Int} (hun : allUniquePledges s)
    (h : stepEvent view s (.pledge a u c v) auth = some s') : allUniquePledges s' := by
  obtain ⟨col, rest, hpull, hg, _, hs'⟩ := step_pledge_inv h
  obtain ⟨_, _, hna1, hna2, _, _⟩ := pledge_guard_inv hg
  subst hs'
  have ha1 := user_absent_of_any_false hna1
  have ha2 := user_absent_of_any_false hna2
  have habs : ∀ p ∈ col.accepted ++ col.pending, p.user ≠ u := by
    intro p hp
    rcases List.mem_append.mp hp with hm | hm
    · exact ha1 p hm
    · exact ha2 p hm
  intro c0 hc0
  rcases List.mem_cons.mp hc0 with hc0 | hc0
  · subst hc0
    exact uniquePledges_place habs (hun col (pullCollection_mem hpull))
  · exact hun c0 (pullCollection_sublist hpull c0 hc0)


private theorem splitUser_removes_user_lemma {u : KelGroups.Key} :
    ∀ (l : List Pledge) (v : Int) (r : List Pledge),
      splitUser u l = some (v, r) → (l.map (·.user)).Nodup → ∀ p ∈ r, p.user ≠ u := by
  intro l
  induction l with
  | nil => intro v r h; cases h
  | cons q t ih =>
    intro v r h hnd p hp
    have hnd' : (q.user :: t.map (·.user)).Nodup := hnd
    rw [splitUser] at h
    split at h
    · next hq =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨-, rfl⟩ := h
      intro hpu
      exact (List.nodup_cons.mp hnd').1 (List.mem_map.mpr ⟨p, hp, hpu.trans hq.symm⟩)
    · next hq =>
      cases hx : splitUser u t with
      | none => rw [hx] at h; cases h
      | some w =>
        obtain ⟨wv, wr⟩ := w
        rw [hx] at h
        simp only [Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨-, rfl⟩ := h
        rcases List.mem_cons.mp hp with hc | hc
        · subst hc; exact hq
        · exact ih wv wr hx (List.nodup_cons.mp hnd').2 p hc

/-- With distinct owners, removing the first row of `u` leaves no row of `u`. -/
theorem splitUser_removes_user {u : KelGroups.Key} {l : List Pledge} {v : Int}
    {r : List Pledge} (h : splitUser u l = some (v, r)) (hnd : (l.map (·.user)).Nodup) :
    ∀ p ∈ r, p.user ≠ u :=
  splitUser_removes_user_lemma l v r h hnd

/-! ### Pledge sovereignty (issue #69)

The ruled guards of the pledge and its correction, as facts about the step.
A pledge is signed by its owner; a correction is in the accepted regime (the
referente, as before) or in the pending regime (the owner, who may withdraw
the pledge with a zero correction). -/

/-- A successful pledge is signed by its owner. -/
theorem pledge_signed_by_owner {s s' : State} {a u : KelGroups.Key} {c : CollId} {v : Int}
    (h : stepEvent view s (.pledge a u c v) auth = some s') : a = u := by
  obtain ⟨w1, _, hw2⟩ := option_bind_inv h
  obtain ⟨_, hdem, _⟩ := option_bind_inv hw2
  exact beq_iff_eq.mp (bool_and_left (bool_and_left (bool_and_left (bool_and_left
    (bool_and_left (bool_and_left (demand_eq_true_of_some hdem)))))))

/-- A successful correction of a pledge that is not accepted is signed by its
owner, and leaves the accepted list of the collection as it was. -/
theorem pending_correction_by_owner {s s' : State} {a u : KelGroups.Key} {c : CollId}
    {v' : Int}
    (hno : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      splitUser u col.accepted = none)
    (h : stepEvent view s (.correctPledge a u c v') auth = some s') :
    a = u ∧ ∃ col rest col',
      pullCollection c s.collections = some (col, rest) ∧
      s'.collections = col' :: rest ∧ col'.accepted = col.accepted := by
  obtain ⟨w1, hw1, hw2⟩ := option_bind_inv h
  obtain ⟨col, rest⟩ := w1
  have hsp := hno col rest hw1
  simp only [hsp] at hw2
  obtain ⟨w2, _, hw4⟩ := option_bind_inv hw2
  obtain ⟨v, pend'⟩ := w2
  obtain ⟨_, hdem, hx⟩ := option_bind_inv hw4
  simp only [pure, Option.some.injEq] at hx
  subst hx
  exact ⟨beq_iff_eq.mp (bool_and_left (bool_and_left (demand_eq_true_of_some hdem))), col, rest,
    { col with pending := if v' = 0 then pend' else ⟨u, v'⟩ :: pend' }, hw1, rfl, rfl⟩

/-- A successful correction of an accepted pledge is the referente's, with the
effect of the base arm: the difference settles in the owner's credit and the
accepted row is replaced. -/
theorem accepted_correction_by_referente {s s' : State} {a u : KelGroups.Key} {c : CollId}
    {v' : Int}
    (hacc : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      ∃ w, splitUser u col.accepted = some w)
    (h : stepEvent view s (.correctPledge a u c v') auth = some s') :
    ∃ col rest v acc',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.accepted = some (v, acc') ∧
      isResponsabile view a = true ∧ col.referente = a ∧
      s' = { s with
        conti := bump s.conti (payee view u) (v - v'),
        collections := { col with accepted := ⟨u, v'⟩ :: acc' } :: rest } := by
  obtain ⟨col, rest, v, acc', hpull, hspl, hg, hs'⟩ := step_correct_inv hacc h
  obtain ⟨hresp, href⟩ := auth_referente_guard_inv (bool_and_left (bool_and_left hg))
  exact ⟨col, rest, v, acc', hpull, hspl, hresp, href, hs'⟩

/-- A zero correction of a pending pledge removes the owner's row and returns
the whole pledge to their credit; the accepted list is untouched. -/
theorem pending_withdrawal_removes_row {s s' : State} {a u : KelGroups.Key} {c : CollId}
    (hno : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      splitUser u col.accepted = none)
    (h : stepEvent view s (.correctPledge a u c 0) auth = some s') :
    ∃ col rest v col',
      pullCollection c s.collections = some (col, rest) ∧
      splitUser u col.pending = some (v, col'.pending) ∧
      col'.accepted = col.accepted ∧ s'.collections = col' :: rest ∧
      bal s'.conti (payee view u) = bal s.conti (payee view u) + v := by
  obtain ⟨w1, hpull, hw2⟩ := option_bind_inv h
  obtain ⟨col, rest⟩ := w1
  have hsp := hno col rest hpull
  simp only [hsp] at hw2
  obtain ⟨w2, hspl, hw4⟩ := option_bind_inv hw2
  obtain ⟨v, pend'⟩ := w2
  obtain ⟨_, _, hx⟩ := option_bind_inv hw4
  simp only [pure, Option.some.injEq] at hx
  subst hx
  refine ⟨col, rest, v, { col with pending := if (0 : Int) = 0 then pend' else ⟨u, 0⟩ :: pend' },
    hpull, ?_, rfl, rfl, ?_⟩
  · simpa using hspl
  · show bal (bump s.conti (payee view u) (v - 0)) (payee view u)
      = bal s.conti (payee view u) + v
    have hb := bal_bump s.conti (payee view u) (v - 0)
    omega

/-- The row a zero correction removes is the only row of its owner when the
owners of a collection's pending pledges are distinct (L8 keeps them so): the
owner has no pledge left in the collection. -/
theorem pending_withdrawal_leaves_no_row {s s' : State} {a u : KelGroups.Key} {c : CollId}
    (hno : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      splitUser u col.accepted = none)
    (hnd : ∀ col rest, pullCollection c s.collections = some (col, rest) →
      (col.pending.map (·.user)).Nodup)
    (h : stepEvent view s (.correctPledge a u c 0) auth = some s') :
    ∃ col', col' ∈ s'.collections ∧ col'.id = c ∧
      ∀ p ∈ col'.accepted ++ col'.pending, p.user ≠ u := by
  obtain ⟨col, rest, v, pend', hpull, hspl, _, hs'⟩ := pending_correction_effect hno h
  have hnone := hno col rest hpull
  have hnodup := hnd col rest hpull
  have hid : col.id = c := pullCollection_id hpull
  subst hs'
  refine ⟨_, List.mem_cons.mpr (Or.inl rfl), hid, ?_⟩
  intro p hp
  dsimp only at hp
  rcases List.mem_append.mp hp with hm | hm
  · exact not_mem_users_of_splitUser_none hnone p hm
  · have hm' : p ∈ pend' := by simpa using hm
    exact splitUser_removes_user hspl hnodup p hm'

/-- A correction of a pledge the collection does not hold is refused. -/
theorem correction_without_row_refused {s : State} {a u : KelGroups.Key} {c : CollId}
    {v' : Int} {col : Collection} {rest : List Collection}
    (hpull : pullCollection c s.collections = some (col, rest))
    (hacc : splitUser u col.accepted = none) (hpend : splitUser u col.pending = none) :
    stepEvent view s (.correctPledge a u c v') auth = none := by
  simp [stepEvent, step, hpull, hacc, hpend]

/-! ## S62-B — the one transition system, executed against production

Every witness below runs the production root `Reactivegas.apply`. They live in
a `lake`-built module on purpose: `Reactivegas/TraceTests.lean` is imported by
nothing, so `lake build` and `just ci` never elaborate it, and a check that only
appears there is a source string rather than a decided fact. `TraceTests`
carries gate-visible aliases of these names.
-/

namespace Reactivegas

/-! ## JSON of the money and vote payload -/

deriving instance Lean.ToJson, Lean.FromJson for Pledge
deriving instance Lean.ToJson, Lean.FromJson for Collection
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.Verdict
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.Ballot
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.QuestionKind
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.ClosureCause
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.Question
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.ClosureRecord
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.VoteState
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.VoteEvent
deriving instance Lean.ToJson, Lean.FromJson for Sharing
deriving instance Lean.ToJson, Lean.FromJson for EconomicTarget
deriving instance Lean.ToJson, Lean.FromJson for LiveAuth

/-- `State` JSON: the four payload fields always; `bindings` and `live` only
when non-empty, so a payload that holds no closure-derived authorization
encodes exactly as it did before those fields existed (the frozen corpora hold
none). Decoding treats an absent field as empty. -/
instance : Lean.ToJson State where
  toJson s :=
    Lean.Json.mkObj
      ([ ("casse", Lean.toJson s.casse)
       , ("collections", Lean.toJson s.collections)
       , ("conti", Lean.toJson s.conti)
       , ("votes", Lean.toJson s.votes) ]
      ++ (if s.bindings.isEmpty then [] else [("bindings", Lean.toJson s.bindings)])
      ++ (if s.live.isEmpty then [] else [("live", Lean.toJson s.live)]))

instance : Lean.FromJson State where
  fromJson? j := do
    let conti ← j.getObjValAs? (List (KelGroups.Key × Int)) "conti"
    let casse ← j.getObjValAs? (List (KelGroups.Key × Int)) "casse"
    let collections ← j.getObjValAs? (List Collection) "collections"
    let votes ← j.getObjValAs? KelGroups.Vote.VoteState "votes"
    let bindings ← match j.getObjVal? "bindings" with
      | .ok v => Lean.fromJson? v
      | .error _ => pure []
    let live ← match j.getObjVal? "live" with
      | .ok v => Lean.fromJson? v
      | .error _ => pure []
    pure { conti, casse, collections, votes, bindings, live }
deriving instance Lean.ToJson, Lean.FromJson for Event
deriving instance Lean.ToJson, Lean.FromJson for AppEvent
deriving instance Lean.ToJson, Lean.FromJson for StepError

end Reactivegas

/-! ## Money over production histories

Membership changes are part of a production history, so what follows holds
across them: the money is conserved, and no account other than the common
fund's is ever negative. -/

namespace Reactivegas

/-- What a production history keeps of the money: cash boxes minus accounts
minus escrow is zero, no account other than the common fund's is negative, and
no pledge is. -/
structure MoneySound (s : State) : Prop where
  conserved : conservation s
  accounts : ∀ u : KelGroups.Key, u ≠ comuneId → bal s.conti u ≥ 0
  pledges : ∀ col ∈ s.collections, ∀ p ∈ col.accepted ++ col.pending, 0 ≤ p.amount

theorem moneySound_empty : MoneySound State.empty :=
  ⟨by simp [conservation, State.empty, sumBal, escrowSum],
   fun _ _ => by simp [State.empty, bal],
   fun col hc => by cases hc⟩

/-- The economic core is the event-shaped step with the signer put back into
the event. -/
theorem stepEvent_of_step {view : KelGroups.GroupView} {auth : BackdonateAuth}
    {s s' : State} {signer : KelGroups.Key} {e : AppEvent}
    (h : step view s signer e auth = some s') :
    ∃ ev : Event, stepEvent view s ev auth = some s' := by
  cases e with
  | openPurchase c => exact ⟨.openPurchase signer c, h⟩
  | grantPermission c => exact ⟨.grantPermission signer c, h⟩
  | denyPermission c => exact ⟨.denyPermission signer c, h⟩
  | deposit u v => exact ⟨.deposit signer u v, h⟩
  | withdraw u v => exact ⟨.withdraw signer u v, h⟩
  | transferCassa f v => exact ⟨.transferCassa signer f v, h⟩
  | donate v => exact ⟨.donate signer v, h⟩
  | backdonate w => exact ⟨.backdonate signer w, h⟩
  | pledge u c v => exact ⟨.pledge signer u c v, h⟩
  | acceptPledge u c => exact ⟨.acceptPledge signer u c, h⟩
  | refusePledge u c => exact ⟨.refusePledge signer u c, h⟩
  | correctPledge u c v => exact ⟨.correctPledge signer u c v, h⟩
  | closePurchase c => exact ⟨.closePurchase signer c, h⟩
  | failPurchase c => exact ⟨.failPurchase signer c, h⟩
  | openQuestion _ _ => simp [step] at h
  | cast _ _ => simp [step] at h
  | renounce _ => simp [step] at h
  | openBound _ _ _ => simp [step] at h

theorem moneySound_step {view : KelGroups.GroupView} {auth : BackdonateAuth}
    {s s' : State} {signer : KelGroups.Key} {e : AppEvent} (hs : MoneySound s)
    (h : step view s signer e auth = some s') : MoneySound s' := by
  obtain ⟨ev, hev⟩ := stepEvent_of_step h
  have credit := credit_pledges_step hs.accounts hs.pledges hev
  exact ⟨conservation_preserved hs.conserved hev, credit.1, credit.2⟩

theorem moneySound_pruneAuth {s : State} (hs : MoneySound s) : MoneySound (pruneAuth s) :=
  ⟨hs.conserved, hs.accounts, hs.pledges⟩

theorem moneySound_syncAuth {s : State} (votes : KelGroups.Vote.VoteState)
    (hs : MoneySound s) : MoneySound (syncAuth s votes) :=
  ⟨hs.conserved, hs.accounts, hs.pledges⟩

theorem moneySound_voteApply {θ : KelGroups.Vote.Threshold} {view : KelGroups.GroupView}
    {s s' : State} {signer : KelGroups.Key} {ev : KelGroups.Vote.VoteEvent}
    (hs : MoneySound s) (h : voteApply θ view s signer ev = .ok s') : MoneySound s' := by
  unfold voteApply at h
  split at h
  · cases h
  · cases h
    exact moneySound_syncAuth _ hs

private theorem eq_some_of_ofOption {o : Option State} {s : State}
    (h : ofOption o = .ok s) : o = some s := by
  cases o with
  | none => cases h
  | some value => cases h; rfl

private theorem moneySound_spendThen {target : EconomicTarget}
    {verdict : KelGroups.Vote.Verdict} {s s' : State} {effect : State → Option State}
    (hs : MoneySound s)
    (heffect : ∀ t t', MoneySound t → effect t = some t' → MoneySound t')
    (h : spendThen target verdict s effect = .ok s') : MoneySound s' := by
  have hlive : ∀ live, MoneySound { s with live := live } :=
    fun _ => ⟨hs.conserved, hs.accounts, hs.pledges⟩
  unfold spendThen at h
  split at h
  · cases h
  · split at h
    · next t heq =>
      cases h
      exact heffect _ _ (hlive _) heq
    · cases h

theorem moneySound_denyByClosure {view : KelGroups.GroupView} {s s' : State}
    {c : CollId} (hs : MoneySound s) (h : denyByClosure view s c = some s') :
    MoneySound s' := by
  unfold denyByClosure at h
  split at h
  · cases h
  · split at h
    · cases h
    · next col cs hpull =>
      cases h
      refine ⟨?_, ?_, ?_⟩
      · have hc := hs.conserved
        have hps := pullCollection_sum hpull
        simp only [conservation] at hc ⊢
        simp only [escrowOf] at hps
        rw [refundAll_sum, sumPledges_toPayees, sumPledges_append]
        omega
      · intro u hu
        have h1 := refundAll_bal_ge (m := s.conti) (w := u)
          (l := toPayees view (col.accepted ++ col.pending))
          (fun p hp => by
            obtain ⟨q, hq, e⟩ := amount_of_mem_toPayees hp
            rw [e]; exact hs.pledges col (pullCollection_mem hpull) q hq)
        have h2 := hs.accounts u hu
        dsimp only
        omega
      · intro c0 hc0 p hp
        exact hs.pledges c0 (pullCollection_sublist hpull c0 hc0) p hp

theorem moneySound_appFold {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State} {e : AppEvent} (hs : MoneySound s)
    (h : appFold auth threshold signer view s e = .ok s') : MoneySound s' := by
  have core : ∀ t, appFoldCore auth threshold signer view s e = .ok t →
      MoneySound t := by
    intro t ht
    cases e with
    | openQuestion _ _ => exact moneySound_voteApply hs ht
    | cast _ _ => exact moneySound_voteApply hs ht
    | renounce _ => exact moneySound_voteApply hs ht
    | openBound qid kind target =>
      simp only [appFoldCore] at ht
      split at ht
      · exact moneySound_voteApply
          (s := { s with bindings := (qid, target) :: s.bindings })
          ⟨hs.conserved, hs.accounts, hs.pledges⟩ ht
      · cases ht
    | grantPermission c =>
      exact moneySound_spendThen hs (fun _ _ hu heq => moneySound_step hu heq) ht
    | backdonate w =>
      exact moneySound_spendThen hs (fun _ _ hu heq => moneySound_step hu heq) ht
    | denyPermission c =>
      simp only [appFoldCore] at ht
      split at ht
      · exact moneySound_denyByClosure hs (eq_some_of_ofOption ht)
      · cases ht
    | openPurchase _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | deposit _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | withdraw _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | transferCassa _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | donate _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | pledge _ _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | acceptPledge _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | refusePledge _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | correctPledge _ _ _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | closePurchase _ => exact moneySound_step hs (eq_some_of_ofOption ht)
    | failPurchase _ => exact moneySound_step hs (eq_some_of_ofOption ht)
  unfold appFold at h
  split at h
  · next t heq =>
    cases h
    exact moneySound_pruneAuth (core t heq)
  · cases h

/-! ### The consequences of a membership change keep the money sound -/

theorem moneySound_absorbConto {s : State} (key : KelGroups.Key) (hs : MoneySound s) :
    MoneySound (absorbConto s key) := by
  refine ⟨?_, ?_, hs.pledges⟩
  · have hc := hs.conserved
    simp only [conservation, absorbConto] at hc ⊢
    rw [bump_sum, bump_sum]
    omega
  · intro u hu
    show bal (bump (bump s.conti key (-(bal s.conti key))) comuneId (bal s.conti key)) u ≥ 0
    rw [bal_bump_ne hu]
    by_cases h : u = key
    · subst h
      rw [bal_bump]
      omega
    · rw [bal_bump_ne h]
      exact hs.accounts u hu

theorem moneySound_windUpAdmin (view : KelGroups.GroupView) {s : State}
    (key : KelGroups.Key) (hs : MoneySound s) :
    MoneySound (windUpAdmin view s key) := by
  have hsum := stripCollections_sum key s.collections
  have hamounts : ∀ p ∈ (stripCollections key s.collections).2, 0 ≤ p.amount := by
    intro p hp
    obtain ⟨col, hcol, hp'⟩ := stripCollections_amount_lemma key s.collections p hp
    exact hs.pledges col hcol p hp'
  have hrest : ∀ col ∈ (stripCollections key s.collections).1, col ∈ s.collections :=
    fun _ hcol => stripCollections_sublist key s.collections hcol
  cases hsplit : stripCollections key s.collections with
  | mk rest ps =>
    rw [hsplit] at hsum hamounts hrest
    simp only at hsum hamounts hrest
    simp only [windUpAdmin, hsplit]
    refine ⟨?_, ?_, ?_⟩
    · have hc := hs.conserved
      simp only [conservation] at hc ⊢
      rw [bump_sum, bump_sum, refundAll_sum, sumPledges_toPayees]
      omega
    · intro u hu
      show bal (bump (refundAll s.conti (toPayees view ps)) comuneId
        (-(bal s.casse key))) u ≥ 0
      rw [bal_bump_ne hu]
      have h1 := refundAll_bal_ge (m := s.conti) (w := u) (l := toPayees view ps)
        (fun p hp => by
          obtain ⟨q, hq, e⟩ := amount_of_mem_toPayees hp
          rw [e]; exact hamounts q hq)
      have h2 := hs.accounts u hu
      omega
    · intro col hc p hp
      exact hs.pledges col (hrest col hc) p hp

theorem moneySound_economicCleanup {s : State} (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView) (hs : MoneySound s) :
    MoneySound (economicCleanup change pre post s) := by
  cases change with
  | memberAdded _ => exact hs
  | wentSilent _ => exact hs
  | cameBack _ => exact hs
  | configured => exact hs
  | memberRemoved key =>
    refine moneySound_absorbConto key ?_
    split
    · exact moneySound_windUpAdmin pre key hs
    · exact hs
  | adminGranted _ => exact hs
  | adminRevoked key =>
    simp only [economicCleanup]
    split
    · exact moneySound_windUpAdmin pre key hs
    · exact hs

theorem moneySound_baseHook {s : State} (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (hs : MoneySound s) :
    MoneySound (baseHook change pre post threshold s) :=
  moneySound_pruneAuth (moneySound_syncAuth _ (moneySound_economicCleanup change pre post hs))

/-! ### Over histories -/

section

variable {name : KelGroups.Sovereign.Ident → KelGroups.Key}
  {auth : BackdonateAuth} {C : KelGroups.Sovereign.Assumptions} {skew : Nat}

/-- Being told any run of happenings keeps the money sound. -/
theorem moneySound_told (happenings : List KelGroups.Sovereign.Happening) :
    ∀ s : State, MoneySound s →
      MoneySound (KelGroups.told (integration name auth C skew) happenings s) := by
  induction happenings with
  | nil => intro s hs; exact hs
  | cons h rest ih =>
    intro s hs
    exact ih _ (moneySound_baseHook _ _ _ _ hs)

private theorem moneySound_interpret (gs : KelGroups.GroupState State)
    (action : KelGroups.Sovereign.Action) (hs : MoneySound gs.appFold) :
    MoneySound
      (KelGroups.interpret (integration name auth C skew) gs action).1.appFold := by
  unfold KelGroups.interpret
  simp only
  split
  · split
    · exact moneySound_told _ _ (moneySound_told _ _ hs)
    · split
      · next heq =>
        exact moneySound_told _ _ (moneySound_appFold (moneySound_told _ _ hs) heq)
      · exact moneySound_told _ _ (moneySound_told _ _ hs)
  · exact moneySound_told _ _ (moneySound_told _ _ hs)

theorem history_moneySound {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) : MoneySound gs.appFold := by
  induction h with
  | empty => exact moneySound_empty
  | admit _ _ _ action h ih =>
    obtain ⟨_, hresult⟩ := KelGroups.admitAction_eq_some.mp h
    have hnext := congrArg Prod.fst hresult
    dsimp only at hnext
    rw [hnext]
    exact moneySound_interpret _ action ih

/-- **Money is conserved** in every state a production history reaches. -/
theorem history_conservation {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) : conservation gs.appFold :=
  (history_moneySound h).conserved

/-- No account other than the common fund's is negative in any state a
production history reaches, whoever the identities are. -/
theorem history_accounts_never_negative {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) :
    ∀ u : KelGroups.Key, u ≠ comuneId → bal gs.appFold.conti u ≥ 0 :=
  (history_moneySound h).accounts

/-- With no identity named as the common fund, the fund is not a member of any
view. -/
theorem member_ne_comune (hfund : ComuneNotAnIdentity name)
    (view : KelGroups.Sovereign.View) :
    ∀ u ∈ (KelGroups.keyedView name view).members, u ≠ comuneId := by
  intro u hu
  obtain ⟨identity, _, rfl⟩ := List.mem_map.mp hu
  exact hfund identity

theorem history_comune_not_a_member (hfund : ComuneNotAnIdentity name)
    (view : KelGroups.Sovereign.View) :
    comune_not_a_member (KelGroups.keyedView name view) := by
  intro h
  exact member_ne_comune hfund view comuneId
    (by simpa [KelGroups.GroupView.isMember] using h) rfl

/-- **Member accounts are never negative**, across membership changes, when no
identity is named with the common fund's key. -/
theorem member_accounts_never_negative (hfund : ComuneNotAnIdentity name)
    {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) :
    solvent (KelGroups.groupView (integration name auth C skew) gs) gs.appFold := by
  refine ⟨fun u hu => ?_, (history_moneySound h).pledges⟩
  exact history_accounts_never_negative h u
    (member_ne_comune hfund _ u (by
      simpa [KelGroups.GroupView.isMember] using hu))

private theorem bal_foldl_bump_absent (w : Int) (u : KelGroups.Key) :
    ∀ (l : List KelGroups.Key) (m : List (KelGroups.Key × Int)), u ∉ l →
      bal (l.foldl (fun acc v => bump acc v w) m) u = bal m u := by
  intro l
  induction l with
  | nil => intro m _; rfl
  | cons x rest ih =>
    intro m hu
    have hne : u ≠ x := fun h => hu (by subst h; exact List.mem_cons_self)
    have hrest : u ∉ rest := fun h => hu (List.mem_cons_of_mem _ h)
    rw [List.foldl_cons, ih _ hrest, bal_bump_ne hne]

private theorem bal_foldl_bump_once (w : Int) (u : KelGroups.Key) :
    ∀ (l : List KelGroups.Key) (m : List (KelGroups.Key × Int)), l.Nodup → u ∈ l →
      bal (l.foldl (fun acc v => bump acc v w) m) u = bal m u + w := by
  intro l
  induction l with
  | nil => intro m _ hu; cases hu
  | cons x rest ih =>
    intro m hnodup hu
    obtain ⟨hx, hrest⟩ := List.nodup_cons.mp hnodup
    rw [List.foldl_cons]
    by_cases h : u = x
    · subst h
      rw [bal_foldl_bump_absent w u rest _ hx, bal_bump]
    · have hmem : u ∈ rest := (List.mem_cons.mp hu).resolve_left h
      rw [ih _ hrest hmem, bal_bump_ne h]

/-- The share of one backdonation at the economic core: with the members listed
once and the fund not among them, each grows by `w` and the fund falls by `w`
per member. -/
private theorem step_backdonate_shares {view : KelGroups.GroupView} {s s' : State}
    {signer : KelGroups.Key} {w : Int} {allow : BackdonateAuth}
    (hnodup : view.members.Nodup) (hfund : ∀ u ∈ view.members, u ≠ comuneId)
    (hstep : step view s signer (.backdonate w) allow = some s') :
    (∀ u ∈ view.members, bal s'.conti u = bal s.conti u + w) ∧
      comuneBal s' = comuneBal s - (view.members.length : Int) * w := by
  have hevent : stepEvent view s (.backdonate signer w) allow = some s' := hstep
  obtain ⟨_, hs'⟩ := step_backdonate_inv hevent
  subst hs'
  dsimp only [memberKeys, comuneBal]
  refine ⟨fun u hu => ?_, ?_⟩
  · rw [bal_foldl_bump_once w u _ _ hnodup hu, bal_bump_ne (hfund u hu)]
  · rw [bal_foldl_bump_absent w comuneId _ _ (fun h => hfund _ h rfl), bal_bump]
    omega

/-- **A backdonation pays each member one share.** The action first brings what
was due; then, in the view its signer acts in, every member's account grows by
exactly `w`, the share the action declared, and the common fund falls by `w`
for each member. -/
theorem backdonation_pays_each_member_one_share (hname : Function.Injective name)
    (hfund : ComuneNotAnIdentity name) {gs next : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs)
    {hosted : KelGroups.Sovereign.Ident → Bool} {now : Nat}
    {action : KelGroups.Sovereign.Action} {data : Nat} {w : Int}
    (hpayload : action.payload = .app data)
    (hdata : decodeEvent data = some (.backdonate w))
    (hstep : apply name auth C skew hosted now gs action = some (next, .applied)) :
    let i := integration name auth C skew
    let s := KelGroups.stepped i gs.chain action
    let met := KelGroups.told i s.passed gs.appFold
    let view := KelGroups.keyedView name s.view
    ∃ paid, next.appFold = KelGroups.told i s.caused paid ∧
      (∀ u ∈ view.members, bal paid.conti u = bal met.conti u + w) ∧
      comuneBal paid = comuneBal met - (view.members.length : Int) * w := by
  intro i s met view
  have hdecode : i.decode data = some (.backdonate w) := hdata
  obtain ⟨_, hresult⟩ := KelGroups.admitAction_eq_some.mp hstep
  change _ = KelGroups.interpret i gs action at hresult
  unfold KelGroups.interpret at hresult
  simp only [hpayload, hdecode] at hresult
  split at hresult
  · next state happ =>
    have hnext : next.appFold = KelGroups.told i s.caused state := by
      rw [(Prod.mk.inj hresult).1]
    have happ' : appFold auth s.threshold (name action.signer) view met
        (.backdonate w) = .ok state := happ
    have hnodup : view.members.Nodup := by
      have sound := (KelGroups.Sovereign.later_ready
        (KelGroups.groupOf i gs.chain) action).sound (KelGroups.history_sound h)
      -- application data is judged on the group as the action finds it
      have hview : s.view
          = ((KelGroups.groupOf i gs.chain).ready action).view := by
        change ((KelGroups.groupOf i gs.chain).step i.idOf i.skew action).view
          = _
        rw [KelGroups.Sovereign.step_on _ _ _ _
          (by rw [hpayload]; rfl)]
        rfl
      have hnames : view.members.Nodup := by
        change (s.view.members.map name).Nodup
        rw [hview]
        exact List.Pairwise.map _ (fun _ _ hne heq => hne (hname heq))
          sound.members_nodup
      exact hnames
    unfold appFold appFoldCore spendThen at happ'
    simp only at happ'
    split at happ'
    · next t heq =>
      cases happ'
      split at heq
      · cases heq
      · next rest _ =>
        split at heq
        · next result hpaid =>
          cases heq
          have shares :=
            step_backdonate_shares hnodup (member_ne_comune hfund s.view) hpaid
          exact ⟨_, hnext, shares.1, shares.2⟩
        · cases heq
    · cases happ'
  · cases (Prod.mk.inj hresult).2

end

/-! ## Every happening judges the open questions again -/

/-- The hook's vote half, isolated: whatever the economic cleanup does, the
payload it returns carries the recomputation under the new view and the
threshold now in force, after the departed member's own questions and the
silent ballots of a lost role are dropped. -/
theorem baseHook_votes (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (s : State) :
    (baseHook change pre post threshold s).votes
      = KelGroups.Vote.sweepClosures threshold.count post
          (departedVotes change pre s.votes) := by
  cases change <;> rfl

/-! ## What survives the single-group engine about the fund and the votes -/

/-- The fund's key and a sample threshold, so that renaming either is noticed. -/
theorem comuneThresholdSanity_holds :
    comuneId = "comune" ∧ KelGroups.Vote.legacyThreshold 3 = 2 := ⟨rfl, rfl⟩

/-- The legacy majority of responsabili, for up to five of them. -/
theorem legacyThreshold_table :
    (List.range 6).map KelGroups.Vote.legacyThreshold = [0, 1, 1, 2, 2, 3] := by decide

/-- On an even franchise the legacy threshold is half, not a strict majority. -/
theorem legacyThreshold_not_strict_on_even {n : Nat} (_positive : 0 < n)
    (_even : n % 2 = 0) : 2 * KelGroups.Vote.legacyThreshold n ≤ n := by
  unfold KelGroups.Vote.legacyThreshold
  omega

/-- The common fund is a responsabile in no group, when no identity is named
with its key. -/
theorem comune_is_never_a_responsabile
    {name : KelGroups.Sovereign.Ident → KelGroups.Key}
    (hfund : ComuneNotAnIdentity name) (view : KelGroups.Sovereign.View) :
    isResponsabile (KelGroups.keyedView name view) comuneId = false := by
  have hnot : KelGroups.GroupView.isMember comuneId
      (KelGroups.keyedView name view) = false := by
    simpa [comune_not_a_member] using history_comune_not_a_member hfund view
  simp [isResponsabile, KelGroups.GroupView.isAdmin, KelGroups.GroupView.hasAdmin,
    hnot]

end Reactivegas

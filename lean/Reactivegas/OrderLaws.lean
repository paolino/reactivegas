import Reactivegas.Buying
import Reactivegas.Invariants
import Reactivegas.SupplyLaws

/-!
# What holds of an order and its pledge

In every state the members can reach, what each has pledged on a purchase by an
offer is what their order comes to. An order the account does not cover is
refused, and paying the producer spends exactly what was ordered.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)
open Reactivegas.Supply (Buy Line Offer orderCost)

/-- Every state the members can reach: from the empty one, by accepted events and
by what happens to the members. -/
inductive Reached (auth : BackdonateAuth) : Buying → Prop
  | empty : Reached auth Buying.empty
  | event {time : Nat} {w w' : Buying} {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key}
      {view : GroupView} {event : BuyingEvent} :
      Reached auth w → fold auth time threshold signer view w event = .ok w' → Reached auth w'
  | change {w : Buying} (change : KelGroups.BaseChange) (pre post : GroupView)
      (threshold : KelGroups.Sovereign.ThresholdRule) :
      Reached auth w → Reached auth (hook change pre post threshold w)

/-! ## Rows and orders, key by key -/

/-- Whose rows a collection holds. -/
abbrev rowsOf (col : Collection) : List Key := (col.accepted ++ col.pending).map (·.user)

theorem same_by {α β : Type} (f : α → β) {l : List α} (h : (l.map f).Nodup)
    {a b : α} (ha : a ∈ l) (hb : b ∈ l) (e : f a = f b) : a = b := by
  induction l with
  | nil => cases ha
  | cons x t ih =>
    rw [List.map_cons, List.nodup_cons] at h
    rcases List.mem_cons.mp ha with ea | ha <;> rcases List.mem_cons.mp hb with eb | hb
    · rw [ea, eb]
    · exact absurd (List.mem_map.mpr ⟨b, hb, (ea ▸ e).symm⟩) h.1
    · exact absurd (List.mem_map.mpr ⟨a, ha, eb ▸ e⟩) h.1
    · exact ih h.2 ha hb

private theorem sumPledges_perm {l l' : List Pledge} (h : l.Perm l') :
    sumPledges l = sumPledges l' := by
  induction h with
  | nil => rfl
  | cons x _ ih => simp only [sumPledges, ih]
  | swap x y l => simp only [sumPledges]; omega
  | trans _ _ ih ih' => exact ih.trans ih'

private theorem pledged_of_perm {col : Collection} {l : List Pledge}
    (h : (col.accepted ++ col.pending).Perm l) (u : Key) :
    pledgedBy u col = sumPledges (l.filter (·.user == u)) :=
  sumPledges_perm (h.filter _)

private theorem none_of_absent {l : List Pledge} {u : Key} (h : u ∉ l.map (·.user)) :
    l.filter (·.user == u) = [] := by
  refine List.filter_eq_nil_iff.mpr fun p hp => ?_
  simp only [beq_iff_eq]
  exact fun e => h (List.mem_map.mpr ⟨p, hp, e⟩)

private theorem filter_other {l : List Pledge} {u k : Key} (h : k ≠ u) :
    (l.filter (·.user != u)).filter (·.user == k) = l.filter (·.user == k) := by
  rw [List.filter_filter]
  refine List.filter_congr fun p _ => ?_
  by_cases e : p.user = k
  · simp [e, h]
  · simp [e]

private theorem filter_gone {l : List Pledge} {u : Key} :
    (l.filter (·.user != u)).filter (·.user == u) = [] := by
  rw [List.filter_filter]
  exact List.filter_eq_nil_iff.mpr fun p _ => by simp

@[simp] theorem repledged_id (col : Collection) (u : Key) (v : Int) :
    (repledged col u v).id = col.id := by
  simp only [repledged]
  split <;> simp

@[simp] theorem repledged_referente (col : Collection) (u : Key) (v : Int) :
    (repledged col u v).referente = col.referente := by
  simp only [repledged]
  split <;> simp

/-- An order leaves the rows of the others as they are, and one of its own if it
costs anything. -/
theorem repledged_rows (col : Collection) (u : Key) (v : Int) :
    ((repledged col u v).accepted ++ (repledged col u v).pending).Perm
      ((if 0 < v then [⟨u, v⟩] else []) ++
        (col.accepted.filter (·.user != u) ++ col.pending.filter (·.user != u))) := by
  simp only [repledged]
  split
  · exact placePledge_rows _ u v
  · exact .refl _

/-- **The buyer's own order waits for nobody**: what it costs is among the accepted
pledges at once, and nothing of theirs is left waiting. -/
theorem own_order_accepted {col : Collection} {u : Key} (own : col.referente = u) {v : Int}
    (cost : 0 < v) : ⟨u, v⟩ ∈ (repledged col u v).accepted
      ∧ ∀ p ∈ (repledged col u v).pending, p.user ≠ u := by
  simp [repledged, cost, placePledge, own]

theorem pledged_repledged (col : Collection) (u : Key) {v : Int} (hv : 0 ≤ v) (k : Key) :
    pledgedBy k (repledged col u v) = if k = u then v else pledgedBy k col := by
  rw [pledged_of_perm (repledged_rows col u v) k]
  simp only [pledgedBy, List.filter_append]
  by_cases e : k = u
  · subst e
    rw [if_pos rfl, filter_gone, filter_gone]
    by_cases hp : 0 < v
    · simp [hp, sumPledges]
    · simp [hp, sumPledges]; omega
  · rw [if_neg e, filter_other e, filter_other e]
    have other : (if 0 < v then [(⟨u, v⟩ : Pledge)] else []).filter (·.user == k) = [] := by
      split
      · simp [Ne.symm e]
      · rfl
    rw [other, List.nil_append]

private theorem sumPledges_without (l : List Pledge) (u : Key) :
    sumPledges (l.filter (·.user != u))
      = sumPledges l - sumPledges (l.filter (·.user == u)) := by
  induction l with
  | nil => rfl
  | cons p t ih =>
    by_cases e : p.user = u
    · simp only [List.filter_cons, bne, e, beq_self_eq_true, Bool.not_true, Bool.false_eq_true,
        if_false, if_true, sumPledges]
      simp only [bne] at ih
      omega
    · have b : (p.user == u) = false := beq_false_of_ne e
      simp only [List.filter_cons, bne, b, Bool.not_false, if_true, Bool.false_eq_true,
        if_false, sumPledges]
      simp only [bne] at ih
      omega

theorem escrow_repledged (col : Collection) (u : Key) {v : Int} (hv : 0 ≤ v) :
    escrowOf (repledged col u v) = escrowOf col - pledgedBy u col + v := by
  have row : sumPledges (if 0 < v then [(⟨u, v⟩ : Pledge)] else []) = v := by
    split
    · simp [sumPledges]
    · simp [sumPledges]; omega
  have rows := sumPledges_perm (repledged_rows col u v)
  simp only [sumPledges_append, row, sumPledges_without] at rows
  simp only [escrowOf, pledgedBy, sumPledges_append, List.filter_append]
  omega

theorem rows_repledged {col : Collection} (u : Key) (v : Int) (h : (rowsOf col).Nodup) :
    (rowsOf (repledged col u v)).Nodup := by
  have kept : ((col.accepted.filter (·.user != u) ++ col.pending.filter (·.user != u)).map
      (·.user)).Nodup := by
    refine h.sublist (List.Sublist.map _ ?_)
    exact List.filter_sublist.append List.filter_sublist
  have gone : u ∉ (col.accepted.filter (·.user != u) ++ col.pending.filter (·.user != u)).map
      (·.user) := by
    simp only [List.mem_map, List.mem_append, List.mem_filter, not_exists, not_and]
    intro p hp e
    rcases hp with ⟨_, hp⟩ | ⟨_, hp⟩ <;> simp [e] at hp
  refine ((repledged_rows col u v).map _).nodup_iff.mpr ?_
  by_cases hp : 0 < v
  · simp only [hp, if_true, List.singleton_append, List.map_cons]
    exact List.nodup_cons.mpr ⟨gone, kept⟩
  · simpa [hp] using kept

private theorem lookup_without_self {α : Type} (l : List (Key × α)) (u : Key) :
    (l.filter (·.1 != u)).lookup u = none := by
  simp only [List.lookup_eq_none_iff, List.mem_filter, bne_iff_ne, ne_eq, and_imp]
  intro p _ other same
  exact other (by simpa using same.symm)

private theorem lookup_without_other {α : Type} (l : List (Key × α)) {u k : Key} (e : k ≠ u) :
    (l.filter (·.1 != u)).lookup k = l.lookup k := by
  induction l with
  | nil => rfl
  | cons p ps ih =>
    obtain ⟨a, n⟩ := p
    by_cases ea : a = u
    · subst ea
      have apart : (k == a) = false := beq_false_of_ne e
      simp [List.lookup_cons, apart, ih]
    · simp [ea, List.lookup_cons, ih]

private theorem lookup_of_mem {α : Type} {l : List (Key × α)} (h : (l.map (·.1)).Nodup)
    {k : Key} {v : α} (hm : (k, v) ∈ l) : l.lookup k = some v := by
  induction l with
  | nil => cases hm
  | cons p ps ih =>
    obtain ⟨a, n⟩ := p
    simp only [List.map_cons, List.nodup_cons] at h
    rcases List.mem_cons.mp hm with e | hm
    · cases e; simp
    · have apart : (k == a) = false :=
        beq_false_of_ne fun e => h.1 (e ▸ List.mem_map.mpr ⟨(k, v), hm, rfl⟩)
      simp [List.lookup_cons, apart, ih h.2 hm]

theorem ordered_withOrder (b : Buy) (u : Key) (lines : List Line) (k : Key) :
    (b.withOrder u lines).ordered k = if k = u then lines else b.ordered k := by
  simp only [Buy.ordered, Buy.withOrder, List.lookup_append]
  by_cases e : k = u
  · subst e
    rw [if_pos rfl, lookup_without_self]
    cases lines <;> simp
  · rw [if_neg e, lookup_without_other _ e]
    have apart : (k == u) = false := beq_false_of_ne e
    have tail : (if lines.isEmpty then [] else [(u, lines)]).lookup k = none := by
      split
      · rfl
      · simp [List.lookup_cons, apart]
    rw [tail, Option.or_none]

private theorem keys_withOrder {b : Buy} (u : Key) (lines : List Line)
    (h : (b.orders.map (·.1)).Nodup) : ((b.withOrder u lines).orders.map (·.1)).Nodup := by
  have kept : ((b.orders.filter (·.1 != u)).map (·.1)).Nodup :=
    h.sublist (List.filter_sublist.map _)
  simp only [Buy.withOrder, List.map_append, List.nodup_append]
  refine ⟨kept, by split <;> simp, ?_⟩
  intro a ha c hc e
  split at hc
  · cases hc
  · simp only [List.map_cons, List.map_nil, List.mem_singleton] at hc
    subst hc; subst e
    obtain ⟨p, hp, e⟩ := List.mem_map.mp ha
    simp [e] at hp

/-! ## The collections, by their number -/

theorem pulled {c : CollId} {cols : List Collection} {x : Collection}
    {rest : List Collection} (h : pullCollection c cols = some (x, rest)) :
    cols.Perm (x :: rest) := by
  induction cols generalizing x rest with
  | nil => cases h
  | cons y t ih =>
    rw [pullCollection] at h
    split at h
    · cases h; exact .refl _
    · split at h
      · next z r hz => cases h; exact ((ih hz).cons y).trans (.swap _ _ _)
      · cases h

private theorem apart {c : CollId} {cols rest : List Collection} {x : Collection}
    (ids : (cols.map (·.id)).Nodup) (h : pullCollection c cols = some (x, rest)) :
    ∀ y ∈ rest, y.id ≠ c := by
  have n := ((pulled h).map (·.id)).nodup_iff.mp ids
  rw [List.map_cons, List.nodup_cons, pullCollection_id h] at n
  exact fun y hy e => n.1 (List.mem_map.mpr ⟨y, hy, e⟩)

private theorem rest_ids {c : CollId} {cols rest : List Collection} {x : Collection}
    (ids : (cols.map (·.id)).Nodup) (h : pullCollection c cols = some (x, rest)) :
    (rest.map (·.id)).Nodup := by
  have n := ((pulled h).map (·.id)).nodup_iff.mp ids
  exact (List.nodup_cons.mp (by simpa using n)).2

theorem same_collection {cols : List Collection} (ids : (cols.map (·.id)).Nodup)
    {a b : Collection} (ha : a ∈ cols) (hb : b ∈ cols) (h : a.id = b.id) : a = b :=
  same_by _ ids ha hb h

/-! ## What a money event does to the collections -/

/- What an accepted money event leaves of the collections: each is one that was
there, under its number and its buyer, with one row for each still; and on a
purchase by an offer only what was given back has moved. A wording for the
lemmas below, not a predicate of the model. -/
set_option quotPrecheck false in
local notation "Carried" => fun (bound : CollId → Bool) (gone : Option (Key × CollId))
    (before after : List Collection) =>
  (after.map (·.id)).Nodup ∧ ∀ y ∈ after, ∃ x ∈ before, y.id = x.id
    ∧ y.referente = x.referente
    ∧ ((rowsOf x).Nodup → (rowsOf y).Nodup
      ∧ (bound x.id = true → ∀ k, pledgedBy k y
          = if gone = some (k, x.id) then 0 else pledgedBy k x))

private theorem carried_same {bound : CollId → Bool} {cols : List Collection}
    (ids : (cols.map (·.id)).Nodup) : Carried bound none cols cols :=
  ⟨ids, fun y hy => ⟨y, hy, rfl, rfl, fun h => ⟨h, fun _ _ => by simp⟩⟩⟩

/-- The pulled collection changed, the others as they were. -/
private theorem carried_one {bound : CollId → Bool} {gone : Option (Key × CollId)}
    {c : CollId} {cols rest : List Collection} {x y : Collection}
    (ids : (cols.map (·.id)).Nodup) (h : pullCollection c cols = some (x, rest))
    (elsewhere : ∀ k d, gone = some (k, d) → d = c)
    (number : y.id = x.id) (buyer : y.referente = x.referente)
    (moved : (rowsOf x).Nodup → (rowsOf y).Nodup
      ∧ (bound x.id = true → ∀ k, pledgedBy k y
          = if gone = some (k, x.id) then 0 else pledgedBy k x)) :
    Carried bound gone cols (y :: rest) := by
  refine ⟨?_, fun z hz => ?_⟩
  · have n := ((pulled h).map (·.id)).nodup_iff.mp ids
    simpa [number] using n
  · rcases List.mem_cons.mp hz with rfl | hz
    · exact ⟨x, pullCollection_mem h, number, buyer, moved⟩
    · refine ⟨z, pullCollection_sublist h z hz, rfl, rfl, fun n => ⟨n, fun _ k => ?_⟩⟩
      have : gone ≠ some (k, z.id) := fun e => apart ids h z hz (elsewhere k z.id e)
      simp [this]

private theorem carried_less {bound : CollId → Bool} {c : CollId}
    {cols rest : List Collection} {x : Collection}
    (ids : (cols.map (·.id)).Nodup) (h : pullCollection c cols = some (x, rest)) :
    Carried bound none cols rest :=
  ⟨rest_ids ids h, fun z hz =>
    ⟨z, pullCollection_sublist h z hz, rfl, rfl, fun n => ⟨n, fun _ _ => by simp⟩⟩⟩

private theorem splitUser_perm {u : Key} {l : List Pledge} {v : Int} {r : List Pledge}
    (h : splitUser u l = some (v, r)) : l.Perm (⟨u, v⟩ :: r) := by
  induction l generalizing v r with
  | nil => cases h
  | cons p t ih =>
    rw [splitUser] at h
    split at h
    · next e =>
      cases h
      cases p
      subst e
      exact .refl _
    · split at h
      · next v' r' hz => cases h; exact ((ih hz).cons p).trans (.swap _ _ _)
      · cases h

/-- The same rows, in another order. -/
private theorem kept_rows {x y : Collection}
    (h : (y.accepted ++ y.pending).Perm (x.accepted ++ x.pending)) (n : (rowsOf x).Nodup) :
    (rowsOf y).Nodup ∧ ∀ k, pledgedBy k y = pledgedBy k x :=
  ⟨(h.map _).nodup_iff.mpr n, fun _ => sumPledges_perm (h.filter _)⟩

/-- One row taken off. -/
private theorem row_off {x y : Collection} {u : Key} {v : Int}
    (h : (x.accepted ++ x.pending).Perm (⟨u, v⟩ :: (y.accepted ++ y.pending)))
    (n : (rowsOf x).Nodup) :
    (rowsOf y).Nodup ∧ ∀ k, pledgedBy k y = if k = u then 0 else pledgedBy k x := by
  have m := (h.map (·.user)).nodup_iff.mp n
  rw [List.map_cons, List.nodup_cons] at m
  refine ⟨m.2, fun k => ?_⟩
  split
  · next e =>
    subst e
    simp only [pledgedBy, none_of_absent m.1, sumPledges]
  · next e =>
    rw [pledged_of_perm h k, List.filter_cons_of_neg (by simpa using Ne.symm e)]
    rfl

/-- One row's sum changed. -/
private theorem row_changed {x y : Collection} {u : Key} {v v' : Int} {l : List Pledge}
    (hx : (x.accepted ++ x.pending).Perm (⟨u, v⟩ :: l))
    (hy : (y.accepted ++ y.pending).Perm (⟨u, v'⟩ :: l))
    (n : (rowsOf x).Nodup) :
    (rowsOf y).Nodup ∧ ∀ k, pledgedBy k y = if k = u then v' else pledgedBy k x := by
  have m := (hx.map (·.user)).nodup_iff.mp n
  rw [List.map_cons] at m
  refine ⟨(hy.map (·.user)).nodup_iff.mpr (by rw [List.map_cons]; exact m), fun k => ?_⟩
  rw [pledged_of_perm hy k, pledged_of_perm hx k]
  split
  · next e =>
    subst e
    rw [List.filter_cons_of_pos (by simp),
      none_of_absent (List.nodup_cons.mp m).1]
    simp [sumPledges]
  · next e =>
    rw [List.filter_cons_of_neg (by simpa using Ne.symm e),
      List.filter_cons_of_neg (by simpa using Ne.symm e)]

theorem carried_money {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {s s' : State} {e : AppEvent} {bound : CollId → Bool}
    (ids : (s.collections.map (·.id)).Nodup)
    (h : appFold auth threshold signer view s e = .ok s')
    (noOpen : opensPurchase e = false)
    (noPledge : ∀ u c v, e = .pledge u c v → bound c = false)
    (noCorrect : ∀ u c v, e = .correctPledge u c v → bound c = true → v = 0) :
    Carried bound (givenBack e) s.collections s'.collections := by
  have core : ∀ t, appFoldCore auth threshold signer view s e = .ok t →
      Carried bound (givenBack e) s.collections t.collections := by
    have vote : ∀ {s₀ t : State} {θ : KelGroups.Vote.Threshold} {ev : KelGroups.Vote.VoteEvent},
        voteApply θ view s₀ signer ev = .ok t → t.collections = s₀.collections := by
      intro s₀ t θ ev hv
      unfold voteApply at hv
      split at hv
      · cases hv
      · cases hv; rfl
    have ofOk : ∀ {o : Option State} {t : State}, ofOption o = .ok t → o = some t := by
      intro o t hv
      cases o with
      | none => cases hv
      | some x => cases hv; rfl
    have spent : ∀ {target : EconomicTarget} {verdict : KelGroups.Vote.Verdict}
        {effect : State → Option State} {t : State},
        spendThen target verdict s effect = .ok t →
          ∃ s₀ : State, effect s₀ = some t ∧ s₀.collections = s.collections := by
      intro target verdict effect t hv
      unfold spendThen at hv
      split at hv
      · cases hv
      · next rest _ =>
        split at hv
        · next x hx => cases hv; exact ⟨_, hx, rfl⟩
        · cases hv
    intro t ht
    cases e with
    | openPurchase c => cases noOpen
    | openQuestion _ _ => rw [vote ht]; exact carried_same ids
    | cast _ _ => rw [vote ht]; exact carried_same ids
    | renounce _ => rw [vote ht]; exact carried_same ids
    | openBound qid kind target =>
      simp only [appFoldCore] at ht
      split at ht
      · rw [vote ht]; exact carried_same ids
      · cases ht
    | grantPermission c =>
      simp only [appFoldCore] at ht
      obtain ⟨s₀, hs, hc⟩ := spent ht
      simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, _, _, hs⟩ := hs
      cases hs
      rw [hc] at hp
      exact carried_one ids hp (fun _ _ g => by cases g) rfl rfl
        fun n => ⟨n, fun _ _ => by simp [givenBack, pledgedBy]⟩
    | denyPermission c =>
      simp only [appFoldCore] at ht
      split at ht
      · have hd := ofOk ht
        unfold denyByClosure at hd
        split at hd
        · cases hd
        · split at hd
          · cases hd
          · next col cs hp => cases hd; exact carried_less ids hp
      · cases ht
    | backdonate w =>
      simp only [appFoldCore] at ht
      obtain ⟨s₀, hs, hc⟩ := spent ht
      simp only [step] at hs
      split at hs
      · cases hs; simp only [hc]; exact carried_same ids
      · cases hs
    | deposit u v =>
      have hs := ofOk ht
      simp only [step] at hs
      split at hs
      · cases hs; exact carried_same ids
      · cases hs
    | withdraw u v =>
      have hs := ofOk ht
      simp only [step] at hs
      split at hs
      · cases hs; exact carried_same ids
      · cases hs
    | transferCassa f v =>
      have hs := ofOk ht
      simp only [step] at hs
      split at hs
      · cases hs; exact carried_same ids
      · cases hs
    | donate v =>
      have hs := ofOk ht
      simp only [step] at hs
      split at hs
      · cases hs; exact carried_same ids
      · cases hs
    | pledge u c v =>
      have hs := ofOk ht
      simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, _, hd, hs⟩ := hs
      cases hs
      have free := noPledge u c v rfl
      have absent : u ∉ rowsOf col := by
        unfold demand at hd
        split at hd
        · next ok =>
          simp only [Bool.and_eq_true, Bool.not_eq_true', List.any_eq_false,
            beq_iff_eq] at ok
          obtain ⟨⟨⟨⟨⟨_, a⟩, b⟩, _⟩, _⟩, _⟩ := ok
          intro m
          obtain ⟨p, hp, e⟩ := List.mem_map.mp m
          rcases List.mem_append.mp hp with hp | hp
          · exact a p hp e
          · exact b p hp e
        · cases hd
      refine carried_one ids hp (fun _ _ g => by cases g) (placePledge_id ..)
        (placePledge_referente ..) fun n => ⟨?_, fun hb => ?_⟩
      · refine ((placePledge_rows col u v).map _).nodup_iff.mpr ?_
        exact List.nodup_cons.mpr ⟨absent, n⟩
      · rw [pullCollection_id hp, free] at hb; cases hb
    | acceptPledge u c =>
      have hs := ofOk ht
      simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, ⟨v, pend⟩, hu, _, _, hs⟩ := hs
      cases hs
      have same : ((⟨u, v⟩ :: col.accepted) ++ pend).Perm (col.accepted ++ col.pending) :=
        List.perm_middle.symm.trans ((splitUser_perm hu).symm.append_left _)
      refine carried_one ids hp (fun _ _ g => by cases g) rfl rfl fun n => ?_
      obtain ⟨m, k⟩ := kept_rows (y := { col with pending := pend, accepted := ⟨u, v⟩ :: col.accepted })
        same n
      exact ⟨m, fun _ q => by simp [givenBack, k q]⟩
    | refusePledge u c =>
      have hs := ofOk ht
      simp only [step, Option.bind_eq_bind, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, hs⟩ := hs
      have finish : ∀ (y : Collection) (v : Int), y.id = col.id → y.referente = col.referente →
          (col.accepted ++ col.pending).Perm (⟨u, v⟩ :: (y.accepted ++ y.pending)) →
          Carried bound (givenBack (.refusePledge u c)) s.collections (y :: rest) := by
        intro y v number buyer off
        refine carried_one ids hp (fun _ _ g => by cases g; rfl) number buyer fun n => ?_
        obtain ⟨m, k⟩ := row_off (y := y) off n
        refine ⟨m, fun _ q => ?_⟩
        rw [k q, pullCollection_id hp]
        by_cases e : q = u
        · simp [givenBack, e]
        · simp [givenBack, e, Ne.symm e]
      split at hs
      · next v pend hu =>
        simp only [Option.pure_def, Option.bind_eq_some_iff] at hs
        obtain ⟨_, _, hs⟩ := hs
        cases hs
        exact finish { col with pending := pend } v rfl rfl
          (((splitUser_perm hu).append_left _).trans List.perm_middle)
      · simp only [Option.pure_def, Option.bind_eq_some_iff] at hs
        obtain ⟨⟨v, acc⟩, hu, _, _, hs⟩ := hs
        cases hs
        exact finish { col with accepted := acc } v rfl rfl ((splitUser_perm hu).append_right _)
    | correctPledge u c v' =>
      have hs := ofOk ht
      simp only [step, Option.bind_eq_bind, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, hs⟩ := hs
      have zero := noCorrect u c v' rfl
      have here : ∀ k d, givenBack (.correctPledge u c v') = some (k, d) → d = c := by
        intro k d g
        simp only [givenBack] at g
        split at g
        · cases g; rfl
        · cases g
      have finish : ∀ y : Collection, y.id = col.id → y.referente = col.referente →
          ((rowsOf col).Nodup → (rowsOf y).Nodup ∧ (∀ k, k ≠ u → pledgedBy k y = pledgedBy k col)
            ∧ (v' = 0 → pledgedBy u y = 0)) →
          Carried bound (givenBack (.correctPledge u c v')) s.collections (y :: rest) := by
        intro y number buyer moved
        refine carried_one ids hp here number buyer fun n => ?_
        obtain ⟨m, others, own⟩ := moved n
        refine ⟨m, fun hb q => ?_⟩
        rw [pullCollection_id hp] at hb ⊢
        have v0 : v' = 0 := zero hb
        by_cases e : q = u
        · subst e; simp [givenBack, v0, own v0]
        · simp [givenBack, v0, Ne.symm e, others q e]
      split at hs
      · next v acc hu =>
        simp only [Option.pure_def, Option.bind_eq_some_iff] at hs
        obtain ⟨_, _, hs⟩ := hs
        cases hs
        refine finish _ rfl rfl fun n => ?_
        obtain ⟨m, k⟩ := row_changed (y := { col with accepted := ⟨u, v'⟩ :: acc })
          (u := u) (v := v) (v' := v') (l := acc ++ col.pending)
          ((splitUser_perm hu).append_right _) (.refl _) n
        exact ⟨m, fun q e => by simp [k q, e], fun v0 => (k u).trans (by simp [v0])⟩
      · next hu =>
        simp only [Option.pure_def, Option.bind_eq_some_iff] at hs
        obtain ⟨⟨v, pend⟩, hv, _, _, hs⟩ := hs
        cases hs
        have off : (col.accepted ++ col.pending).Perm (⟨u, v⟩ :: (col.accepted ++ pend)) :=
          ((splitUser_perm hv).append_left _).trans List.perm_middle
        refine finish _ rfl rfl fun n => ?_
        by_cases v0 : v' = 0
        · rw [if_pos v0]
          obtain ⟨m, k⟩ := row_off (y := { col with pending := pend }) off n
          exact ⟨m, fun q e => by simp [k q, e], fun _ => by simp [k u]⟩
        · rw [if_neg v0]
          obtain ⟨m, k⟩ := row_changed (y := { col with pending := ⟨u, v'⟩ :: pend })
            (u := u) (v := v) (v' := v') (l := col.accepted ++ pend)
            off List.perm_middle n
          exact ⟨m, fun q e => by simp [k q, e], fun z => absurd z v0⟩
    | closePurchase c =>
      have hs := ofOk ht
      simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, _, _, hs⟩ := hs
      cases hs
      exact carried_less ids hp
    | failPurchase c =>
      have hs := ofOk ht
      simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
      obtain ⟨⟨col, rest⟩, hp, _, _, hs⟩ := hs
      cases hs
      exact carried_less ids hp
  unfold appFold at h
  split at h
  · next t heq => cases h; exact core t heq
  · cases h

/-! ## What is kept, whatever is signed -/

/-- What every reached state keeps of its purchases: numbers that name one of each,
one row and one order for each member, a collection for every purchase with its
buyer, and on a purchase by an offer each member's money equal to their order. -/
structure Matched (w : Buying) : Prop where
  numbers : (w.money.collections.map (·.id)).Nodup
  rows : ∀ col ∈ w.money.collections, (rowsOf col).Nodup
  once : (w.supply.buys.map (·.purchase)).Nodup
  orders : ∀ b ∈ w.supply.buys, (b.orders.map (·.1)).Nodup
  held : ∀ b ∈ w.supply.buys, ∃ col ∈ w.money.collections,
    col.id = b.purchase ∧ col.referente = b.buyer
  paid : ∀ b ∈ w.supply.buys, ∀ name, b.offer = some name → ∃ offer,
    w.supply.offer? name = some offer ∧ ∀ col ∈ w.money.collections, col.id = b.purchase →
      ∀ key, pledgedBy key col = (orderCost offer (b.ordered key) : Int)

theorem matched_empty : Matched Buying.empty :=
  ⟨.nil, (fun _ h => by cases h), .nil, (fun _ h => by cases h), (fun _ h => by cases h),
    fun _ h => by cases h⟩

theorem buy_of {s : Supply.State} {c : CollId} {b : Buy} (h : s.buy? c = some b) :
    b ∈ s.buys ∧ b.purchase = c :=
  ⟨List.mem_of_find?_eq_some h, by simpa using List.find?_some h⟩

theorem bound_of {s : Supply.State} (once : (s.buys.map (·.purchase)).Nodup)
    {b : Buy} (hb : b ∈ s.buys) (offer : b.offer.isSome = true) :
    isBound s b.purchase = true := by
  unfold isBound Supply.State.buy?
  cases hf : s.buys.find? (·.purchase == b.purchase) with
  | none => exact absurd (List.find?_eq_none.mp hf b hb) (by simp)
  | some x =>
    have e : x = b := same_by _ once (List.mem_of_find?_eq_some hf) hb
      (by simpa using List.find?_some hf)
    simp [e, offer]

private theorem isOpen_spec {s : State} {c : CollId} (h : isOpen s c = true) :
    ∃ col ∈ s.collections, col.id = c := by
  obtain ⟨col, hc, e⟩ := List.any_eq_true.mp h
  exact ⟨col, hc, by simpa using e⟩

/-- Purchases settled against money whose collections come from the ones before,
with the same rows' sums once the orders that go have gone. -/
private theorem matched_settled {w : Buying} (m : Matched w) {money : State}
    {paid : Option CollId} (gone : Option (Key × CollId))
    (c : Carried (isBound w.supply) gone w.money.collections money.collections) :
    Matched ⟨money, Supply.settle (isOpen money) paid (dropOrder w.supply gone), w.spending, w.producers⟩ := by
  have came : ∀ b' ∈ (Supply.settle (isOpen money) paid (dropOrder w.supply gone)).buys,
      ∃ b ∈ w.supply.buys, b'.purchase = b.purchase ∧ b'.buyer = b.buyer ∧ b'.offer = b.offer
        ∧ ((b.orders.map (·.1)).Nodup → (b'.orders.map (·.1)).Nodup)
        ∧ (∀ k, b'.ordered k = if gone = some (k, b.purchase) then [] else b.ordered k)
        ∧ isOpen money b'.purchase = true := by
    intro b' hb'
    obtain ⟨hb', opened⟩ := List.mem_filter.mp hb'
    cases gone with
    | none => exact ⟨b', hb', rfl, rfl, rfl, id, fun _ => by simp, opened⟩
    | some g =>
      obtain ⟨u, d⟩ := g
      simp only [dropOrder, Supply.State.onBuy, List.mem_map] at hb'
      obtain ⟨b, hb, rfl⟩ := hb'
      refine ⟨b, hb, ?_⟩
      by_cases e : b.purchase = d
      · simp only [e, beq_self_eq_true, if_true] at opened ⊢
        refine ⟨e.symm ▸ e, rfl, rfl, keys_withOrder u [], fun k => ?_, opened⟩
        rw [ordered_withOrder]
        by_cases ek : k = u
        · simp [ek]
        · simp [ek, Ne.symm ek]
      · have b0 : (b.purchase == d) = false := beq_false_of_ne e
        simp only [b0, Bool.false_eq_true, if_false] at opened ⊢
        refine ⟨trivial, trivial, trivial, id, fun k => ?_, opened⟩
        simp [Ne.symm e]
  have once : ((Supply.settle (isOpen money) paid (dropOrder w.supply gone)).buys.map
      (·.purchase)).Nodup := by
    have same : (dropOrder w.supply gone).buys.map (·.purchase)
        = w.supply.buys.map (·.purchase) := by
      cases gone with
      | none => rfl
      | some g =>
        obtain ⟨u, d⟩ := g
        simp only [dropOrder, Supply.State.onBuy, List.map_map]
        refine List.map_congr_left fun b _ => ?_
        simp only [Function.comp]
        split <;> rfl
    refine (same ▸ m.once).sublist (List.Sublist.map _ ?_)
    exact List.filter_sublist
  have offers : ∀ name, (Supply.settle (isOpen money) paid (dropOrder w.supply gone)).offer? name
      = w.supply.offer? name := by
    intro name
    cases gone <;> rfl
  refine ⟨c.1, fun col hc => ?_, once, fun b' hb' => ?_, fun b' hb' => ?_,
    fun b' hb' name hn => ?_⟩
  · obtain ⟨x, hx, _, _, moved⟩ := c.2 col hc
    exact (moved (m.rows x hx)).1
  · obtain ⟨b, hb, _, _, _, keys, _, _⟩ := came b' hb'
    exact keys (m.orders b hb)
  · obtain ⟨b, hb, number, buyer, _, _, _, opened⟩ := came b' hb'
    obtain ⟨col, hc, e⟩ := isOpen_spec opened
    obtain ⟨x, hx, ex, er, _⟩ := c.2 col hc
    obtain ⟨y, hy, ey, ry⟩ := m.held b hb
    have : x = y := same_collection m.numbers hx hy (by rw [ey, ← number, ← e, ex])
    exact ⟨col, hc, e, by rw [er, this, ry, buyer]⟩
  · obtain ⟨b, hb, number, _, offered, _, ordered, _⟩ := came b' hb'
    obtain ⟨offer, ho, money'⟩ := m.paid b hb name (offered ▸ hn)
    refine ⟨offer, (offers name).trans ho, fun col hc e key => ?_⟩
    obtain ⟨x, hx, ex, _, moved⟩ := c.2 col hc
    have xb : x.id = b.purchase := by rw [← ex, e, number]
    have bound : isBound w.supply x.id = true :=
      xb ▸ bound_of m.once hb (by rw [← offered, hn]; rfl)
    rw [(moved (m.rows x hx)).2 bound key, ordered key, xb]
    split
    · simp [orderCost]
    · exact money' x hx xb key

theorem supply_keeps {view : GroupView} {s s' : Supply.State} {signer : Key}
    {event : Supply.Event} (h : Supply.step view s signer event = some s') :
    s'.buys.map (·.purchase) = s.buys.map (·.purchase)
      ∧ ∀ b' ∈ s'.buys, ∃ b ∈ s.buys, b' = { b with taking := b'.taking, arrives := b'.arrives } := by
  have same : s'.buys = s.buys → s'.buys.map (·.purchase) = s.buys.map (·.purchase)
      ∧ ∀ b' ∈ s'.buys, ∃ b ∈ s.buys, b' = { b with taking := b'.taking, arrives := b'.arrives } :=
    fun e => ⟨by rw [e], fun b hb => ⟨b, e ▸ hb, rfl⟩⟩
  have flipped : ∀ (c : CollId) (t : Bool),
      (s.onBuy c fun b => { b with taking := t }).buys.map (·.purchase)
          = s.buys.map (·.purchase)
        ∧ ∀ b' ∈ (s.onBuy c fun b => { b with taking := t }).buys,
            ∃ b ∈ s.buys, b' = { b with taking := b'.taking, arrives := b'.arrives } := by
    intro c t
    simp only [Supply.State.onBuy, List.map_map, List.mem_map]
    refine ⟨List.map_congr_left fun b _ => ?_, ?_⟩
    · simp only [Function.comp]; split <;> rfl
    · rintro _ ⟨b, hb, rfl⟩
      exact ⟨b, hb, by split <;> rfl⟩
  have came : ∀ (c : CollId) (d : Option String),
      (s.onBuy c fun b => { b with arrives := d }).buys.map (·.purchase)
          = s.buys.map (·.purchase)
        ∧ ∀ b' ∈ (s.onBuy c fun b => { b with arrives := d }).buys,
            ∃ b ∈ s.buys, b' = { b with taking := b'.taking, arrives := b'.arrives } := by
    intro c d
    simp only [Supply.State.onBuy, List.map_map, List.mem_map]
    refine ⟨List.map_congr_left fun b _ => ?_, ?_⟩
    · simp only [Function.comp]; split <;> rfl
    · rintro _ ⟨b, hb, rfl⟩
      exact ⟨b, hb, by split <;> rfl⟩
  unfold Supply.step at h
  split at h
  · cases h
  · cases event with
    | stopOrders c =>
      simp only at h
      (repeat' split at h) <;> cases h
      exact flipped c false
    | takeOrders c =>
      simp only at h
      (repeat' split at h) <;> cases h
      exact flipped c true
    | arriveOn c day =>
      simp only at h
      (repeat' split at h) <;> cases h
      exact came c day
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> exact same rfl

/-- What one accepted order was, read back. -/
theorem order_spec {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (h : order time view w u c lines = some w') :
    ∃ b offer col rest, w.supply.buy? c = some b
      ∧ b.offer.bind w.supply.offer? = some offer
      ∧ pullCollection c w.money.collections = some (col, rest)
      ∧ mayOrder time view w u b lines (pledgedBy u col) (orderCost offer lines) = true
      ∧ w' = { w with
          money := { w.money with
            conti := bump w.money.conti u (pledgedBy u col - orderCost offer lines)
            collections := repledged col u (orderCost offer lines) :: rest }
          supply := w.supply.onBuy c fun b => b.withOrder u lines } := by
  simp only [order, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at h
  obtain ⟨b, hb, offer, ho, ⟨col, rest⟩, hc, _, hd, h⟩ := h
  cases h
  refine ⟨b, offer, col, rest, hb, Option.bind_eq_some_iff.mpr ho, hc, ?_, rfl⟩
  unfold demand at hd
  split at hd
  · assumption
  · cases hd

theorem order_of_fold {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying} {c : CollId} {lines : List Line}
    (h : fold auth time threshold signer view w (.order c lines) = .ok w') :
    order time view w signer c lines = some w' := by
  simp only [fold] at h
  split at h
  · next x hx => cases h; exact hx
  · cases h

private theorem matched_order {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (m : Matched w) (h : order time view w u c lines = some w') :
    Matched w' := by
  obtain ⟨b₀, offer, col, rest, hb₀, ho, hc, _, rfl⟩ := order_spec h
  obtain ⟨mem₀, at₀⟩ := buy_of hb₀
  have hcol := pullCollection_mem hc
  have number := pullCollection_id hc
  have v0 : (0 : Int) ≤ orderCost offer lines := Int.natCast_nonneg _
  have came : ∀ b' ∈ (w.supply.onBuy c fun b => b.withOrder u lines).buys,
      ∃ b ∈ w.supply.buys, b' = if b.purchase = c then b.withOrder u lines else b := by
    intro b' hb'
    simp only [Supply.State.onBuy, List.mem_map] at hb'
    obtain ⟨b, hb, rfl⟩ := hb'
    exact ⟨b, hb, by simp⟩
  have numbers : ((repledged col u (orderCost offer lines) :: rest).map (·.id)).Nodup := by
    have n := ((pulled hc).map (·.id)).nodup_iff.mp m.numbers
    simpa using n
  refine ⟨numbers, fun y hy => ?_, ?_, fun b' hb' => ?_, fun b' hb' => ?_,
    fun b' hb' name hn => ?_⟩
  · rcases List.mem_cons.mp hy with rfl | hy
    · exact rows_repledged u _ (m.rows col hcol)
    · exact m.rows y (pullCollection_sublist hc y hy)
  · have same : (w.supply.onBuy c fun b => b.withOrder u lines).buys.map (·.purchase)
        = w.supply.buys.map (·.purchase) := by
      simp only [Supply.State.onBuy, List.map_map]
      refine List.map_congr_left fun b _ => ?_
      simp only [Function.comp]
      split <;> rfl
    exact same ▸ m.once
  · obtain ⟨b, hb, rfl⟩ := came b' hb'
    split
    · exact keys_withOrder u lines (m.orders b hb)
    · exact m.orders b hb
  · obtain ⟨b, hb, rfl⟩ := came b' hb'
    have keep : (if b.purchase = c then b.withOrder u lines else b).purchase = b.purchase
        ∧ (if b.purchase = c then b.withOrder u lines else b).buyer = b.buyer := by
      split <;> exact ⟨rfl, rfl⟩
    rw [keep.1, keep.2]
    obtain ⟨x, hx, ex, rx⟩ := m.held b hb
    by_cases e : b.purchase = c
    · have : x = col := same_collection m.numbers hx hcol (by rw [ex, e, number])
      subst this
      exact ⟨_, List.mem_cons_self, by simpa using ex, by simpa using rx⟩
    · have : x ∈ col :: rest := (pulled hc).mem_iff.mp hx
      rcases List.mem_cons.mp this with rfl | hr
      · exact absurd (ex.symm.trans number) e
      · exact ⟨x, List.mem_cons_of_mem _ hr, ex, rx⟩
  · obtain ⟨b, hb, rfl⟩ := came b' hb'
    have keep : (if b.purchase = c then b.withOrder u lines else b).offer = b.offer
        ∧ (if b.purchase = c then b.withOrder u lines else b).purchase = b.purchase := by
      split <;> exact ⟨rfl, rfl⟩
    rw [keep.1] at hn
    obtain ⟨o, hoo, money⟩ := m.paid b hb name hn
    refine ⟨o, hoo, fun y hy ey key => ?_⟩
    rw [keep.2] at ey
    by_cases e : b.purchase = c
    · have eb : b = b₀ := same_by _ m.once hb mem₀ (by rw [e, at₀])
      have eo : o = offer := by
        rw [← eb, hn] at ho
        exact Option.some.inj (hoo.symm.trans ho)
      rcases List.mem_cons.mp hy with rfl | hy
      · rw [if_pos e, ordered_withOrder, pledged_repledged _ _ v0, eo]
        split
        · rfl
        · rw [← eo]; exact money col hcol (by rw [number, e]) key
      · exact absurd (ey.trans e) (apart m.numbers hc y hy)
    · rw [if_neg e]
      rcases List.mem_cons.mp hy with rfl | hy
      · exact absurd (ey.symm.trans (by simpa using number)) e
      · exact money y (pullCollection_sublist hc y hy) ey key

private theorem matched_opened {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w : Buying} {money : State} {c : CollId} {producer : Supply.Name}
    {offer request : Option Supply.Name} {closes : Option Nat} {arrives : Option String}
    (m : Matched w)
    (can : Supply.canOpen w.supply producer offer request = true)
    (h : appFold auth threshold signer view w.money (.openPurchase c) = .ok money) :
    Matched ⟨money, Supply.opened w.supply signer c producer offer request closes arrives,
      w.spending, w.producers⟩ := by
  have shape : money.collections = ⟨c, signer, false, [], []⟩ :: w.money.collections
      ∧ ∀ col ∈ w.money.collections, col.id ≠ c := by
    unfold appFold at h
    split at h
    · next t heq =>
      cases h
      simp only [appFoldCore] at heq
      have hs : step view w.money signer (.openPurchase c) auth = some t := by
        cases o : step view w.money signer (.openPurchase c) auth with
        | none => rw [o] at heq; cases heq
        | some x => rw [o] at heq; cases heq; rfl
      simp only [step] at hs
      split at hs
      · next ok =>
        cases hs
        refine ⟨rfl, fun col hc e => ?_⟩
        simp only [Bool.and_eq_true, Bool.not_eq_true', List.any_eq_false, beq_iff_eq] at ok
        exact ok.2 col hc e
      · cases hs
    · cases h
  obtain ⟨cols, fresh⟩ := shape
  have noBuy : ∀ b ∈ w.supply.buys, b.purchase ≠ c := by
    intro b hb e
    obtain ⟨col, hc, ec, _⟩ := m.held b hb
    exact fresh col hc (ec.trans e)
  have buys : (Supply.opened w.supply signer c producer offer request closes arrives).buys
      = w.supply.buys ++ [(⟨c, signer, producer, offer, request, [], true, closes, arrives⟩ : Buy)] := by
    cases request <;> rfl
  have offers : ∀ name, (Supply.opened w.supply signer c producer offer request closes arrives).offer? name
      = w.supply.offer? name := by
    intro name; cases request <;> rfl
  refine ⟨?_, fun col hc => ?_, ?_, fun b hb => ?_, fun b hb => ?_, fun b hb name hn => ?_⟩
  · rw [cols, List.map_cons, List.nodup_cons]
    exact ⟨fun h => by
      obtain ⟨col, hc, e⟩ := List.mem_map.mp h
      exact fresh col hc e, m.numbers⟩
  · rw [cols] at hc
    rcases List.mem_cons.mp hc with rfl | hc
    · exact .nil
    · exact m.rows col hc
  · rw [buys, List.map_append, List.nodup_append]
    refine ⟨m.once, by simp, fun a ha d hd e => ?_⟩
    simp only [List.map_cons, List.map_nil, List.mem_singleton] at hd
    obtain ⟨b, hb, eb⟩ := List.mem_map.mp ha
    exact noBuy b hb (eb.trans (e.trans hd))
  · rw [buys] at hb
    rcases List.mem_append.mp hb with hb | hb
    · exact m.orders b hb
    · rw [List.mem_singleton] at hb; subst hb; exact .nil
  · rw [buys] at hb
    rw [cols]
    rcases List.mem_append.mp hb with hb | hb
    · obtain ⟨col, hc, e, r⟩ := m.held b hb
      exact ⟨col, List.mem_cons_of_mem _ hc, e, r⟩
    · rw [List.mem_singleton] at hb; subst hb
      exact ⟨_, List.mem_cons_self, rfl, rfl⟩
  · rw [buys] at hb
    rcases List.mem_append.mp hb with hb | hb
    · obtain ⟨o, ho, paid⟩ := m.paid b hb name hn
      refine ⟨o, (offers name).trans ho, fun col hc e key => ?_⟩
      rw [cols] at hc
      rcases List.mem_cons.mp hc with rfl | hc
      · exact absurd e.symm (noBuy b hb)
      · exact paid col hc e key
    · rw [List.mem_singleton] at hb; subst hb
      simp only at hn
      have known : (w.supply.offer? name).isSome = true := by
        simp only [Supply.canOpen, hn, Option.all_some, Bool.and_eq_true] at can
        cases o : w.supply.offer? name with
        | none => rw [o] at can; simp at can
        | some _ => rfl
      obtain ⟨o, ho⟩ := Option.isSome_iff_exists.mp known
      refine ⟨o, (offers name).trans ho, fun col hc e key => ?_⟩
      rw [cols] at hc
      rcases List.mem_cons.mp hc with rfl | hc
      · simp [pledgedBy, sumPledges, Buy.ordered, orderCost]
      · exact absurd e (fresh col hc)

/-- Moving a last day leaves every order with its pledge. -/
private theorem matched_closing {w : Buying} (m : Matched w) (c : CollId) (closes : Nat) :
    Matched { w with supply := w.supply.onBuy c fun b => { b with closes := some closes } } := by
  have came : ∀ b' ∈ (w.supply.onBuy c fun b => { b with closes := some closes }).buys,
      ∃ b ∈ w.supply.buys, b'.purchase = b.purchase ∧ b'.buyer = b.buyer ∧ b'.offer = b.offer
        ∧ b'.orders = b.orders := by
    intro b' hb'
    simp only [Supply.State.onBuy, List.mem_map] at hb'
    obtain ⟨b, hb, rfl⟩ := hb'
    exact ⟨b, hb, by split <;> exact ⟨rfl, rfl, rfl, rfl⟩⟩
  have same : (w.supply.onBuy c fun b => { b with closes := some closes }).buys.map (·.purchase)
      = w.supply.buys.map (·.purchase) := by
    simp only [Supply.State.onBuy, List.map_map]
    refine List.map_congr_left fun b _ => ?_
    simp only [Function.comp]
    split <;> rfl
  refine ⟨m.numbers, m.rows, same ▸ m.once, fun b' hb' => ?_, fun b' hb' => ?_,
    fun b' hb' name hn => ?_⟩
  · obtain ⟨b, hb, _, _, _, e⟩ := came b' hb'
    rw [e]; exact m.orders b hb
  · obtain ⟨b, hb, ep, eb, _, _⟩ := came b' hb'
    rw [ep, eb]; exact m.held b hb
  · obtain ⟨b, hb, ep, _, eo, e⟩ := came b' hb'
    rw [eo] at hn
    obtain ⟨o, ho, paid⟩ := m.paid b hb name hn
    refine ⟨o, ho, fun y hy ey key => ?_⟩
    rw [ep] at ey
    simpa [Buy.ordered, e] using paid y hy ey key

theorem matched_fold {auth : BackdonateAuth} {time : Nat} {threshold : KelGroups.Sovereign.ThresholdRule}
    {signer : Key} {view : GroupView} {w w' : Buying} {event : BuyingEvent}
    (m : Matched w) (h : fold auth time threshold signer view w event = .ok w') : Matched w' := by
  cases event with
  | settle _ _ | askSharing _ | paySharing _ | producer _ => cases h
  | money e =>
    simp only [fold] at h
    split at h
    · cases h
    · next allowed =>
      split at h
      · next money hm =>
        cases h
        simp only [Bool.or_eq_true, not_or, Bool.not_eq_true] at allowed
        obtain ⟨⟨noOpen, hand⟩, _⟩ := allowed
        refine matched_settled m (givenBack e) (carried_money m.numbers hm noOpen ?_ ?_)
        · rintro u c v rfl; exact hand
        · rintro u c v rfl bound
          simp only [byHand, bound, Bool.true_and, Bool.not_eq_false', Bool.and_eq_true,
            beq_iff_eq] at hand
          exact hand.1
      · cases h
  | supply e =>
    simp only [fold] at h
    split at h
    · next supply hs =>
      cases h
      obtain ⟨numbers, came⟩ := supply_keeps hs
      refine ⟨m.numbers, m.rows, numbers ▸ m.once, fun b' hb' => ?_, fun b' hb' => ?_,
        fun b' hb' name hn => ?_⟩
      · obtain ⟨b, hb, e⟩ := came b' hb'
        rw [e]; exact m.orders b hb
      · obtain ⟨b, hb, e⟩ := came b' hb'
        rw [e]; exact m.held b hb
      · obtain ⟨b, hb, e⟩ := came b' hb'
        rw [e] at hn ⊢
        obtain ⟨o, ho, paid⟩ := m.paid b hb name hn
        exact ⟨o, Supply.offer_found_as_written hs ho, paid⟩
    · cases h
  | order c lines => exact matched_order m (order_of_fold h)
  | openFrom c producer offer request closes arrives =>
    simp only [fold] at h
    split at h
    · next can =>
      split at h
      · next money hm =>
        cases h
        simp only [Bool.and_eq_true] at can
        exact matched_opened m can.1.1 hm
      · cases h
    · cases h
  | closeOn c closes =>
    simp only [fold] at h
    split at h
    · cases h; exact matched_closing m c closes
    · cases h

private theorem stripped (r : Key) (cols : List Collection) :
    (stripCollections r cols).1.Sublist cols := by
  induction cols with
  | nil => exact .slnil
  | cons c t ih =>
    simp only [stripCollections]
    split
    · exact ih.cons _
    · exact ih.cons₂ _

private theorem hook_collections (change : KelGroups.BaseChange) (pre post : GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (s : State) :
    (baseHook change pre post threshold s).collections.Sublist s.collections := by
  have cleaned : (economicCleanup change pre post s).collections.Sublist s.collections := by
    unfold economicCleanup
    cases change with
    | memberRemoved key =>
      simp only [absorbConto]
      split
      · exact stripped key _
      · exact .refl _
    | adminRevoked key =>
      simp only
      split
      · exact stripped key _
      · exact .refl _
    | _ => exact .refl _
  exact cleaned

theorem matched_hook {w : Buying} (m : Matched w) (change : KelGroups.BaseChange)
    (pre post : GroupView) (threshold : KelGroups.Sovereign.ThresholdRule) :
    Matched (hook change pre post threshold w) := by
  have sub := hook_collections change pre post threshold w.money
  have carried : Carried (isBound w.supply) none w.money.collections
      (baseHook change pre post threshold w.money).collections :=
    ⟨m.numbers.sublist (sub.map _), fun y hy =>
      ⟨y, sub.subset hy, rfl, rfl, fun n => ⟨n, fun _ _ => by simp⟩⟩⟩
  have settled := matched_settled m (paid := none) none carried
  unfold hook
  cases departed change <;> exact ⟨settled.numbers, settled.rows, settled.once, settled.orders,
    settled.held, settled.paid⟩

theorem reached_matched {auth : BackdonateAuth} {w : Buying} (h : Reached auth w) :
    Matched w := by
  induction h with
  | empty => exact matched_empty
  | event _ ok ih => exact matched_fold ih ok
  | change c pre post threshold _ ih => exact matched_hook ih c pre post threshold

/-! ## The order is its pledge -/

/-- **In every state the members can reach**, on every open purchase by an offer
each key has pledged, accepted or waiting, what their order comes to: nothing
when they have no order. -/
theorem order_is_its_pledge {auth : BackdonateAuth} {w : Buying} (h : Reached auth w) :
    ∀ b ∈ w.supply.buys, ∀ name, b.offer = some name →
      ∃ offer col, w.supply.offer? name = some offer ∧ col ∈ w.money.collections
        ∧ col.id = b.purchase
        ∧ ∀ key, pledgedBy key col = (orderCost offer (b.ordered key) : Int) := by
  intro b hb name hn
  have m := reached_matched h
  obtain ⟨offer, ho, paid⟩ := m.paid b hb name hn
  obtain ⟨col, hc, e, _⟩ := m.held b hb
  exact ⟨offer, col, ho, hc, e, paid col hc e⟩

/-- With less on the account than what the order adds to the pledge, it is
refused. -/
theorem short_account_cannot_order {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w : Buying} {c : CollId} {lines : List Line} {b : Buy} {offer : Offer}
    {col : Collection} {rest : List Collection}
    (hb : w.supply.buy? c = some b) (ho : b.offer.bind w.supply.offer? = some offer)
    (hc : pullCollection c w.money.collections = some (col, rest))
    (short : bal w.money.conti signer < orderCost offer lines - pledgedBy signer col) :
    fold auth time threshold signer view w (.order c lines) = .error StepError.rejected := by
  have refused : order time view w signer c lines = none := by
    cases h : order time view w signer c lines with
    | none => rfl
    | some w' =>
      obtain ⟨b', offer', col', rest', hb', ho', hc', may, _⟩ := order_spec h
      rw [hb] at hb'; cases hb'
      rw [ho] at ho'; cases ho'
      rw [hc] at hc'; cases hc'
      simp only [mayOrder, Bool.and_eq_true, decide_eq_true_eq] at may
      omega
  simp only [fold, refused]

/-- Whoever signs an order changes only their own. -/
theorem order_is_ones_own {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying} {c : CollId} {lines : List Line}
    (h : fold auth time threshold signer view w (.order c lines) = .ok w') (other : Key)
    (hne : other ≠ signer) (theirs : List Line) (purchase : CollId) :
    (∃ b ∈ w'.supply.buys, b.purchase = purchase ∧ (other, theirs) ∈ b.orders)
      ↔ ∃ b ∈ w.supply.buys, b.purchase = purchase ∧ (other, theirs) ∈ b.orders := by
  obtain ⟨_, _, _, _, _, _, _, _, rfl⟩ := order_spec (order_of_fold h)
  have kept : ∀ b : Buy, (other, theirs) ∈ (b.withOrder signer lines).orders
      ↔ (other, theirs) ∈ b.orders := by
    intro b
    simp only [Buy.withOrder, List.mem_append, List.mem_filter]
    constructor
    · rintro (⟨h, _⟩ | h)
      · exact h
      · split at h
        · cases h
        · simp at h; exact absurd h.1 hne
    · exact fun h => Or.inl ⟨h, by simpa using hne⟩
  simp only [Supply.State.onBuy, List.mem_map]
  constructor
  · rintro ⟨_, ⟨b, hb, rfl⟩, hp, ho⟩
    refine ⟨b, hb, ?_, ?_⟩
    · split at hp <;> exact hp
    · split at ho
      · exact (kept b).mp ho
      · exact ho
  · rintro ⟨b, hb, hp, ho⟩
    refine ⟨_, ⟨b, hb, rfl⟩, ?_, ?_⟩
    · split <;> exact hp
    · split
      · exact (kept b).mpr ho
      · exact ho

/-! ## The money's invariants, over the new step -/

/-- An order moves money between an account and a purchase and nowhere else. -/
theorem order_conserves {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (hc : conservation w.money) (h : order time view w u c lines = some w') :
    conservation w'.money := by
  obtain ⟨_, offer, col, rest, _, _, hp, _, rfl⟩ := order_spec h
  have v0 : (0 : Int) ≤ orderCost offer lines := Int.natCast_nonneg _
  simp only [conservation] at hc ⊢
  rw [pullCollection_sum hp] at hc
  rw [bump_sum, escrowSum_cons, escrow_repledged _ _ v0]
  omega

private theorem order_accounts {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (h : order time view w u c lines = some w') :
    (∀ k, k ≠ u → bal w'.money.conti k = bal w.money.conti k) ∧ 0 ≤ bal w'.money.conti u
      ∧ ((∀ col ∈ w.money.collections, ∀ p ∈ col.accepted ++ col.pending, 0 ≤ p.amount) →
          ∀ col ∈ w'.money.collections, ∀ p ∈ col.accepted ++ col.pending, 0 ≤ p.amount) := by
  obtain ⟨_, offer, col, rest, _, _, hp, may, rfl⟩ := order_spec h
  simp only [mayOrder, Bool.and_eq_true, decide_eq_true_eq] at may
  refine ⟨fun k e => bal_bump_ne e, ?_, fun old y hy p hr => ?_⟩
  · dsimp only
    rw [bal_bump]
    omega
  · rcases List.mem_cons.mp hy with rfl | hy
    · have hr := (repledged_rows ..).mem_iff.mp hr
      simp only [List.mem_append, List.mem_filter] at hr
      rcases hr with hr | ⟨hr, _⟩ | ⟨hr, _⟩
      · split at hr
        · rw [List.mem_singleton] at hr; subst hr; dsimp only; omega
        · cases hr
      · exact old col (pullCollection_mem hp) p (List.mem_append_left _ hr)
      · exact old col (pullCollection_mem hp) p (List.mem_append_right _ hr)
    · exact old y (pullCollection_sublist hp y hy) p hr

/-- No member's account goes below zero by an order, and no pledge is below zero. -/
theorem order_keeps_solvent {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (hs : solvent view w.money) (h : order time view w u c lines = some w') :
    solvent view w'.money := by
  obtain ⟨others, own, rows⟩ := order_accounts h
  refine ⟨fun k hk => ?_, rows hs.2⟩
  by_cases e : k = u
  · rw [e]; exact own
  · rw [others k e]; exact hs.1 k hk

theorem moneySound_order {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (hs : MoneySound w.money) (h : order time view w u c lines = some w') :
    MoneySound w'.money := by
  obtain ⟨others, own, rows⟩ := order_accounts h
  refine ⟨order_conserves hs.conserved h, fun k hk => ?_, rows hs.pledges⟩
  by_cases e : k = u
  · rw [e]; exact own
  · rw [others k e]; exact hs.accounts k hk

/-- The money of every reached state is sound. -/
theorem reached_moneySound {auth : BackdonateAuth} {w : Buying} (h : Reached auth w) :
    MoneySound w.money := by
  induction h with
  | empty => exact moneySound_empty
  | event _ ok ih =>
    rename_i event _
    have moved := fold_money ok
    cases event with
    | settle _ _ | askSharing _ | paySharing _ | producer _ => exact moved.elim
    | money e => exact moneySound_appFold ih moved
    | supply e => exact moved ▸ ih
    | order c lines => exact moneySound_order ih (order_of_fold ok)
    | openFrom c producer offer request closes arrives => exact moneySound_appFold ih moved
    | closeOn c closes => exact moved ▸ ih
  | change c pre post threshold _ ih => exact moneySound_baseHook c pre post threshold ih

private theorem unique_of_rows {col : Collection} (h : (rowsOf col).Nodup) :
    uniquePledges col :=
  fun _ hp _ hq e => same_by _ h hp hq e

/-- An order leaves each member one row. -/
theorem order_keeps_one_row {time : Nat} {view : GroupView} {w w' : Buying} {u : Key} {c : CollId}
    {lines : List Line} (hs : ∀ col ∈ w.money.collections, (rowsOf col).Nodup)
    (h : order time view w u c lines = some w') : allUniquePledges w'.money := by
  obtain ⟨_, offer, col, rest, _, _, hp, _, rfl⟩ := order_spec h
  intro y hy
  refine unique_of_rows ?_
  rcases List.mem_cons.mp hy with rfl | hy
  · exact rows_repledged u _ (hs col (pullCollection_mem hp))
  · exact hs y (pullCollection_sublist hp y hy)

/-- One row for each member on every purchase, in every reached state. -/
theorem reached_one_row {auth : BackdonateAuth} {w : Buying} (h : Reached auth w) :
    allUniquePledges w.money :=
  fun col hc => unique_of_rows ((reached_matched h).rows col hc)

/-! ## Paying spends the orders -/

private theorem sum_outside {α : Type} (f : α → Int) (p : α → Bool) (l : List α)
    (zero : ∀ a ∈ l, p a = false → f a = 0) : (l.map f).sum = ((l.filter p).map f).sum := by
  induction l with
  | nil => rfl
  | cons a t ih =>
    have rest := ih fun b hb => zero b (List.mem_cons_of_mem _ hb)
    cases h : p a
    · simp [h, rest, zero a List.mem_cons_self h]
    · simp [h, rest]

private theorem sum_nothing (f : Key → Int) (l : List Key) (zero : ∀ k ∈ l, f k = 0) :
    (l.map f).sum = 0 := by
  induction l with
  | nil => rfl
  | cons k t ih =>
    simp [zero k List.mem_cons_self, ih fun j hj => zero j (List.mem_cons_of_mem _ hj)]

private theorem sum_of_perm {l l' : List Int} (h : l.Perm l') : l.sum = l'.sum := by
  induction h with
  | nil => rfl
  | cons x _ ih => simp [ih]
  | swap x y l => simp only [List.sum_cons]; omega
  | trans _ _ ih ih' => exact ih.trans ih'

/-- Two lists without repetitions add up the same, when what is in only one of
them counts nothing. -/
private theorem sum_either (f : Key → Int) {ks us : List Key} (nk : ks.Nodup) (nu : us.Nodup)
    (only : ∀ k ∈ ks, k ∉ us → f k = 0) (only' : ∀ k ∈ us, k ∉ ks → f k = 0) :
    (ks.map f).sum = (us.map f).sum := by
  induction ks generalizing us with
  | nil => exact (sum_nothing f us fun k hk => only' k hk (by simp)).symm
  | cons k t ih =>
    obtain ⟨fresh, nt⟩ := List.nodup_cons.mp nk
    by_cases h : k ∈ us
    · have split := sum_of_perm ((List.perm_cons_erase h).map f)
      rw [List.map_cons, List.sum_cons] at split
      rw [List.map_cons, List.sum_cons, split]
      congr 1
      refine ih nt (nu.erase k) (fun j hj out => ?_) (fun j hj out => ?_)
      · refine only j (List.mem_cons_of_mem _ hj) fun inside => out ?_
        exact nu.mem_erase_iff.mpr ⟨fun e => fresh (e ▸ hj), inside⟩
      · obtain ⟨ne, inside⟩ := nu.mem_erase_iff.mp hj
        exact only' j inside (by simp [ne, out])
    · rw [List.map_cons, List.sum_cons, only k List.mem_cons_self h, Int.zero_add]
      refine ih nt nu (fun j hj out => only j (List.mem_cons_of_mem _ hj) out) fun j hj out => ?_
      refine only' j hj ?_
      have ne : j ≠ k := fun e => h (e ▸ hj)
      simp [ne, out]

private theorem pledges_by_user {l : List Pledge} (n : (l.map (·.user)).Nodup) :
    sumPledges l
      = ((l.map fun p => p.user).map fun k : Key => sumPledges (l.filter fun p => p.user == k)).sum := by
  have own : ∀ p ∈ l, sumPledges (l.filter (·.user == p.user)) = p.amount := by
    intro p hp
    obtain ⟨a, b, rfl⟩ := List.append_of_mem hp
    have m := (List.perm_middle.map fun q : Pledge => q.user).nodup_iff.mp n
    rw [List.map_cons, List.nodup_cons, List.map_append, List.mem_append, not_or] at m
    simp [List.filter_append, none_of_absent m.1.1, none_of_absent m.1.2, sumPledges]
  have total : ∀ t : List Pledge, sumPledges t = (t.map (·.amount)).sum := by
    intro t
    induction t with
    | nil => rfl
    | cons p t ih => simp [sumPledges, ih]
  rw [total l, List.map_map]
  exact congrArg List.sum (List.map_congr_left fun p hp => (own p hp).symm)

/-- Paying the producer of a purchase by an offer takes from the buyer's cash the
sum of what the orders cost. -/
theorem paying_spends_the_orders {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying} {c : CollId} {b : Buy} {name : Supply.Name} (h : Reached auth w)
    (paid : fold auth time threshold signer view w (.money (.closePurchase c)) = .ok w')
    (hb : w.supply.buy? c = some b) (bound : b.offer = some name) :
    ∃ offer, w.supply.offer? name = some offer ∧ b.buyer = signer
      ∧ bal w'.money.casse signer
          = bal w.money.casse signer - (b.orders.map fun o => (orderCost offer o.2 : Int)).sum := by
  have m := reached_matched h
  obtain ⟨mem, atc⟩ := buy_of hb
  obtain ⟨offer, ho, money⟩ := m.paid b mem name bound
  have moved : appFold auth threshold signer view w.money (.closePurchase c) = .ok w'.money :=
    fold_money paid
  unfold appFold at moved
  split at moved
  · next t ht =>
    have hs : step view w.money signer (.closePurchase c) auth = some t := by
      simp only [appFoldCore] at ht
      cases o : step view w.money signer (.closePurchase c) auth with
      | none => rw [o] at ht; cases ht
      | some x => rw [o] at ht; cases ht; rfl
    simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
    obtain ⟨⟨col, rest⟩, hp, _, hd, hs⟩ := hs
    cases hs
    have eq := Except.ok.inj moved
    have ok : col.referente = signer ∧ col.pending = [] := by
      unfold demand at hd
      split at hd
      · next ok =>
        simp only [Bool.and_eq_true, beq_iff_eq, List.isEmpty_iff] at ok
        exact ⟨ok.1.1.1.2, ok.1.2⟩
      · cases hd
    have hcol := pullCollection_mem hp
    have number : col.id = b.purchase := (pullCollection_id hp).trans atc.symm
    have buyer : b.buyer = signer := by
      obtain ⟨x, hx, ex, rx⟩ := m.held b mem
      have : x = col := same_collection m.numbers hx hcol (by rw [ex, number])
      rw [← rx, this, ok.1]
    refine ⟨offer, ho, buyer, ?_⟩
    have cash : bal w'.money.casse signer
        = bal w.money.casse signer - sumPledges col.accepted := by
      rw [← eq]
      simp only [pruneAuth, ok.1, bal_bump]
      omega
    have nodup : (col.accepted.map (·.user)).Nodup := by
      simpa [rowsOf, ok.2] using m.rows col hcol
    have own : ∀ k, sumPledges (col.accepted.filter (·.user == k))
        = (orderCost offer (b.ordered k) : Int) := by
      intro k
      rw [← money col hcol number k]
      simp [pledgedBy, ok.2]
    have keys := m.orders b mem
    have spent : (b.orders.map fun o => (orderCost offer o.2 : Int))
        = (b.orders.map (·.1)).map fun k => (orderCost offer (b.ordered k) : Int) := by
      rw [List.map_map]
      refine List.map_congr_left fun o ho => ?_
      simp only [Function.comp, Buy.ordered, lookup_of_mem keys (k := o.1) (v := o.2) ho,
        Option.getD_some]
    rw [cash, spent, pledges_by_user nodup]
    simp only [own]
    refine congrArg _ (sum_either _ nodup keys (fun k _ out => ?_) fun k _ out => ?_)
    · have none : b.orders.lookup k = none := by
        rw [List.lookup_eq_none_iff]
        intro p hp'
        simp only [bne_iff_ne, ne_eq]
        exact fun e => out (List.mem_map.mpr ⟨p, hp', e.symm⟩)
      simp [Buy.ordered, none, orderCost]
    · rw [← own k, none_of_absent out]
      rfl
  · cases moved

/-! ## The group's own histories -/

/-- Every state a group's history gives is a reached one, so what is proved of
reached states holds of it. -/
theorem history_reached {name : KelGroups.Sovereign.Ident → Key} {auth : BackdonateAuth}
    {C : KelGroups.Sovereign.Assumptions} {skew : Nat} {decode : Nat → Option BuyingEvent}
    {gs : KelGroups.GroupState Buying}
    (h : KelGroups.History (integration name auth C skew decode) gs) :
    Reached auth gs.appFold := by
  have told : ∀ (happenings : List KelGroups.Sovereign.Happening) (w : Buying),
      Reached auth w →
        Reached auth (KelGroups.told (integration name auth C skew decode) happenings w) := by
    intro happenings
    induction happenings with
    | nil => intro w hw; exact hw
    | cons x rest ih =>
      intro w hw
      exact ih _ (.change _ _ _ _ hw)
  induction h with
  | empty => exact .empty
  | admit _ _ _ action h ih =>
    rename_i gs next _ _
    obtain ⟨_, hresult⟩ := KelGroups.admitAction_eq_some.mp h
    have hnext := congrArg Prod.fst hresult
    dsimp only at hnext
    rw [hnext]
    unfold KelGroups.interpret
    simp only
    split
    · split
      · exact told _ _ (told _ _ ih)
      · split
        · next heq => exact told _ _ (.event (told _ _ ih) heq)
        · exact told _ _ (told _ _ ih)
    · exact told _ _ (told _ _ ih)

end Reactivegas.Buying

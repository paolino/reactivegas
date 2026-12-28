import Reactivegas.Predicates
import Reactivegas.Step
import Reactivegas.Departed
import Reactivegas.Invariants

/-!
# Executable Bool mirrors for the law predicates (S4-B, #66)

For each finite law/state `Prop` in `Reactivegas.Predicates` (except the named
exceptions below) this module ships an independently implemented `Bool` mirror
and proves the exact correspondence `P … ↔ B … = true`.

Rules honoured throughout:
* existing expressions are RELATED, never duplicated: `P01` relates
  `comune_not_a_member` to the existing `KelGroups.GroupView.isMember`, and
  `P07` relates `permissionToClose` to its existing
  `permitted && pending.isEmpty` expression. No new runtime is introduced for
  either (R4);
* equality is decided with `decide` over `DecidableEq` instances, never with
  bare `BEq` (NOTE-003);
* finite list reductions preserve lookup semantics on ARBITRARY states: no
  well-formedness (`Nodup`) premise appears in any statement. Duplicate keys
  are handled by first-match-consistent reductions, absent keys by the
  default-balance lemma
  (`bal_absent`) (R14, R15);
* no original definition or theorem is touched (R1, R5).

Named exceptions (covered by `scripts/check-lean-mirrors`, not here):
* `authorizedStep` (P11) — definitional projection onto the existing
  `isResponsabile`; per-constructor relating evidence lives in the checker;
* `stalled` (R0) — already executable (`stalledDecidable`, and it evaluates);
* `Reach` (P13) — NOT-EXECUTABLE, bounded: per ruling RG-S4-REACH-20260906 an
  arbitrary-state decision procedure is NOT-REQUIRED for this milestone (the
  required observable is finite-history validation, owned as S5); not an
  undecidability claim and not inferred from absent callers.
-/

/-- Balance lookup of an absent key is the default zero. -/
private theorem bal_absent {m : List (KelGroups.Key × Int)} {u : KelGroups.Key}
    (h : u ∉ m.map Prod.fst) : bal m u = 0 := by
  induction m with
  | nil => rfl
  | cons entry rest ih =>
      obtain ⟨k, v⟩ := entry
      rw [bal_cons]
      by_cases hku : k = u
      · subst hku
        exact absurd (List.mem_map.mpr ⟨(k, v), List.mem_cons_self, rfl⟩) h
      · simp only [hku, if_false]
        exact ih (fun hm => h (List.mem_cons_of_mem _ hm))

/-- Member-list occurrence and the canonical membership test coincide. -/
private theorem keys_mem_coe (view : KelGroups.GroupView) (u : KelGroups.Key) :
    u ∈ view.members ↔ ↑(KelGroups.GroupView.isMember u view) := by
  simp [KelGroups.GroupView.isMember]

/-- P02 mirror: conservation is already a closed arithmetic equation. -/
def conservationB (s : State) : Bool :=
  decide (sumBal s.casse - sumBal s.conti - escrowSum s.collections = 0)

/-- P02 correspondence. -/
theorem conservation_corr (s : State) : conservation s ↔ conservationB s = true := by
  simp only [conservation, conservationB, decide_eq_true_eq]

/-- A key the view calls a member is listed. -/
theorem view_mem_of_isMember {view : KelGroups.GroupView} {u : KelGroups.Key}
    (h : KelGroups.GroupView.isMember u view = true) : u ∈ view.members := by
  simpa [KelGroups.GroupView.isMember] using h

/-- A listed key is a member. -/
theorem isMember_of_view_mem {view : KelGroups.GroupView} {u : KelGroups.Key}
    (h : u ∈ view.members) : KelGroups.GroupView.isMember u view = true := by
  simpa [KelGroups.GroupView.isMember] using h

/-- P01 correspondence: RELATES the existing `isMember` expression (R4).
No new runtime is introduced. -/
theorem comune_not_a_member_corr (view : KelGroups.GroupView) :
    comune_not_a_member view ↔ ((!KelGroups.GroupView.isMember comuneId view) = true) := by
  unfold comune_not_a_member
  cases KelGroups.GroupView.isMember comuneId view <;> simp

/-- P03 mirror: member balances over the member-list keys (duplicates give
redundant identical checks), pledged amounts over the collection lists. -/
def solventB (view : KelGroups.GroupView) (s : State) : Bool :=
  view.members.all (fun u => decide (bal s.conti u ≥ 0)) &&
  s.collections.all (fun col =>
    (col.accepted ++ col.pending).all (fun p => decide (0 ≤ p.amount)))

/-- P03 correspondence: exact on arbitrary states, no well-formedness premise. -/
theorem solvent_corr (view : KelGroups.GroupView) (s : State) :
    solvent view s ↔ solventB view s = true := by
  simp only [solvent, solventB, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq,
    keys_mem_coe]

/-- P04 mirror: existential over the member-list keys. -/
def insolventB (view : KelGroups.GroupView) (s : State) : Bool :=
  view.members.any (fun u => decide (bal s.conti u < 0))

/-- P04 correspondence: exact on arbitrary states, no well-formedness premise. -/
theorem insolvent_corr (view : KelGroups.GroupView) (s : State) :
    insolvent view s ↔ insolventB view s = true := by
  simp only [insolvent, insolventB, List.any_eq_true, decide_eq_true_eq, keys_mem_coe]

/-- P05 mirror: pairwise uniqueness check over the pledge lists. -/
def uniquePledgesB (col : Collection) : Bool :=
  (col.accepted ++ col.pending).all fun p =>
    (col.accepted ++ col.pending).all fun q =>
      (!decide (p.user = q.user) || decide (p = q))

/-- Pointwise step for P05 (decided Booleans, `DecidableEq Pledge`). -/
private theorem uniquePledges_pt (p q : Pledge) :
    ((!decide (p.user = q.user) || decide (p = q)) = true) ↔
      (p.user = q.user → p = q) := by
  cases h1 : decide (p.user = q.user) <;> cases h2 : decide (p = q) <;> simp_all

/-- P05 correspondence. -/
theorem uniquePledges_corr (col : Collection) :
    uniquePledges col ↔ uniquePledgesB col = true := by
  simp only [uniquePledges, uniquePledgesB, List.all_eq_true, uniquePledges_pt]

/-- P06 mirror: per-collection uniqueness over the state lists. -/
def allUniquePledgesB (s : State) : Bool :=
  s.collections.all fun col => uniquePledgesB col

/-- P06 correspondence. -/
theorem allUniquePledges_corr (s : State) :
    allUniquePledges s ↔ allUniquePledgesB s = true := by
  simp only [allUniquePledges, allUniquePledgesB, List.all_eq_true, uniquePledges_corr]

/-- P07 correspondence: RELATES the existing `permitted && pending.isEmpty`
expression (R4). No new runtime is introduced. -/
theorem permissionToClose_corr (col : Collection) :
    permissionToClose col ↔ ((col.permitted && col.pending.isEmpty) = true) := by
  obtain ⟨id, ref, perm, acc, pend⟩ := col
  cases perm <;> cases pend <;> simp [permissionToClose]

/-- What `u` has among these pledges, if anything, is `v`. -/
def heldAmong (l : List Pledge) (u : KelGroups.Key) (v : Int) : Bool :=
  match splitUser u l with
  | some (amt, _) => decide (amt = v)
  | none => false

private theorem heldAmong_corr (l : List Pledge) (u : KelGroups.Key) (v : Int) :
    (∃ r, splitUser u l = some (v, r)) ↔ heldAmong l u v = true := by
  unfold heldAmong
  cases splitUser u l with
  | none => simp
  | some w =>
    obtain ⟨amount, r⟩ := w
    simp

/-- P08 mirror: the `splitUser` outcome determines the held amount, waiting or
accepted. -/
def escrowHeldB (col : Collection) (u : KelGroups.Key) (v : Int) : Bool :=
  heldAmong col.pending u v || heldAmong col.accepted u v

/-- P08 correspondence. -/
theorem escrowHeld_corr (col : Collection) (u : KelGroups.Key) (v : Int) :
    escrowHeld col u v ↔ escrowHeldB col u v = true := by
  simp only [escrowHeld, escrowHeldB, Bool.or_eq_true, heldAmong_corr]

/-- P09 mirror: every collection's referente differs from `u`. -/
def governanceEnactsB (u : KelGroups.Key) (s' : State) : Bool :=
  s'.collections.all fun c => decide (c.referente ≠ u)

/-- P09 correspondence. -/
theorem governanceEnacts_corr (u : KelGroups.Key) (s' : State) :
    governanceEnacts u s' ↔ governanceEnactsB u s' = true := by
  simp only [governanceEnacts, governanceEnactsB, List.all_eq_true, decide_eq_true_eq]

/-- P10 mirror: the two balance equations, decided separately. -/
def doubleEntryB (s s' : State) (a u : KelGroups.Key) (v : Int) : Bool :=
  decide (bal s'.conti u = bal s.conti u + v) &&
  decide (bal s'.casse a = bal s.casse a + v)

/-- P10 correspondence. -/
theorem doubleEntry_corr (s s' : State) (a u : KelGroups.Key) (v : Int) :
    doubleEntry s s' a u v ↔ doubleEntryB s s' a u v = true := by
  simp only [doubleEntry, doubleEntryB, Bool.and_eq_true, decide_eq_true_eq]

/-- Third conjunct of P12, finitised: checking the balance at every occurring
key is exactly checking it at every key, because absent keys read the default
zero (`bal_absent`). Duplicate keys give redundant identical checks. -/
private theorem canClose_third (s : State) :
    (∀ r : KelGroups.Key, bal s.casse r = 0) ↔
      ∀ r ∈ s.casse.map Prod.fst, bal s.casse r = 0 := by
  constructor
  · intro h r _
    exact h r
  · intro h r
    by_cases hm : r ∈ s.casse.map Prod.fst
    · exact h r hm
    · exact bal_absent hm

/-- P12 mirror: member conti over the member-list keys, no open collections,
cassa over the occurring cassa keys (exact by `canClose_third`). -/
def canCloseGroupB (view : KelGroups.GroupView) (s : State) : Bool :=
  view.members.all (fun u => decide (bal s.conti u = 0)) &&
  (decide (s.collections = []) &&
  (s.casse.map Prod.fst).all (fun r => decide (bal s.casse r = 0)))

/-- P12 correspondence: exact on arbitrary states, no well-formedness premise. -/
theorem canCloseGroup_corr (view : KelGroups.GroupView) (s : State) :
    canCloseGroup view s ↔ canCloseGroupB view s = true := by
  simp only [canCloseGroup, canCloseGroupB, Bool.and_eq_true, List.all_eq_true,
    decide_eq_true_eq, keys_mem_coe, canClose_third]

namespace Reactivegas

/-- A key with no entry has a zero balance. -/
private theorem bal_of_not_mem_keys (u : KelGroups.Key) :
    ∀ m : List (KelGroups.Key × Int), u ∉ m.map Prod.fst → bal m u = 0
  | [], _ => rfl
  | (k, v) :: rest, h => by
      have hk : ¬k = u := fun e => h (by simp [e])
      have hrest : u ∉ rest.map Prod.fst := fun m => h (List.mem_cons_of_mem _ m)
      simp only [bal, if_neg hk]
      exact bal_of_not_mem_keys u rest hrest

/-- Mirror of `MoneySound`: the account clause is read at the keys the payload
holds, every other balance being zero. -/
def moneySoundB (s : State) : Bool :=
  conservationB s &&
  ((s.conti.map Prod.fst).all (fun u => u == comuneId || decide (bal s.conti u ≥ 0)) &&
  s.collections.all (fun col =>
    (col.accepted ++ col.pending).all (fun p => decide (0 ≤ p.amount))))

/-- Mirror of `Books`: the account clause is read at the keys the payload
holds, every other balance being zero. -/
def booksB (view : KelGroups.GroupView) (s : State) : Bool :=
  decide (s.conti.map Prod.fst).Nodup &&
  (s.conti.map Prod.fst).all (fun u =>
    u == comuneId || KelGroups.GroupView.isMember u view || decide (bal s.conti u = 0))

/-- `Books` correspondence, exact on arbitrary states. -/
theorem books_corr (view : KelGroups.GroupView) (s : State) :
    Books view s ↔ booksB view s = true := by
  simp only [booksB, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq,
    Bool.or_eq_true, beq_iff_eq]
  constructor
  · intro h
    refine ⟨h.accounts, fun u _ => ?_⟩
    by_cases hu : u = comuneId
    · exact Or.inl (Or.inl hu)
    · cases hm : KelGroups.GroupView.isMember u view
      · exact Or.inr (h.strangers u hu hm)
      · exact Or.inl (Or.inr rfl)
  · intro ⟨hn, ha⟩
    refine ⟨hn, fun u hu hnot => ?_⟩
    by_cases hmem : u ∈ s.conti.map Prod.fst
    · rcases ha u hmem with (h | h) | h
      · exact absurd h hu
      · rw [hnot] at h; cases h
      · exact h
    · rw [bal_of_not_mem_keys u s.conti hmem]

/-- `MoneySound` correspondence, exact on arbitrary states. -/
theorem moneySound_corr (s : State) : MoneySound s ↔ moneySoundB s = true := by
  simp only [moneySoundB, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq,
    Bool.or_eq_true, beq_iff_eq]
  constructor
  · intro h
    refine ⟨(conservation_corr s).mp h.conserved, fun u _ => ?_, h.pledges⟩
    by_cases hu : u = comuneId
    · exact Or.inl hu
    · exact Or.inr (h.accounts u hu)
  · intro ⟨hc, ha, hp⟩
    refine ⟨(conservation_corr s).mpr hc, fun u hu => ?_, hp⟩
    by_cases hmem : u ∈ s.conti.map Prod.fst
    · exact (ha u hmem).resolve_left hu
    · rw [bal_of_not_mem_keys u s.conti hmem]
      decide

end Reactivegas

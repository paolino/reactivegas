import Reactivegas.DiskAccounts

/-!
# Open purchases on the disk

An open purchase is one line on the disk, with its pledges. An action about a
purchase reads that line and the accounts it moves money between; the other
purchases are not read.
-/

namespace Reactivegas.OnDisk

open KelGroups (Key)
open KelGroups.Sovereign.Disk

/-- The purchases as a list with names. -/
def named (cs : List Collection) : List (CollId × Collection) := cs.map fun c => (c.id, c)

variable {t : CollId → Option (Int × Collection)} {lo hi : Int} {cs : List Collection}

theorem named_id {c : CollId} {x : Collection} (h : (c, x) ∈ named cs) : x.id = c := by
  obtain ⟨y, _, e⟩ := List.mem_map.mp h
  injection e with e e'; subst e'; exact e

theorem pull_absent {c : CollId} : ∀ {cs : List Collection}, (∀ x, (c, x) ∉ named cs) →
    pullCollection c cs = none
  | [], _ => rfl
  | y :: ys, no => by
    have ne : y.id ≠ c := fun e => no y (by simp [named, e])
    simp [pullCollection, ne,
      pull_absent (cs := ys) fun x m => no x (List.mem_cons_of_mem _ m)]

theorem pull_present {c : CollId} {x : Collection} : ∀ {cs : List Collection},
    (cs.map (·.id)).Nodup → (c, x) ∈ named cs →
    pullCollection c cs = some (x, cs.filter fun y => decide (y.id ≠ c))
  | y :: ys, nd, mem => by
    have ⟨no, nd'⟩ := List.nodup_cons.mp nd
    have only : ∀ z ∈ ys, z.id = y.id → False := fun z mz e =>
      no (List.mem_map.mpr ⟨z, mz, e⟩)
    by_cases e : y.id = c
    · have same : x = y := by
        rcases List.mem_cons.mp mem with h | h
        · injection h
        · obtain ⟨z, mz, e'⟩ := List.mem_map.mp h
          injection e' with e₁ e₂
          exact (only z mz (e₁.trans e.symm)).elim
      subst same
      have all : ys.filter (fun z => decide (z.id ≠ c)) = ys :=
        List.filter_eq_self.mpr fun z mz => by
          simpa using fun h => only z mz (h.trans e.symm)
      simp only [pullCollection, e, if_true, List.filter_cons, ne_eq, not_true_eq_false,
        decide_false, Bool.false_eq_true, if_false]
      exact congrArg (fun r => some (x, r)) all.symm
    · have mem' : (c, x) ∈ named ys := by
        rcases List.mem_cons.mp mem with h | h
        · injection h with h _; exact absurd h.symm e
        · exact h
      simp [pullCollection, e, pull_present nd' mem']

theorem ids_once (h : Holds t lo hi (named cs)) : (cs.map (·.id)).Nodup := by
  obtain ⟨rs, e, up, ht, _⟩ := h.rows
  have : cs.map (·.id) = rs.map (·.2.1) := by
    have := congrArg (List.map (·.1)) e
    simpa [named, List.map_map, Function.comp] using this
  rw [this]
  refine List.pairwise_map.mpr (List.Pairwise.imp_of_mem ?_ up)
  rintro ⟨p, k, v⟩ ⟨q, j, w⟩ ma mb lt e
  simp only at e
  subst e
  have a := (ht p k v).mpr ma
  rw [(ht q k w).mpr mb] at a
  injection a with a; injection a with a; simp only at lt; omega

/-- The purchases that are left when one is taken out. -/
theorem out_on_disk (h : Holds t lo hi (named cs)) (c : CollId) :
    Holds (put t c none) lo hi (named (cs.filter fun y => decide (y.id ≠ c))) := by
  have := h.out c
  rwa [named, List.filter_map] at this

/-- **Finding a purchase in the model is reading its line.** -/
theorem pull_on_disk (h : Holds t lo hi (named cs)) (c : CollId) :
    match t c with
    | none => pullCollection c cs = none
    | some (_, x) => x.id = c ∧ ∃ rest, pullCollection c cs = some (x, rest) ∧
        Holds (put t c none) lo hi (named rest) := by
  cases ht : t c with
  | none => exact pull_absent (h.absent ht)
  | some r =>
    obtain ⟨p, x⟩ := r
    have mem := (h.mem c x).mp ⟨p, ht⟩
    exact ⟨named_id mem, _, pull_present (ids_once h) mem, out_on_disk h c⟩

/-- **Changing a purchase in the model**, which puts it before the others, **is
writing its line again** with the first number. -/
theorem back_on_disk {rest : List Collection} {c : CollId}
    (h : Holds (put t c none) lo hi (named rest)) (lt : lo < hi) {y : Collection}
    (hy : y.id = c) :
    Holds (put t c (some (lo, y))) (lo - 1) hi (named (y :: rest)) := by
  have g : put t c none c = none := by simp [put]
  have := h.first lt g y
  have e : put (put t c none) c (some (lo, y)) = put t c (some (lo, y)) := by
    funext j; simp only [put]; split <;> rfl
  rw [e] at this
  simpa [named, hy] using this

theorem any_on_disk (h : Holds t lo hi (named cs)) (c : CollId) :
    cs.any (fun x => x.id == c) = (t c).isSome := by
  cases ht : t c with
  | none =>
    have no := h.absent ht
    simp only [Option.isSome_none, List.any_eq_false, beq_iff_eq]
    exact fun x mx e => no x (List.mem_map.mpr ⟨x, mx, by simp [e]⟩)
  | some r =>
    obtain ⟨p, x⟩ := r
    have mem := (h.mem c x).mp ⟨p, ht⟩
    obtain ⟨y, my, e⟩ := List.mem_map.mp mem
    injection e with e _
    simp only [Option.isSome_some, List.any_eq_true, beq_iff_eq]
    exact ⟨y, my, e⟩

end Reactivegas.OnDisk

import KelGroups.Sovereign.DiskTable
import Reactivegas.Step

/-!
# Accounts on the disk

An account, or a cash box, is one line on the disk. To move money the program
reads the line of whoever it is about, and writes it again: the other accounts
are not read.
-/

namespace Reactivegas.OnDisk

open KelGroups (Key)
open KelGroups.Sovereign.Disk

variable {t : Key → Option (Int × Int)} {lo hi : Int} {m : List (Key × Int)}

/-- What is in an account, from its line: nobody's line is nothing. -/
def amount : Option (Int × Int) → Int
  | some (_, v) => v
  | none => 0

/-- What the model finds by going through the accounts is what is on the line. -/
theorem bal_on_disk (h : Holds t lo hi m) (u : Key) : bal m u = amount (t u) := by
  have there : ∀ {l : List (Key × Int)} {v : Int}, (u, v) ∈ l →
      (∀ w, (u, w) ∈ l → w = v) → bal l u = v := by
    intro l v mem uniq
    induction l with
    | nil => cases mem
    | cons x xs ih =>
      obtain ⟨k, w⟩ := x
      simp only [bal]
      split
      · next e => subst e; exact uniq w (by simp)
      · next e =>
        refine ih ?_ fun w' m' => uniq w' (List.mem_cons_of_mem _ m')
        rcases List.mem_cons.mp mem with e' | e'
        · injection e' with e' _; exact absurd e'.symm e
        · exact e'
  have gone : ∀ {l : List (Key × Int)}, (∀ v, (u, v) ∉ l) → bal l u = 0 := by
    intro l no
    induction l with
    | nil => rfl
    | cons x xs ih =>
      obtain ⟨k, w⟩ := x
      simp only [bal]
      split
      · next e => subst e; exact absurd (by simp) (no w)
      · exact ih fun v m' => no v (List.mem_cons_of_mem _ m')
  cases ht : t u with
  | none => exact gone (h.absent ht)
  | some x =>
    obtain ⟨p, v⟩ := x
    have mem : (u, v) ∈ m := (h.mem u v).mp ⟨p, ht⟩
    exact there mem fun w mw => h.once mw mem

/-- The line after money came or went, and the number the next new line gets. -/
def moved (x : Option (Int × Int)) (hi d : Int) : (Int × Int) × Int :=
  match x with
  | some (p, v) => ((p, v + d), hi)
  | none => ((hi, d), hi + 1)

theorem bump_absent {u : Key} (d : Int) : ∀ {l : List (Key × Int)}, (∀ v, (u, v) ∉ l) →
    bump l u d = l ++ [(u, d)]
  | [], _ => rfl
  | (k, w) :: xs, no => by
    have ne : k ≠ u := fun e => no w (by simp [e])
    simp [bump, ne, bump_absent d fun v m => no v (List.mem_cons_of_mem _ m)]

theorem bump_present {u : Key} (d : Int) {v : Int} : ∀ {l : List (Key × Int)},
    (l.map (·.1)).Nodup → (u, v) ∈ l →
    bump l u d = l.map fun x => if x.1 = u then (x.1, v + d) else x
  | (k, w) :: xs, nd, mem => by
    have ⟨no, nd'⟩ := List.nodup_cons.mp nd
    by_cases e : k = u
    · subst e
      have : v = w := by
        rcases List.mem_cons.mp mem with e | e
        · injection e
        · exact absurd (List.mem_map.mpr ⟨_, e, rfl⟩) no
      subst this
      simp only [bump, List.map_cons, if_true]
      congr 1
      refine (List.map_id xs).symm.trans (List.map_congr_left fun x mx => ?_)
      split
      · next e => exact absurd (List.mem_map.mpr ⟨x, mx, e⟩) no
      · rfl
    · have mem' : (u, v) ∈ xs := by
        rcases List.mem_cons.mp mem with h | h
        · injection h with h _; exact absurd h.symm e
        · exact h
      simp [bump, e, bump_present d nd' mem']

/-- Each name once, as a list. -/
theorem names_once (h : Holds t lo hi m) : (m.map (·.1)).Nodup := by
  obtain ⟨rs, rfl, up, ht, _⟩ := h.rows
  rw [List.map_map]
  refine List.pairwise_map.mpr (List.Pairwise.imp_of_mem ?_ up)
  rintro ⟨p, k, v⟩ ⟨q, j, w⟩ ma mb lt e
  simp only [Function.comp] at e
  subst e
  have a := (ht p k v).mpr ma
  rw [(ht q k w).mpr mb] at a
  injection a with a; injection a with a; simp only at lt; omega

/-- **Money moved on one line is money moved in the model.** -/
theorem bump_on_disk (h : Holds t lo hi m) (lt : lo < hi) (u : Key) (d : Int) :
    Holds (put t u (some (moved (t u) hi d).1)) lo (moved (t u) hi d).2 (bump m u d) ∧
      lo < (moved (t u) hi d).2 := by
  cases ht : t u with
  | none =>
    rw [bump_absent d (h.absent ht)]
    exact ⟨h.last lt ht d, by simp only [moved]; omega⟩
  | some x =>
    obtain ⟨p, v⟩ := x
    rw [bump_present d (names_once h) ((h.mem u v).mp ⟨p, ht⟩)]
    exact ⟨h.changed ht (v + d), lt⟩

/-! ## The actions that only move money -/

/-- The accounts and the cash boxes on the disk, each with the numbers its next
first and last line get. -/
structure Books where
  conti : Key → Option (Int × Int)
  contiEnds : Int × Int
  casse : Key → Option (Int × Int)
  casseEnds : Int × Int

/-- These books hold the accounts and the cash boxes of a state. -/
structure Books.Hold (b : Books) (s : State) : Prop where
  conti : Holds b.conti b.contiEnds.1 b.contiEnds.2 s.conti
  contiLt : b.contiEnds.1 < b.contiEnds.2
  casse : Holds b.casse b.casseEnds.1 b.casseEnds.2 s.casse
  casseLt : b.casseEnds.1 < b.casseEnds.2

/-- Money in or out of one account: one line is read, one is written. -/
def Books.conto (b : Books) (u : Key) (d : Int) : Books :=
  let x := moved (b.conti u) b.contiEnds.2 d
  { b with conti := put b.conti u (some x.1), contiEnds := (b.contiEnds.1, x.2) }

/-- Money in or out of one cash box. -/
def Books.cassa (b : Books) (u : Key) (d : Int) : Books :=
  let x := moved (b.casse u) b.casseEnds.2 d
  { b with casse := put b.casse u (some x.1), casseEnds := (b.casseEnds.1, x.2) }

theorem Books.Hold.conto {b : Books} {s : State} (h : b.Hold s) (u : Key) (d : Int) :
    (b.conto u d).Hold { s with conti := bump s.conti u d } := by
  have ⟨a, l⟩ := bump_on_disk h.conti h.contiLt u d
  exact ⟨a, l, h.casse, h.casseLt⟩

theorem Books.Hold.cassa {b : Books} {s : State} (h : b.Hold s) (u : Key) (d : Int) :
    (b.cassa u d).Hold { s with casse := bump s.casse u d } := by
  have ⟨a, l⟩ := bump_on_disk h.casse h.casseLt u d
  exact ⟨h.conti, h.contiLt, a, l⟩

/-- Whether the common fund is below nothing, from its one line. -/
def Books.short (b : Books) : Bool := decide (amount (b.conti comuneId) < 0)

/-- What the program does for an action that only moves money, from the lines it
is about; anything else is not for it. -/
def Books.act (view : KelGroups.GroupView) (b : Books) (signer : Key) :
    AppEvent → Option (Option Books)
  | .deposit u v => some <|
    if isResponsabile view signer && KelGroups.GroupView.isMember u view
        && signer != u && decide (0 < v) then some ((b.conto u v).cassa signer v) else none
  | .withdraw u v => some <|
    if isResponsabile view signer && KelGroups.GroupView.isMember u view
        && signer != u && decide (0 < v) && decide (amount (b.conti u) ≥ v)
        && !b.short then some ((b.conto u (-v)).cassa signer (-v)) else none
  | .transferCassa f v => some <|
    if isResponsabile view signer && KelGroups.GroupView.hasAdmin f view
        && signer != f && v > 0 then some ((b.cassa f (-v)).cassa signer v) else none
  | .donate v => some <|
    if KelGroups.GroupView.isMember signer view && decide (0 < v)
        && decide (amount (b.conti signer) ≥ v) then
      some ((b.conto signer (-v)).conto comuneId v) else none
  | _ => none

/-- What came of an action on the books is what came of it in the model. -/
def Same : Option Books → Option State → Prop
  | some b, some s => b.Hold s
  | none, none => True
  | _, _ => False

/-- **Deposits, withdrawals, cash between admins and gifts are taken from the
disk as the model takes them**, and refused when it refuses them. -/
theorem act_right (view : KelGroups.GroupView) (auth : BackdonateAuth) {b : Books}
    {s : State} (h : b.Hold s) (signer : Key) (e : AppEvent) (r : Option Books)
    (hr : b.act view signer e = some r) : Same r (step view s signer e auth) := by
  have fund : b.short = decide (stalled s) := by
    simp only [Books.short, stalled, comuneBal, bal_on_disk h.conti]
  cases e <;> simp only [Books.act, Option.some.injEq, reduceCtorEq] at hr <;> subst hr <;>
    simp only [step, bal_on_disk h.conti, fund]
  case deposit u v =>
    split
    · exact (h.conto u v).cassa signer v
    · trivial
  case withdraw u v =>
    split
    · exact (h.conto u (-v)).cassa signer (-v)
    · trivial
  case transferCassa f v =>
    split
    · exact (h.cassa f (-v)).cassa signer v
    · trivial
  case donate v =>
    split
    · exact (h.conto signer (-v)).conto comuneId v
    · trivial

end Reactivegas.OnDisk

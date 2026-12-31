import Reactivegas.DiskPurchases

/-!
# The money rules on the disk

Every action of the money rules done from the lines it is about: at most one
purchase and the accounts its money goes to or comes from. Sharing out the
common fund is about everyone, and goes from one account to the next.
-/

set_option linter.unusedSimpArgs false

namespace Reactivegas.OnDisk

open KelGroups (Key)
open KelGroups.Sovereign.Disk

/-- The accounts, the cash boxes and the open purchases on the disk. -/
structure Sheet where
  books : Books
  buys : CollId → Option (Int × Collection)
  ends : Int × Int

structure Sheet.Hold (d : Sheet) (s : State) : Prop where
  books : d.books.Hold s
  buys : Holds d.buys d.ends.1 d.ends.2 (named s.collections)
  lt : d.ends.1 < d.ends.2

/-- A purchase as it is after an action, written on its line. -/
def Sheet.back (d : Sheet) (c : CollId) (x : Collection) : Sheet :=
  { d with buys := put d.buys c (some (d.ends.1, x)), ends := (d.ends.1 - 1, d.ends.2) }

/-- A purchase that is over: its line goes. -/
def Sheet.over (d : Sheet) (c : CollId) : Sheet := { d with buys := put d.buys c none }

def Sheet.conto (d : Sheet) (u : Key) (v : Int) : Sheet := { d with books := d.books.conto u v }
def Sheet.cassa (d : Sheet) (u : Key) (v : Int) : Sheet := { d with books := d.books.cassa u v }

/-- Pledges given back, each to one account. -/
def Books.refund (b : Books) (ps : List Pledge) : Books :=
  ps.foldl (fun b p => b.conto p.user p.amount) b

theorem Books.Hold.refund (ps : List Pledge) : ∀ {b : Books} {s : State}, b.Hold s →
    (b.refund ps).Hold { s with conti := refundAll s.conti ps } := by
  induction ps with
  | nil => exact fun h => h
  | cons p ps ih => exact fun h => ih (h.conto p.user p.amount)

/-- The same money to each of some accounts, one after the other. -/
def Books.each (b : Books) (us : List Key) (w : Int) : Books :=
  us.foldl (fun b u => b.conto u w) b

theorem Books.Hold.each (us : List Key) (w : Int) : ∀ {b : Books} {s : State}, b.Hold s →
    (b.each us w).Hold { s with conti := us.foldl (fun acc u => bump acc u w) s.conti } := by
  induction us with
  | nil => exact fun h => h
  | cons u us ih => exact fun h => ih (h.conto u w)

/-- The books hold a state by its accounts and cash boxes alone. -/
theorem Books.Hold.of {b : Books} {s s' : State} (h : b.Hold s) (e : s'.conti = s.conti)
    (e' : s'.casse = s.casse) : b.Hold s' :=
  ⟨e ▸ h.conti, h.contiLt, e' ▸ h.casse, h.casseLt⟩

/-- What the program does for an action, from the lines it is about; the votes are
not for it. `may` is the word of whoever is asked before the common fund is
shared out. -/
def Sheet.act (view : KelGroups.GroupView) (may : Int → Bool) (d : Sheet) (signer : Key) :
    AppEvent → Option (Option Sheet)
  | .openPurchase c => some <|
    if isResponsabile view signer && !(d.buys c).isSome then
      some (d.back c ⟨c, signer, false, [], []⟩) else none
  | .grantPermission c => some <| match d.buys c with
    | none => none
    | some (_, x) => if isResponsabile view signer then
        some (d.back c { x with permitted := true }) else none
  | .denyPermission c => some <| match d.buys c with
    | none => none
    | some (_, x) => if isResponsabile view signer then
        some { d.over c with
          books := d.books.refund (toPayees view (x.accepted ++ x.pending)) } else none
  | .pledge u c v => some <| match d.buys c with
    | none => none
    | some (_, x) =>
      if signer == u && KelGroups.GroupView.isMember u view
          && !(x.accepted.any (fun p => p.user == u))
          && !(x.pending.any (fun p => p.user == u))
          && decide (0 < v) && decide (amount (d.books.conti u) ≥ v) && !d.books.short then
        some ((d.conto u (-v)).back c (placePledge x u v)) else none
  | .acceptPledge u c => some <| match d.buys c with
    | none => none
    | some (_, x) => match splitUser u x.pending with
      | none => none
      | some (v, pend) =>
        if isResponsabile view signer && x.referente == signer && !d.books.short then
          some (d.back c { x with pending := pend, accepted := ⟨u, v⟩ :: x.accepted })
        else none
  | .refusePledge u c => some <| match d.buys c with
    | none => none
    | some (_, x) => match splitUser u x.pending with
      | some (v, pend) =>
        if isResponsabile view signer && x.referente == signer then
          some ((d.conto (payee view u) v).back c { x with pending := pend }) else none
      | none => match splitUser u x.accepted with
        | none => none
        | some (v, acc) =>
          if isResponsabile view signer && x.referente == signer && signer == u then
            some ((d.conto (payee view u) v).back c { x with accepted := acc }) else none
  | .correctPledge u c v' => some <| match d.buys c with
    | none => none
    | some (_, x) => match splitUser u x.accepted with
      | some (v, acc) =>
        if isResponsabile view signer && x.referente == signer && decide (0 ≤ v')
            && decide (amount (d.books.conti u) + (v - v') ≥ 0) then
          some ((d.conto (payee view u) (v - v')).back c
            { x with accepted := ⟨u, v'⟩ :: acc }) else none
      | none => match splitUser u x.pending with
        | none => none
        | some (v, pend) =>
          if signer == u && decide (0 ≤ v')
              && decide (amount (d.books.conti u) + (v - v') ≥ 0) then
            some ((d.conto (payee view u) (v - v')).back c
              { x with pending := if v' = 0 then pend else ⟨u, v'⟩ :: pend }) else none
  | .closePurchase c => some <| match d.buys c with
    | none => none
    | some (_, x) =>
      if isResponsabile view signer && x.referente == signer && x.permitted
          && x.pending.isEmpty && !d.books.short then
        some ((d.cassa x.referente (-(sumPledges x.accepted))).over c) else none
  | .failPurchase c => some <| match d.buys c with
    | none => none
    | some (_, x) =>
      if isResponsabile view signer && x.referente == signer && x.pending.isEmpty then
        some { d.over c with
          books := d.books.refund (toPayees view (x.accepted ++ x.pending)) } else none
  | .backdonate w => some <|
    let members := memberKeys view
    let n : Int := members.length
    if isResponsabile view signer && decide (0 < w)
        && decide (amount (d.books.conti comuneId) ≥ n * w) && may w then
      some { d with books := (d.books.conto comuneId (-(n * w))).each members w } else none
  | e => (d.books.act view signer e).map fun r => r.map fun b => { d with books := b }

/-- What came of an action on the disk is what came of it in the model. -/
def Alike : Option Sheet → Option State → Prop
  | some d, some s => d.Hold s
  | none, none => True
  | _, _ => False

theorem demand_then {β : Type} (b : Bool) (x : β) :
    (demand b >>= fun _ => some x) = if b then some x else none := by
  cases b <;> rfl

theorem placePledge_id (x : Collection) (u : Key) (v : Int) : (placePledge x u v).id = x.id := by
  unfold placePledge; split <;> rfl

/-- **The money rules are taken from the disk as the model takes them**, and an
action the model refuses is refused. -/
theorem sheet_right (view : KelGroups.GroupView) (auth : BackdonateAuth) (may : Int → Bool) {d : Sheet}
    {s : State} (h : d.Hold s) (signer : Key) (e : AppEvent) (r : Option Sheet)
    (asked : ∀ w, auth s w = may w)
    (hr : d.act view may signer e = some r) : Alike r (step view s signer e auth) := by
  have fund : d.books.short = decide (stalled s) := by
    simp only [Books.short, stalled, comuneBal, bal_on_disk h.books.conti]
  have line : ∀ u, amount (d.books.conti u) = bal s.conti u :=
    fun u => (bal_on_disk h.books.conti u).symm
  have plain : ∀ r', d.books.act view signer e = some r' →
      r = r'.map (fun b => { d with books := b }) →
      (∀ s', step view s signer e auth = some s' → s'.collections = s.collections) →
      Alike r (step view s signer e auth) := by
    intro r' hb e' keep
    have a := act_right view auth h.books signer e r' hb
    subst e'
    cases r' <;> cases hs : step view s signer e auth <;> rw [hs] at a
    · trivial
    · exact a.elim
    · exact a.elim
    · exact ⟨a, (keep _ hs) ▸ h.buys, h.lt⟩
  have found := fun c => pull_on_disk h.buys c
  cases e
  case openPurchase c =>
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step, any_on_disk h.buys c]
    split
    · next ok =>
      have no : d.buys c = none := by
        simp only [Bool.and_eq_true, Bool.not_eq_true'] at ok
        exact Option.not_isSome_iff_eq_none.mp (by simp [ok.2])
      refine ⟨h.books.of rfl rfl, ?_, by simp only [Sheet.back]; have := h.lt; omega⟩
      exact h.buys.first h.lt no _
    · trivial
  case deposit u v =>
    simp only [Sheet.act, Books.act, Option.map_some, Option.some.injEq] at hr
    exact plain _ rfl hr.symm fun s' e => by
      simp only [step] at e; split at e <;> simp at e; subst e; rfl
  case withdraw u v =>
    simp only [Sheet.act, Books.act, Option.map_some, Option.some.injEq] at hr
    exact plain _ rfl hr.symm fun s' e => by
      simp only [step] at e; split at e <;> simp at e; subst e; rfl
  case transferCassa f v =>
    simp only [Sheet.act, Books.act, Option.map_some, Option.some.injEq] at hr
    exact plain _ rfl hr.symm fun s' e => by
      simp only [step] at e; split at e <;> simp at e; subst e; rfl
  case donate v =>
    simp only [Sheet.act, Books.act, Option.map_some, Option.some.injEq] at hr
    exact plain _ rfl hr.symm fun s' e => by
      simp only [step] at e; split at e <;> simp at e; subst e; rfl
  case backdonate w =>
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step, comuneBal, line, asked]
    split
    · exact ⟨(h.books.conto comuneId _).each _ w, h.buys, h.lt⟩
    · trivial
  case openQuestion => simp [Sheet.act, Books.act] at hr
  case cast => simp [Sheet.act, Books.act] at hr
  case renounce => simp [Sheet.act, Books.act] at hr
  case openBound => simp [Sheet.act, Books.act] at hr
  case grantPermission c =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
      split
      · exact ⟨h.books.of rfl rfl, back_on_disk out h.lt id, by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
      · trivial
  case denyPermission c =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
      split
      · exact ⟨(h.books.refund _).of rfl rfl, out, h.lt⟩
      · trivial
  case pledge u c v =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
      split
      · exact ⟨(h.books.conto u (-v)).of rfl rfl, back_on_disk out h.lt ((placePledge_id x u v).trans id), by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
      · trivial
  case acceptPledge u c =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      cases hs : splitUser u x.pending with
      | none => trivial
      | some vr =>
        obtain ⟨v, pend⟩ := vr
        simp only [Option.bind_some]
        simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
        split
        · exact ⟨h.books.of rfl rfl, back_on_disk out h.lt id, by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
        · trivial
  case refusePledge u c =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      cases hs : splitUser u x.pending with
      | some vr =>
        obtain ⟨v, pend⟩ := vr
        simp only
        simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
        split
        · exact ⟨(h.books.conto (payee view u) v).of rfl rfl, back_on_disk out h.lt id, by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
        · trivial
      | none =>
        simp only
        cases ha : splitUser u x.accepted with
        | none => trivial
        | some vr =>
          obtain ⟨v, acc⟩ := vr
          simp only [Option.bind_some]
          simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
          split
          · exact ⟨(h.books.conto (payee view u) v).of rfl rfl, back_on_disk out h.lt id, by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
          · trivial
  case correctPledge u c v' =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      cases hs : splitUser u x.accepted with
      | some vr =>
        obtain ⟨v, acc⟩ := vr
        simp only
        simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
        split
        · exact ⟨(h.books.conto (payee view u) (v - v')).of rfl rfl, back_on_disk out h.lt id, by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
        · trivial
      | none =>
        simp only
        cases ha : splitUser u x.pending with
        | none => trivial
        | some vr =>
          obtain ⟨v, pend⟩ := vr
          simp only [Option.bind_some]
          simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
          split
          · exact ⟨(h.books.conto (payee view u) (v - v')).of rfl rfl, back_on_disk out h.lt id, by simp only [Sheet.back, Sheet.conto]; have := h.lt; omega⟩
          · trivial
  case closePurchase c =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
      split
      · exact ⟨(h.books.cassa _ _).of rfl rfl, out, h.lt⟩
      · trivial
  case failPurchase c =>
    have f := found c
    simp only [Sheet.act, Option.some.injEq] at hr; subst hr
    simp only [step]
    cases hc : d.buys c with
    | none => rw [hc] at f; simp only at f; rw [f]; trivial
    | some px =>
      obtain ⟨p, x⟩ := px
      rw [hc] at f; obtain ⟨id, rest, hp, out⟩ := f
      simp only [hp, Option.bind_eq_bind, Option.bind_some, line, fund]
      simp only [← Option.bind_eq_bind, Option.pure_def, demand_then]
      split
      · exact ⟨(h.books.refund _).of rfl rfl, out, h.lt⟩
      · trivial

end Reactivegas.OnDisk

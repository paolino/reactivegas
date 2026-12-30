import Reactivegas.Producers
import Reactivegas.SupplyLaws

/-!
# What is promised of the producers

An admin can take off any producer nobody is buying from, and then nothing of it is
left. Its identifier does not come back. What members think decides nothing; the
record changes only by the admins' vote; and each member has one opinion.
-/

namespace Reactivegas.Producers

open KelGroups (Key GroupView)
open Reactivegas.Supply (Name)

variable {threshold : Nat → Nat} {view : GroupView} {s s' : Supply.State} {w w' : State}
  {signer : Key} {event : Event} {id : Name}

/-! ## Finding -/

theorem find_filter {α : Type} {p q : α → Bool} {l : List α}
    (keeps : ∀ x, l.find? p = some x → q x = true) : (l.filter q).find? p = l.find? p := by
  induction l with
  | nil => rfl
  | cons a l ih =>
    by_cases hp : p a = true
    · have := keeps a (by simp [hp])
      simp [this, hp]
    · have hp' : p a = false := by simpa using hp
      have rest := ih fun x hx => keeps x (by simpa [hp'] using hx)
      by_cases hq : q a = true
      · simp [hq, hp', rest]
      · simp [hq, hp', rest]

/-- What is known of a producer just put in its place. -/
theorem find_put {p : Producer} (known : isKnown s p.id = true) :
    find s (w.put p) p.id = some p := by
  obtain ⟨x, hx⟩ := Option.isSome_iff_exists.mp known
  have none : (w.producers.filter (·.id != p.id)).find? (·.id == p.id) = none := by
    simp [List.find?_eq_none]
  simp [find, State.put, hx, List.find?_append, none]

theorem find_put_other {p : Producer} (other : p.id ≠ id) :
    find s (w.put p) id = find s w id := by
  have same : (w.producers.filter (·.id != p.id)).find? (·.id == id)
      = w.producers.find? (·.id == id) :=
    find_filter fun x hx => by
      have : x.id = id := by simpa using List.find?_some hx
      simp [this, Ne.symm other]
  simp [find, State.put, List.find?_append, same, other]

theorem find_id {p : Producer} (h : find s w id = some p) : p.id = id := by
  unfold find at h
  obtain ⟨x, hx, rfl⟩ := Option.map_eq_some_iff.mp h
  cases hf : w.producers.find? (·.id == id) with
  | none => simpa [fromList] using List.find?_some hx
  | some y => simpa using List.find?_some hf

theorem known_of_find {p : Producer} (h : find s w id = some p) : isKnown s id = true := by
  unfold find at h
  obtain ⟨x, hx, _⟩ := Option.map_eq_some_iff.mp h
  simp [isKnown, hx]

theorem judge_id (p : Producer) : (judge threshold view p).id = p.id := by
  unfold judge; (repeat' split) <;> rfl

theorem judge_opinions (p : Producer) : (judge threshold view p).opinions = p.opinions := by
  unfold judge; (repeat' split) <;> rfl

/-! ## What each event does -/

theorem member_of_step (h : step threshold view s w signer event = some (s', w')) :
    GroupView.isMember signer view = true := by
  unfold step at h
  split at h
  · cases h
  · next m => simpa using m

theorem introduce_spec {number : Nat} {record : Record}
    (h : step threshold view s w signer (.introduce number record) = some (s', w')) :
    record.wellFormed = true ∧ w.last < number ∧ isKnown s (idOf number) = false
      ∧ s' = { s with producers := s.producers ++
          [{ name := idOf number, about := "", listed := true, poll := none }] }
      ∧ w' = { (w.put { id := idOf number, record }) with last := number } := by
  unfold step at h
  split at h
  · cases h
  · simp only at h
    split at h
    · cases h
    · next no =>
      cases h
      simp only [Bool.or_eq_true, Bool.not_eq_true', decide_eq_true_eq, not_or,
        Bool.not_eq_false, Nat.not_le, Bool.not_eq_true] at no
      exact ⟨no.1.1, no.1.2, no.2, rfl, rfl⟩

theorem think_spec {opinion : Option (Bool × String)}
    (h : step threshold view s w signer (.think id opinion) = some (s', w')) :
    ∃ p said, find s w id = some p ∧ s' = s
      ∧ w' = w.put { p with opinions := p.opinions.filter (·.author != signer) ++ said }
      ∧ ((opinion = none ∧ said = [])
        ∨ ∃ wouldBuy why, opinion = some (wouldBuy, why)
          ∧ said = [{ author := signer, wouldBuy, why, edition := p.edition }]) := by
  unfold step at h
  split at h
  · cases h
  · simp only [Option.bind_eq_bind, Option.bind_eq_some_iff] at h
    obtain ⟨p, hp, h⟩ := h
    split at h
    · cases h; exact ⟨p, _, hp, rfl, rfl, .inr ⟨_, _, rfl, rfl⟩⟩
    · split at h
      · cases h; exact ⟨p, [], hp, rfl, by simp, .inl ⟨rfl, rfl⟩⟩
      · cases h

theorem propose_spec {record : Record}
    (h : step threshold view s w signer (.propose id record) = some (s', w')) :
    ∃ p, find s w id = some p ∧ p.change = none ∧ s' = s
      ∧ w' = w.put { p with change := some { proposer := signer, record, yes := [], no := [] } } := by
  unfold step at h
  split at h
  · cases h
  · simp only [Option.bind_eq_bind, Option.bind_eq_some_iff] at h
    obtain ⟨p, hp, h⟩ := h
    split at h
    · cases h
    · next no =>
      cases h
      simp only [Bool.or_eq_true, not_or, Bool.not_eq_true, Option.isSome_eq_false_iff,
        Option.isNone_iff_eq_none] at no
      exact ⟨p, hp, no.1.2, rfl, rfl⟩

theorem vote_spec {ballot : KelGroups.Vote.Ballot}
    (h : step threshold view s w signer (.vote id ballot) = some (s', w')) :
    ∃ p c, find s w id = some p ∧ p.change = some c ∧ GroupView.isAdmin signer view = true
      ∧ s' = s
      ∧ w' = w.put (judge threshold view { p with change := some (c.cast signer ballot) }) := by
  unfold step at h
  split at h
  · cases h
  · simp only [Option.bind_eq_bind, Option.bind_eq_some_iff] at h
    obtain ⟨p, hp, c, hc, h⟩ := h
    split at h
    · next admin => cases h; exact ⟨p, c, hp, hc, admin, rfl, rfl⟩
    · cases h

theorem withdraw_spec (h : step threshold view s w signer (.withdraw id) = some (s', w')) :
    ∃ p c, find s w id = some p ∧ p.change = some c ∧ c.proposer = signer ∧ s' = s
      ∧ w' = w.put { p with change := none } := by
  unfold step at h
  split at h
  · cases h
  · simp only [Option.bind_eq_bind, Option.bind_eq_some_iff] at h
    obtain ⟨p, hp, c, hc, h⟩ := h
    split at h
    · next mine => cases h; exact ⟨p, c, hp, hc, by simpa using mine, rfl, rfl⟩
    · cases h

theorem remove_spec (h : step threshold view s w signer (.remove id) = some (s', w')) :
    GroupView.isAdmin signer view = true ∧ isKnown s id = true ∧ inUse s id = false
      ∧ s' = takenOff s id ∧ w' = { w with producers := w.producers.filter (·.id != id) } := by
  unfold step at h
  split at h
  · cases h
  · simp only at h
    split at h
    · next can =>
      cases h
      simp only [Bool.and_eq_true, Bool.not_eq_true'] at can
      exact ⟨can.1.1, can.1.2, can.2, rfl, rfl⟩
    · cases h

/-! ## Taking off -/

/-- **An admin alone can take off a producer nobody is buying from**, whoever wrote it
down and whatever is being voted or said about it. -/
theorem an_admin_can_take_it_off (member : GroupView.isMember signer view = true)
    (admin : GroupView.isAdmin signer view = true) (known : isKnown s id = true)
    (free : inUse s id = false) :
    ∃ s' w', step threshold view s w signer (.remove id) = some (s', w') :=
  ⟨takenOff s id, { w with producers := w.producers.filter (·.id != id) },
    by simp [step, member, admin, known, free]⟩

/-- **Nothing of it is left**: not the producer, with its record and what was thought
of it, nor its offers, the requests for it, or anything said about any of them. -/
theorem nothing_is_left (h : step threshold view s w signer (.remove id) = some (s', w')) :
    find s' w' id = none ∧ (∀ p ∈ w'.producers, p.id ≠ id)
      ∧ (∀ o ∈ s'.offers, o.producer ≠ id) ∧ (∀ r ∈ s'.requests, r.producer ≠ id)
      ∧ ∀ x ∈ s'.statements, concerns s id x.about = false := by
  obtain ⟨_, _, _, rfl, rfl⟩ := remove_spec h
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · have gone : (s.producers.filter (·.name != id)).find? (·.name == id) = none := by
      simp [List.find?_eq_none]
    simp [find, Supply.State.producer?, takenOff, gone]
  · intro p hp; simpa using (List.mem_filter.mp hp).2
  · intro o ho; simpa using (List.mem_filter.mp ho).2
  · intro r hr; simpa using (List.mem_filter.mp hr).2
  · intro x hx; simpa using (List.mem_filter.mp hx).2

/-- Only an admin takes anything off: whatever else is signed, who was known still
is. -/
theorem nobody_else_takes_off (h : step threshold view s w signer event = some (s', w'))
    (was : isKnown s id = true) (gone : isKnown s' id = false) :
    event = .remove id ∧ GroupView.isAdmin signer view = true := by
  cases event with
  | introduce number record =>
    obtain ⟨_, _, _, rfl, _⟩ := introduce_spec h
    simp only [isKnown, Supply.State.producer?, List.find?_append] at was gone
    obtain ⟨x, hx⟩ := Option.isSome_iff_exists.mp was
    rw [hx] at gone; cases gone
  | think i o => obtain ⟨_, _, _, rfl, _⟩ := think_spec h; simp [was] at gone
  | propose i r => obtain ⟨_, _, _, rfl, _⟩ := propose_spec h; simp [was] at gone
  | vote i b => obtain ⟨_, _, _, _, _, rfl, _⟩ := vote_spec h; simp [was] at gone
  | withdraw i => obtain ⟨_, _, _, _, _, rfl, _⟩ := withdraw_spec h; simp [was] at gone
  | remove i =>
    obtain ⟨admin, _, _, rfl, _⟩ := remove_spec h
    by_cases e : i = id
    · exact ⟨by rw [e], admin⟩
    · have same : (s.producers.filter (·.name != i)).find? (·.name == id)
          = s.producers.find? (·.name == id) :=
        find_filter fun x hx => by
          have : x.name = id := by simpa using List.find?_some hx
          simp [this, Ne.symm e]
      simp only [isKnown, Supply.State.producer?, takenOff] at was gone
      rw [same, was] at gone; cases gone

/-! ## The identifier -/

/-- The number of the last producer never goes back. -/
theorem last_never_falls (h : step threshold view s w signer event = some (s', w')) :
    w.last ≤ w'.last := by
  cases event with
  | introduce number record => obtain ⟨_, more, _, _, rfl⟩ := introduce_spec h; exact Nat.le_of_lt more
  | think i o => obtain ⟨_, _, _, _, rfl, _⟩ := think_spec h; exact Nat.le_refl _
  | propose i r => obtain ⟨_, _, _, _, rfl⟩ := propose_spec h; exact Nat.le_refl _
  | vote i b => obtain ⟨_, _, _, _, _, _, rfl⟩ := vote_spec h; exact Nat.le_refl _
  | withdraw i => obtain ⟨_, _, _, _, _, _, rfl⟩ := withdraw_spec h; exact Nat.le_refl _
  | remove i => obtain ⟨_, _, _, _, rfl⟩ := remove_spec h; exact Nat.le_refl _

/-- **An identifier is never used again**: once a number was given, no producer is
written down under it, also after the first was taken off. -/
theorem a_number_is_never_used_again {number : Nat} {record : Record} (used : number ≤ w.last) :
    step threshold view s w signer (.introduce number record) = none := by
  unfold step
  split
  · rfl
  · simp [used]

/-- **What points to a producer still does** whatever is thought, proposed or voted:
its name may change, the producers known and everything bought from them do not. -/
theorem nothing_else_moves (h : step threshold view s w signer event = some (s', w'))
    (writing : ∀ number record, event ≠ .introduce number record)
    (taking : ∀ i, event ≠ .remove i) : s' = s := by
  cases event with
  | introduce number record => exact absurd rfl (writing _ _)
  | think i o => obtain ⟨_, _, _, e, _⟩ := think_spec h; exact e
  | propose i r => obtain ⟨_, _, _, e, _⟩ := propose_spec h; exact e
  | vote i b => obtain ⟨_, _, _, _, _, e, _⟩ := vote_spec h; exact e
  | withdraw i => obtain ⟨_, _, _, _, _, e, _⟩ := withdraw_spec h; exact e
  | remove i => exact absurd rfl (taking _)

/-! ## Opinions decide nothing -/

/-- **An opinion changes what is thought and nothing else**: neither the record nor
the vote on it, of this producer or of another. -/
theorem an_opinion_decides_nothing {opinion : Option (Bool × String)}
    (h : step threshold view s w signer (.think id opinion) = some (s', w')) :
    s' = s ∧ (∀ i, i ≠ id → find s' w' i = find s w i)
      ∧ ∃ p p', find s w id = some p ∧ find s' w' id = some p'
        ∧ p'.record = p.record ∧ p'.edition = p.edition ∧ p'.change = p.change
        ∧ ∀ o ∈ p.opinions, o.author ≠ signer → o ∈ p'.opinions := by
  obtain ⟨p, said, hp, rfl, rfl, _⟩ := think_spec h
  have hid := find_id hp
  subst hid
  refine ⟨rfl, fun i hi => find_put_other (Ne.symm hi), p, _, hp,
    find_put (known_of_find hp), rfl, rfl, rfl, fun o ho other => ?_⟩
  simp [ho, other]

/-- **Any producer known can be bought from**, whatever is thought of it. -/
theorem known_is_enough (is : isKnown s id = true) : Supply.canOpen (known s) id none none = true := by
  simp only [isKnown, Supply.State.producer?, Option.isSome_iff_exists] at is
  obtain ⟨x, hx⟩ := is
  have : (s.producers.map fun p => { p with listed := true, poll := none }).find? (·.name == id)
      = some { x with listed := true, poll := none } := by
    rw [List.find?_map]
    simp only [Function.comp_def, hx, Option.map_some]
  simp [Supply.canOpen, Supply.State.isListed, Supply.State.producer?, known, this]

/-! ## The record -/

/-- Only a change that enough admins said yes to changes a record. -/
theorem judge_record {p : Producer} (moved : (judge threshold view p).record ≠ p.record) :
    ∃ c, p.change = some c ∧ (judge threshold view p).record = c.record
      ∧ (judge threshold view p).edition = p.edition + 1
      ∧ threshold (counted view c).length ≤ saidYes view c := by
  unfold judge at moved ⊢
  split
  · next none => simp [none] at moved
  · next c some =>
    simp only [some] at moved ⊢
    split
    · next silent => simp [silent] at moved
    · next present =>
      simp only [present, if_false] at moved
      split
      · next enough => exact ⟨c, rfl, rfl, rfl, enough⟩
      · next few => simp only [few, if_false] at moved; split at moved <;> exact absurd rfl moved

/-- **A record changes only by the admins' vote**: the signer is an admin, a change was
proposed, as many admins as the group's rule asks said yes, and the record reads as
they were shown. -/
theorem only_the_admins_change_a_record {p p' : Producer}
    (h : step threshold view s w signer event = some (s', w'))
    (before : find s w id = some p) (later : find s' w' id = some p')
    (moved : p'.record ≠ p.record) :
    GroupView.isAdmin signer view = true ∧ ∃ c ballot, event = .vote id ballot
      ∧ p.change = some c ∧ p'.record = c.record ∧ p'.edition = p.edition + 1
      ∧ threshold (counted view (c.cast signer ballot)).length
          ≤ saidYes view (c.cast signer ballot) := by
  have untouched : ∀ {q : Producer}, s' = s → w' = w.put q → find s w q.id = some p →
      q.record = p.record → q.id = id → False := by
    intro q hs hw hq same e
    rw [hs, hw, ← e, find_put (known_of_find hq)] at later
    cases later; exact moved same
  have elsewhere : ∀ {q : Producer}, s' = s → w' = w.put q → q.id ≠ id → False := by
    intro q hs hw other
    rw [hs, hw, find_put_other other, before] at later
    cases later; exact moved rfl
  cases event with
  | introduce number record =>
    obtain ⟨_, _, new, rfl, rfl⟩ := introduce_spec h
    have hne : idOf number ≠ id := fun e => by
      have := known_of_find before
      rw [← e, new] at this; cases this
    have : find { s with producers := s.producers ++
          [{ name := idOf number, about := "", listed := true, poll := none }] }
        { (w.put { id := idOf number, record }) with last := number } id = find s w id := by
      have := find_put_other (s := s) (w := w) (p := { id := idOf number, record }) hne
      rw [← this]
      simp [find, Supply.State.producer?, List.find?_append, hne]
    rw [this, before] at later
    cases later; exact absurd rfl moved
  | think i o =>
    obtain ⟨q, said, hq, hs, hw, _⟩ := think_spec h
    have hid := find_id hq
    by_cases e : i = id
    · subst e
      rw [before] at hq; cases hq
      exact (untouched hs hw (by simpa [hid] using before) rfl hid).elim
    · exact (elsewhere hs hw (by simpa [hid] using e)).elim
  | propose i r =>
    obtain ⟨q, hq, _, hs, hw⟩ := propose_spec h
    have hid := find_id hq
    by_cases e : i = id
    · subst e
      rw [before] at hq; cases hq
      exact (untouched hs hw (by simpa [hid] using before) rfl hid).elim
    · exact (elsewhere hs hw (by simpa [hid] using e)).elim
  | withdraw i =>
    obtain ⟨q, _, hq, _, _, hs, hw⟩ := withdraw_spec h
    have hid := find_id hq
    by_cases e : i = id
    · subst e
      rw [before] at hq; cases hq
      exact (untouched hs hw (by simpa [hid] using before) rfl hid).elim
    · exact (elsewhere hs hw (by simpa [hid] using e)).elim
  | vote i ballot =>
    obtain ⟨q, c, hq, hc, admin, hs, hw⟩ := vote_spec h
    have hid := find_id hq
    by_cases e : i = id
    · subst e
      rw [before] at hq; cases hq
      have at' : (judge threshold view { p with change := some (c.cast signer ballot) }).id = i := by
        rw [judge_id]; exact hid
      have known := known_of_find before
      rw [hs, hw] at later
      have now := find_put (w := w) (p := judge threshold view
        { p with change := some (c.cast signer ballot) }) (s := s) (by rw [at']; exact known)
      rw [at', later] at now
      cases now
      obtain ⟨c', hc', record, edition, enough⟩ := judge_record
        (p := { p with change := some (c.cast signer ballot) }) moved
      cases hc'
      refine ⟨admin, c, ballot, rfl, hc, ?_, edition, enough⟩
      rw [record]; unfold Change.cast; split <;> rfl
    · exact (elsewhere hs hw (by rw [judge_id]; simpa [hid] using e)).elim
  | remove i =>
    obtain ⟨_, _, _, rfl, rfl⟩ := remove_spec h
    by_cases e : i = id
    · subst e
      rw [(nothing_is_left h).1] at later; cases later
    · have a : (s.producers.filter (·.name != i)).find? (·.name == id)
          = s.producers.find? (·.name == id) :=
        find_filter fun x hx => by
          have : x.name = id := by simpa using List.find?_some hx
          simp [this, Ne.symm e]
      have b : (w.producers.filter (·.id != i)).find? (·.id == id)
          = w.producers.find? (·.id == id) :=
        find_filter fun x hx => by
          have : x.id = id := by simpa using List.find?_some hx
          simp [this, Ne.symm e]
      have : find (takenOff s i) { w with producers := w.producers.filter (·.id != i) } id
          = find s w id := by
        simp only [find, Supply.State.producer?, takenOff, a, b]
      rw [this, before] at later
      cases later; exact absurd rfl moved

/-! ## The vote ends -/

/-- **A vote ends once everybody who counts has voted**: it does not stay open for ever,
whatever the group's rule, as long as it asks for no more admins than there are. -/
theorem all_voted_ends {p : Producer} {c : Change} (proposed : p.change = some c)
    (somebody : GroupView.admins view ≠ [])
    (rule : threshold (counted view c).length ≤ (counted view c).length)
    (all : ∀ key ∈ counted view c, c.voted key = true) :
    (judge threshold view p).change = none := by
  have adds : (counted view c).length ≤ saidYes view c + saidNo view c := by
    unfold saidYes saidNo
    generalize counted view c = l at all
    induction l with
    | nil => simp
    | cons a l ih =>
      have rest := ih fun k hk => all k (by simp [hk])
      have here := all a (by simp)
      simp only [Change.voted, Bool.or_eq_true] at here
      simp only [List.filter_cons, List.length_cons]
      rcases here with y | n
      · rw [if_pos y]; split <;> simp only [List.length_cons] <;> omega
      · rw [if_pos n]; split <;> simp only [List.length_cons] <;> omega
  unfold judge
  simp only [proposed, somebody, if_false]
  split
  · rfl
  · next few =>
    split
    · rfl
    · next more => omega

/-! ## One opinion each -/

/-- Each member has one opinion of each producer. -/
def OneEach (w : State) : Prop := ∀ p ∈ w.producers, (p.opinions.map (·.author)).Nodup

/-- `OneEach`, computed. -/
def oneEachB (w : State) : Bool := w.producers.all fun p => distinctB (p.opinions.map (·.author))
where
  distinctB : List Key → Bool
    | [] => true
    | u :: t => !t.contains u && distinctB t

theorem oneEach_corr (w : State) : OneEach w ↔ oneEachB w = true := by
  have distinct : ∀ l : List Key, l.Nodup ↔ oneEachB.distinctB l = true := by
    intro l
    induction l with
    | nil => simp [oneEachB.distinctB]
    | cons u t ih => simp [oneEachB.distinctB, List.nodup_cons, ih]
  unfold OneEach oneEachB
  simp only [distinct, List.all_eq_true]

theorem oneEach_put {p : Producer} (one : OneEach w) (own : (p.opinions.map (·.author)).Nodup) :
    OneEach (w.put p) := by
  intro q hq
  simp only [State.put, List.mem_append, List.mem_filter, List.mem_singleton] at hq
  rcases hq with ⟨hq, _⟩ | rfl
  · exact one q hq
  · exact own

theorem oneEach_find {p : Producer} (one : OneEach w) (h : find s w id = some p) :
    (p.opinions.map (·.author)).Nodup := by
  unfold find at h
  obtain ⟨x, _, rfl⟩ := Option.map_eq_some_iff.mp h
  cases hf : w.producers.find? (·.id == id) with
  | none => simp [fromList]
  | some y => exact one y (List.mem_of_find?_eq_some hf)

/-- **Each member has one opinion of a producer, the last they gave.** -/
theorem oneEach_step (one : OneEach w)
    (h : step threshold view s w signer event = some (s', w')) : OneEach w' := by
  cases event with
  | introduce number record =>
    obtain ⟨_, _, _, _, rfl⟩ := introduce_spec h
    exact oneEach_put (p := { id := idOf number, record }) one (by simp)
  | think i o =>
    obtain ⟨p, said, hp, _, rfl, said⟩ := think_spec h
    refine oneEach_put one ?_
    have before := oneEach_find one hp
    have kept : ((p.opinions.filter (·.author != signer)).map (·.author)).Nodup :=
      before.sublist (List.filter_sublist.map _)
    rcases said with ⟨_, rfl⟩ | ⟨_, _, _, rfl⟩
    · simpa using kept
    · simp only [List.map_append, List.map_cons, List.map_nil]
      refine List.nodup_append.mpr ⟨kept, by simp, ?_⟩
      intro a ha b hb e
      simp only [List.mem_map, List.mem_filter] at ha
      obtain ⟨o, ⟨_, other⟩, rfl⟩ := ha
      simp only [List.mem_singleton] at hb
      simp [e, hb] at other
  | propose i r =>
    obtain ⟨p, hp, _, _, rfl⟩ := propose_spec h
    have own := oneEach_find one hp
    exact oneEach_put one own
  | vote i b =>
    obtain ⟨p, c, hp, _, _, _, rfl⟩ := vote_spec h
    have own := oneEach_find one hp
    exact oneEach_put one (by rw [judge_opinions]; exact own)
  | withdraw i =>
    obtain ⟨p, c, hp, _, _, _, rfl⟩ := withdraw_spec h
    have own := oneEach_find one hp
    exact oneEach_put one own
  | remove i =>
    obtain ⟨_, _, _, _, rfl⟩ := remove_spec h
    exact fun q hq => one q (List.mem_filter.mp hq).1

/-! ## Who leaves -/

/-- **Who is no member any more leaves no opinion and no proposal behind.** -/
theorem who_leaves_says_nothing {p : Producer} (h : p ∈ (after threshold view w).producers) :
    (∀ o ∈ p.opinions, GroupView.isMember o.author view = true)
      ∧ ∀ c, p.change = some c → GroupView.isMember c.proposer view = true := by
  simp only [after, List.mem_map] at h
  obtain ⟨q, _, rfl⟩ := h
  refine ⟨fun o ho => ?_, fun c hc => ?_⟩
  · rw [judge_opinions] at ho; exact (List.mem_filter.mp ho).2
  · unfold judge at hc
    split at hc
    · next none => rw [none] at hc; cases hc
    · next x some =>
      have : c = x := by
        (repeat' split at hc) <;> first | (cases hc; done) | (rw [some] at hc; cases hc; rfl)
      subst this
      obtain ⟨y, hy, rfl⟩ := Option.map_eq_some_iff.mp some
      exact (Option.filter_eq_some_iff.mp hy).2

theorem oneEach_after (one : OneEach w) : OneEach (after threshold view w) := by
  intro p hp
  simp only [after, List.mem_map] at hp
  obtain ⟨q, hq, rfl⟩ := hp
  rw [judge_opinions]
  exact (one q hq).sublist (List.filter_sublist.map _)

/-! ## Purchases go on -/

/-- No event here touches an open purchase or the offer it is by. -/
theorem purchases_go_on (h : step threshold view s w signer event = some (s', w')) :
    s'.buys = s.buys ∧ ∀ b ∈ s.buys, ∀ name, b.offer = some name →
      s'.offer? name = s.offer? name := by
  cases event with
  | introduce number record =>
    obtain ⟨_, _, _, rfl, _⟩ := introduce_spec h; exact ⟨rfl, fun _ _ _ _ => rfl⟩
  | think i o => obtain ⟨_, _, _, rfl, _⟩ := think_spec h; exact ⟨rfl, fun _ _ _ _ => rfl⟩
  | propose i r => obtain ⟨_, _, _, rfl, _⟩ := propose_spec h; exact ⟨rfl, fun _ _ _ _ => rfl⟩
  | vote i b => obtain ⟨_, _, _, _, _, rfl, _⟩ := vote_spec h; exact ⟨rfl, fun _ _ _ _ => rfl⟩
  | withdraw i => obtain ⟨_, _, _, _, _, rfl, _⟩ := withdraw_spec h; exact ⟨rfl, fun _ _ _ _ => rfl⟩
  | remove i =>
    obtain ⟨_, _, free, rfl, _⟩ := remove_spec h
    refine ⟨rfl, fun b hb name hn => ?_⟩
    refine find_filter fun o ho => ?_
    simp only [inUse, List.any_eq_false] at free
    have := free b hb
    simp only [hn, Option.any_some, Bool.or_eq_true, not_or, Bool.not_eq_true] at this
    have got : s.offer? name = some o := ho
    simpa [got] using this.2

end Reactivegas.Producers

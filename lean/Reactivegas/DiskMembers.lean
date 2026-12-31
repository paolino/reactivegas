import Reactivegas.DiskVotes

/-!
# Changes of the members on the disk

When somebody leaves, or is no admin any more, the purchases they opened are
cancelled. The program reads those lines, one purchase after the other as they
stand, and the accounts their pledges go back to; the other purchases are not
read.
-/

set_option linter.unusedSimpArgs false

namespace Reactivegas.OnDisk

open KelGroups (Key)
open KelGroups.Sovereign.Disk
open KelGroups.Vote (VoteState Question QuestionId ClosureRecord Threshold)

/-! ## The purchases somebody opened -/

/-- Lines taken out for what they say; the others stay as they stand. -/
theorem holds_filter {κ β : Type} {t : κ → Option (Int × β)} {lo hi : Int}
    {l : List (κ × β)} (h : Holds t lo hi l) (p : β → Bool) :
    Holds (fun k => (t k).filter fun x => p x.2) lo hi (l.filter fun x => p x.2) := by
  obtain ⟨rs, rfl, up, ht, bd⟩ := h.rows
  refine ⟨rs.filter (fun x => p x.2.2), ?_, up.filter _, fun q j w => ?_,
    fun r m => bd r (List.mem_filter.mp m).1⟩
  · rw [List.filter_map]; rfl
  · simp only [List.mem_filter, ← ht, Option.filter_eq_some_iff]

/-- What the model does going through the purchases, as two readings of them. -/
theorem strip_filters (k : Key) : ∀ cs : List Collection, stripCollections k cs =
    (cs.filter fun c => decide (c.referente ≠ k),
      (cs.filter fun c => decide (c.referente = k)).flatMap fun c => c.accepted ++ c.pending)
  | [] => rfl
  | c :: cs => by
    simp only [stripCollections, strip_filters k cs]
    by_cases e : c.referente = k <;> simp [e]

/-- `mine` are the lines of the purchases this person opened, in the order they
stand on the disk. -/
def Opened (d : Sheet) (k : Key) (mine : List Collection) : Prop :=
  ∃ lo hi, Holds (fun c => (d.buys c).filter fun x => decide (x.2.referente = k)) lo hi
    (named mine)

theorem named_one {a b : List Collection} (h : named a = named b) : a = b := by
  have back : ∀ cs : List Collection, (named cs).map (·.2) = cs := fun cs => by
    induction cs with
    | nil => rfl
    | cons c cs ih => exact congrArg (c :: ·) ih
  rw [← back a, h, back b]

theorem Sheet.Hold.opened {d : Sheet} {s : State} (h : d.Hold s) (k : Key) :
    Opened d k (s.collections.filter fun c => decide (c.referente = k)) := by
  have := holds_filter h.buys fun c => decide (c.referente = k)
  rw [named, List.filter_map] at this
  exact ⟨_, _, this⟩

/-- The disk says which they are, and in which order: there is one answer. -/
theorem Opened.one {d : Sheet} {k : Key} {a b : List Collection} (h : Opened d k a)
    (h' : Opened d k b) : a = b := by
  obtain ⟨_, _, h⟩ := h; obtain ⟨_, _, h'⟩ := h'
  exact named_one (h.one h')

/-- Somebody is no admin any more: their purchases are cancelled, the pledges go
back, and their cash box is taken from the common fund. -/
def Sheet.wind (view : KelGroups.GroupView) (d : Sheet) (k : Key) (mine : List Collection) :
    Sheet :=
  let cash := amount (d.books.casse k)
  { d with
    books := ((d.books.refund (toPayees view (mine.flatMap fun c => c.accepted ++ c.pending))).conto
      comuneId (-cash)).cassa k (-cash)
    buys := fun c => (d.buys c).filter fun x => decide (x.2.referente ≠ k) }

theorem Sheet.Hold.wind {d : Sheet} {s : State} (h : d.Hold s) (view : KelGroups.GroupView)
    (k : Key) {mine : List Collection} (o : Opened d k mine) :
    (d.wind view k mine).Hold (windUpAdmin view s k) := by
  have e := o.one (h.opened k)
  subst e
  have left := holds_filter h.buys fun c => decide (c.referente ≠ k)
  rw [named, List.filter_map] at left
  refine ⟨?_, ?_, h.lt⟩
  · simp only [Sheet.wind, windUpAdmin, strip_filters, ← bal_on_disk h.books.casse]
    exact (((h.books.refund _).conto _ _).cassa _ _).of rfl rfl
  · simp only [windUpAdmin, strip_filters]
    exact left

/-- Somebody left: what is in their account goes to the common fund. -/
def Sheet.absorb (d : Sheet) (k : Key) : Sheet :=
  let own := amount (d.books.conti k)
  (d.conto k (-own)).conto comuneId own

theorem Sheet.Hold.absorb {d : Sheet} {s : State} (h : d.Hold s) (k : Key) :
    (d.absorb k).Hold (absorbConto s k) := by
  simp only [Sheet.absorb, absorbConto, bal_on_disk h.books.conti]
  exact ⟨((h.books.conto _ _).conto _ _).of rfl rfl, h.buys, h.lt⟩

/-- Whose purchases a change cancels: nobody's, or one person's. -/
def winds (change : KelGroups.BaseChange) (pre post : KelGroups.GroupView) : Option Key :=
  match change with
  | .memberRemoved k => if KelGroups.GroupView.hasAdmin k pre then some k else none
  | .adminRevoked k =>
    if KelGroups.GroupView.hasAdmin k pre && !(KelGroups.GroupView.hasAdmin k post) then some k
    else none
  | _ => none

/-- What a change of the members does to the money, on the disk. -/
def Sheet.cleanup (change : KelGroups.BaseChange) (pre post : KelGroups.GroupView)
    (d : Sheet) (mine : List Collection) : Sheet :=
  let wound := match winds change pre post with
    | some k => d.wind pre k mine
    | none => d
  match change with
  | .memberRemoved k => wound.absorb k
  | _ => wound

theorem Sheet.Hold.cleanup {d : Sheet} {s : State} (h : d.Hold s)
    (change : KelGroups.BaseChange) (pre post : KelGroups.GroupView) {mine : List Collection}
    (o : ∀ k, winds change pre post = some k → Opened d k mine) :
    (d.cleanup change pre post mine).Hold (economicCleanup change pre post s) := by
  cases change <;> simp only [Sheet.cleanup, economicCleanup, winds] at o ⊢
  case memberRemoved k =>
    by_cases e : KelGroups.GroupView.hasAdmin k pre = true
    · simp only [e, if_true] at o ⊢; exact (h.wind pre k (o k rfl)).absorb k
    · simp only [e, if_false] at o ⊢; exact h.absorb k
  case adminRevoked k =>
    by_cases e : (KelGroups.GroupView.hasAdmin k pre
        && !KelGroups.GroupView.hasAdmin k post) = true
    · simp only [e, if_true] at o ⊢; exact h.wind pre k (o k rfl)
    · simp only [e, if_false] at o ⊢; exact h
  all_goals exact h

/-! ## The votes of who left -/

/-- The ballots of somebody who was silent when they lost the role are taken
back. -/
def quieted (k : Key) (pre : KelGroups.GroupView) (qs : List (QuestionId × Question)) :
    List (QuestionId × Question) :=
  if (KelGroups.GroupView.silentAdmins pre).contains k then
    qs.map fun x => (x.1, { x.2 with
      assents := x.2.assents.filter (· != k), dissents := x.2.dissents.filter (· != k) })
  else qs

/-- What stays open after a change of the members, and what closes because who
asked has left. -/
def leaving (change : KelGroups.BaseChange) (pre : KelGroups.GroupView)
    (qs : List (QuestionId × Question)) : List (QuestionId × Question) × List ClosureRecord :=
  match change with
  | .memberRemoved k =>
    let q := quieted k pre qs
    (q.filter fun x => x.2.proposer != k,
      (q.filter fun x => x.2.proposer == k).map fun x => ⟨x.1, x.2, .negative, .proposerDeparted⟩)
  | .adminRevoked k => (quieted k pre qs, [])
  | _ => (qs, [])

theorem departed_leaving (change : KelGroups.BaseChange) (pre : KelGroups.GroupView)
    (vs : VoteState) : departedVotes change pre vs =
      ⟨(leaving change pre vs.openQuestions).1,
        vs.closed ++ (leaving change pre vs.openQuestions).2⟩ := by
  have q : ∀ k, quietVotes k pre vs = ⟨quieted k pre vs.openQuestions, vs.closed⟩ := by
    intro k; simp only [quietVotes, quieted, withoutBallots]; split <;> rfl
  cases change <;>
    simp only [departedVotes, leaving, q, KelGroups.Vote.closeProposerQuestions, List.append_nil]

/-- What a change of the members does to the money leaves the votes. -/
theorem cleanup_keeps (change : KelGroups.BaseChange) (pre post : KelGroups.GroupView)
    (s : State) : (economicCleanup change pre post s).votes = s.votes
      ∧ (economicCleanup change pre post s).bindings = s.bindings
      ∧ (economicCleanup change pre post s).live = s.live := by
  cases change <;> simp only [economicCleanup, absorbConto] <;>
    first | trivial | exact ⟨rfl, rfl, rfl⟩ | (split <;> exact ⟨rfl, rfl, rfl⟩) | simp

/-! ## The whole of a change -/

/-- What the program does when the members or their roles change. -/
def Room.change (θ : Threshold) (change : KelGroups.BaseChange) (pre post : KelGroups.GroupView)
    (r : Room) (mine : List Collection) : Room :=
  (Room.sync { r with sheet := r.sheet.cleanup change pre post mine }
    (judged θ post (leaving change pre r.asked.questions))).prune

/-- **A change of the members is taken from the disk as the model takes it.**
Nothing is read of the purchases of others, nor of the questions that closed but
the names of those closing now. -/
theorem change_right {θ : KelGroups.Sovereign.ThresholdRule} {r : Room} {s : State}
    (h : r.Hold s) (change : KelGroups.BaseChange) (pre post : KelGroups.GroupView)
    {mine : List Collection}
    (o : ∀ k, winds change pre post = some k → Opened r.sheet k mine) :
    (r.change θ.count change pre post mine).Hold (baseHook change pre post θ s) := by
  obtain ⟨hv, hb, hl⟩ := cleanup_keeps change pre post s
  have clean : Room.Hold { r with sheet := r.sheet.cleanup change pre post mine }
      (economicCleanup change pre post s) :=
    ⟨h.sheet.cleanup change pre post o, by simp only [hv, hb, hl, h.asked],
      by simpa only [hv] using h.log⟩
  have e := sweep_judged θ.count post (leaving change pre s.votes.openQuestions) s.votes.closed
  simp only [baseHook, departed_leaving, e, Room.change, h.asked]
  have := (clean.sync (judged θ.count post (leaving change pre s.votes.openQuestions)).1
    (judged θ.count post (leaving change pre s.votes.openQuestions)).2).prune
  simpa only [hv, h.asked] using this

end Reactivegas.OnDisk

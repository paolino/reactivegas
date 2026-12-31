import Reactivegas.DiskSteps
import Reactivegas.CompositionRoot

/-!
# Votes on the disk

What is being decided is read whole: the open questions, what they are about, and
the answers nobody has used yet. That is as long as what the group is deciding.
The questions already closed only ever grow: they stay on the disk, and an action
asks of them only whether one is there, and whether the votes decided it.
-/

set_option linter.unusedSimpArgs false

namespace Reactivegas.OnDisk

open KelGroups (Key)
open KelGroups.Sovereign.Disk
open KelGroups.Vote (VoteState Question QuestionId ClosureRecord Threshold VoteEvent)

/-! ## The closed questions -/

/-- The closed questions: a line for each, in the order they closed, and for each
name whether the votes decided it. -/
structure Log where
  lines : Nat → Option ClosureRecord
  next : Nat
  about : QuestionId → Option Bool

/-- What the closed questions say of a name: nothing if it never closed. -/
def told (rs : List ClosureRecord) (q : QuestionId) : Option Bool :=
  if rs.any (fun r => r.questionId == q) then
    some (rs.any fun r => decide (r.questionId = q) && votesDecided r.cause)
  else none

structure Log.Hold (l : Log) (rs : List ClosureRecord) : Prop where
  lines : ∀ n, l.lines n = rs[n]?
  next : l.next = rs.length
  about : ∀ q, l.about q = told rs q

/-- One disk holds one list of closed questions. -/
theorem Log.Hold.one {l : Log} {rs rs' : List ClosureRecord} (h : l.Hold rs)
    (h' : l.Hold rs') : rs = rs' :=
  List.ext_getElem? fun n => (h.lines n).symm.trans (h'.lines n)

def Log.add (l : Log) (r : ClosureRecord) : Log where
  lines n := if n = l.next then some r else l.lines n
  next := l.next + 1
  about q := if r.questionId = q then
    some ((l.about q).getD false || votesDecided r.cause) else l.about q

theorem Log.Hold.add {l : Log} {rs : List ClosureRecord} (h : l.Hold rs)
    (r : ClosureRecord) : (l.add r).Hold (rs ++ [r]) where
  lines n := by
    simp only [Log.add, h.next, h.lines]
    split
    · next e => subst e; simp
    · next e =>
      by_cases lt : n < rs.length
      · rw [List.getElem?_append_left lt]
      · have : rs.length < n := by omega
        rw [List.getElem?_eq_none (by omega), List.getElem?_eq_none (by simp; omega)]
  next := by simp [Log.add, h.next]
  about q := by
    simp only [Log.add, h.about, told, List.any_append, List.any_cons, List.any_nil,
      Bool.or_false]
    by_cases e : r.questionId = q
    · simp only [e, if_true, beq_self_eq_true, Bool.or_true, decide_true, Bool.true_and]
      split
      · rfl
      · next no =>
        congr 1
        have : rs.any (fun r => decide (r.questionId = q) && votesDecided r.cause) = false := by
          simp only [Bool.not_eq_true, List.any_eq_false, beq_iff_eq] at no ⊢
          intro x mx; simp [no x mx]
        simp [this]
    · have e' : (r.questionId == q) = false := by simpa using e
      simp [e, e']

def Log.adds (l : Log) (rs : List ClosureRecord) : Log := rs.foldl Log.add l

theorem Log.Hold.adds (new : List ClosureRecord) : ∀ {l : Log} {rs : List ClosureRecord},
    l.Hold rs → (l.adds new).Hold (rs ++ new) := by
  induction new with
  | nil => intro l rs h; simpa using h
  | cons r new ih => intro l rs h; simpa using ih (h.add r)

theorem Log.Hold.closed {l : Log} {rs : List ClosureRecord} (h : l.Hold rs) (q : QuestionId) :
    (l.about q).isSome = rs.any (fun r => r.questionId == q) := by
  rw [h.about, told]; split <;> simp_all

theorem Log.Hold.decided {l : Log} {rs : List ClosureRecord} (h : l.Hold rs) (q : QuestionId) :
    (l.about q == some true) =
      rs.any (fun r => decide (r.questionId = q) && votesDecided r.cause) := by
  rw [h.about, told]
  split
  · simp
  · next no =>
    have : rs.any (fun r => decide (r.questionId = q) && votesDecided r.cause) = false := by
      simp only [Bool.not_eq_true, List.any_eq_false, beq_iff_eq] at no ⊢
      intro x mx; simp [no x mx]
    simp [this]

/-! ## One vote -/

/-- What a vote does to the open questions, and what it closes by itself. `known`
says of a name whether it has closed before. -/
def turned (signer : Key) (known : QuestionId → Bool) (qs : List (QuestionId × Question)) :
    VoteEvent → List (QuestionId × Question) × List ClosureRecord
  | .openQuestion q kind =>
    if (KelGroups.assocLookup q qs).isNone && !known q then
      (KelGroups.assocInsert q { kind, proposer := signer, assents := [], dissents := [] } qs, [])
    else (qs, [])
  | .cast q ballot => match KelGroups.assocLookup q qs with
    | some x => (KelGroups.assocInsert q (KelGroups.Vote.placeBallot signer ballot x) qs, [])
    | none => (qs, [])
  | .renounce q => match KelGroups.assocLookup q qs with
    | some x => (KelGroups.assocErase q qs, [⟨q, x, .negative, .renounced⟩])
    | none => (qs, [])

/-- What stays open, and what closes, when every open question is judged. -/
def judged (θ : Threshold) (view : KelGroups.GroupView)
    (x : List (QuestionId × Question) × List ClosureRecord) :
    List (QuestionId × Question) × List ClosureRecord :=
  (x.1.filter (fun entry => KelGroups.Vote.verdictOf θ view entry.2 = .open),
    x.2 ++ x.1.filterMap (KelGroups.Vote.sweepStep θ view))

/-- A vote, from what is open and the names that have closed. -/
def voted (θ : Threshold) (view : KelGroups.GroupView) (signer : Key)
    (known : QuestionId → Bool) (qs : List (QuestionId × Question)) (e : VoteEvent) :
    Option (List (QuestionId × Question) × List ClosureRecord) :=
  match KelGroups.Vote.validateVoteEvent θ view ⟨qs, []⟩ signer e with
  | .error _ => none
  | .ok () => some (judged θ view (turned signer known qs e))

theorem sweep_judged (θ : Threshold) (view : KelGroups.GroupView)
    (x : List (QuestionId × Question) × List ClosureRecord) (closed : List ClosureRecord) :
    KelGroups.Vote.sweepClosures θ view ⟨x.1, closed ++ x.2⟩ =
      ⟨(judged θ view x).1, closed ++ (judged θ view x).2⟩ := by
  simp [KelGroups.Vote.sweepClosures, judged]

theorem effected_turned (signer : Key) (vs : VoteState) (e : VoteEvent) :
    KelGroups.Vote.effectedState vs signer e =
      let x := turned signer (fun q => vs.closed.any (fun r => r.questionId == q))
        vs.openQuestions e
      ⟨x.1, vs.closed ++ x.2⟩ := by
  cases e with
  | openQuestion q kind =>
    simp only [KelGroups.Vote.effectedState, turned, KelGroups.Vote.lookupQuestion]
    split <;> simp
  | cast q ballot =>
    simp only [KelGroups.Vote.effectedState, turned, KelGroups.Vote.lookupQuestion]
    cases KelGroups.assocLookup q vs.openQuestions <;> simp
  | renounce q =>
    simp only [KelGroups.Vote.effectedState, turned, KelGroups.Vote.lookupQuestion]
    cases KelGroups.assocLookup q vs.openQuestions <;> simp

theorem voted_right (θ : Threshold) (view : KelGroups.GroupView) (signer : Key)
    (vs : VoteState) (e : VoteEvent) :
    match voted θ view signer (fun q => vs.closed.any (fun r => r.questionId == q))
        vs.openQuestions e,
      KelGroups.Vote.applyVoteEventChecked θ view vs signer e with
    | some (qs, new), .ok vs' => vs' = ⟨qs, vs.closed ++ new⟩
    | none, .error _ => True
    | _, _ => False := by
  have same : KelGroups.Vote.validateVoteEvent θ view ⟨vs.openQuestions, []⟩ signer e =
      KelGroups.Vote.validateVoteEvent θ view vs signer e := by cases e <;> rfl
  simp only [voted, KelGroups.Vote.applyVoteEventChecked, same]
  cases KelGroups.Vote.validateVoteEvent θ view vs signer e with
  | error _ => trivial
  | ok u =>
    simp only [effected_turned]
    exact sweep_judged θ view _ vs.closed

/-! ## The answers -/

/-- What is being decided, read whole. -/
structure Asked where
  questions : List (QuestionId × Question)
  bindings : List (QuestionId × EconomicTarget)
  live : List LiveAuth

/-- The answers that questions closing now leave to be used. -/
def minted (known : QuestionId → Bool) (bindings : List (QuestionId × EconomicTarget))
    (new : List ClosureRecord) : List (LiveAuth × Bool) :=
  (new.filter (fun r => !known r.questionId)).filterMap fun r =>
    (List.lookup r.questionId bindings).map fun target =>
      ({ questionId := r.questionId, target, verdict := r.verdict }, votesDecided r.cause)

/-- What is being decided after questions closed. -/
def Asked.after (a : Asked) (known : QuestionId → Bool)
    (x : List (QuestionId × Question) × List ClosureRecord) : Asked where
  questions := x.1
  bindings := a.bindings.filter fun b => (KelGroups.assocLookup b.1 x.1).isSome
  live := (minted known a.bindings x.2).foldl supersede a.live

theorem minted_right (s : State) (qs : List (QuestionId × Question))
    (new : List ClosureRecord) :
    mintedBy s ⟨qs, s.votes.closed ++ new⟩ =
      minted (fun q => s.votes.closed.any (fun r => r.questionId == q)) s.bindings new := by
  have old : s.votes.closed.filter
      (fun r => !(s.votes.closed.any (fun p => p.questionId == r.questionId))) = [] :=
    List.filter_eq_nil_iff.mpr fun r mr => by
      simp only [Bool.not_eq_true', Bool.not_eq_false, List.any_eq_true]
      exact ⟨r, mr, by simp⟩
  simp only [mintedBy, minted, List.filter_append, old, List.nil_append]

/-! ## The whole of the money rules and the votes -/

/-- Accounts, cash boxes, purchases, what is being decided, and what was. -/
structure Room where
  sheet : Sheet
  asked : Asked
  log : Log

structure Room.Hold (r : Room) (s : State) : Prop where
  sheet : r.sheet.Hold s
  asked : r.asked = ⟨s.votes.openQuestions, s.bindings, s.live⟩
  log : r.log.Hold s.votes.closed

/-- A name that has closed, from its one line. -/
def Room.known (r : Room) (q : QuestionId) : Bool := (r.log.about q).isSome

/-- Questions close: their answers can be used, and they go to the closed ones. -/
def Room.sync (r : Room) (x : List (QuestionId × Question) × List ClosureRecord) : Room :=
  { r with asked := r.asked.after r.known x, log := r.log.adds x.2 }

/-- A purchase that somebody was asked about is still there: one line is read. -/
def Room.present (r : Room) : EconomicTarget → Bool
  | .permission c => (r.sheet.buys c).isSome
  | .backdonation _ | .sharing _ => true

/-- What was asked about a purchase that is over goes with it. -/
def Room.prune (r : Room) : Room :=
  { r with asked := { r.asked with
      bindings := r.asked.bindings.filter fun b => r.present b.2
      live := r.asked.live.filter fun a => r.present a.target } }

theorem Sheet.Hold.of {d : Sheet} {s s' : State} (h : d.Hold s) (e : s'.conti = s.conti)
    (e' : s'.casse = s.casse) (e'' : s'.collections = s.collections) : d.Hold s' :=
  ⟨h.books.of e e', e'' ▸ h.buys, h.lt⟩

theorem Room.Hold.known {r : Room} {s : State} (h : r.Hold s) :
    r.known = fun q => s.votes.closed.any (fun r => r.questionId == q) :=
  funext fun q => h.log.closed q

theorem Room.Hold.sync {r : Room} {s : State} (h : r.Hold s)
    (qs : List (QuestionId × Question)) (new : List ClosureRecord) :
    (r.sync (qs, new)).Hold (syncAuth s ⟨qs, s.votes.closed ++ new⟩) where
  sheet := h.sheet.of rfl rfl rfl
  asked := by
    simp only [Room.sync, Asked.after, h.asked, h.known, syncAuth, minted_right]
    rfl
  log := h.log.adds new

theorem Room.Hold.present {r : Room} {s : State} (h : r.Hold s) :
    r.present = targetPresent s := by
  funext t
  cases t with
  | permission c => exact (any_on_disk h.sheet.buys c).symm
  | backdonation _ => rfl
  | sharing _ => rfl

theorem Room.Hold.prune {r : Room} {s : State} (h : r.Hold s) : r.prune.Hold (pruneAuth s) where
  sheet := h.sheet.of rfl rfl rfl
  asked := by simp only [Room.prune, pruneAuth, h.present, h.asked]
  log := h.log

/-- A vote taken from the disk. -/
def Room.vote (θ : Threshold) (view : KelGroups.GroupView) (r : Room) (signer : Key)
    (e : VoteEvent) : Option Room :=
  (voted θ view signer r.known r.asked.questions e).map r.sync

/-- The group voted no on a purchase and nobody has used the answer. -/
def Room.no (r : Room) (c : CollId) : Bool :=
  r.asked.live.any fun a =>
    decide (a.target = .permission c ∧ a.verdict = .negative)
      && (r.log.about a.questionId == some true)

/-- Whether something can be asked bound to money. -/
def Room.bindable (r : Room) (q : QuestionId) (target : EconomicTarget) : Bool :=
  (KelGroups.assocLookup q r.asked.questions).isNone && !r.known q
    && match target with
      | .permission c => (r.sheet.buys c).isSome
      | .backdonation w => decide (0 < w)
      | .sharing _ => false

/-- An action on accounts and purchases; what is being decided stays. -/
def Room.money (view : KelGroups.GroupView) (may : Int → Bool) (r : Room) (signer : Key)
    (e : AppEvent) : Option Room :=
  (r.sheet.act view may signer e).join.map fun d => { r with sheet := d }

/-- An answer is used, once, for what was asked. -/
def Room.spend (view : KelGroups.GroupView) (may : Int → Bool) (r : Room) (signer : Key)
    (target : EconomicTarget) (e : AppEvent) : Option Room :=
  match pullLive target .positive r.asked.live with
  | none => none
  | some (_, rest) =>
    Room.money view may { r with asked := { r.asked with live := rest } } signer e

/-- What the program does for an action, before it drops what was asked about
purchases that are over. -/
def Room.core (θ : Threshold) (view : KelGroups.GroupView) (may : Int → Bool) (r : Room)
    (signer : Key) : AppEvent → Option Room
  | .openQuestion q kind => r.vote θ view signer (.openQuestion q kind)
  | .cast q ballot => r.vote θ view signer (.cast q ballot)
  | .renounce q => r.vote θ view signer (.renounce q)
  | .openBound q kind target =>
    if r.bindable q target && decide (kind = .collective) then
      Room.vote θ view
        { r with asked := { r.asked with bindings := (q, target) :: r.asked.bindings } }
        signer (.openQuestion q kind)
    else none
  | .grantPermission c => r.spend view may signer (.permission c) (.grantPermission c)
  | .denyPermission c =>
    if isResponsabile view signer && r.no c then
      match pullLive (.permission c) .negative r.asked.live with
      | none => none
      | some (_, rest) => match r.sheet.buys c with
        | none => none
        | some (_, x) => some { r with
            sheet := { r.sheet.over c with
              books := r.sheet.books.refund (toPayees view (x.accepted ++ x.pending)) }
            asked := { r.asked with live := rest } }
    else none
  | .backdonate w => r.spend view may signer (.backdonation w) (.backdonate w)
  | e => r.money view may signer e

/-- What the program does for an action. -/
def Room.act (θ : Threshold) (view : KelGroups.GroupView) (may : Int → Bool) (r : Room)
    (signer : Key) (e : AppEvent) : Option Room :=
  (r.core θ view may signer e).map Room.prune

/-- What came of an action on the disk is what came of it in the model. -/
def Even : Option Room → Except StepError State → Prop
  | some r, .ok s => r.Hold s
  | none, .error _ => True
  | _, _ => False

theorem vote_right {θ : Threshold} {view : KelGroups.GroupView} {r : Room} {s : State}
    (h : r.Hold s) (signer : Key) (e : VoteEvent) :
    Even (r.vote θ view signer e) (voteApply θ view s signer e) := by
  have v := voted_right θ view signer s.votes e
  simp only [Room.vote, voteApply, h.known, h.asked]
  revert v
  cases voted θ view signer _ s.votes.openQuestions e <;>
    cases KelGroups.Vote.applyVoteEventChecked θ view s.votes signer e <;>
    intro v
  · trivial
  · exact v.elim
  · exact v.elim
  · next x vs' =>
    obtain ⟨qs, new⟩ := x
    simp only at v; subst v
    exact h.sync qs new

theorem money_right {view : KelGroups.GroupView} {auth : BackdonateAuth} {may : Int → Bool}
    {r : Room} {s : State} (h : r.Hold s) (asked : ∀ s w, auth s w = may w) (signer : Key)
    (e : AppEvent) (his : (r.sheet.act view may signer e).isSome) :
    Even (r.money view may signer e) (ofOption (step view s signer e auth)) := by
  obtain ⟨o, ho⟩ := Option.isSome_iff_exists.mp his
  have a := sheet_right view auth may h.sheet signer e o (asked s) ho
  simp only [Room.money, ho, Option.join]
  cases o <;> cases hs : step view s signer e auth <;> rw [hs] at a
  · trivial
  · exact a.elim
  · exact a.elim
  · have ⟨hl, hv, hb⟩ := Composition.step_auth_frame hs
    exact ⟨a, by simp only [h.asked, hl, hv, hb], by simpa only [hv] using h.log⟩

theorem spend_right {view : KelGroups.GroupView} {auth : BackdonateAuth} {may : Int → Bool}
    {r : Room} {s : State} (h : r.Hold s) (asked : ∀ s w, auth s w = may w) (signer : Key)
    (target : EconomicTarget) (e : AppEvent)
    (his : ∀ d : Sheet, (d.act view may signer e).isSome) :
    Even (r.spend view may signer target e)
      (spendThen target .positive s fun s₁ => step view s₁ signer e auth) := by
  simp only [Room.spend, spendThen, h.asked]
  cases pullLive target .positive s.live with
  | none => trivial
  | some x =>
    obtain ⟨_, rest⟩ := x
    have h' : Room.Hold { r with asked := ⟨s.votes.openQuestions, s.bindings, rest⟩ }
        { s with live := rest } := ⟨h.sheet.of rfl rfl rfl, rfl, h.log⟩
    have := money_right (auth := auth) h' asked signer e (his _)
    simp only
    revert this
    cases step view { s with live := rest } signer e auth <;> exact id

/-- **Votes and money are taken from the disk as the model takes them.** What is
read is what the group is deciding, the lines of the purchase and the accounts an
action is about, and of the closed questions one word for each name asked. -/
theorem room_right {θ : KelGroups.Sovereign.ThresholdRule} {view : KelGroups.GroupView}
    {auth : BackdonateAuth} {may : Int → Bool} {r : Room} {s : State} (h : r.Hold s)
    (asked : ∀ s w, auth s w = may w) (signer : Key) (e : AppEvent) :
    Even (r.act θ.count view may signer e) (appFold auth θ signer view s e) := by
  suffices c : Even (r.core θ.count view may signer e)
      (appFoldCore auth θ signer view s e) by
    simp only [Room.act, appFold]
    revert c
    cases r.core θ.count view may signer e <;>
      cases appFoldCore auth θ signer view s e <;> intro c
    · trivial
    · exact c.elim
    · exact c.elim
    · exact c.prune
  cases e
  case openQuestion q kind => exact vote_right h signer _
  case cast q ballot => exact vote_right h signer _
  case renounce q => exact vote_right h signer _
  case openBound q kind target =>
    have b : r.bindable q target = bindable s q target := by
      simp only [Room.bindable, bindable, h.known, h.asked, KelGroups.Vote.lookupQuestion]
      cases target <;> simp only [any_on_disk h.sheet.buys]
    simp only [Room.core, appFoldCore, b]
    split
    · refine vote_right (s := { s with bindings := (q, target) :: s.bindings }) ?_ signer _
      exact ⟨h.sheet.of rfl rfl rfl, by simp only [h.asked], h.log⟩
    · trivial
  case grantPermission c => exact spend_right h asked signer _ _ fun _ => rfl
  case backdonate w => exact spend_right h asked signer _ _ fun _ => rfl
  case denyPermission c =>
    have n : r.no c = votedNo s c := by
      simp only [Room.no, votedNo, h.asked, h.log.decided]
    simp only [Room.core, appFoldCore, n]
    split
    · simp only [denyByClosure, h.asked]
      cases pullLive (.permission c) .negative s.live with
      | none => trivial
      | some x =>
        obtain ⟨_, rest⟩ := x
        have f := pull_on_disk h.sheet.buys c
        simp only
        cases hc : r.sheet.buys c with
        | none => rw [hc] at f; simp only at f; rw [f]; trivial
        | some px =>
          obtain ⟨p, x⟩ := px
          rw [hc] at f; obtain ⟨id, rest', hp, out⟩ := f
          simp only [hp]
          exact ⟨⟨(h.sheet.books.refund _).of rfl rfl, out, h.sheet.lt⟩, rfl, h.log⟩
    · trivial
  all_goals exact money_right h asked signer _ rfl

end Reactivegas.OnDisk

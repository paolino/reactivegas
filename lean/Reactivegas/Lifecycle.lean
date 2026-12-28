import Reactivegas.Fixtures

/-!
# The lifecycle of a question and the refusals of the vote — executed rows

A proposer who renounces, or who leaves the group, closes their question
**negatively**, the closure kept with its cause. A renounce by anyone but the
proposer, and a ballot on a permission question by anyone but its designee, are
refused and change nothing of the application state.

Every row is one Bool oracle over a `Machine`: the checked vote step, the
vote-machine departure closure, and the production step. `production` is the
shipped machine; each can-fail mutant is a `Machine` that differs from
production in exactly one named part, and the *same* oracle is evaluated on
both. Both facts are theorems.

Two production paths are exercised by every row:

* the vote machine — `KelGroups.Vote.applyVoteEventChecked` from a payload the
  production fold `foldVote` produced (`foldVoteWith_production` binds the
  checked-step fold used below to `foldVote`), and
  `KelGroups.Vote.closeProposerQuestions` for departure;
* the production step `Reactivegas.apply` — `appFold`/`voteApply` for vote
  events, and the action that enacts a removal and so runs `baseHook` for
  departure, from states production steps reached from the empty chain.

A removal is a proposal and approvals; the departing step is the approval that
carries it. A vote event the machine refuses is not admitted at all.

Expected closure records are computed from the fixture's own pre-state by the
production lookup (`lookupQuestion`) and sweep (`sweepStep`); the literals
`.negative`, `.renounced` and `.proposerDeparted` are the rulings themselves.
-/

set_option maxHeartbeats 8000000
set_option maxRecDepth 100000

namespace Reactivegas.Lifecycle

open Reactivegas.Fixtures (names hosted app runAll founding empty actionOf
  approveNewest integrationOf)
open KelGroups.Sovereign (Action Ident Payload concrete)

open KelGroups.Vote (VoteState VoteEvent VoteError Threshold Question
  QuestionId ClosureRecord ClosureCause Verdict lookupQuestion sweepClosures
  sweepStep verdictOf validateVoteEvent effectedState applyVoteEventChecked
  foldVote closeProposerQuestions)

/-! ## The machine under judgement -/

/-- The checked vote step's shape (`applyVoteEventChecked`). -/
abbrev VoteStep :=
  Threshold → KelGroups.GroupView → VoteState → KelGroups.Key → VoteEvent →
    Except VoteError VoteState

/-- The production step's shape at the witnesses' naming. -/
abbrev Root :=
  KelGroups.GroupState State → Ident → Payload →
    Option (KelGroups.GroupState State × KelGroups.Outcome StepError)

/-- One transition system under judgement: the checked vote step, the vote
machine's departure closure, and the production step. -/
structure Machine where
  vote : VoteStep
  depart : KelGroups.Key → VoteState → VoteState
  root : Root

/-- The threshold of the witnesses' groups, as the vote machine takes it: half
the admins rounded up, which is what their settings say. -/
def θ : Threshold := KelGroups.Vote.legacyThreshold

/-- Identities 1 to 9 and the keys they are named with. -/
def keys : List KelGroups.Key :=
  ["a", "b", "c", "d", "e", "m", "alice", "dora", "eve"]

def name : Ident → KelGroups.Key := names keys

/-- The identity named with a key. -/
def idOf (key : KelGroups.Key) : Ident := keys.idxOf key + 1

/-- The view of a state under the witnesses' naming. -/
def viewOf (gs : KelGroups.GroupState State) : KelGroups.GroupView :=
  KelGroups.groupView (integrationOf name) gs

/-- The shipped machine. -/
def production : Machine :=
  { vote := applyVoteEventChecked
    depart := closeProposerQuestions
    root := Reactivegas.Fixtures.step name }

/-- What the group rules say one action changes. -/
def changesOf (gs : KelGroups.GroupState State) (signer : Ident)
    (payload : Payload) : List KelGroups.BaseChange :=
  (KelGroups.stepped (integrationOf name) gs.chain
      (actionOf name gs signer payload)).caused.map
    (fun happening => KelGroups.keyedChange name happening.change)

/-! ## Folds over a machine's own step -/

/-- Fold signed vote events through a checked step from the empty payload; a
refused event leaves the payload as it was. -/
def foldVoteWith (step : VoteStep) (threshold : Threshold)
    (view : KelGroups.GroupView) (events : List (KelGroups.Key × VoteEvent)) :
    VoteState :=
  events.foldl
    (fun gs signed =>
      match step threshold view gs signed.1 signed.2 with
      | .ok next => next
      | .error _ => gs)
    KelGroups.Vote.emptyVoteState

/-- The checked-step fold of the production step *is* the production fold
`foldVote`, so every fold leg below is a `foldVote` witness for `production`. -/
theorem foldVoteWith_production (threshold : Threshold)
    (view : KelGroups.GroupView) (events : List (KelGroups.Key × VoteEvent)) :
    foldVoteWith applyVoteEventChecked threshold view events
      = foldVote threshold view events := by
  have hstep :
      (fun (gs : VoteState) (signed : KelGroups.Key × VoteEvent) =>
        match applyVoteEventChecked threshold view gs signed.1 signed.2 with
        | .ok next => next
        | .error _ => gs)
        = (fun current signed =>
            KelGroups.Vote.applyVoteEvent threshold view current signed.1
              signed.2) := by
    funext gs signed
    unfold applyVoteEventChecked KelGroups.Vote.applyVoteEvent
    rcases validateVoteEvent threshold view gs signed.1 signed.2 with _ | ⟨⟩ <;> rfl
  simp only [foldVoteWith, foldVote, hstep]

/-- A vote event as the integrated app event carrying it. -/
def appOf : VoteEvent → AppEvent
  | .openQuestion questionId kind => .openQuestion questionId kind
  | .cast questionId ballot => .cast questionId ballot
  | .renounce questionId => .renounce questionId

def asActions (trace : List (KelGroups.Key × VoteEvent)) : List (Ident × Payload) :=
  trace.map (fun signed => (idOf signed.1, app (appOf signed.2)))

/-! ## Fixture: renounce (three responsabili, one plain member)

`legacyThreshold 3 = 2`. `qc` closes negative by tally during the setup, so the
closure log is non-empty before any V-5 closure; `q1` (two ballots) and `q2`
(a permission question addressed to `c`) are `a`'s; `q3` is `b`'s. -/

def v5RenounceGroup : KelGroups.GroupState State :=
  runAll name empty (founding 1 [2, 3] [6])

def v5RenounceView : KelGroups.GroupView := viewOf v5RenounceGroup

def v5RenounceSetup : List (KelGroups.Key × VoteEvent) :=
  [ ("b", .openQuestion "qc" .collective), ("b", .cast "qc" .dissent)
  , ("c", .cast "qc" .dissent)
  , ("a", .openQuestion "q1" .collective), ("b", .cast "q1" .assent)
  , ("c", .cast "q1" .dissent)
  , ("a", .openQuestion "q2" (.permission "c"))
  , ("b", .openQuestion "q3" .collective), ("a", .cast "q3" .assent) ]

/-- Vote-machine pre-state: the production fold over the setup. -/
def v5RenounceVotes : VoteState := foldVote θ v5RenounceView v5RenounceSetup

/-- Integrated pre-state: the production steps over the same setup. -/
def v5RenouncePre : KelGroups.GroupState State :=
  runAll name v5RenounceGroup (asActions v5RenounceSetup)

/-! ## Fixture: departure (five responsabili)

`legacyThreshold 5 = 3`, `legacyThreshold 4 = 2`. `d` proposed `qd1` (assents
`d`, `a`) and `qd2` (permission, designee `b`, no ballot); `a` proposed `qx`
(assents `a`, `d`); `b` proposed `qy` (one dissent). `qc` closes by tally in the
setup. After `d` leaves, `qd1` and `qx` both cross the four-responsabile
threshold on a stale tally, `qd2` and `qy` do not. -/

def v5DepartGroup : KelGroups.GroupState State :=
  runAll name empty (founding 1 [2, 3, 4, 5] [])

def v5DepartView : KelGroups.GroupView := viewOf v5DepartGroup

/-- The post-departure view: the same without `d`. -/
def v5PostView : KelGroups.GroupView :=
  { members := v5DepartView.members.filter (· != "d")
    adminKeys := v5DepartView.adminKeys.filter (· != "d")
    presentKeys := v5DepartView.presentKeys.filter (· != "d") }

def v5DepartSetup : List (KelGroups.Key × VoteEvent) :=
  [ ("e", .openQuestion "qc" .collective), ("b", .cast "qc" .dissent)
  , ("c", .cast "qc" .dissent), ("e", .cast "qc" .dissent)
  , ("d", .openQuestion "qd1" .collective), ("d", .cast "qd1" .assent)
  , ("a", .cast "qd1" .assent)
  , ("d", .openQuestion "qd2" (.permission "b"))
  , ("a", .openQuestion "qx" .collective), ("a", .cast "qx" .assent)
  , ("d", .cast "qx" .assent)
  , ("b", .openQuestion "qy" .collective), ("c", .cast "qy" .dissent) ]

def v5DepartVotes : VoteState := foldVote θ v5DepartView v5DepartSetup

/-- After the questions, `a` proposes to remove `d`, and `d` and `b` approve:
one approval short of the removal, whether or not `d`'s own approval counts. -/
def v5DepartPre : KelGroups.GroupState State :=
  runAll name v5DepartGroup
    (asActions v5DepartSetup
      ++ [(1, .propose (.remove 4)), (4, approveNewest), (2, approveNewest)])

/-- The approval of `c` that carries the removal of `d`. -/
def departD : Payload := approveNewest

/-! ## The franchise-only closure: a departure of a member who proposed nothing -/

def v3Group : KelGroups.GroupState State :=
  runAll name empty (founding 7 [8, 9] [])

/-- `alice` opens a question and assents: one assent of the two that three
admins require. -/
def v3Pre : KelGroups.GroupState State :=
  runAll name v3Group
    (asActions [("alice", .openQuestion "q" .collective), ("alice", .cast "q" .assent)]
      ++ [(7, .propose (.remove 9)), (9, approveNewest)])

def v3Question : Option Question := lookupQuestion "q" v3Pre.appFold.votes

/-! ## Expected values, from the fixture's own pre-state -/

/-- A V-5 closure record of `questionId` as it stood in `gs` (D-1). -/
def v5Record (gs : VoteState) (questionId : QuestionId) (cause : ClosureCause) :
    Option ClosureRecord :=
  (lookupQuestion questionId gs).map (fun question =>
    { questionId, question, verdict := Verdict.negative, cause })

/-- The record a closure log holds for `questionId`, if any. -/
def recordOf (gs : VoteState) (questionId : QuestionId) : Option ClosureRecord :=
  gs.closed.find? (fun record => record.questionId == questionId)

/-- `questionId` was open in `pre` and is open with the same value in `post`. -/
def keeps (pre post : VoteState) (questionId : QuestionId) : Bool :=
  (lookupQuestion questionId pre).isSome
    && lookupQuestion questionId post == lookupQuestion questionId pre

/-- The departing member's questions, in pre-state open order (D-2). -/
def leaverIds : List QuestionId :=
  (v5DepartVotes.openQuestions.map Prod.fst).filter
    (fun questionId => questionId == "qd1" || questionId == "qd2")

def departRecords : List ClosureRecord :=
  leaverIds.filterMap (fun questionId =>
    v5Record v5DepartVotes questionId ClosureCause.proposerDeparted)

/-- The unrelated question's closure under the post franchise, computed by the
production sweep step. -/
def qxRecord : Option ClosureRecord :=
  (lookupQuestion "qx" v5DepartVotes).bind (fun question =>
    sweepStep θ v5PostView ("qx", question))

/-! ## Outcomes of each machine on the fixtures -/

/-- `a` renounces their own `q1`, on the vote machine. -/
def renounceVote (m : Machine) : Option VoteState :=
  (m.vote θ v5RenounceView v5RenounceVotes "a" (.renounce "q1")).toOption

/-- The same renounce through the production step: an applied application event
that moves nothing but the vote payload. -/
def renounceRoot (m : Machine) : Option VoteState :=
  match m.root v5RenouncePre 1 (app (.renounce "q1")) with
  | some (next, .applied) =>
      if viewOf next == viewOf v5RenouncePre
          && next.appFold
              == { v5RenouncePre.appFold with votes := next.appFold.votes }
      then some next.appFold.votes
      else none
  | _ => none

/-- Two renounces by the proposer, then an attempt to re-open the first id,
folded through the machine's own step (`foldVote` for production). -/
def renounceFold (m : Machine) : VoteState :=
  foldVoteWith m.vote θ v5RenounceView
    (v5RenounceSetup ++
      [("a", .renounce "q1"), ("a", .renounce "q2"),
       ("a", .openQuestion "q1" .collective)])

/-- `d`'s departure on the vote machine: the departure closure alone. -/
def departVote (m : Machine) : VoteState := m.depart "d" v5DepartVotes

/-- The vote-machine composition the hook owes a departure: the closure, then
the sweep over the post view. -/
def departVoteSwept (m : Machine) : VoteState :=
  sweepClosures θ v5PostView (departVote m)

/-- The departure through the production step: the vote payload just before the
removal, the state after it and the changes it committed. -/
def departRoot (m : Machine) :
    Option (VoteState × KelGroups.GroupState State × List KelGroups.BaseChange) :=
  match m.root v5DepartPre 3 departD with
  | some (next, .changed) =>
      some (v5DepartPre.appFold.votes, next, changesOf v5DepartPre 3 departD)
  | _ => none

/-- The removal's vote payload, when it really is `d`'s departure committed
against the post view. -/
def departRootVotes (m : Machine) : Option VoteState :=
  match departRoot m with
  | some (_, next, changes) =>
      if changes == [KelGroups.BaseChange.memberRemoved "d"] && viewOf next == v5PostView
      then some next.appFold.votes
      else none
  | none => none

/-! ## Row oracles — one per acceptance row, each taking the machine -/

private def renounceL1 : Option VoteState → Bool
  | some post =>
      (lookupQuestion "q1" v5RenounceVotes).isSome
        && lookupQuestion "q1" post == none
  | none => false

/-- **L-1**: a `renounce` by the question's proposer removes it from the open
set — on the checked step, on the fold (both renounced ids), and through the
integrated root. -/
def checkL1 (m : Machine) : Bool :=
  renounceL1 (renounceVote m) && renounceL1 (renounceRoot m)
    && lookupQuestion "q1" (renounceFold m) == none
    && lookupQuestion "q2" (renounceFold m) == none

private def departL2 (post : VoteState) : Bool :=
  leaverIds.length == 2
    && leaverIds.all (fun questionId =>
        (lookupQuestion questionId v5DepartVotes).isSome
          && lookupQuestion questionId post == none
          && (recordOf post questionId).isSome)

/-- L-2's vote-machine leg: the departure closure closes the leaver's
questions. -/
def checkL2Vote (m : Machine) : Bool := departL2 (departVote m)

/-- L-2's integrated leg: the closures are in the very transition that commits
`memberRemoved`, and the payload one step earlier still holds them open. -/
def checkL2Root (m : Machine) : Bool :=
  match departRoot m, departRootVotes m with
  | some (before, _, _), some post => before == v5DepartVotes && departL2 post
  | _, _ => false

/-- **L-2**: removing the proposer from the group closes every open question
they proposed, inside the very transition that commits `memberRemoved` — the
payload one step earlier still holds them open. -/
def checkL2 (m : Machine) : Bool := checkL2Vote m && checkL2Root m

private def verdictIs (post : VoteState) (questionId : QuestionId) : Bool :=
  (recordOf post questionId).map (·.verdict) == some Verdict.negative

/-- **L-3**: both V-5 closures carry `verdict = .negative`. -/
def checkL3 (m : Machine) : Bool :=
  (match renounceVote m, renounceRoot m with
   | some byVote, some byRoot => verdictIs byVote "q1" && verdictIs byRoot "q1"
   | _, _ => false)
    && verdictIs (renounceFold m) "q1" && verdictIs (renounceFold m) "q2"
    && leaverIds.length == 2
    && leaverIds.all (verdictIs (departVote m))
    && (match departRootVotes m with
        | some post => leaverIds.all (verdictIs post)
        | none => false)

private def causeIs (cause : ClosureCause) (post : VoteState)
    (questionId : QuestionId) : Bool :=
  (recordOf post questionId).map (·.cause) == some cause

/-- **L-4**: the causes are exactly `.renounced` (renounce) and
`.proposerDeparted` (departure). -/
def checkL4 (m : Machine) : Bool :=
  (match renounceVote m, renounceRoot m with
   | some byVote, some byRoot =>
       causeIs .renounced byVote "q1" && causeIs .renounced byRoot "q1"
   | _, _ => false)
    && causeIs .renounced (renounceFold m) "q1"
    && causeIs .renounced (renounceFold m) "q2"
    && leaverIds.length == 2
    && leaverIds.all (causeIs .proposerDeparted (departVote m))
    && (match departRootVotes m with
        | some post => leaverIds.all (causeIs .proposerDeparted post)
        | none => false)

private def renounceL5 (pre : VoteState) : Option VoteState → Bool
  | some post =>
      (v5Record pre "q1" .renounced).isSome
        && post.closed == pre.closed ++ (v5Record pre "q1" .renounced).toList
  | none => false

/-- **L-5**: each V-5 closure is *appended* to `VoteState.closed` with the
question as it stood — the earlier log is kept, nothing is discarded, and a
closed id is never revived by re-opening it (D-6). -/
def checkL5 (m : Machine) : Bool :=
  renounceL5 v5RenounceVotes (renounceVote m)
    && renounceL5 v5RenouncePre.appFold.votes (renounceRoot m)
    && (renounceFold m).closed
        == v5RenounceVotes.closed
          ++ (v5Record v5RenounceVotes "q1" .renounced).toList
          ++ (v5Record v5RenounceVotes "q2" .renounced).toList
    && lookupQuestion "q1" (renounceFold m) == none
    && departRecords.length == 2
    && (departVote m).closed == v5DepartVotes.closed ++ departRecords
    && (match departRootVotes m with
        | some post =>
            post.closed.take (v5DepartVotes.closed.length + 2)
              == v5DepartVotes.closed ++ departRecords
        | none => false)

private def renounceL6 (pre : VoteState) : Option VoteState → Bool
  | some post =>
      (recordOf post "q1").isSome
        && keeps pre post "q2"
        && (post.closed.drop pre.closed.length).all
            (fun record => record.questionId == "q1")
  | none => false

private def departL6 (post : VoteState) : Bool :=
  leaverIds.length == 2
    && leaverIds.all (fun questionId => (recordOf post questionId).isSome)
    && (post.closed.drop v5DepartVotes.closed.length).all (fun record =>
    record.cause != .proposerDeparted || record.question.proposer == "d")

/-- **L-6**: the V-5 rule closes no question but the renouncing / departing
proposer's own: a renounce closes exactly the named question (D-4), and a
departure closure touches only the leaver's questions. Each leg first requires
that the V-5 closure fired, so an absent rule cannot satisfy it vacuously. -/
def checkL6 (m : Machine) : Bool :=
  renounceL6 v5RenounceVotes (renounceVote m)
    && renounceL6 v5RenouncePre.appFold.votes (renounceRoot m)
    && keeps v5DepartVotes (departVote m) "qx"
    && keeps v5DepartVotes (departVote m) "qy"
    && departL6 (departVote m)
    && (match departRootVotes m with
        | some post => keeps v5DepartVotes post "qy" && departL6 post
        | none => false)

/-- L-6a's vote-machine leg: the closure-then-sweep composition over the post
view, with the fixture conjuncts showing the fixture discriminates (a sweep
alone would close `qd1` positive on the same stale tally). -/
def checkL6aVote (m : Machine) : Bool :=
  (match lookupQuestion "qd1" v5DepartVotes with
   | some question => verdictOf θ v5PostView question == Verdict.positive
   | none => false)
    && (match qxRecord with
        | some record =>
            record.verdict == Verdict.positive
              && record.cause == ClosureCause.franchiseChange
        | none => false)
    && departRecords.length == 2
    && (departVoteSwept m).closed
        == v5DepartVotes.closed ++ departRecords ++ qxRecord.toList
    && keeps v5DepartVotes (departVoteSwept m) "qy"

/-- L-6a's integrated leg: the one enacting transition carries both closures. -/
def checkL6aRoot (m : Machine) : Bool :=
  match departRootVotes m with
  | some post =>
      departRecords.length == 2
        && post.closed == v5DepartVotes.closed ++ departRecords ++ qxRecord.toList
        && keeps v5DepartVotes post "qy"
        && post.openQuestions.length == 1
  | none => false

/-- **L-6a**: in one departure transition the leaver's questions close
`.negative`/`.proposerDeparted` *and* the unrelated `qx`, crossing its threshold
under the post franchise, closes with `.franchiseChange`; all retained, in D-3
order. -/
def checkL6a (m : Machine) : Bool := checkL6aVote m && checkL6aRoot m

private def renounceL6b (pre : VoteState) : Option VoteState → Bool
  | some post =>
      keeps pre post "q3"
        && (recordOf post "q3").isNone
        && post.openQuestions.length + 1 == pre.openQuestions.length
  | none => false

/-- **L-6b**: a renounce under an unchanged franchise leaves unrelated
questions unaffected. -/
def checkL6b (m : Machine) : Bool :=
  renounceL6b v5RenounceVotes (renounceVote m)
    && renounceL6b v5RenouncePre.appFold.votes (renounceRoot m)
    && keeps v5RenounceVotes (renounceFold m) "q3"

/-- The refusal shape of the production step: the event is not admitted, though
the same signer can still act, so it is the event that is refused. -/
private def rootRefuses (m : Machine) (signer : KelGroups.Key) (event : AppEvent) :
    Bool :=
  (m.root v5RenouncePre (idOf signer) (app event)).isNone
    && (m.root v5RenouncePre (idOf signer) .present).isSome

private def voteRefuses (m : Machine) (signer : KelGroups.Key) (event : VoteEvent)
    (error : VoteError) : Bool :=
  match m.vote θ v5RenounceView v5RenounceVotes signer event with
  | .error got => got == error
  | .ok _ => false

private def foldInert (m : Machine) (signer : KelGroups.Key) (event : VoteEvent) :
    Bool :=
  foldVoteWith m.vote θ v5RenounceView (v5RenounceSetup ++ [(signer, event)])
    == v5RenounceVotes

/-- **R-1**: a `renounce` by a responsabile who is not the proposer is refused
with `notProposer`, reaches neither effect nor sweep, and the integrated path
does not admit it. The proposer's own renounce of the same question is
admitted (no over-refusal). -/
def checkR1 (m : Machine) : Bool :=
  voteRefuses m "b" (.renounce "q1") .notProposer
    && foldInert m "b" (.renounce "q1")
    && rootRefuses m "b" (.renounce "q1")
    && voteRefuses m "c" (.renounce "q2") .notProposer
    && (renounceVote m).isSome

/-- **R-2**: a `cast` on a permission question by a responsabile who is not its
designee is refused with `notDesignee` and changes nothing; the designee's own
ballot and a non-designee ballot on a collective question are admitted. -/
def checkR2 (m : Machine) : Bool :=
  voteRefuses m "b" (.cast "q2" .assent) .notDesignee
    && voteRefuses m "a" (.cast "q2" .dissent) .notDesignee
    && foldInert m "b" (.cast "q2" .assent)
    && rootRefuses m "b" (.cast "q2" .assent)
    && (match m.vote θ v5RenounceView v5RenounceVotes "c" (.cast "q2" .assent) with
        | .ok post => (recordOf post "q2").map (·.verdict) == some Verdict.positive
        | .error _ => false)
    && (m.vote θ v5RenounceView v5RenounceVotes "b" (.cast "q3" .dissent)).toOption.isSome

/-- **INV81-ORDER**: first-error identity — `notResponsabile`, then
`questionNotFound`, then `notProposer` / `notDesignee`. -/
def checkOrder (m : Machine) : Bool :=
  voteRefuses m "m" (.renounce "q1") .notResponsabile
    && voteRefuses m "x" (.renounce "q1") .notResponsabile
    && voteRefuses m "m" (.renounce "zz") .notResponsabile
    && voteRefuses m "b" (.renounce "zz") .questionNotFound
    && voteRefuses m "m" (.cast "q2" .assent) .notResponsabile
    && voteRefuses m "b" (.cast "zz" .assent) .questionNotFound
    && voteRefuses m "b" (.renounce "q1") .notProposer
    && voteRefuses m "b" (.cast "q2" .assent) .notDesignee
    && rootRefuses m "m" (.renounce "q1")
    && rootRefuses m "m" (.cast "q2" .assent)

/-- **INV81-V3**: the post-change sweep runs on a departure whose leaver
proposed nothing: the question the smaller franchise carries closes. -/
def checkV3 (m : Machine) : Bool :=
  match v3Question, m.root v3Pre 8 approveNewest with
  | some question, some (next, .changed) =>
      changesOf v3Pre 8 approveNewest == [KelGroups.BaseChange.memberRemoved "eve"]
        && next.appFold.votes.openQuestions == []
        && recordOf next.appFold.votes "q" == sweepStep θ (viewOf next) ("q", question)
        && (recordOf next.appFold.votes "q").isSome
  | _, _ => false

/-! ## Fixture and path agreement (production) -/

/-- The fixtures are what the oracles assume, and the two paths agree on them:
the production steps reach the same vote payload as `foldVote`, members and
money untouched; proposers are the openers; `qc` closed by tally. -/
def checkFixtures : Bool :=
  v5RenouncePre.appFold.votes == v5RenounceVotes
    && v5RenounceView.members.length == 4 && v5RenounceView.adminCount == 3
    && viewOf v5RenouncePre == v5RenounceView
    && v5DepartPre.appFold.votes == v5DepartVotes
    && v5DepartView.members.length == 5 && v5DepartView.adminCount == 5
    && viewOf v5DepartPre == v5DepartView
    && (viewOf v3Pre).adminCount == 3
    && v3Question.map (fun question => (question.proposer, question.assents))
        == some ("alice", ["alice"])
    && (recordOf v5RenounceVotes "qc").map (·.cause) == some ClosureCause.tally
    && (recordOf v5DepartVotes "qc").map (·.cause) == some ClosureCause.tally
    && ["q1", "q2"].all (fun questionId =>
        (lookupQuestion questionId v5RenounceVotes).map (·.proposer) == some "a")
    && (lookupQuestion "q3" v5RenounceVotes).map (·.proposer) == some "b"
    && ["qd1", "qd2"].all (fun questionId =>
        (lookupQuestion questionId v5DepartVotes).map (·.proposer) == some "d")
    && (lookupQuestion "qx" v5DepartVotes).map (·.proposer) == some "a"
    && (lookupQuestion "qy" v5DepartVotes).map (·.proposer) == some "b"
    && v5DepartVotes.openQuestions.length == 4

/-- The two production paths agree on the closure: the renounce's payload is the
checked step's, and a departure's payload is the vote machine's
closure-then-sweep, whether `d` is removed or leaves. -/
def checkPathsAgree : Bool :=
  (match renounceVote production, renounceRoot production with
   | some byVote, some byRoot => byVote == byRoot
   | _, _ => false)
    && departRootVotes production == some (departVoteSwept production)
    && (match production.root v5DepartPre 4 .leave with
        | some (next, .changed) =>
            changesOf v5DepartPre 4 .leave == [KelGroups.BaseChange.memberRemoved "d"]
              && next.appFold.votes == departVoteSwept production
        | _ => false)

/-- INV81-REFUSAL-INERT on production steps: refused events change nothing,
neither the chain nor the application state. -/
def checkRefusalFoldInert : Bool :=
  let after := runAll name v5RenouncePre
    [ (2, app (.renounce "q1")), (2, app (.cast "q2" .assent))
    , (6, app (.renounce "q1")) ]
  after == v5RenouncePre

/-! ## Mutation-only definitions (not production helpers)

Each mutant machine differs from `production` in one named part. The builders
below rebuild the production shape around a substituted part; `checkAssembly`
shows that with the production parts plugged in they *are* production on every
fixture step, so a mutant's rejection is caused by its substitution alone. -/

/-- Mutation-only: close every open entry `select` picks, with the given
verdict and cause, appending records iff `record`. -/
def closeWith (select : QuestionId × Question → Bool) (verdict : Verdict)
    (cause : ClosureCause) (record : Bool) (gs : VoteState) : VoteState :=
  { openQuestions := gs.openQuestions.filter (fun entry => !select entry)
    closed := gs.closed ++
      (if record then
        (gs.openQuestions.filter select).map (fun entry =>
          { questionId := entry.1, question := entry.2, verdict, cause })
      else []) }

/-- Mutation-only: a checked vote step with substituted validation and renounce
effect; every other effect and the sweep are production's. -/
def voteStepWith
    (validate : Threshold → KelGroups.GroupView → VoteState → KelGroups.Key →
      VoteEvent → Except VoteError Unit)
    (renounce : VoteState → KelGroups.Key → QuestionId → VoteState) : VoteStep :=
  fun threshold view gs signer event =>
    match validate threshold view gs signer event with
    | .error err => .error err
    | .ok () =>
        .ok (sweepClosures threshold view
          (match event with
           | .renounce questionId => renounce gs signer questionId
           | other => effectedState gs signer other))

/-- Production's renounce effect, in the builder's shape. -/
def productionRenounce (gs : VoteState) (signer : KelGroups.Key)
    (questionId : QuestionId) : VoteState :=
  effectedState gs signer (.renounce questionId)

abbrev VotesAfter :=
  KelGroups.BaseChange → KelGroups.GroupView → KelGroups.GroupView →
    VoteState → VoteState

/-- Mutation-only: the hook's vote half with a substituted departure closure. -/
def votesAfterWith (depart : KelGroups.Key → VoteState → VoteState) : VotesAfter :=
  fun change pre post votes =>
    sweepClosures θ post
      (match change with
       | .memberRemoved key => depart key (quietVotes key pre votes)
       | .adminRevoked key => quietVotes key pre votes
       | _ => votes)

/-- Mutation-only: a production step with a substituted vote step and hook vote
half; economic events, economic cleanup and admission are production's. -/
def rootWith (vote : VoteStep) (after : VotesAfter) : Root :=
  fun gs signer payload =>
    let integ : KelGroups.Integration State AppEvent StepError :=
      { integrationOf name with
        appFold := fun _ threshold signer view s e =>
          let viaVote : VoteEvent → Except StepError State := fun ev =>
            match vote threshold.count view s.votes signer ev with
            | .error _ => .error StepError.rejected
            | .ok votes => .ok (pruneAuth (syncAuth s votes))
          match e with
          | .openQuestion questionId kind => viaVote (.openQuestion questionId kind)
          | .cast questionId ballot => viaVote (.cast questionId ballot)
          | .renounce questionId => viaVote (.renounce questionId)
          | other => Reactivegas.appFold probeAuth threshold signer view s other
        baseHook := fun change pre post _ s =>
          let cleaned := economicCleanup change pre post s
          pruneAuth (syncAuth cleaned (after change pre post s.votes)) }
    let action := actionOf name gs signer payload
    (KelGroups.admitAction integ hosted action.time gs action).filter fun r =>
      match r.2 with
      | .applied | .changed => true
      | .refused _ | .unreadable => false

def voteMutant (vote : VoteStep) : Machine :=
  { vote, depart := closeProposerQuestions
    root := rootWith vote (votesAfterWith closeProposerQuestions) }

def departMutant (depart : KelGroups.Key → VoteState → VoteState) : Machine :=
  { vote := applyVoteEventChecked, depart
    root := rootWith applyVoteEventChecked (votesAfterWith depart) }

def hookMutant (after : VotesAfter) : Machine :=
  { vote := applyVoteEventChecked, depart := closeProposerQuestions
    root := rootWith applyVoteEventChecked after }

/-! ### Renounce mutants -/

/-- L-1 mutant: renounce leaves the question open (the superseded no-op). -/
def renounceNoop (gs : VoteState) (_ : KelGroups.Key) (_ : QuestionId) :
    VoteState := gs

/-- L-3 mutant: renounce closes `.positive`. -/
def renouncePositive (gs : VoteState) (_ : KelGroups.Key) (questionId : QuestionId) :
    VoteState :=
  closeWith (·.1 == questionId) .positive .renounced true gs

/-- L-4 mutant: renounce records `.tally`. -/
def renounceTally (gs : VoteState) (_ : KelGroups.Key) (questionId : QuestionId) :
    VoteState :=
  closeWith (·.1 == questionId) .negative .tally true gs

/-- L-5 mutant: renounce removes the question and discards the record. -/
def renounceDiscard (gs : VoteState) (_ : KelGroups.Key) (questionId : QuestionId) :
    VoteState :=
  closeWith (·.1 == questionId) .negative .renounced false gs

/-- L-6 mutant: renounce closes every open question. -/
def renounceAll (gs : VoteState) (_ : KelGroups.Key) (_ : QuestionId) :
    VoteState :=
  closeWith (fun _ => true) .negative .renounced true gs

/-- L-6b mutant: a bare renounce also closes the questions other members
proposed. -/
def renounceAlsoUnrelated (gs : VoteState) (signer : KelGroups.Key)
    (questionId : QuestionId) : VoteState :=
  closeWith (fun entry => entry.1 == questionId || entry.2.proposer != signer)
    .negative .renounced true gs

/-- The production-shaped renounce closure, built by the mutation builder. -/
def renounceShaped (gs : VoteState) (_ : KelGroups.Key) (questionId : QuestionId) :
    VoteState :=
  closeWith (·.1 == questionId) .negative .renounced true gs

/-! ### Departure mutants -/

/-- L-2 mutant: departure closes nothing (the superseded hook). -/
def departNone (_ : KelGroups.Key) (gs : VoteState) : VoteState := gs

def departPositive (key : KelGroups.Key) (gs : VoteState) : VoteState :=
  closeWith (·.2.proposer == key) .positive .proposerDeparted true gs

def departTally (key : KelGroups.Key) (gs : VoteState) : VoteState :=
  closeWith (·.2.proposer == key) .negative .tally true gs

def departDiscard (key : KelGroups.Key) (gs : VoteState) : VoteState :=
  closeWith (·.2.proposer == key) .negative .proposerDeparted false gs

def departAll (_ : KelGroups.Key) (gs : VoteState) : VoteState :=
  closeWith (fun _ => true) .negative .proposerDeparted true gs

/-- The production-shaped departure closure, built by the mutation builder. -/
def departShaped (key : KelGroups.Key) (gs : VoteState) : VoteState :=
  closeWith (·.2.proposer == key) .negative .proposerDeparted true gs

/-! ### Hook-order mutants (L-6a, INV81-V3) -/

/-- Sweep first, then the departure closure: the leaver's question that the
stale tally carries is closed by the sweep with the wrong cause. -/
def votesAfterSweepFirst : VotesAfter :=
  fun change pre post votes =>
    match change with
    | .memberRemoved key => closeProposerQuestions key (sweepClosures θ post votes)
    | _ => votesAfterWith closeProposerQuestions change pre post votes

/-- The sweep narrowed away on departure: only the V-5 closure runs. -/
def votesAfterNoSweepOnDeparture : VotesAfter :=
  fun change pre post votes =>
    match change with
    | .memberRemoved key => closeProposerQuestions key votes
    | _ => votesAfterWith closeProposerQuestions change pre post votes

/-- Both causes collapsed to one: every record a base change appends is
re-labelled `.proposerDeparted`. -/
def votesAfterCollapsed : VotesAfter :=
  fun change pre post votes =>
    let after := votesAfterWith closeProposerQuestions change pre post votes
    { after with
      closed := votes.closed ++
        (after.closed.drop votes.closed.length).map
          (fun record => { record with cause := .proposerDeparted }) }

/-- L-2 "not at all" / L-6a "suppresses the `proposerDeparted` closure", in
the hook only: the departure transition sweeps but runs no V-5 closure. The
vote machine's `depart` stays production's. -/
def votesAfterNoClosure : VotesAfter := votesAfterWith departNone

/-- L-2 "closes on a later step": the vote half of every *later* app event
first closes, as V-5 departures, the open questions of proposers who are no
longer members; the departure transition itself runs no closure. -/
def voteStepClosingAbsentProposers : VoteStep :=
  fun threshold view gs signer event =>
    let absent := (gs.openQuestions.map (·.2.proposer)).eraseDups.filter
      (fun key => !KelGroups.GroupView.isMember key view)
    applyVoteEventChecked threshold view
      (absent.foldl (fun acc key => closeProposerQuestions key acc) gs) signer event

/-! ### Refusal mutants -/

/-- R-1 mutant: any responsabile may renounce an existing question. -/
def validateAnyRenouncer (threshold : Threshold) (view : KelGroups.GroupView)
    (gs : VoteState) (signer : KelGroups.Key) (event : VoteEvent) :
    Except VoteError Unit :=
  match event with
  | .renounce questionId =>
      if !(KelGroups.Vote.isResponsabile signer view) then .error .notResponsabile
      else
        match lookupQuestion questionId gs with
        | some _ => .ok ()
        | none => .error .questionNotFound
  | other => validateVoteEvent threshold view gs signer other

/-- R-2 mutant: any responsabile's ballot on a permission question is recorded. -/
def validateAnyCaster (threshold : Threshold) (view : KelGroups.GroupView)
    (gs : VoteState) (signer : KelGroups.Key) (event : VoteEvent) :
    Except VoteError Unit :=
  match event with
  | .cast questionId _ =>
      if !(KelGroups.Vote.isResponsabile signer view) then .error .notResponsabile
      else
        match lookupQuestion questionId gs with
        | some _ => .ok ()
        | none => .error .questionNotFound
  | other => validateVoteEvent threshold view gs signer other

/-- INV81-ORDER mutant: the proposer / designee identity is judged before
standing. -/
def validateIdentityFirst (threshold : Threshold) (view : KelGroups.GroupView)
    (gs : VoteState) (signer : KelGroups.Key) (event : VoteEvent) :
    Except VoteError Unit :=
  match event with
  | .renounce questionId =>
      match lookupQuestion questionId gs with
      | some question =>
          if signer != question.proposer then .error .notProposer
          else validateVoteEvent threshold view gs signer event
      | none => validateVoteEvent threshold view gs signer event
  | .cast questionId _ =>
      match lookupQuestion questionId gs with
      | some { kind := .permission designee, .. } =>
          if signer != designee then .error .notDesignee
          else validateVoteEvent threshold view gs signer event
      | _ => validateVoteEvent threshold view gs signer event
  | other => validateVoteEvent threshold view gs signer other

/-! ### The mutant machines -/

def mutRenounceNoop : Machine := voteMutant (voteStepWith validateVoteEvent renounceNoop)
def mutRenouncePositive : Machine :=
  voteMutant (voteStepWith validateVoteEvent renouncePositive)
def mutRenounceTally : Machine := voteMutant (voteStepWith validateVoteEvent renounceTally)
def mutRenounceDiscard : Machine :=
  voteMutant (voteStepWith validateVoteEvent renounceDiscard)
def mutRenounceAll : Machine := voteMutant (voteStepWith validateVoteEvent renounceAll)
def mutRenounceAlsoUnrelated : Machine :=
  voteMutant (voteStepWith validateVoteEvent renounceAlsoUnrelated)
def mutDepartNone : Machine := departMutant departNone
def mutDepartPositive : Machine := departMutant departPositive
def mutDepartTally : Machine := departMutant departTally
def mutDepartDiscard : Machine := departMutant departDiscard
def mutDepartAll : Machine := departMutant departAll
def mutSweepFirst : Machine := hookMutant votesAfterSweepFirst
def mutNoSweepOnDeparture : Machine := hookMutant votesAfterNoSweepOnDeparture
def mutCollapsedCauses : Machine := hookMutant votesAfterCollapsed
def mutHookNoClosure : Machine := hookMutant votesAfterNoClosure
/-- The deferred-closure machine: production vote step and departure closure,
an integrated root whose closure arrives one transition late. -/
def mutDeferredClosure : Machine :=
  { vote := applyVoteEventChecked, depart := closeProposerQuestions
    root := rootWith voteStepClosingAbsentProposers votesAfterNoClosure }

/-- Non-vacuity of the deferred mutant: right after the departure `qd2` is
still open, and the next app event (`a` opens `qz`) closes it
`.negative`/`.proposerDeparted` — the closure is late, not absent. -/
def checkDeferredClosesLater : Bool :=
  match departRoot mutDeferredClosure with
  | some (_, next, _) =>
      (lookupQuestion "qd2" next.appFold.votes).isSome
        && (match mutDeferredClosure.root next 1
              (app (.openQuestion "qz" .collective)) with
            | some (later, .applied) =>
                lookupQuestion "qd2" later.appFold.votes == none
                  && (recordOf later.appFold.votes "qd2").map
                      (fun record => (record.verdict, record.cause))
                    == some (Verdict.negative, ClosureCause.proposerDeparted)
            | _ => false)
  | none => false
def mutAnyRenouncer : Machine :=
  voteMutant (voteStepWith validateAnyRenouncer productionRenounce)
def mutAnyCaster : Machine :=
  voteMutant (voteStepWith validateAnyCaster productionRenounce)
def mutIdentityFirst : Machine :=
  voteMutant (voteStepWith validateIdentityFirst productionRenounce)

/-! ### Assembly control -/

private def sameVote (x y : Except VoteError VoteState) : Bool :=
  match x, y with
  | .ok a, .ok b => a == b
  | .error e, .error f => e == f
  | _, _ => false

/-- A step's result apart from the chain. Admission writes the chain, the given
one and the action, whatever the money rules and the hook are. -/
private def besideChain
    (result : Option (KelGroups.GroupState State × KelGroups.Outcome StepError)) :
    Option (State × KelGroups.Outcome StepError) :=
  result.map (fun r => (r.1.appFold, r.2))

private def departureOf (m : Machine) :
    Option (VoteState × State × List KelGroups.BaseChange) :=
  (departRoot m).map (fun r => (r.1, r.2.1.appFold, r.2.2))

/-- With production's parts plugged in, the mutation builders reproduce
production on every fixture step the oracles take, and the production-shaped
closures built by `closeWith` equal the shipped ones. -/
def checkAssembly : Bool :=
  let assembled := rootWith applyVoteEventChecked (votesAfterWith closeProposerQuestions)
  let step := voteStepWith validateVoteEvent productionRenounce
  let roots : List (KelGroups.GroupState State × Ident × Payload) :=
    [ (v5RenouncePre, 1, app (.renounce "q1"))
    , (v5RenouncePre, 2, app (.renounce "q1"))
    , (v5RenouncePre, 2, app (.cast "q2" .assent))
    , (v5RenouncePre, 6, app (.renounce "q1"))
    , (v5RenouncePre, 3, app (.cast "q2" .assent))
    , (v5DepartPre, 3, departD)
    , (v3Pre, 8, approveNewest) ]
  let votes : List (KelGroups.Key × VoteEvent) :=
    [ ("a", .renounce "q1"), ("b", .renounce "q1"), ("b", .cast "q2" .assent)
    , ("c", .cast "q2" .assent), ("m", .renounce "q1"), ("b", .renounce "zz") ]
  roots.all (fun r => besideChain (assembled r.1 r.2.1 r.2.2)
      == besideChain (production.root r.1 r.2.1 r.2.2))
    && votes.all (fun v => sameVote (step θ v5RenounceView v5RenounceVotes v.1 v.2)
      (applyVoteEventChecked θ v5RenounceView v5RenounceVotes v.1 v.2))
    && renounceShaped v5RenounceVotes "a" "q1" == productionRenounce v5RenounceVotes "a" "q1"
    && departShaped "d" v5DepartVotes == closeProposerQuestions "d" v5DepartVotes
    && departureOf (hookMutant (votesAfterWith closeProposerQuestions))
      == departureOf production

/-! ## The rows, decided -/

theorem fixtures_hold : checkFixtures = true := by decide
theorem paths_agree : checkPathsAgree = true := by decide
theorem refusal_fold_inert : checkRefusalFoldInert = true := by decide
theorem assembly_faithful : checkAssembly = true := by decide

theorem l1_holds : checkL1 production = true := by decide
theorem l2_holds : checkL2 production = true := by decide
theorem l3_holds : checkL3 production = true := by decide
theorem l4_holds : checkL4 production = true := by decide
theorem l5_holds : checkL5 production = true := by decide
theorem l6_holds : checkL6 production = true := by decide
theorem l6a_holds : checkL6a production = true := by decide
theorem l6b_holds : checkL6b production = true := by decide
theorem r1_holds : checkR1 production = true := by decide
theorem r2_holds : checkR2 production = true := by decide
theorem order_holds : checkOrder production = true := by decide
theorem v3_holds : checkV3 production = true := by decide

/-! ## Every mutant, rejected by its row's own oracle (INV81-CANFAIL) -/

theorem l1_renounce_noop_caught : checkL1 mutRenounceNoop = false := by decide
theorem l2_depart_none_caught : checkL2 mutDepartNone = false := by decide
theorem l3_renounce_positive_caught : checkL3 mutRenouncePositive = false := by decide
theorem l3_depart_positive_caught : checkL3 mutDepartPositive = false := by decide
theorem l4_renounce_tally_caught : checkL4 mutRenounceTally = false := by decide
theorem l4_depart_tally_caught : checkL4 mutDepartTally = false := by decide
theorem l5_renounce_discard_caught : checkL5 mutRenounceDiscard = false := by decide
theorem l5_depart_discard_caught : checkL5 mutDepartDiscard = false := by decide
theorem l6_renounce_all_caught : checkL6 mutRenounceAll = false := by decide
theorem l6_depart_all_caught : checkL6 mutDepartAll = false := by decide
theorem l6a_sweep_first_caught : checkL6a mutSweepFirst = false := by decide
theorem l6a_no_sweep_caught : checkL6a mutNoSweepOnDeparture = false := by decide
theorem l6a_collapsed_caught : checkL6a mutCollapsedCauses = false := by decide
theorem l6a_suppress_departed_caught : checkL6a mutHookNoClosure = false := by decide
theorem l2_hook_no_closure_caught : checkL2 mutHookNoClosure = false := by decide
theorem l2_later_step_caught : checkL2 mutDeferredClosure = false := by decide
theorem deferred_mutant_closes_later : checkDeferredClosesLater = true := by decide

/-! ### The departure rows' atomicity is judged by the integrated leg alone

For each hook-only mutant the vote-machine leg of the row oracle still holds:
only the integrated transition can see that the closure is missing, late, out
of order or mislabelled, and it rejects. -/

theorem l2_root_leg_alone_no_closure :
    checkL2Vote mutHookNoClosure = true ∧ checkL2Root mutHookNoClosure = false := by
  decide
theorem l2_root_leg_alone_later_step :
    checkL2Vote mutDeferredClosure = true ∧ checkL2Root mutDeferredClosure = false := by
  decide
theorem l6a_root_leg_alone_suppress_departed :
    checkL6aVote mutHookNoClosure = true ∧ checkL6aRoot mutHookNoClosure = false := by
  decide
theorem l6a_root_leg_alone_suppress_franchise :
    checkL6aVote mutNoSweepOnDeparture = true
      ∧ checkL6aRoot mutNoSweepOnDeparture = false := by
  decide
theorem l6a_root_leg_alone_sweep_first :
    checkL6aVote mutSweepFirst = true ∧ checkL6aRoot mutSweepFirst = false := by
  decide
theorem l6a_root_leg_alone_collapsed :
    checkL6aVote mutCollapsedCauses = true ∧ checkL6aRoot mutCollapsedCauses = false := by
  decide
theorem l6b_also_unrelated_caught : checkL6b mutRenounceAlsoUnrelated = false := by decide
theorem r1_any_renouncer_caught : checkR1 mutAnyRenouncer = false := by decide
theorem r2_any_caster_caught : checkR2 mutAnyCaster = false := by decide
theorem order_identity_first_caught : checkOrder mutIdentityFirst = false := by decide
theorem v3_no_sweep_caught : checkV3 mutNoSweepOnDeparture = false := by decide

end Reactivegas.Lifecycle

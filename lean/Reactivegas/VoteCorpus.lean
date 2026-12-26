import Lean
import Reactivegas.CorpusCodec

/-!
# Integrated vote corpus (`reactivegas#75`)

The third frozen corpus: signed actions driven through the production step as a
writer takes it, `Reactivegas.written`, so one replayable file carries the founding of a group,
the vote machine, the membership actions that move its franchise, and the
economic payload that closures authorize.

Everything is call, not restatement: steps are produced by the production step,
the history starts from the empty chain, and the journey of `VOTE_TRACES_V1` is
lifted onto it with the same question names where they carry over.

## Refusal identity

A vote event the money rules refuse is refused by the server and not recorded,
and every such refusal is `StepError.rejected` (`voteApply`). Each step
therefore records `voteError`: the `VoteError` that
`KelGroups.Vote.applyVoteEventChecked` returns on the arguments `voteApply`
receives for that step: the view the signer acts in, the votes after what had
passed by then, the signer, the vote event and the threshold of the group's
settings. A refusal that never reaches the vote machine (a signer who is not a
member, an `openBound` that cannot be bound) records `none`.

## Coverage over discovered extents

Constructor lists of `VoteEvent`, `VoteError`, `ClosureCause` and `Verdict` are
read from the inductive declarations in the Lean environment by `ctorNames%`
when this module elaborates, never written by hand; adding a constructor to any
of them makes `voteCorpusCoversDiscovered` fail until the corpus exhibits it.

This module imports no replay-context code and no exporter.
-/

namespace Reactivegas

deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Vote.VoteError

/-! ## Steps -/

/-- One stored step: the signed payload, whether it was accepted, the complete
aggregate after it, the membership changes, and the `VoteError` the vote machine
returned when it refused a vote event. -/
structure VoteTraceStep where
  signer : KelGroups.Key
  event : KelGroups.Sovereign.Payload
  accepted : Bool
  state : KelGroups.GroupState State
  changes : List KelGroups.BaseChange
  voteError : Option KelGroups.Vote.VoteError
deriving Repr, DecidableEq, BEq, Lean.ToJson, Lean.FromJson

def voteKeys : List KelGroups.Key :=
  ["anna", "bruno", "elena", "dora", "carlo", "zed"]

def voteIntegration : KelGroups.Integration State AppEvent StepError :=
  Fixtures.integrationOf (Fixtures.names voteKeys)

/-- The view of the group as of its last recorded action. -/
def voteView (gs : KelGroups.GroupState State) : KelGroups.GroupView :=
  KelGroups.groupView voteIntegration gs

/-- The threshold of the group's settings. -/
def voteThreshold (gs : KelGroups.GroupState State) : KelGroups.Vote.Threshold :=
  (KelGroups.groupOf voteIntegration gs.chain).config.threshold.count

/-- The application event a payload carries, if it carries one. -/
def appOf : KelGroups.Sovereign.Payload → Option AppEvent
  | .app data => decodeEvent data
  | _ => none

/-- The vote event `voteApply` hands to the vote machine for an app event, if
the app event is vote-routed. `openBound` reaches the machine as an
`openQuestion` only when its target can be bound; the bindings it adds never
touch the votes. -/
def voteEventOfApp (s : State) : AppEvent → Option KelGroups.Vote.VoteEvent
  | .openQuestion qid kind => some (.openQuestion qid kind)
  | .cast qid ballot => some (.cast qid ballot)
  | .renounce qid => some (.renounce qid)
  | .openBound qid kind target =>
      if bindable s qid target then some (.openQuestion qid kind) else none
  | _ => none

/-- The vote machine's refusal for this step, on the exact arguments
`voteApply` would receive: only an application event of a current member reaches
it. -/
def voteErrorOf (gs : KelGroups.GroupState State) (signer : KelGroups.Key)
    (event : KelGroups.Sovereign.Payload) : Option KelGroups.Vote.VoteError :=
  match appOf event with
  | some event =>
      let action := corpusAction voteKeys gs signer (Fixtures.app event)
      let brought := KelGroups.stepped voteIntegration gs.chain action
      let view := KelGroups.keyedView voteIntegration.name brought.view
      let s := KelGroups.told voteIntegration brought.passed gs.appFold
      if KelGroups.GroupView.isMember signer view then
        match voteEventOfApp s event with
        | some voteEvent =>
            match KelGroups.Vote.applyVoteEventChecked brought.threshold.count view
                s.votes signer voteEvent with
            | .error err => some err
            | .ok _ => none
        | none => none
      else none
  | none => none

def snapshotVoteStep (gs : KelGroups.GroupState State) (signer : KelGroups.Key)
    (event : KelGroups.Sovereign.Payload) : VoteTraceStep :=
  let out := corpusStep voteKeys gs signer event
  { signer, event, accepted := out.2.1, state := out.1, changes := out.2.2
    voteError := if out.2.1 then none else voteErrorOf gs signer event }

def emitVoteSteps (gs : KelGroups.GroupState State) :
    List (KelGroups.Key × KelGroups.Sovereign.Payload) → List VoteTraceStep
  | [] => []
  | signed :: rest =>
      let step := snapshotVoteStep gs signed.1 signed.2
      step :: emitVoteSteps step.state rest

/-! ## The corpus

`anna` founds the group, whose questions are decided by half the admins rounded
up, and makes `bruno` and `elena` responsabili, so the threshold is two;
`dora` is a member without that role. A grant and a removal are proposed and
approved. The admin concerned by the second removal approves it first:
kelgroups records that approval and does not count it, so the removal waits for
the next admin.
`anna` takes in cash for `dora` and `bruno`. A fourth responsabile (`carlo`)
is added and granted part-way, so the franchise the threshold is applied to
grows from three to four. Every step is a signed action of the production
step:

* the `VOTE_TRACES_V1` journey: empty-tally opening, refusals by
  `notResponsabile` / `questionNotFound` / `notDesignee` / `notProposer`, a
  below-threshold assent, a mixed tally, a position switch closing positive, an
  idempotent re-cast, a dissent closing negative, a permission question decided
  by its designee, and the proposer's renounce closing negative;
* a signer who is not a member, and an `openBound` that cannot be bound, as
  refusals that never reach the vote machine;
* bound questions: the closure of a question opened with `openBound` mints an
  authorization that `grantPermission` spends (positive) or `denyPermission`
  spends with a refund (negative);
* membership actions: the removal of a proposer closes their open question
  negative (`proposerDeparted`), and the removal of a voter shrinks the
  franchise so a question closes by `franchiseChange` while a collection with
  an accepted pledge is open.
-/

def voteCorpusInitial : KelGroups.GroupState State := Fixtures.empty

def voteCorpusEventsUnder (rule : KelGroups.Sovereign.ThresholdRule) :
    List (KelGroups.Key × KelGroups.Sovereign.Payload) :=
  let app := Fixtures.app
  [ ("anna", .genesis { Fixtures.config with threshold := rule } Fixtures.server)
  , ("anna", .add 2), ("anna", .propose (.grant 2))
  , ("anna", Fixtures.approveNewest)
  , ("anna", .add 3), ("anna", .propose (.grant 3))
  , ("bruno", Fixtures.approveNewest)
  , ("anna", .add 4)
  , ("anna", app (.deposit "dora" 100))
  , ("anna", app (.deposit "bruno" 60))
  , ("anna", app (.openQuestion "q:olio" .collective))
  , ("dora", app (.cast "q:olio" .assent))
  , ("anna", app (.cast "q:nessuna" .assent))
  , ("anna", app (.cast "q:olio" .assent))
  , ("bruno", app (.cast "q:olio" .dissent))
  , ("bruno", app (.cast "q:olio" .assent))
  , ("anna", app (.openQuestion "q:sconto" .collective))
  , ("elena", app (.cast "q:sconto" .dissent))
  , ("elena", app (.cast "q:sconto" .dissent))
  , ("bruno", app (.cast "q:sconto" .dissent))
  , ("anna", app (.openQuestion "q:incarico" (.permission "bruno")))
  , ("elena", app (.cast "q:incarico" .assent))
  , ("bruno", app (.cast "q:incarico" .assent))
  , ("anna", app (.openQuestion "q:aperta" .collective))
  , ("bruno", app (.openQuestion "q:altra" .collective))
  , ("bruno", app (.cast "q:altra" .assent))
  , ("dora", app (.renounce "q:aperta"))
  , ("elena", app (.renounce "q:nessuna"))
  , ("elena", app (.renounce "q:aperta"))
  , ("anna", app (.renounce "q:aperta"))
  , ("zed", app (.cast "q:altra" .assent))
  , ("anna", app (.openPurchase 1))
  , ("dora", app (.pledge "dora" 1 30))
  , ("anna", app (.acceptPledge "dora" 1))
  , ("anna", app (.openBound "q:fantasma" .collective (.permission 9)))
  , ("anna", app (.openBound "q:acquisto" .collective (.permission 1)))
  , ("bruno", app (.cast "q:acquisto" .assent))
  , ("elena", app (.cast "q:acquisto" .assent))
  , ("anna", app (.grantPermission 1))
  , ("anna", app (.closePurchase 1))
  , ("anna", app (.openPurchase 2))
  , ("dora", app (.pledge "dora" 2 20))
  , ("anna", app (.acceptPledge "dora" 2))
  , ("bruno", app (.openBound "q:rifiuto" .collective (.permission 2)))
  , ("elena", app (.cast "q:rifiuto" .dissent))
  , ("anna", app (.cast "q:rifiuto" .dissent))
  , ("anna", app (.denyPermission 2))
  , ("anna", app (.openPurchase 3))
  , ("dora", app (.pledge "dora" 3 10))
  , ("anna", app (.acceptPledge "dora" 3))
  , ("anna", .add 5)
  , ("anna", .propose (.grant 5))
  , ("bruno", Fixtures.approveNewest)
  , ("elena", Fixtures.approveNewest)
  , ("elena", app (.openBound "q:franchise" .collective (.permission 3)))
  , ("carlo", app (.cast "q:franchise" .assent))
  , ("anna", .propose (.remove 2))
  , ("elena", Fixtures.approveNewest)
  , ("carlo", Fixtures.approveNewest)
  , ("anna", .propose (.remove 5))
  , ("carlo", Fixtures.approveNewest)
  , ("elena", Fixtures.approveNewest)
  , ("anna", app (.openQuestion "q:resto" .collective))
  , ("anna", app (.grantPermission 3))
  ]

/-- The rule the corpus's group is founded with: half the voters rounded up. -/
def voteRule : KelGroups.Sovereign.ThresholdRule := .atLeast 1 2

/-- The rule of the second corpus: more than half the voters. -/
def strictVoteRule : KelGroups.Sovereign.ThresholdRule := .moreThan 1 2

def voteCorpusEvents : List (KelGroups.Key × KelGroups.Sovereign.Payload) :=
  voteCorpusEventsUnder voteRule

/-- The corpus. -/
def emitVoteCorpus : List VoteTraceStep :=
  emitVoteSteps voteCorpusInitial voteCorpusEvents

/-- The same signed payloads in a group founded with the other rule. -/
def emitStrictVoteCorpus : List VoteTraceStep :=
  emitVoteSteps voteCorpusInitial (voteCorpusEventsUnder strictVoteRule)

/-- What the votes came to at a step: whether it was accepted, the closures so
far and the questions still open. -/
def voteResults (st : VoteTraceStep) :
    Bool × List (KelGroups.Vote.QuestionId × KelGroups.Vote.Verdict
      × KelGroups.Vote.ClosureCause) × List KelGroups.Vote.QuestionId :=
  (st.accepted,
    st.state.appFold.votes.closed.map (fun r => (r.questionId, r.verdict, r.cause)),
    st.state.appFold.votes.openQuestions.map (·.1))

def signedPayloads (steps : List VoteTraceStep) :
    List (KelGroups.Key × KelGroups.Sovereign.Payload) :=
  steps.map (fun st => (st.signer, st.event))

/-- The first step at which two corpora give different results, when their
founding actions differ and every later signed payload is the same; `none`
otherwise, and when no vote tells the two foundings apart. -/
def ruleWitness (one other : List VoteTraceStep) : Option Nat :=
  if (signedPayloads one).drop 1 != (signedPayloads other).drop 1
      || (signedPayloads one).take 1 == (signedPayloads other).take 1 then
    none
  else (one.zip other).findIdx? (fun (a, b) => voteResults a != voteResults b)

/-- Replay stored steps from `gs`: the index of the first step that
disagrees with the production step or with the vote machine's refusal, or `none`
when all agree. -/
def firstVoteMismatch :
    Nat → KelGroups.GroupState State → List VoteTraceStep → Option Nat
  | _, _, [] => none
  | i, gs, st :: rest =>
      if corpusJudge voteKeys gs
            (corpusHistoryStep voteKeys gs st.signer st.event st.accepted st.state
              st.changes)
          && st.voteError ==
            (if st.accepted then none else voteErrorOf gs st.signer st.event)
      then firstVoteMismatch (i + 1) st.state rest
      else some i

/-! ## Observables

Each is evaluated over stored steps and the stored initial state, never over the
generator, so the file's own bytes are what the check sees. -/

/-- Each step with the state it was applied to. -/
def withPre (initial : KelGroups.GroupState State) :
    List VoteTraceStep → List (KelGroups.GroupState State × VoteTraceStep)
  | [] => []
  | st :: rest => (initial, st) :: withPre st.state rest

def closedOf (gs : KelGroups.GroupState State) : List KelGroups.Vote.ClosureRecord :=
  gs.appFold.votes.closed

/-- Closure records a step appended (`closed` is append-only). -/
def newClosures (pre post : KelGroups.GroupState State) :
    List KelGroups.Vote.ClosureRecord :=
  (closedOf post).drop (closedOf pre).length

def isVoteRouted : AppEvent → Bool
  | .openQuestion _ _ | .cast _ _ | .renounce _ | .openBound _ _ _ => true
  | _ => false

/-- V1: a signed vote event the root accepted through its `.app` route. -/
def voteRouteObservable (steps : List VoteTraceStep) : Bool :=
  steps.any (fun st =>
    st.accepted && match appOf st.event with
      | some e => isVoteRouted e
      | none => false)

/-- A payload is economically active when a balance is nonzero or an open
collection holds an accepted pledge. -/
def economicallyActive (s : State) : Bool :=
  s.conti.any (fun kv => kv.2 != 0) || s.casse.any (fun kv => kv.2 != 0)
    || s.collections.any (fun c => !c.accepted.isEmpty)

def spendsAuth : AppEvent → Bool
  | .grantPermission _ | .denyPermission _ | .backdonate _ => true
  | _ => false

/-- Question ids whose authorization a step minted. -/
def mintedIds (pre post : KelGroups.GroupState State) : List KelGroups.Vote.QuestionId :=
  (post.appFold.live.filter (fun a =>
      !(pre.appFold.live.any (fun b => b.questionId == a.questionId)))).map (·.questionId)

/-- Question ids whose authorization a step consumed. -/
def spentIds (pre post : KelGroups.GroupState State) : List KelGroups.Vote.QuestionId :=
  (pre.appFold.live.filter (fun a =>
      !(post.appFold.live.any (fun b => b.questionId == a.questionId)))).map (·.questionId)

/-- A closure that minted an authorization, and a later accepted app-decided
event that spent exactly that authorization. -/
def mintedAndSpent (pairs : List (KelGroups.GroupState State × VoteTraceStep)) : Nat :=
  (pairs.zipIdx.filter (fun ((pre, st), i) =>
      st.accepted
        && (mintedIds pre st.state).any (fun q =>
          (newClosures pre st.state).any (fun r => r.questionId == q)
            && (pairs.drop (i + 1)).any (fun (pre', st') =>
              st'.accepted
                && (match appOf st'.event with | some e => spendsAuth e | none => false)
                && (spentIds pre' st'.state).contains q)))).length

/-- A negative closure followed by an accepted `denyPermission` that dissolved
its collection and refunded the pledges. -/
def refundOnNegative (pairs : List (KelGroups.GroupState State × VoteTraceStep)) : Nat :=
  (pairs.filter (fun (pre, st) =>
      st.accepted
        && (match appOf st.event with
            | some (.denyPermission c) =>
                pre.appFold.collections.any (fun col =>
                  col.id == c && !(col.accepted ++ col.pending).isEmpty)
                  && !(st.state.appFold.collections.any (fun col => col.id == c))
                  && decide (sumBal pre.appFold.conti < sumBal st.state.appFold.conti)
                  && (spentIds pre st.state).any (fun q =>
                    (closedOf st.state).any (fun r =>
                      r.questionId == q && r.verdict == .negative))
            | _ => false))).length

/-- V2: a closure record and an economic effect of that closure in one file:
an authorization minted by a closure and spent later, and a refund on a negative
closure. -/
def closureWithEconomics (steps : List VoteTraceStep)
    (initial : KelGroups.GroupState State) : Bool :=
  let pairs := withPre initial steps
  decide (0 < mintedAndSpent pairs) && decide (0 < refundOnNegative pairs)

/-- V3: a `franchiseChange` closure at a step whose pre-state payload was
economically active. -/
def franchiseClosureWhileActive (steps : List VoteTraceStep)
    (initial : KelGroups.GroupState State) : Bool :=
  (withPre initial steps).any (fun (pre, st) =>
    st.accepted
      && (newClosures pre st.state).any (fun r => r.cause == .franchiseChange)
      && economicallyActive pre.appFold)

/-- Lifecycle rows (V-5): the proposer's renounce closes negative `renounced`,
and a proposer's departure closes their question negative `proposerDeparted`,
with both records in the final stored state. -/
def lifecycleRows (steps : List VoteTraceStep) (initial : KelGroups.GroupState State) :
    Bool :=
  let pairs := withPre initial steps
  let final := (steps.getLast?.map (·.state)).getD initial
  pairs.any (fun (pre, st) =>
      st.accepted
        && (match appOf st.event with
            | some (.renounce q) =>
                (newClosures pre st.state).any (fun r =>
                  r.questionId == q && r.verdict == .negative && r.cause == .renounced
                    && r.question.proposer == st.signer
                    && (closedOf final).contains r)
            | _ => false))
    && pairs.any (fun (pre, st) =>
      st.accepted
        && st.changes.any (fun change => match change with
            | .memberRemoved k =>
                (newClosures pre st.state).any (fun r =>
                  r.verdict == .negative && r.cause == .proposerDeparted
                    && r.question.proposer == k && (closedOf final).contains r)
            | _ => false))

/-- Items of the lifted `VOTE_TRACES_V1` journey, each with the evidence that it
appears as steps through the production root. -/
def journeyItems (steps : List VoteTraceStep) (initial : KelGroups.GroupState State) :
    List (String × Bool) :=
  let pairs := withPre initial steps
  let votesOf := fun (gs : KelGroups.GroupState State) => gs.appFold.votes
  let refusedWith := fun (e : KelGroups.Vote.VoteError) (isEvent : AppEvent → Bool) =>
    steps.any (fun st =>
      !st.accepted && st.voteError == some e
        && (match appOf st.event with | some a => isEvent a | none => false))
  let isCast := fun (a : AppEvent) => match a with | .cast _ _ => true | _ => false
  let isRenounce := fun (a : AppEvent) => match a with | .renounce _ => true | _ => false
  [ ("collective question opened with empty tallies",
      pairs.any (fun (_, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.openQuestion q .collective) =>
                  (KelGroups.Vote.lookupQuestion q (votesOf st.state)).any
                    (fun qu => qu.assents.isEmpty && qu.dissents.isEmpty)
              | _ => false)))
  , ("cast by a non-responsabile refused notResponsabile",
      refusedWith .notResponsabile isCast)
  , ("cast on an unknown question refused questionNotFound",
      refusedWith .questionNotFound isCast)
  , ("assent below threshold leaves the question open",
      pairs.any (fun (pre, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.cast q .assent) =>
                  (KelGroups.Vote.lookupQuestion q (votesOf pre)).isSome
                    && (KelGroups.Vote.lookupQuestion q (votesOf st.state)).any
                      (fun qu => qu.assents.contains st.signer)
              | _ => false)))
  , ("one assent and one dissent, still open",
      pairs.any (fun (_, st) =>
        (votesOf st.state).openQuestions.any (fun kv =>
          kv.2.assents.length == 1 && kv.2.dissents.length == 1
            && kv.2.kind == .collective)))
  , ("ballot switch dissent to assent reaches threshold: positive",
      pairs.any (fun (pre, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.cast q .assent) =>
                  (KelGroups.Vote.lookupQuestion q (votesOf pre)).any
                    (fun qu => qu.dissents.contains st.signer)
                    && (newClosures pre st.state).any (fun r =>
                      r.questionId == q && r.verdict == .positive && r.cause == .tally)
              | _ => false)))
  , ("dissent reaches threshold: negative",
      pairs.any (fun (pre, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.cast q .dissent) =>
                  (newClosures pre st.state).any (fun r =>
                    r.questionId == q && r.verdict == .negative && r.cause == .tally
                      && r.question.kind == .collective)
              | _ => false)))
  , ("idempotent re-cast leaves the votes unchanged",
      pairs.any (fun (pre, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.cast q b) =>
                  (KelGroups.Vote.lookupQuestion q (votesOf pre)).any (fun qu =>
                    (match b with
                     | .assent => qu.assents.contains st.signer
                     | .dissent => qu.dissents.contains st.signer))
                    && votesOf pre == votesOf st.state
              | _ => false)))
  , ("permission question: non-designee refused notDesignee",
      refusedWith .notDesignee isCast)
  , ("permission question: designee decides, positive",
      pairs.any (fun (pre, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.cast q .assent) =>
                  (newClosures pre st.state).any (fun r =>
                    r.questionId == q && r.verdict == .positive
                      && r.question.kind == .permission st.signer)
              | _ => false)))
  , ("a question stays open to the end",
      !((votesOf ((steps.getLast?.map (·.state)).getD initial)).openQuestions.isEmpty))
  , ("renounce by a non-responsabile refused notResponsabile",
      refusedWith .notResponsabile isRenounce)
  , ("renounce of an unknown question refused questionNotFound",
      refusedWith .questionNotFound isRenounce)
  , ("renounce by a responsabile who is not the proposer refused notProposer",
      refusedWith .notProposer isRenounce)
  , ("the proposer's renounce closes negative while another question stays open",
      pairs.any (fun (pre, st) =>
        st.accepted
          && (match appOf st.event with
              | some (.renounce q) =>
                  (newClosures pre st.state).any (fun r =>
                    r.questionId == q && r.verdict == .negative && r.cause == .renounced)
                    && !((votesOf st.state).openQuestions.isEmpty)
              | _ => false))) ]

/-- Every journey item present. -/
def journeyLifted (steps : List VoteTraceStep) (initial : KelGroups.GroupState State) :
    Bool :=
  (journeyItems steps initial).all (·.2)

/-- Cross-check that does not use `voteErrorOf`: a refused `openQuestion`, `cast`
or `renounce` of a current member always reaches the vote machine, so it carries
a `voteError`; an accepted step carries none. -/
def refusalIdentityCrossCheck (steps : List VoteTraceStep)
    (initial : KelGroups.GroupState State) : Bool :=
  (withPre initial steps).all (fun (pre, st) =>
    (st.accepted == st.voteError.isNone
      || !(KelGroups.GroupView.isMember st.signer (voteView pre))
      || !(match appOf st.event with
          | some (.openQuestion _ _) | some (.cast _ _) | some (.renounce _) => true
          | _ => false))
      && (!st.accepted || st.voteError.isNone))

/-- Every step's `voteError`, recomputed from the stored predecessor state, and the invariants of the field: accepted steps carry none; a refused
vote-routed step of a member that reaches the machine carries its refusal. -/
def voteErrorIdentityObserved
    (steps : List VoteTraceStep) (initial : KelGroups.GroupState State) : Bool :=
  (withPre initial steps).all (fun (pre, st) =>
    (st.voteError == voteErrorOf pre st.signer st.event)
      && (!st.accepted || st.voteError.isNone)
      && (st.voteError.isNone || (!st.accepted
            && (match appOf st.event with
                | some e => isVoteRouted e
                | none => false))))
  && refusalIdentityCrossCheck steps initial

/-! ## Coverage over discovered extents -/

open Lean Elab Term in
/-- The constructor names of an inductive type, read from the environment when
the term elaborates. -/
elab "ctorNames% " id:ident : term => do
  let n ← realizeGlobalConstNoOverloadWithInfo id
  match (← getEnv).find? n with
  | some (.inductInfo ii) => return toExpr (ii.ctors.map (fun c => c.getString!))
  | _ => throwError "{n} is not an inductive type"

/-- The extents the corpus must cover, discovered from the declarations. -/
def discoveredExtents : List (String × List String) :=
  [ ("VoteEvent", ctorNames% KelGroups.Vote.VoteEvent)
  , ("VoteError", ctorNames% KelGroups.Vote.VoteError)
  , ("ClosureCause", ctorNames% KelGroups.Vote.ClosureCause)
  , ("Verdict", ctorNames% KelGroups.Vote.Verdict)
  , ("AppEvent.openBound",
      (ctorNames% AppEvent).filter (· == "openBound")) ]

/-- The constructor name a derived `ToJson` writes: a bare string for a
constructor without fields, the single key otherwise. -/
def ctorNameOfJson : Lean.Json → Option String
  | .str s => some s
  | .obj kvs => (kvs.toList.head?).map (·.1)
  | _ => none

def jsonCtorName {α : Type} [Lean.ToJson α] (a : α) : List String :=
  (ctorNameOfJson (Lean.toJson a)).toList

/-- The constructors of each extent the steps exhibit. `Verdict.open` appears as
the verdict of a question still open in a stored state, evaluated under that
state's own threshold and view. -/
def seenNames (steps : List VoteTraceStep) (ty : String) : List String :=
  match ty with
  | "VoteEvent" | "AppEvent.openBound" =>
      steps.flatMap (fun st => match appOf st.event with
        | some e => jsonCtorName e
        | none => [])
  | "VoteError" => steps.flatMap (fun st => (st.voteError.map jsonCtorName).getD [])
  | "ClosureCause" =>
      steps.flatMap (fun st => (closedOf st.state).flatMap (fun r => jsonCtorName r.cause))
  | "Verdict" =>
      steps.flatMap (fun st =>
        (closedOf st.state).flatMap (fun r => jsonCtorName r.verdict)
          ++ st.state.appFold.votes.openQuestions.flatMap (fun kv =>
            jsonCtorName (KelGroups.Vote.verdictOf (voteThreshold st.state)
              (voteView st.state) kv.2)))
  | _ => []

/-- Coverage of the given extents by the steps: the error names every missing
constructor. -/
def coverageAgainst (extents : List (String × List String))
    (steps : List VoteTraceStep) : Except String Unit :=
  let missing := extents.filterMap (fun (ty, names) =>
    let seen := seenNames steps ty
    let absent := names.filter (fun n => !seen.contains n)
    if absent.isEmpty then none else some s!"{ty}: {absent}")
  if extents.isEmpty || extents.any (fun e => e.2.isEmpty) then
    .error "coverage: an extent is empty"
  else if missing.isEmpty then .ok ()
  else .error s!"coverage: constructors missing from the corpus: {missing}"

/-- Coverage over the extents discovered from the environment. -/
def voteCorpusCoversDiscovered (steps : List VoteTraceStep) : Except String Unit :=
  coverageAgainst discoveredExtents steps

/-! ## Executed at build time

The corpus meets every observable, and the discovery really reads inductive
declarations (a fixture type), so a coverage check that ignored its extent
argument or a discovery that returned nothing fails the build. -/

private inductive CtorFixture where
  | one
  | two (n : Nat)
  | three

private def isOkE {ε α : Type} : Except ε α → Bool
  | .ok _ => true
  | .error _ => false

#guard (ctorNames% CtorFixture) == ["one", "two", "three"]
#guard (ctorNames% AppEvent).contains "openBound"
#guard voteRouteObservable emitVoteCorpus
#guard (ruleWitness emitVoteCorpus emitStrictVoteCorpus).isSome
#guard (ruleWitness emitVoteCorpus emitVoteCorpus).isNone
#guard closureWithEconomics emitVoteCorpus voteCorpusInitial
#guard franchiseClosureWhileActive emitVoteCorpus voteCorpusInitial
#guard journeyLifted emitVoteCorpus voteCorpusInitial
#guard lifecycleRows emitVoteCorpus voteCorpusInitial
#guard voteErrorIdentityObserved
  emitVoteCorpus voteCorpusInitial
#guard isOkE (voteCorpusCoversDiscovered emitVoteCorpus)
#guard !(isOkE (coverageAgainst (discoveredExtents ++ [("ClosureCause", ["unseen"])])
  emitVoteCorpus))

/-! Each observable fails on a corpus that lacks what it names: a prefix that
stops before the evidence, or a stored refusal identity erased. -/

private def liveCorpus : List VoteTraceStep := emitVoteCorpus

/- Each prefix stops one step before the evidence it lacks. -/

#guard !voteRouteObservable []
#guard !closureWithEconomics (liveCorpus.take 46) voteCorpusInitial
#guard !closureWithEconomics (liveCorpus.take 38) voteCorpusInitial
#guard !franchiseClosureWhileActive (liveCorpus.take 61) voteCorpusInitial
#guard !lifecycleRows (liveCorpus.take 29) voteCorpusInitial
#guard !lifecycleRows (liveCorpus.take 58) voteCorpusInitial
#guard !journeyLifted (liveCorpus.take 29) voteCorpusInitial
#guard !voteErrorIdentityObserved
  (liveCorpus.map (fun st => { st with voteError := none })) voteCorpusInitial
#guard refusalIdentityCrossCheck liveCorpus voteCorpusInitial
#guard !refusalIdentityCrossCheck (liveCorpus.map (fun st => { st with voteError := none })) voteCorpusInitial
#guard !voteErrorIdentityObserved
  (liveCorpus.map (fun st =>
    if st.accepted then { st with voteError := some .notResponsabile } else st))
  voteCorpusInitial


/-- The decoded file: stored initial state and stored steps. -/
def decodeVoteFile (bytes : String) :
    Except String (KelGroups.GroupState State × List VoteTraceStep) := do
  let j ← Lean.Json.parse bytes
  let initial ← j.getObjValAs? (KelGroups.GroupState State) "initial"
  let steps ← j.getObjValAs? (List VoteTraceStep) "steps"
  return (initial, steps)

end Reactivegas

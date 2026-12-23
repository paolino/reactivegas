import Reactivegas.CorpusCodec

/-!
# The integrated corpus

One history from the empty chain: a group is founded, holds money and an open
question, and then goes through an admission, a refusal by kelgroups, a refused
application event, a member's removal, a demotion and a responsabile's
removal. Every step is `Reactivegas.apply`.
-/

namespace Reactivegas

open KelGroups.Sovereign (Ident Payload)

structure IntegratedTraceStep where
  signer : KelGroups.Key
  event : Payload
  accepted : Bool
  state : KelGroups.GroupState State
  change : Option KelGroups.BaseChange
deriving Repr, DecidableEq, BEq, Lean.ToJson, Lean.FromJson

def integratedKeys : List KelGroups.Key :=
  ["alice", "bob", "dora", "eve", "carol", "zed"]

def corpusInitial : KelGroups.GroupState State := Fixtures.empty

def snapshotStep (gs : KelGroups.GroupState State) (signer : KelGroups.Key)
    (event : Payload) : IntegratedTraceStep :=
  let out := corpusStep integratedKeys KelGroups.Vote.legacyThreshold gs signer event
  { signer, event, accepted := out.2.1, state := out.1, change := out.2.2 }

def emitIntegratedSteps (gs : KelGroups.GroupState State) :
    List (KelGroups.Key × Payload) → List IntegratedTraceStep
  | [] => []
  | signed :: rest =>
      let step := snapshotStep gs signed.1 signed.2
      step :: emitIntegratedSteps step.state rest

/-- The founding, the money and the open question the later steps act on. -/
def corpusSetup : List (KelGroups.Key × Payload) :=
  [ ("alice", .genesis)
  , ("alice", .add 3), ("alice", .grant 3)
  , ("alice", .add 4), ("alice", .grant 4)
  , ("alice", .add 2)
  , ("dora", Fixtures.app (.deposit "bob" 40))
  , ("dora", Fixtures.app (.openPurchase 1))
  , ("bob", Fixtures.app (.pledge "bob" 1 20))
  , ("dora", Fixtures.app (.acceptPledge "bob" 1))
  , ("alice", Fixtures.app (.openQuestion "q" .collective))
  , ("alice", Fixtures.app (.cast "q" .assent)) ]

def corpusChanges : List (KelGroups.Key × Payload) :=
  [ ("alice", .add 5)
  , ("bob", .add 6)
  , ("bob", Fixtures.app (.openQuestion "q-bob" .collective))
  , ("alice", .remove 2)
  , ("alice", .revoke 4)
  , ("alice", .remove 3) ]

def corpusEvents : List (KelGroups.Key × Payload) := corpusSetup ++ corpusChanges

def emitIntegratedCorpus : List IntegratedTraceStep :=
  emitIntegratedSteps corpusInitial corpusEvents

/-- Each stored step judged against the production step from the stored state
before it. -/
def replayFrom (gs : KelGroups.GroupState State) : List IntegratedTraceStep → Bool
  | [] => true
  | st :: rest =>
      corpusJudge integratedKeys KelGroups.Vote.legacyThreshold gs
          (corpusHistoryStep integratedKeys st.signer st.event st.accepted st.state
            st.change)
        && replayFrom st.state rest

/-- Decode with `Lean.fromJson?`, then replay the decoded signed events through
the production step. -/
def replayIntegratedCorpus (json : Lean.Json) : Bool :=
  match Lean.fromJson? json with
  | .ok (decoded : List IntegratedTraceStep) => replayFrom corpusInitial decoded
  | .error _ => false

/-- Serialized mutant: omit the complete stored state object. -/
def omittedStateCorpusJson : Lean.Json :=
  Lean.Json.arr
    (emitIntegratedCorpus.map (fun st =>
      Lean.Json.mkObj
        [ ("signer", Lean.Json.str st.signer)
        , ("event", Lean.toJson st.event)
        , ("accepted", Lean.Json.bool st.accepted)
        , ("change", Lean.toJson st.change) ])).toArray

def rosterKeys (gs : KelGroups.GroupState State) : List KelGroups.Key :=
  (KelGroups.groupView
    (integration (Fixtures.names integratedKeys) KelGroups.Vote.legacyThreshold probeAuth)
    gs).members

/-- The changes show what they are there for, each with the flag it must carry:
the setup, the admission, the removal, the demotion and the retirement are
accepted; the outsider's action and the refused event are not. -/
def integratedCorpusCoversRequired (steps : List IntegratedTraceStep) : Bool :=
  match steps.drop (corpusSetup.length - 1) with
  | [before, admitted, outsider, refused, removed, demoted, retired] =>
      (steps.take corpusSetup.length).all (·.accepted)
        && before.accepted
        && removed.accepted && demoted.accepted && retired.accepted
        && admitted.accepted && admitted.change == some (.memberAdded "carol")
        && (rosterKeys admitted.state).contains "carol"
        && !outsider.accepted && outsider.state == admitted.state
        && !refused.accepted && refused.state.appFold == outsider.state.appFold
        && refused.state.chain.length == outsider.state.chain.length + 1
        && removed.change == some (.memberRemoved "bob")
        && !(rosterKeys removed.state).contains "bob"
        && bal before.state.appFold.conti "bob" == 20
        && bal removed.state.appFold.conti "bob" == 0
        && comuneBal removed.state.appFold == 20
        && demoted.change == some (.adminRevoked "eve")
        && demoted.state.appFold.votes.closed.any (fun r => r.questionId == "q")
        && retired.change == some (.memberRemoved "dora")
        && !(rosterKeys retired.state).contains "dora"
        && retired.state.appFold.collections.isEmpty
        && bal retired.state.appFold.casse "dora" == 0
        && comuneBal retired.state.appFold == -20
  | _ => false

def corpusAllError (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st => { st with accepted := false })

def corpusReordered (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  match steps with
  | a :: b :: rest => b :: a :: rest
  | _ => steps

def corpusAlteredState (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  match steps with
  | st :: rest =>
      { st with state := { chain := [], appFold := { st.state.appFold with conti := [] } } }
        :: rest
  | _ => steps

def corpusSameLength (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st => { st with accepted := !st.accepted })

/-- One step's flag turned round. -/
def corpusFlipOne (i : Nat) (steps : List IntegratedTraceStep) :
    List IntegratedTraceStep :=
  steps.mapIdx (fun j st => if j == i then { st with accepted := !st.accepted } else st)

def corpusOmitEvent (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st => { st with event := Fixtures.app (.donate 0) })

def corpusCorruptChange (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st => { st with change := none })

def corpusOmitSigner (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st => { st with signer := "forged" })

def corpusCorruptCleanup (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st =>
    if st.change == some (.memberRemoved "bob") then
      { st with state := { st.state with appFold :=
          { st.state.appFold with conti := [("bob", 999), (comuneId, 0)] } } }
    else st)

/-- The serialized history replays step for step, covers what it claims, and
every planted defect is refused. -/
def checkIntegratedCorpus : Bool :=
  replayIntegratedCorpus (Lean.toJson emitIntegratedCorpus)
    && integratedCorpusCoversRequired emitIntegratedCorpus
    && !replayIntegratedCorpus (Lean.toJson (corpusAllError emitIntegratedCorpus))
    && !replayIntegratedCorpus (Lean.toJson (corpusReordered emitIntegratedCorpus))
    && !replayIntegratedCorpus (Lean.toJson (corpusAlteredState emitIntegratedCorpus))
    && !replayIntegratedCorpus (Lean.toJson (corpusSameLength emitIntegratedCorpus))
    && !replayIntegratedCorpus (Lean.toJson (corpusOmitEvent emitIntegratedCorpus))
    && !replayIntegratedCorpus (Lean.toJson (corpusCorruptChange emitIntegratedCorpus))
    && !replayIntegratedCorpus (Lean.toJson (corpusOmitSigner emitIntegratedCorpus))
    && !replayIntegratedCorpus omittedStateCorpusJson
    && !replayIntegratedCorpus (Lean.toJson (corpusCorruptCleanup emitIntegratedCorpus))
    && !integratedCorpusCoversRequired (corpusCorruptCleanup emitIntegratedCorpus)
    && (List.range corpusEvents.length).all (fun i =>
      !replayIntegratedCorpus (Lean.toJson (corpusFlipOne i emitIntegratedCorpus)))
    && emitIntegratedCorpus.length == corpusEvents.length

end Reactivegas

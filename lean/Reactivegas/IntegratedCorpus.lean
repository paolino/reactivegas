import Reactivegas.CorpusCodec

/-!
# The integrated corpus

One history from the empty chain: a group is founded, holds money and an open
question, and then goes through an admission, a refusal by kelgroups, a refused
application event, a member's removal, a demotion and a responsabile's
removal, each of the last three proposed and approved. Every step is
`Reactivegas.written`; a refused one is not sent.
-/

namespace Reactivegas

open KelGroups.Sovereign (Ident Payload)

structure IntegratedTraceStep where
  signer : KelGroups.Key
  event : Payload
  accepted : Bool
  state : KelGroups.GroupState State
  changes : List KelGroups.BaseChange
deriving Repr, DecidableEq, BEq, Lean.ToJson, Lean.FromJson

def integratedKeys : List KelGroups.Key :=
  ["alice", "bob", "dora", "eve", "carol", "zed"]

def corpusInitial : KelGroups.GroupState State := Fixtures.empty

def snapshotStep (gs : KelGroups.GroupState State) (signer : KelGroups.Key)
    (event : Payload) : IntegratedTraceStep :=
  let out := corpusStep integratedKeys gs signer event
  { signer, event, accepted := out.2.1, state := out.1, changes := out.2.2 }

def emitIntegratedSteps (gs : KelGroups.GroupState State) :
    List (KelGroups.Key × Payload) → List IntegratedTraceStep
  | [] => []
  | signed :: rest =>
      let step := snapshotStep gs signed.1 signed.2
      step :: emitIntegratedSteps step.state rest

/-- The founding, the money and the open question the later steps act on. -/
def corpusSetup : List (KelGroups.Key × Payload) :=
  [ ("alice", .genesis Fixtures.config Fixtures.server)
  , ("alice", .add 3), ("alice", .propose (.grant 3))
  , ("alice", Fixtures.approveNewest)
  , ("alice", .add 4), ("alice", .propose (.grant 4))
  , ("dora", Fixtures.approveNewest)
  , ("alice", .add 2)
  , ("dora", Fixtures.app (.deposit "bob" 40))
  , ("dora", Fixtures.app (.openPurchase 1))
  , ("bob", Fixtures.app (.pledge "bob" 1 20))
  , ("dora", Fixtures.app (.acceptPledge "bob" 1))
  , ("alice", Fixtures.app (.openQuestion "q" .collective))
  , ("alice", Fixtures.app (.cast "q" .assent)) ]

/-- The admin a change is about approves it before the deciding approval: their
approval counts when two hold the role and need not when three do. -/
def corpusChanges : List (KelGroups.Key × Payload) :=
  [ ("alice", .add 5)
  , ("bob", .add 6)
  , ("bob", Fixtures.app (.openQuestion "q-bob" .collective))
  , ("alice", .propose (.remove 2))
  , ("dora", Fixtures.approveNewest)
  , ("eve", Fixtures.approveNewest)
  , ("alice", .propose (.revoke 4))
  , ("eve", Fixtures.approveNewest)
  , ("dora", Fixtures.approveNewest)
  , ("alice", .propose (.remove 3))
  , ("dora", Fixtures.approveNewest) ]

def corpusEvents : List (KelGroups.Key × Payload) := corpusSetup ++ corpusChanges

def emitIntegratedCorpus : List IntegratedTraceStep :=
  emitIntegratedSteps corpusInitial corpusEvents

/-- Each stored step judged against the production step from the stored state
before it. -/
def replayFrom (gs : KelGroups.GroupState State) : List IntegratedTraceStep → Bool
  | [] => true
  | st :: rest =>
      corpusJudge integratedKeys gs
          (corpusHistoryStep integratedKeys gs st.signer st.event st.accepted
            st.state st.changes)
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
        , ("changes", Lean.toJson st.changes) ])).toArray

def rosterKeys (gs : KelGroups.GroupState State) : List KelGroups.Key :=
  let name := Fixtures.names integratedKeys
  (Fixtures.group name gs).members.map name

/-- The changes show what they are there for, each with the flag it must carry:
the setup, the admission, the removal, the demotion and the retirement are
accepted; the outsider's action and the refused event are not. -/
def integratedCorpusCoversRequired (steps : List IntegratedTraceStep) : Bool :=
  match steps.drop (corpusSetup.length - 1) with
  | [before, admitted, outsider, refused, removing, seconded, removed,
      demoting, consented, demoted, retiring, retired] =>
      (steps.take corpusSetup.length).all (·.accepted)
        && before.accepted
        && [removing, seconded, removed, demoting, consented, demoted,
              retiring, retired].all (·.accepted)
        && admitted.accepted && admitted.changes == [.memberAdded "carol"]
        && (rosterKeys admitted.state).contains "carol"
        && !outsider.accepted && outsider.state == admitted.state
        && !refused.accepted && refused.state == outsider.state
        && seconded.changes == []
        && removed.changes == [.memberRemoved "bob"]
        && !(rosterKeys removed.state).contains "bob"
        && bal before.state.appFold.conti "bob" == 20
        && bal removed.state.appFold.conti "bob" == 0
        && comuneBal removed.state.appFold == 20
        && demoted.changes == [.adminRevoked "eve"]
        && demoted.state.appFold.votes.closed.any (fun r => r.questionId == "q")
        && retired.changes == [.memberRemoved "dora"]
        && !(rosterKeys retired.state).contains "dora"
        && retired.state.appFold.collections.isEmpty
        && bal retired.state.appFold.casse "dora" == 0
        -- bob's pledge, given back after bob was removed, is the common fund's:
        -- it makes up for the box charged for dora
        && comuneBal retired.state.appFold == 0
        && bal retired.state.appFold.conti "bob" == 0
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
  steps.map (fun st => { st with changes := [] })

def corpusOmitSigner (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st => { st with signer := "forged" })

def corpusCorruptCleanup (steps : List IntegratedTraceStep) : List IntegratedTraceStep :=
  steps.map (fun st =>
    if st.changes == [.memberRemoved "bob"] then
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

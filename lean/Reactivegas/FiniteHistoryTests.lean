import Reactivegas.FiniteHistory
import Reactivegas.Fixtures

/-!
# Finite-history controls (`reactivegas#66`, slice S5-C)

Positive controls and the named negative controls of the two validators of
`Reactivegas.FiniteHistory`. Every history validated here is produced by
`Reactivegas.apply` or `emitTrace` at elaboration time; nothing a control
compares against is typed in. Each planted defect is applied to a history that
the same file shows is validated, and is refused for its own reason at the step
it was planted in.
-/

namespace Reactivegas

open KelGroups.Sovereign (Action Ident Payload concrete)

/-! ## Genesis controls -/

def fhName : Ident → KelGroups.Key := Fixtures.names ["alice", "bob", "carol"]

/-- The starting aggregate: that of the empty chain. -/
def fhGenesis : KelGroups.GroupState State := Fixtures.empty

#guard genesisRefusal fhGenesis = none

/-- Control: a chain already extended. -/
def fhChain : KelGroups.GroupState State :=
  { fhGenesis with chain := [Fixtures.genesis 1 Fixtures.config] }

/-- Control: a non-zero common fund. -/
def fhFund : KelGroups.GroupState State :=
  { fhGenesis with appFold := { fhGenesis.appFold with conti := [(comuneId, 1)] } }

/-- Control: a non-empty `live`. -/
def fhLive : KelGroups.GroupState State :=
  { fhGenesis with appFold := { fhGenesis.appFold with
      live := [{ questionId := "forged", target := .permission 1, verdict := .positive }] } }

/-- Control: a non-empty `bindings`. -/
def fhBindings : KelGroups.GroupState State :=
  { fhGenesis with appFold := { fhGenesis.appFold with
      bindings := [("forged", .backdonation 5)] } }

/-- Control: a non-empty closed-vote record. -/
def fhClosed : KelGroups.GroupState State :=
  { fhGenesis with appFold := { fhGenesis.appFold with
      votes := { fhGenesis.appFold.votes with
        closed := [{ questionId := "forged"
                     question := { kind := .collective, proposer := "alice"
                                   assents := [], dissents := [] }
                     verdict := .positive, cause := .tally }] } } }

#guard genesisRefusal fhChain = some .initialNotEmpty
#guard genesisRefusal fhFund = some .initialNotEmpty
#guard genesisRefusal fhLive = some .initialNotEmpty
#guard genesisRefusal fhBindings = some .initialNotEmpty
#guard genesisRefusal fhClosed = some .initialNotEmpty

/-! ## Integrated history controls -/

/-- The history a run of signed payloads leaves, recorded from the production
step itself. -/
def fhRecord :
    KelGroups.GroupState State → List (Ident × Payload) → List HistoryStep
  | _, [] => []
  | gs, (signer, payload) :: rest =>
      let action := Fixtures.actionOf fhName gs signer payload
      let out := stepResult fhName probeAuth concrete Fixtures.skew Fixtures.hosted
        action.time gs action
      { action, hosted := true, now := action.time, accepted := out.2.1
        state := out.1, changes := out.2.2 }
        :: fhRecord out.1 rest

def fhEvents : List (Ident × Payload) :=
  let app := Fixtures.app
  [ (1, .genesis Fixtures.config Fixtures.server)
  , (1, .add 2)
  , (1, app (.openPurchase 1))
  , (1, app (.openPurchase 1))
  , (1, app (.deposit "bob" 40))
  , (2, app (.pledge "bob" 1 30))
  , (1, app (.grantPermission 9))
  , (1, app (.acceptPledge "bob" 1))
  , (2, .add 3)
  , (1, .propose (.remove 2))
  , (1, Fixtures.approveNewest) ]

def fhHistory : History :=
  { initial := fhGenesis
    steps := fhRecord fhGenesis fhEvents }

/-- Replace the element at index `i`. -/
def fhSetAt {α : Type} (i : Nat) (f : α → α) : List α → List α
  | [] => []
  | x :: xs => if i = 0 then f x :: xs else x :: fhSetAt (i - 1) f xs

/-- Plant `f` in step `i` of the recorded history. -/
def fhPlant (i : Nat) (f : HistoryStep → HistoryStep) : History :=
  { fhHistory with steps := fhSetAt i f fhHistory.steps }

def fhRefusalOf (h : History) : Option HistoryRefusal :=
  historyRefusal fhName probeAuth concrete Fixtures.skew h

def fhValidated : Option HistoryRefusal := fhRefusalOf fhHistory

/-- Drop the first action of a stored chain. -/
def fhCut (st : HistoryStep) : HistoryStep :=
  { st with state := { st.state with chain := st.state.chain.tail } }

-- The fixture has accepted and refused steps, several of each, and among the
-- refused ones both refusals of the money rules and one of the group rules.
-- What the money rules refuse is recorded and counts for nothing: the chain
-- grows with it. What the group rules refuse is not recorded.
#guard fhHistory.steps.length = 11
#guard (fhHistory.steps.map (·.accepted))
  = [true, true, true, false, true, true, false, true, false, true, true]
#guard (fhHistory.steps.map (·.state.chain.length)) = [1, 2, 3, 4, 5, 6, 7, 8, 8, 9, 10]

-- Positive control: the recorded history is validated.
#guard fhValidated = none

-- Planted post-state on an accepted step.
#guard fhRefusalOf (fhPlant 4 fhCut) = some (.postStateDiffers 4)

-- Flipped `accepted`, both directions.
#guard fhRefusalOf (fhPlant 5 (fun st => { st with accepted := false }))
  = some (.appliedButStoredRefused 5)
#guard fhRefusalOf (fhPlant 6 (fun st => { st with accepted := true }))
  = some (.refusedButStoredAccepted 6)

-- Planted membership change on an accepted step; planted state and change on
-- each kind of refused step.
#guard (fhHistory.steps.map (·.changes)).getLast? = some [.memberRemoved "bob"]
#guard fhRefusalOf (fhPlant 10 (fun st => { st with changes := [.memberRemoved "carol"] }))
  = some (.changesDiffer 10)
#guard fhRefusalOf (fhPlant 3 fhCut) = some (.postStateDiffers 3)
#guard fhRefusalOf (fhPlant 8 fhCut) = some (.postStateDiffers 8)
#guard fhRefusalOf (fhPlant 6 (fun st => { st with changes := [.memberRemoved "bob"] }))
  = some (.changesDiffer 6)

-- A non-empty initial aggregate is refused before any step is recomputed.
#guard fhRefusalOf { fhHistory with initial := fhChain } = some .initialNotEmpty
#guard fhRefusalOf { fhHistory with initial := fhLive } = some .initialNotEmpty
#guard fhRefusalOf { fhHistory with initial := fhFund } = some .initialNotEmpty

/-! ## A recorded action that counts for nothing

Alice comes back after everybody has been silent, with an event the money rules
refuse, or with bytes that are no event at all. Neither counts, both are
recorded, and both bring what the group rules bring. -/

def fhLate (payload : Payload) : History :=
  let before := fhRecord fhGenesis (fhEvents.take 3)
  let action := Fixtures.act 1 payload 1000005
  let out := stepResult fhName probeAuth concrete Fixtures.skew Fixtures.hosted
    action.time (finalFrom fhGenesis before) action
  { initial := fhGenesis
    steps := before ++
      [{ action, hosted := true, now := action.time, accepted := out.2.1
         state := out.1, changes := out.2.2 }] }

/-- Plant `f` in the late step. -/
def fhPlantLate (h : History) (f : HistoryStep → HistoryStep) : History :=
  { h with steps := fhSetAt 3 f h.steps }

/-- The late step is stored as recorded and not counted, with its changes; it
is validated so, and refused without the changes or as counted. -/
def fhLateKept (h : History) : Bool :=
  decide ((h.steps.map (·.accepted)) = [true, true, true, false])
    && decide ((h.steps.map (·.state.chain.length)) = [1, 2, 3, 4])
    && decide ((h.steps.map (·.changes)).getLast? = some
        [.wentSilent ["bob"], .wentSilent ["alice"], .cameBack "alice"])
    && decide (fhRefusalOf h = none)
    && decide (fhRefusalOf (fhPlantLate h (fun st => { st with changes := [] }))
        = some (.changesDiffer 3))
    && decide (fhRefusalOf (fhPlantLate h (fun st => { st with accepted := true }))
        = some (.refusedButStoredAccepted 3))

#guard decodeEvent 0 = none
#guard fhLateKept (fhLate (Fixtures.app (.openPurchase 1)))
#guard fhLateKept (fhLate (.app 0))

/-! ## Fixed-view controls -/

def fhTrace : Trace := seedCorpus.getD 3 { schema := "", version := 0, initial := State.empty, steps := [] }

def fhTraceRefusalOf (t : Trace) : Option TraceRefusal :=
  traceRefusal seedView seedAuth t

#guard fhTrace.steps.length = 7
#guard (seedCorpus.map (fun t => traceRefusal seedView seedAuth t)) = [none, none, none, none, none]
#guard (fhTrace.steps.filter (fun st => match st.result with | .refused _ => true | .applied _ => false)).length ≥ 1

/-- The index of a refused step of the trace. -/
def fhRefusedIdx : Option Nat :=
  fhTrace.steps.findIdx? (fun st => match st.result with | .refused _ => true | .applied _ => false)

def fhTracePlant (i : Nat) (f : TraceStep → TraceStep) : Trace :=
  { fhTrace with steps := fhSetAt i f fhTrace.steps }

-- Non-empty initial state: `Trace.initial` may be arbitrary, `Reach.boot` may not.
#guard fhTraceRefusalOf
    { fhTrace with initial := { State.empty with conti := [("1", 5)] } } = some .initialNotEmpty
-- A view containing `comuneId`.
#guard traceRefusal { seedView with members := comuneId :: seedView.members }
    seedAuth fhTrace = some .comuneInView
-- Planted continuity, post-state, flipped result, claim.
#guard fhTraceRefusalOf (fhTracePlant 2 (fun st => { st with input := State.empty }))
  = some (.inputDiffers 2)
#guard fhTraceRefusalOf (fhTracePlant 3 (fun st =>
    { st with result := .applied { State.empty with conti := [("1", 5)] } }))
  = some (.postStateDiffers 3)
#guard fhTraceRefusalOf (fhTracePlant 0 (fun st =>
    { st with result := .refused (guardClaim (guardOf st.event)) }))
  = some (.storedRefusedButApplied 0)
#guard fhRefusedIdx.map (fun i => fhTraceRefusalOf (fhTracePlant i (fun st =>
    { st with result := .applied st.input }))) = fhRefusedIdx.map (fun i => some (.storedAppliedButRefused i))
#guard fhRefusedIdx.map (fun i => fhTraceRefusalOf (fhTracePlant i (fun st =>
    { st with result := .refused (guardClaim (if guardOf st.event = .donate then .deposit else .donate)) })))
  = fhRefusedIdx.map (fun i => some (.claimDiffers i))

end Reactivegas

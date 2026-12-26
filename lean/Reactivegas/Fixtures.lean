import Reactivegas.Step
import KelGroups.Sovereign.Example

/-!
# Groups reached by production steps

The witnesses and corpora start from groups built here: the empty chain, a
genesis, then membership actions and application events through
`Reactivegas.written`. Nothing is written into a state by hand. A grant is a
proposal and the approvals of a majority of the other admins.

The cryptographic assumptions are kelgroups' own concrete witness.
-/

namespace Reactivegas.Fixtures

open KelGroups
open KelGroups.Sovereign (Action Config Ident Payload ServerKey concrete)

/-- A naming: identity `n` has the `n`th key of the list, counting from one. -/
def names (keys : List Key) (identity : Ident) : Key :=
  match identity with
  | 0 => "unnamed"
  | n + 1 => keys.getD n "unnamed"

def hosted : Ident → Bool := fun _ => true

/-- The clock skew the server allows. -/
def skew : Nat := 5

/-- Nobody goes silent within the length of a witness, and questions are decided
by half the admins rounded up. -/
def config : Config := ⟨1000000, 100, .atLeast 1 2, 1⟩

def act (signer : Ident) (payload : Payload) (time : Nat) : Action :=
  { signer, gid := 0, p := 0, payload, prev := none, time, sig := signer }

/-- The key of the server the group is founded on. -/
def server : ServerKey := 100

/-- The genesis of the group: the group is named by its founder. -/
def genesis (signer : Ident) (settings : Config) : Action :=
  { act signer (.genesis settings server) 0 with
    gid := signer }

def app (event : AppEvent) : Payload := .app (encodeEvent event)

/-- Stands for the approval of the newest open proposal, whose identifier the
chain gives only when it is signed. -/
def approveNewest : Payload := .approve 0

def integrationOf (name : Ident → Key) : Integration State AppEvent StepError :=
  integration name probeAuth concrete skew

def group (name : Ident → Key) (gs : GroupState State) : Sovereign.Group :=
  groupOf (integrationOf name) gs.chain

/-- The action a signer makes with a payload on a state: one second after the
last recorded action. -/
def actionOf (name : Ident → Key) (gs : GroupState State) (signer : Ident)
    (payload : Payload) : Action :=
  match payload with
  | .genesis settings _ => genesis signer settings
  | .approve 0 => act signer (.approve
      (((group name gs).proposals.getLast?.map (·.id)).getD 0))
      ((group name gs).last + 1)
  | other => act signer other ((group name gs).last + 1)

def empty : GroupState State := { chain := [], appFold := State.empty }

/-- One production step. The server's clock reads the action's own time. -/
def step (name : Ident → Key) (gs : GroupState State)
    (signer : Ident) (payload : Payload) :
    Option (GroupState State × Outcome StepError) :=
  let action := actionOf name gs signer payload
  Reactivegas.written name probeAuth concrete skew hosted action.time gs action

/-- The state after one production step: unchanged when the action is
refused. -/
def run (name : Ident → Key) (gs : GroupState State)
    (signer : Ident) (payload : Payload) : GroupState State :=
  match step name gs signer payload with
  | some (next, _) => next
  | none => gs

def runAll (name : Ident → Key) (gs : GroupState State)
    (actions : List (Ident × Payload)) : GroupState State :=
  actions.foldl (fun gs signed => run name gs signed.1 signed.2) gs

/-- The first admin adds `x` and has the grant approved by a majority of the
admins made so far. -/
def granting (first x : Ident) (others : List Ident) :
    List (Ident × Payload) :=
  let approvers :=
    if others.isEmpty then [first]
    else others.take ((others.length + 2) / 2)
  [(first, .add x), (first, .propose (.grant x))]
    ++ approvers.map (·, approveNewest)

/-- The actions that found a group: the first admin signs the genesis, adds and
grants the other admins, then adds the plain members. -/
def founding (first : Ident) (admins members : List Ident) :
    List (Ident × Payload) :=
  (first, .genesis config server)
    :: (admins.foldl
          (fun (made : List Ident × List (Ident × Payload)) x =>
            (made.1 ++ [x], made.2 ++ granting first x made.1))
          ([], [])).2
    ++ members.map (fun x => (first, .add x))

/-- Every step of a founded group is a production history. -/
theorem run_production (name : Ident → Key)
    (gs : GroupState State) (signer : Ident) (payload : Payload)
    (h : ProductionHistory name probeAuth concrete skew gs) :
    ProductionHistory name probeAuth concrete skew
      (run name gs signer payload) := by
  unfold run step
  cases happ : Reactivegas.written name probeAuth concrete skew hosted
      (actionOf name gs signer payload).time gs
      (actionOf name gs signer payload) with
  | none => exact h
  | some pair =>
    obtain ⟨next, out⟩ := pair
    exact History.admit h hosted _ _ (written_is_apply happ)

theorem runAll_production (name : Ident → Key)
    (actions : List (Ident × Payload)) (gs : GroupState State)
    (h : ProductionHistory name probeAuth concrete skew gs) :
    ProductionHistory name probeAuth concrete skew (runAll name gs actions) := by
  induction actions generalizing gs with
  | nil => exact h
  | cons signed rest ih =>
    exact ih _ (run_production name gs signed.1 signed.2 h)

end Reactivegas.Fixtures

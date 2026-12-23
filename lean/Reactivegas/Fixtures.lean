import Reactivegas.Step
import KelGroups.Sovereign.Example

/-!
# Groups reached by production steps

The witnesses and corpora start from groups built here: the empty chain, a
genesis, then membership actions and application events through
`Reactivegas.apply`. Nothing is written into a state by hand.

The cryptographic assumptions are kelgroups' own concrete witness; the
production step reads only the identifier of a genesis from them.
-/

namespace Reactivegas.Fixtures

open KelGroups
open KelGroups.Sovereign (Action Ident Payload concrete)

/-- A naming: identity `n` has the `n`th key of the list, counting from one. -/
def names (keys : List Key) (identity : Ident) : Key :=
  match identity with
  | 0 => "unnamed"
  | n + 1 => keys.getD n "unnamed"

def hosted : Ident → Bool := fun _ => true

def act (signer : Ident) (payload : Payload) : Action :=
  { signer, gid := 0, p := 0, payload, prev := none, sig := signer }

/-- The genesis of the group: its identifier is that of the action itself. -/
def genesis (signer : Ident) : Action :=
  { act signer .genesis with gid := concrete.said (act signer .genesis) }

def app (event : AppEvent) : Payload := .app (encodeEvent event)

/-- The action a signer makes with a payload. -/
def actionOf (signer : Ident) (payload : Payload) : Action :=
  match payload with
  | .genesis => genesis signer
  | other => act signer other

def empty : GroupState State := { chain := [], appFold := State.empty }

/-- One production step. -/
def step (name : Ident → Key) (θ : Vote.Threshold) (gs : GroupState State)
    (signer : Ident) (payload : Payload) :
    Option (GroupState State × Outcome StepError) :=
  Reactivegas.apply name θ probeAuth concrete hosted gs (actionOf signer payload)

/-- The state after one production step: unchanged when kelgroups refuses the
action. -/
def run (name : Ident → Key) (θ : Vote.Threshold) (gs : GroupState State)
    (signer : Ident) (payload : Payload) : GroupState State :=
  match step name θ gs signer payload with
  | some (next, _) => next
  | none => gs

def runAll (name : Ident → Key) (θ : Vote.Threshold) (gs : GroupState State)
    (actions : List (Ident × Payload)) : GroupState State :=
  actions.foldl (fun gs signed => run name θ gs signed.1 signed.2) gs

/-- The actions that found a group: the first admin signs the genesis, adds and
grants the other admins, then adds the plain members. -/
def founding (first : Ident) (admins members : List Ident) : List (Ident × Payload) :=
  (first, .genesis)
    :: admins.flatMap (fun x => [(first, .add x), (first, .grant x)])
    ++ members.map (fun x => (first, .add x))

/-- Every step of a founded group is a production history. -/
theorem run_production (name : Ident → Key) (θ : Vote.Threshold) 
    (gs : GroupState State) (signer : Ident) (payload : Payload)
    (h : ProductionHistory name θ probeAuth concrete gs) :
    ProductionHistory name θ probeAuth concrete (run name θ gs signer payload) := by
  unfold run step
  cases happ : Reactivegas.apply name θ probeAuth concrete hosted gs
      (actionOf signer payload) with
  | none => exact h
  | some pair =>
    obtain ⟨next, out⟩ := pair
    exact History.admit h hosted _ happ

theorem runAll_production (name : Ident → Key) (θ : Vote.Threshold)
    (actions : List (Ident × Payload)) (gs : GroupState State)
    (h : ProductionHistory name θ probeAuth concrete gs) :
    ProductionHistory name θ probeAuth concrete (runAll name θ gs actions) := by
  induction actions generalizing gs with
  | nil => exact h
  | cons signed rest ih =>
    exact ih _ (run_production name θ gs signed.1 signed.2 h)

end Reactivegas.Fixtures

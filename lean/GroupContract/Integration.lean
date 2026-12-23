import GroupContract.View
import KelGroups.Sovereign.Admission

/-!
# The interpretation of an admitted chain

kelgroups decides which actions enter the group chain: a member signs their own
actions, and the signer rule and the core membership rules admit them or not.
This module is what an application makes of that chain.

The application state is a function of the chain. A membership action changes
the roster kelgroups derives and runs the application's consequences in the same
step; the consequences return a state and have no way to refuse the change. An
application action is offered to the application's own rules, and stays in the
chain whether or not they take it.

The roster is never stored beside the chain: every view is computed from it.
-/

namespace KelGroups

open KelGroups.Sovereign (Action Assumptions Ident roster membershipOk)

/-- What one admitted membership action did to the roster, naming the key it
concerns. A leave is a removal of its signer; a genesis is the addition of its
creator. -/
inductive BaseChange where
  | memberAdded (key : Key)
  | memberRemoved (key : Key)
  | adminGranted (key : Key)
  | adminRevoked (key : Key)
deriving DecidableEq, BEq, Repr

/-- The application's own rules: the signer, the views before and after, the
state and the event give a new state or a refusal, never a roster. -/
abbrev IntegratedAppFold (AppState AppEvent AppError : Type) :=
  (signer : Key) → (preGroup postGroup : GroupView) →
  (state : AppState) → (event : AppEvent) → Except AppError AppState

/-- The consequences of one membership change. Its result is a state: there is
no refusal to return. -/
abbrev BaseHook (AppState : Type) :=
  (change : BaseChange) → (preGroup postGroup : GroupView) →
  (state : AppState) → AppState

/-- What an application supplies. -/
structure Integration (AppState AppEvent AppError : Type) where
  /-- The key each identity has in the application's accounts. -/
  name : Ident → Key
  /-- Reading of an application action's data; `none` when it cannot be read. -/
  decode : Nat → Option AppEvent
  /-- The application state of an empty chain. -/
  initial : AppState
  appFold : IntegratedAppFold AppState AppEvent AppError
  baseHook : BaseHook AppState

/-- An admitted chain and the application state it gives. -/
structure GroupState (AppState : Type) where
  chain : List Action
  appFold : AppState
deriving DecidableEq, Repr

/-- What one admitted action did. -/
inductive Outcome (AppError : Type) where
  | changed (change : BaseChange)
  | applied
  | refused (error : AppError)
  | unreadable
deriving DecidableEq, BEq, Repr

variable {AppState AppEvent AppError : Type}

/-- The view of a chain: kelgroups' roster of it, under the application's keys. -/
def groupView (integration : Integration AppState AppEvent AppError)
    (gs : GroupState AppState) : GroupView :=
  rosterView integration.name (roster gs.chain)

/-- Extend the chain by one admitted action and give the application state that
follows. -/
def interpret (integration : Integration AppState AppEvent AppError)
    (gs : GroupState AppState) (action : Action) :
    GroupState AppState × Outcome AppError :=
  let next : GroupState AppState := { gs with chain := gs.chain ++ [action] }
  let pre := groupView integration gs
  let post := groupView integration next
  let change (c : BaseChange) : GroupState AppState × Outcome AppError :=
    ({ next with appFold := integration.baseHook c pre post gs.appFold }, .changed c)
  match action.payload with
  | .genesis => change (.memberAdded (integration.name action.signer))
  | .add x => change (.memberAdded (integration.name x))
  | .remove x => change (.memberRemoved (integration.name x))
  | .grant x => change (.adminGranted (integration.name x))
  | .revoke x => change (.adminRevoked (integration.name x))
  | .leave => change (.memberRemoved (integration.name action.signer))
  | .app data =>
      match integration.decode data with
      | none => (next, .unreadable)
      | some event =>
          match integration.appFold (integration.name action.signer) pre post
              gs.appFold event with
          | .ok state => ({ next with appFold := state }, .applied)
          | .error err => (next, .refused err)

/-- The state of the empty chain. -/
def emptyState (integration : Integration AppState AppEvent AppError) :
    GroupState AppState :=
  { chain := [], appFold := integration.initial }

/-- The interpretation of a whole chain, in admission order. -/
def interpretChain (integration : Integration AppState AppEvent AppError)
    (chain : List Action) : GroupState AppState :=
  chain.foldl (fun gs action => (interpret integration gs action).1)
    (emptyState integration)

/-- kelgroups' signer rule and core membership rule for one action against the
chain it would extend. The signer disjunct is the one `Sovereign.Admissible`
states inline; `Invariants` proves this is what admission asks. -/
def Admits (C : Assumptions) (hosted : Ident → Bool) (chain : List Action)
    (action : Action) : Prop :=
  (action.payload = .genesis ∨ action.signer ∈ (roster chain).members) ∧
    membershipOk C hosted chain action = true

instance (C : Assumptions) (hosted : Ident → Bool) (chain : List Action)
    (action : Action) : Decidable (Admits C hosted chain action) := by
  unfold Admits; infer_instance

/-- One action: `none` when kelgroups refuses it, and then nothing changes. -/
def admitAction (integration : Integration AppState AppEvent AppError)
    (C : Assumptions) (hosted : Ident → Bool) (gs : GroupState AppState)
    (action : Action) : Option (GroupState AppState × Outcome AppError) :=
  if Admits C hosted gs.chain action then some (interpret integration gs action)
  else none

/-- What admitted histories reach: the empty chain, then actions admission
accepts, each under the hosting of its time. -/
inductive History (integration : Integration AppState AppEvent AppError)
    (C : Assumptions) : GroupState AppState → Prop where
  | empty : History integration C (emptyState integration)
  | admit {gs next : GroupState AppState} {out : Outcome AppError}
      (prior : History integration C gs) (hosted : Ident → Bool) (action : Action)
      (h : admitAction integration C hosted gs action = some (next, out)) :
      History integration C next

end KelGroups

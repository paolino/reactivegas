import GroupContract.View
import KelGroups.Sovereign.Admission

/-!
# The interpretation of an admitted chain

kelgroups decides which actions enter the group chain. A group is replayed from
that chain: what one action brings is a list of happenings, in order — admins
going silent, waits ending, proposals taking effect, the signer's own change —
each with the views before and after it and the vote threshold then in force.

The application state is a function of the chain. It is told every happening
and can refuse none: its consequences return a state. An action carrying
application data is offered to the application's rules on the view its signer
acts in, and those rules are the judge kelgroups asks before it records the
action: what they refuse does not enter the chain.

Neither the roster nor who is present is stored beside the chain: every view is
computed from it.
-/

namespace KelGroups

open KelGroups.Sovereign (Action Assumptions Change Group Happening Ident
  Judge Stepped ThresholdRule groupOk replay)
open KERI.Crypto (Digest)

/-- What one happening did, naming the keys it concerns. -/
inductive BaseChange where
  | memberAdded (key : Key)
  | memberRemoved (key : Key)
  | adminGranted (key : Key)
  | adminRevoked (key : Key)
  | wentSilent (keys : List Key)
  | cameBack (key : Key)
  | configured
deriving DecidableEq, BEq, Repr

/-- A kelgroups change under the application's keys. -/
def keyedChange (name : Ident → Key) : Change → BaseChange
  | .added x => .memberAdded (name x)
  | .removed x => .memberRemoved (name x)
  | .granted x => .adminGranted (name x)
  | .revoked x => .adminRevoked (name x)
  | .wentSilent who => .wentSilent (who.map name)
  | .cameBack x => .cameBack (name x)
  | .configured => .configured

/-- The application's own rules: the group's vote threshold, the signer, the
view the signer acts in, the state and the event give a new state or a refusal,
never a roster. -/
abbrev IntegratedAppFold (AppState AppEvent AppError : Type) :=
  (threshold : ThresholdRule) → (signer : Key) → (view : GroupView) →
  (state : AppState) → (event : AppEvent) → Except AppError AppState

/-- The consequences of one happening. Its result is a state: there is no
refusal to return. -/
abbrev BaseHook (AppState : Type) :=
  (change : BaseChange) → (preGroup postGroup : GroupView) →
  (threshold : ThresholdRule) → (state : AppState) → AppState

/-- What an application supplies, and the two constants of kelgroups' replay. -/
structure Integration (AppState AppEvent AppError : Type) where
  /-- The key each identity has in the application's accounts. -/
  name : Ident → Key
  /-- The id of a proposal: the digest of the action that opened it. -/
  idOf : Action → Digest
  /-- How far a signed time may be behind the server's clock. -/
  skew : Nat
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

/-- What one action did to the application's own data. -/
inductive Outcome (AppError : Type) where
  | changed
  | applied
  | refused (error : AppError)
  | unreadable
deriving DecidableEq, BEq, Repr

variable {AppState AppEvent AppError : Type}

/-- The group kelgroups replays from a chain. -/
def groupOf (integration : Integration AppState AppEvent AppError)
    (chain : List Action) : Group :=
  replay integration.idOf integration.skew chain

/-- The view of a chain as of its last action, under the application's keys. -/
def groupView (integration : Integration AppState AppEvent AppError)
    (gs : GroupState AppState) : GroupView :=
  keyedView integration.name (groupOf integration gs.chain).view

/-- What one action brings to the group a chain gives. -/
def stepped (integration : Integration AppState AppEvent AppError)
    (chain : List Action) (action : Action) : Stepped :=
  (groupOf integration chain).step integration.idOf integration.skew action

/-- The application told one happening. -/
def tell (integration : Integration AppState AppEvent AppError)
    (state : AppState) (happening : Happening) : AppState :=
  integration.baseHook (keyedChange integration.name happening.change)
    (keyedView integration.name happening.before)
    (keyedView integration.name happening.after) happening.threshold state

/-- The application told what happened, in order. -/
def told (integration : Integration AppState AppEvent AppError)
    (happenings : List Happening) (state : AppState) : AppState :=
  happenings.foldl (tell integration) state

/-- What the application's rules answer to an event carried by `action`: asked
after everything that passed before it, on the view the signer acts in. -/
def offer (integration : Integration AppState AppEvent AppError)
    (gs : GroupState AppState) (action : Action) (event : AppEvent) :
    Except AppError AppState :=
  let s := stepped integration gs.chain action
  integration.appFold s.threshold (integration.name action.signer)
    (keyedView integration.name s.view) (told integration s.passed gs.appFold)
    event

/-- Extend the chain by one admitted action and give the application state that
follows. -/
def interpret (integration : Integration AppState AppEvent AppError)
    (gs : GroupState AppState) (action : Action) :
    GroupState AppState × Outcome AppError :=
  let s := stepped integration gs.chain action
  let after (state : AppState) : GroupState AppState :=
    { chain := gs.chain ++ [action], appFold := told integration s.caused state }
  match action.payload with
  | .app data =>
      match integration.decode data with
      | none => (after (told integration s.passed gs.appFold), .unreadable)
      | some event =>
          match offer integration gs action event with
          | .ok state => (after state, .applied)
          | .error err => (after (told integration s.passed gs.appFold), .refused err)
  | _ => (after (told integration s.passed gs.appFold), .changed)

/-- The state of the empty chain. -/
def emptyState (integration : Integration AppState AppEvent AppError) :
    GroupState AppState :=
  { chain := [], appFold := integration.initial }

/-- The interpretation of a whole chain, in admission order. -/
def interpretChain (integration : Integration AppState AppEvent AppError)
    (chain : List Action) : GroupState AppState :=
  chain.foldl (fun gs action => (interpret integration gs action).1)
    (emptyState integration)

/-- **The judge the application gives kelgroups**: data is recorded exactly when
it can be read and the application's rules take it. -/
def judge (integration : Integration AppState AppEvent AppError) : Judge :=
  fun chain action =>
    match action.payload with
    | .app data =>
        match integration.decode data with
        | none => false
        | some event =>
            match offer integration (interpretChain integration chain) action event with
            | .ok _ => true
            | .error _ => false
    | _ => true

/-- kelgroups' group rules for one action against the chain it would extend,
when the server's clock reads `now`, with the application as judge. A genesis
opens an empty chain. -/
def Admits (integration : Integration AppState AppEvent AppError)
    (hosted : Ident → Bool) (now : Nat) (chain : List Action)
    (action : Action) : Prop :=
  (action.payload.isGenesis = true → chain = []) ∧
    groupOk integration.skew hosted (judge integration) now chain
      (groupOf integration chain) action = true

instance (integration : Integration AppState AppEvent AppError)
    (hosted : Ident → Bool) (now : Nat) (chain : List Action)
    (action : Action) : Decidable (Admits integration hosted now chain action) := by
  unfold Admits; infer_instance

/-- One action: `none` when kelgroups refuses it, and then nothing changes. -/
def admitAction (integration : Integration AppState AppEvent AppError)
    (hosted : Ident → Bool) (now : Nat) (gs : GroupState AppState)
    (action : Action) : Option (GroupState AppState × Outcome AppError) :=
  if Admits integration hosted now gs.chain action then
    some (interpret integration gs action)
  else none

/-- What admitted histories reach: the empty chain, then actions admission
accepts, each under the hosting and the clock of its time. -/
inductive History (integration : Integration AppState AppEvent AppError) :
    GroupState AppState → Prop where
  | empty : History integration (emptyState integration)
  | admit {gs next : GroupState AppState} {out : Outcome AppError}
      (prior : History integration gs) (hosted : Ident → Bool) (now : Nat)
      (action : Action)
      (h : admitAction integration hosted now gs action = some (next, out)) :
      History integration next

end KelGroups

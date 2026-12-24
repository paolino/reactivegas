# Functions (#118)

New or changed signatures only. Bodies, helpers and proof structure are the
implementer's.

- `KelGroups.rosterView (name : Sovereign.Ident → Key) (roster : Sovereign.Roster) : GroupView`
- `KelGroups.groupView (integration : Integration AppState AppEvent AppError) (gs : GroupState AppState) : GroupView`
- `KelGroups.BaseHook AppState := (change : BaseChange) → (preGroup postGroup : GroupView) → (state : AppState) → AppState`
- `KelGroups.interpret (integration) (gs : GroupState AppState) (action : Sovereign.Action) : GroupState AppState × Outcome AppError`
- `KelGroups.interpretChain (integration) (chain : List Sovereign.Action) : GroupState AppState`
- `KelGroups.admitAction (integration) (C : Sovereign.Assumptions) (hosted : Sovereign.Ident → Bool) (gs : GroupState AppState) (action : Sovereign.Action) : Option (GroupState AppState × Outcome AppError)`;
  `none` exactly when kelgroups refuses the signer or the membership rule
- `Reactivegas.economicCleanup (change : BaseChange) (pre post : GroupView) (s : State) : State`
- `Reactivegas.baseHook (θ : Vote.Threshold) : BaseHook State`
- `Reactivegas.apply (name) (θ) (auth) (C) (hosted) (gs : GroupState State) (action : Sovereign.Action) : Option (GroupState State × Outcome StepError)`
- `Reactivegas.ProductionHistory`: a genesis, then actions `apply` admits
- `Reactivegas.ComuneNotAnIdentity (name : Sovereign.Ident → Key) : Prop`; the Reactivegas integration takes `name` as an argument

Laws owed, by name of the requirement they discharge:

- agreement, both ways: when the signature, KEL tip and group head conditions of
  `Sovereign.Admissible` hold, `admitAction` succeeds exactly when the action is admissible;
  and when `Sovereign.Admissible C s a` and the group's chain is
  `s.chain a.gid`, `admitAction` succeeds and its chain is `(s.append a).chain a.gid`;
  and every non-empty chain of a `Sovereign.Reachable` server state is the chain of a
  `ProductionHistory`
- roster: the view of an interpreted chain is `rosterView` of `Sovereign.roster chain`
- refused application event: chain extended, `appFold` equal
- consequences: an admitted membership change yields `changed` and the hook's result
- accounts and conservation over `ProductionHistory`

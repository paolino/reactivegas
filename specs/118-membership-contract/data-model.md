# Data (#118)

- **GroupView**: `members : List Key`, `adminKeys : List Key`. An admin of the view is
  a listed admin key that is also a member. No email, no roles.
- **BaseChange**: `memberAdded key`, `memberRemoved key`, `adminGranted key`,
  `adminRevoked key`. A leave is a `memberRemoved` of its signer; a genesis is a
  `memberAdded` of its creator.
- **Integration**: `name : Sovereign.Ident → Key`,
  `decode : Nat → Option AppEvent`, `initial : AppState`, the application fold and the
  total hook.
- **GroupState**: `chain : List Sovereign.Action`, `appFold : AppState`. Its roster is
  computed from the chain, never stored beside it.
- **Outcome** of one admitted action: `changed change`, `applied`, `refused error`,
  `unreadable`.

State invariants: `GroupState.appFold` is the interpretation of `chain`.

**ComuneNotAnIdentity name** is a proposition, not a field: no identity's name is
`comuneId`. That naming is injective is a proposition too. `Integration` contains neither;
theorems that need one take it as a premise.

`State`, `AppEvent`, `Collection`, `Pledge` and the vote payload do not change.

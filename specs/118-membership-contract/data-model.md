# Data (#118)

- **GroupView**: `members : List Key`, `adminKeys : List Key`. An admin of the view is
  a listed admin key that is also a member. No email, no roles.
- **BaseChange**: `memberAdded key`, `memberRemoved key`, `adminGranted key`,
  `adminRevoked key`. A leave is a `memberRemoved` of its signer; a genesis is a
  `memberAdded` of its creator.
- **Integration**: `name : Sovereign.Ident → Key` with its injectivity,
  `decode : Nat → Option AppEvent`, `initial : AppState`, the application fold and the
  total hook.
- **GroupState**: `chain : List Sovereign.Action`, `appFold : AppState`. Its roster is
  computed from the chain, never stored beside it.
- **Outcome** of one admitted action: `changed change`, `applied`, `refused error`,
  `unreadable`.

State invariants: `GroupState.appFold` is the interpretation of `chain`. In the
Reactivegas instance no identity's name is `comuneId`; this stands for the fact that
an identity is a digest and the common fund's key is not one, and the design record
says so.

`State`, `AppEvent`, `Collection`, `Pledge` and the vote payload do not change.

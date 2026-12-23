# Spec: the membership contract for member-owned logs (#118)

Base: master 73e9440. Membership model: kelgroups main abe3648, `lean/KelGroups/Sovereign`.
Class: changes behaviour (Lean model, its witnesses, corpora, simulator, design record).
Model position: design revision. The issue and the two rulings below are the accepted change.

## Outcome

A member signs their actions in their own log. kelgroups decides which actions
enter the group chain and who is a member or an admin. The money and vote rules
read that same roster, and react to every admitted membership change in the step
that admits it.

## Rulings

- A departure, a removal and a loss of admin succeed while the common fund is
  negative; their money and vote consequences run in the same step. Every other
  refusal under a negative fund stays.
- kelgroups owns membership. One admin signs add, remove, grant and revoke; a
  member signs their own leave; the last-admin guard applies. There is no
  membership vote and no pending membership store. Economic votes do not change.

## Requirements

- **membership-comes-from-the-kelgroups-roster**: the group's members and admins
  are `KelGroups.Sovereign.roster` of the admitted chain, and nothing else stores
  or decides them. The kelgroups declarations are imported from the pinned
  kelgroups revision, not restated.
- **no-membership-vote**: no proposal, approval, majority or pending membership
  store exists in the production contract.
- **kelgroups-decides-admission**: an action enters the chain exactly when the
  kelgroups signer and membership rules accept it. What they refuse changes
  nothing: neither the chain nor the application state.
- **refused-application-event-stays-in-the-log**: an application event signed by a
  current member extends the chain whether or not the money rules accept it. When
  they refuse it, or cannot read it, the application state is unchanged.
- **consequences-run-in-the-same-step**: every admitted membership change runs its
  money and vote consequences in the step that extends the chain. The consequences
  have no way to refuse the change.
- **negative-fund-holds-nobody**: a leave, a removal and a revocation succeed with a
  negative common fund. The leaver's balance moves to the common fund. A former
  admin's open collections are cancelled, their pledges refunded, and the cash box
  charged to the common fund. The fund may go further negative.
- **other-stall-refusals-stay**: with a negative common fund a withdrawal, a pledge,
  a pledge acceptance and a purchase closure are refused until a donation cures it.
- **member-accounts-never-negative**: in every state a production history reaches,
  across membership changes, no account other than the common fund is negative.
- **money-is-conserved**: cash boxes minus accounts minus escrow is zero in every
  state a production history reaches, across membership changes.
- **each-member-is-listed-once**: in every admitted chain the roster lists a member, and
  an admin, once, and so does the view the money rules read. A backdonation pays each
  listed member one share.
- **common-fund-is-never-a-member**: no member identity is named with the common
  fund's key. This is one named hypothesis on the naming of identities, a visible
  premise of every theorem that needs it: not an axiom, and not a field of the
  integration or of an instance. An executed witness shows what goes wrong when it
  is false. The design record names where it is discharged, `host` in kelgroups
  `lib/KelGroups/Kel.hs` at the pinned revision, which refuses an inception whose
  digest is not its own or whose prefix is not that digest, and says what the
  coordinator (#67) still has to check.
- **economic-rules-unchanged**: the money transition and the vote machine give the
  same results as on the base for the same view; `corpus/economic.json` is
  byte-identical to the base.
- **dependents-agree**: theorems, witnesses, corpora, simulator and design record
  describe the new contract; nothing on master still describes the retired engine as
  current.

## Proof owed

For each changed rule, one executed witness through the production step and one
mutation of a production definition seen to fail, recorded in the mutant ledger:

| changed rule | witness shows |
|---|---|
| remove by one admin | one signature removes the member and absorbs the balance |
| grant and revoke by one admin | one signature each; a revoked admin is wound up |
| leave | the member's own signature; nobody else's is needed |
| last-admin guard | the last admin with other members cannot leave, be removed or be revoked |
| add | one admin; a non-admin is refused; a current member is refused; an unhosted identity is refused |
| refused application event | the chain grows by one, the application state is equal |
| departure with a negative fund | the leaver is out, the fund absorbs the balance |
| removal with a negative fund | the same, signed by an admin |
| loss of admin with a negative fund | collections cancelled, pledges refunded, box charged, fund lower than before, no member negative |
| stall refusals that stay | withdrawal, pledge, acceptance and closure refused, then accepted after a donation cures the fund |
| the naming hypothesis | with an identity named as the common fund, a member has a negative account; with the hypothesis no history has one |

## Not included

Haskell, clients, any change to kelgroups, new economic rules, sharding the hosted
mutant ledger job.

# The reactivegas state machine

This is a model, not the released program: for what the program does, and where
it differs from this model, read [how the program works](program.md).

This page describes the Lean model on `master`: the economic machine that
manages a group's money, its purchases and its votes, and the way it sits on
kelgroups membership. It is derived from the Lean sources under
[`lean/`](https://github.com/paolino/reactivegas/tree/master/lean) and rewritten
when they change. Every statement that names a Lean declaration is a citation,
and the hosted build resolves each one against the built library
([How to cite this page](#how-to-cite-this-page)).

The substrate (membership, the interpretation of an admitted chain, the vote
machine) has its own page,
[the group substrate and vote machine](kelgroups-vote-machine.md). This page
covers what the economic machine adds to it.

**Law and finite witness.** A claim here rests on one of two kinds of Lean
statement and says which. A **law** is a theorem quantified over every state and
event it names. A **finite witness** is a definition evaluated to `true` on a
fixed exhibit, or an elaboration-time check; it shows that one case behaves as
described and says nothing about any other.
Nothing on this page claims the model complete: what a theorem does not state is
not claimed.

## State

The economic payload `lean:State` has six fields:

| field | contents |
| --- | --- |
| `lean:State.conti` | credit accounts, one entry per key, read by `lean:bal` (an absent key reads zero) |
| `lean:State.casse` | cash boxes, one entry per key |
| `lean:State.collections` | open purchase collections (`lean:Collection`) holding escrow |
| `lean:State.votes` | the vote payload (`lean:KelGroups.Vote.VoteState`): open questions and an append-only closure log |
| `lean:State.bindings` | the target each open bound question will authorize |
| `lean:State.live` | unspent authorizations (`lean:LiveAuth`) minted by closed bound questions, at most one for each purchase and each share |

**Where membership lives.** The payload holds no membership. The members and
admins of a group are kelgroups' replay of its admitted chain
(`lean:KelGroups.Sovereign.replay`), and the economic rules read them through
`lean:KelGroups.GroupView`, a read-only view computed from that roster. An
application fold (`lean:KelGroups.IntegratedAppFold`) and the consequences of a
membership change (`lean:KelGroups.BaseHook`) take views and return payload, so
neither can return a member list.

A collection `lean:Collection` carries its id, its referente (the responsible key),
a flag `lean:Collection.permitted` that closure permission was granted, and two pledge
lists: `lean:Collection.accepted` (money already moved to the collection) and
`lean:Collection.pending` (offers not yet accepted). A pledge `lean:Pledge` is a bare
pair of a user and an amount; it carries no product (see "Whom a group buys
from, and what"). What the referente pledges in their own collection is accepted as
they sign it, since nobody else would accept it; everybody else's waits for them
(`lean:placePledge`, `lean:placePledge_own`,
`lean:placePledge_other`). Balances are plain integers. The money a collection holds is the sum
of both lists (`lean:escrowOf`), and across all collections `lean:escrowSum`.

**Balance facts.**

- A zero balance for an absent key is what `lean:bal` returns.
  `lean:Reactivegas.absorbConto` is a bump, not an erase, so a departed member's
  entry survives at zero: `lean:bump` appends an entry when the key is absent.
  Adding a member creates no entry at all.
- The common fund is the `lean:State.conti` balance at the reserved key `lean:comuneId`
  (`lean:comuneBal`). It is never a field of `lean:State`. The empty
  payload `lean:State.empty` has no accounts, no collections, no questions.
- **Stall.** `lean:stalled` holds when the common fund is negative. While stalled,
  `lean:step` refuses `lean:AppEvent.withdraw`, `lean:AppEvent.pledge`, `lean:AppEvent.acceptPledge` and
  `lean:AppEvent.closePurchase`, for as long as the fund is below zero. A donation
  (`lean:AppEvent.donate`), which any member makes from their own account, raises it, and
  so can a membership change that moves a
  positive account or a negative cash box into it. No membership action is held
  back: a leave, a removal and a
  revocation succeed with a negative fund. `lean:AppEvent.failPurchase`,
  `lean:AppEvent.refusePledge` and `lean:AppEvent.correctPledge` have no stall
  condition. `lean:AppEvent.backdonate` has none of its own; its affordability
  guard refuses it.

**Founding a group.** There is no founding state written by hand. A group starts
as the empty chain with the empty payload (`lean:KelGroups.emptyState`), and its
first action is the founding one, which makes its creator the only member and an
admin.

## Naming, and the common fund

The economic rules keep accounts under string keys; kelgroups knows members by
identity. The naming is a parameter of the production step. Two facts about it
are not proved: they are premises of the theorems that rest on them, and only of
those.

- `lean:Reactivegas.ComuneNotAnIdentity`: no identity is named with the common
  fund's key. Under it no member is the fund
  (`lean:Reactivegas.member_ne_comune`, law). Without it a member can end with a
  negative account by production steps: finite witness
  `lean:Reactivegas.ContractTests.fundNamedMember`, a history under a naming
  that breaks the premise, checked at elaboration time.
- The naming gives different identities different keys (injectivity). Under it
  the view lists each member once
  (`lean:KelGroups.history_view_listed_once`, law).
- Both together: along a production history, an accepted backdonation raises
  each listed member's account by the share and lowers the fund by the share
  times the number listed
  (`lean:Reactivegas.backdonation_pays_each_member_one_share`, law).

**Where they are met.** An identity is the digest of its own inception, 44
characters; the fund's key is the word comune. In kelgroups at the pinned
revision, the function host of `lib/KelGroups/Kel.hs` refuses an inception whose
digest is not its own or whose prefix is not that digest; replaying stored logs
goes through the same function; and admission takes a signer only if hosted, and
an added identity only if made for the group. The released program uses the
identifier from the admitted chain, unchanged, as the account key, never a
display name, and keeps the common fund at the key comune, which no digest can
equal
([Money.hs](https://github.com/paolino/reactivegas/blob/master/coordinator/src/Reactivegas/Money.hs)).
Signatures and the links of the logs are kelgroups' checks, which the program
gets by admitting through kelgroups.

## Events

**Economic events.** `lean:Event` has 14 constructors, each carrying its author. The
application surface `lean:AppEvent` has 18: the same 14 without an author field (the
signer arrives from the fold) and four vote constructors, `lean:AppEvent.openQuestion`,
`lean:AppEvent.cast`, `lean:AppEvent.renounce` and `lean:AppEvent.openBound`. The 14 are:

| economic | application | effect |
| --- | --- | --- |
| `lean:Event.openPurchase` | `lean:AppEvent.openPurchase` | open a collection |
| `lean:Event.grantPermission` | `lean:AppEvent.grantPermission` | set the permission flag |
| `lean:Event.denyPermission` | `lean:AppEvent.denyPermission` | dissolve a collection, refunding every pledge |
| `lean:Event.deposit` | `lean:AppEvent.deposit` | credit a member and the signer's cash box |
| `lean:Event.withdraw` | `lean:AppEvent.withdraw` | debit a member and the signer's cash box |
| `lean:Event.transferCassa` | `lean:AppEvent.transferCassa` | move cash between two responsabili |
| `lean:Event.donate` | `lean:AppEvent.donate` | a member gives from their account to the common fund |
| `lean:Event.backdonate` | `lean:AppEvent.backdonate` | share the common fund equally among members |
| `lean:Event.pledge` | `lean:AppEvent.pledge` | escrow a member's money in a collection |
| `lean:Event.acceptPledge` | `lean:AppEvent.acceptPledge` | move a pledge from pending to accepted |
| `lean:Event.refusePledge` | `lean:AppEvent.refusePledge` | refund a pledge: one that waits, or the referente's own |
| `lean:Event.correctPledge` | `lean:AppEvent.correctPledge` | change or withdraw a pledge |
| `lean:Event.closePurchase` | `lean:AppEvent.closePurchase` | spend the referente's cash box, dissolve the collection |
| `lean:Event.failPurchase` | `lean:AppEvent.failPurchase` | refund every pledge, dissolve the collection |

**Membership is not an economic event.** `lean:Event` and `lean:AppEvent` have no
constructor that adds or removes a member, or grants or revokes a role: those are
kelgroups actions (see the substrate page). An addition is one admin's
signature; a removal, a grant and a revocation are proposed and then approved by
a majority of the admins.

**How an event sits in the log.** A kelgroups application action carries a
number. `lean:Reactivegas.encodeEvent` and `lean:Reactivegas.decodeEvent` read an
application event from it, and reading back what was written is proved
(`lean:Reactivegas.decodeEvent_encodeEvent`, law). The number belongs to the
model: it exists so that the reading inside the production step is total. It is
not a wire format and binds neither the coordinator nor a client.

## The transition and who may sign

There are two layers. The economic core `lean:step` takes the view, the state, the
signer, an application event and a backdonation veto (`lean:BackdonateAuth`), and
returns the next state or nothing; `lean:stepEvent` gives the same core the 14-event
shape. The production step `lean:Reactivegas.apply` takes kelgroups' action and
is the substrate step (`lean:KelGroups.admitAction`) over
`lean:Reactivegas.integration`: it reads the event, adds the spending of
authorizations described under "Votes" and runs the consequences of what happens
to the group. It returns nothing exactly when the server refuses the action. The
server reads nothing of an application event, so one the money rules refuse is in
the chain and counts for nothing
(`lean:KelGroups.refused_event_counts_nothing`, law).

A member who writes with the program does not send what the rules refuse:
`lean:Reactivegas.written` is the production step kept only when the action
counts. The stored histories, the integrated and vote corpora and the simulator's
driver take their steps that way, all but one history made to show what is recorded and counts for
nothing ([MoneyRecorded.lean](https://github.com/paolino/reactivegas/blob/master/lean/MoneyRecorded.lean)).

The guards of `lean:step`, per event. A responsabile is an admin who has not
gone silent (`lean:isResponsabile`); what money and cash an admin holds follows
the role, silent or not.

| event | signer and guard |
| --- | --- |
| `lean:AppEvent.openPurchase` | a responsabile; the collection id is not in use (`lean:Reactivegas.step_open_inv`) |
| `lean:AppEvent.grantPermission` | the collection exists; a responsabile (`lean:step_grant_inv`); at the root also an unspent positive authorization for it |
| `lean:AppEvent.denyPermission` | the collection exists; a responsabile (`lean:step_deny_inv`); at the root a responsabile and an unspent negative authorization for it |
| `lean:AppEvent.deposit` | a responsabile; the user is a member other than the signer; amount above zero (`lean:Reactivegas.step_deposit_inv`) |
| `lean:AppEvent.withdraw` | a responsabile; the user is a member other than the signer; amount above zero; the user's balance covers it; not stalled (`lean:Reactivegas.step_withdraw_inv`) |
| `lean:AppEvent.transferCassa` | a responsabile; cash comes from a different admin, silent or not; amount above zero (`lean:Reactivegas.step_transferCassa_inv`) |
| `lean:AppEvent.donate` | a member, from their own account; amount above zero; balance covers it (`lean:Reactivegas.step_donate_inv`) |
| `lean:AppEvent.backdonate` | a responsabile; share above zero; the common fund covers share times member count; the veto callback agrees (`lean:Reactivegas.step_backdonate_inv`); at the root also an unspent positive authorization for exactly that share |
| `lean:AppEvent.pledge` | **the pledging member** (the signer is the user); the user is a member without a pledge in this collection; amount above zero; balance covers it; not stalled (`lean:step_pledge_inv`, `lean:pledge_signed_by_owner`) |
| `lean:AppEvent.acceptPledge` | a responsabile who is the collection's referente; the pledge is pending; not stalled (`lean:step_accept_inv`) |
| `lean:AppEvent.refusePledge` | a responsabile who is the referente; the pledge is pending, or it is the referente's own (`lean:step_refuse_inv`) |
| `lean:AppEvent.correctPledge` | see below (`lean:step_correct_cases`) |
| `lean:AppEvent.closePurchase` | a responsabile who is the referente; permission granted; no pending pledge; not stalled (`lean:step_close_inv`) |
| `lean:AppEvent.failPurchase` | a responsabile who is the referente; no pending pledge (`lean:step_fail_inv`) |

**Correcting a pledge.** A pledge is signed by the member it belongs to, and
that member alone corrects a pending one: with a new amount, or with zero to
withdraw it, which removes the row and returns the money
(`lean:pending_correction_by_owner`, `lean:pending_withdrawal_removes_row`); where
the pending pledges hold one row per member, none of theirs is left
(`lean:pending_withdrawal_leaves_no_row`). After the referente accepts it, only the
referente may correct it (`lean:accepted_correction_by_referente`). In both cases the
new amount is at least zero and the user's balance must cover the difference. A
correction with no row to correct is refused (`lean:correction_without_row_refused`).
All of these are laws.

**Authorization as a statement.** `lean:authorizedStep` says what the role check of
every event is, and `lean:step_authorized` proves that every successful
`lean:stepEvent` satisfies it (law). The predicate speaks of the author alone (the
role; for a pledge and a correction, that the author may be the pledging member):
membership and argument guards are in `lean:step` and its inversion theorems above.

## Routes and the consequences of a membership change

**Route classifier.** `lean:Reactivegas.Composition.route` classifies each of the 14
economic events by the producer that decides it: 11 are `lean:Reactivegas.Composition.Route.direct` (the economic machine
alone) and 3 are `lean:Reactivegas.Composition.Route.appDecided` (`lean:Event.grantPermission`,
`lean:Event.denyPermission`, `lean:Event.backdonate`). An independent
classifier, `lean:Reactivegas.Composition.voteDerived`, is true on exactly the
app-decided three (`lean:Reactivegas.Composition.voteDerived_iff_not_direct`, law).
The production step does not consult the classifier: it dispatches on the event
constructor itself. A finite witness evaluates the classifier on the three app-decided
events and on a donation (`lean:CompositionTests.checkB9_classifier`).

**The consequences.** Everything that happens to the group runs its money and
vote consequences in the step that extends the chain, from the views before and
after, in `lean:Reactivegas.baseHook`. The money part,
`lean:Reactivegas.economicCleanup`, is exhaustive over the
`lean:KelGroups.BaseChange` constructors, so a new one stops compilation. It
returns a state for every change, whatever the common fund holds. Money follows
the admin role, silent or not:

- `lean:KelGroups.BaseChange.memberRemoved` (a removal or a leave): when the
  leaver held admin, `lean:Reactivegas.windUpAdmin`; then
  `lean:Reactivegas.absorbConto` moves the leaver's account to the common fund.
  The leaver's own open questions are closed negatively
  (`lean:KelGroups.Vote.closeProposerQuestions`) before the sweep.
- `lean:KelGroups.BaseChange.adminRevoked`: `lean:Reactivegas.windUpAdmin`.
- `lean:KelGroups.BaseChange.memberAdded`,
  `lean:KelGroups.BaseChange.adminGranted`,
  `lean:KelGroups.BaseChange.wentSilent`,
  `lean:KelGroups.BaseChange.cameBack` and
  `lean:KelGroups.BaseChange.configured`: no money moves. A returning member
  finds what the payload holds for their key.

`lean:Reactivegas.windUpAdmin` cancels the key's open collections, refunds every
pledge they held (`lean:stripCollections` and `lean:refundAll`), and sets the key's
cash box to zero while debiting the common fund's account by the amount the box held
(the common fund falls by a positive box and rises by a negative one; it may go
further below zero). A removal or a leave does not touch the leaver's pledges in
collections that stay open: they remain in escrow, and a later refund or correction
goes to the common fund while their maker is not a member
(`lean:payee`). So no account of somebody who is not a member holds
anything (`lean:Reactivegas.history_strangers_hold_nothing`, law over production
histories), and, when the common fund's key is nobody's identifier, the accounts of
the members, the common fund and the escrow add up to the cash
(`lean:Reactivegas.history_shown_adds_up`, law). After the wind-up no open
collection has that key as referente (`lean:governance_enacts_windUpAdmin`, law).
The ballots of a silent admin who loses the role or leaves are dropped
(`lean:Reactivegas.quietVotes`). After every happening, every open question is
judged against the admins who count in it and the threshold that follow, so a
question can close because who votes changed and no ballot was cast (finite witness
`lean:Reactivegas.base_change_can_close_without_ballot`).

## Votes

The vote machine (`lean:KelGroups.Vote.applyVoteEventChecked`) is described on the
substrate page. Vote events reach it through one door: `lean:Reactivegas.appFold`
sends `lean:AppEvent.openQuestion`, `lean:AppEvent.cast`, `lean:AppEvent.renounce` and
`lean:AppEvent.openBound` to `lean:Reactivegas.voteApply`; bare `lean:step` refuses all four.

**A question opens with zero approvals.** `lean:KelGroups.Vote.effectedState` opens a
question with empty tallies: the proposer's opening is not an assent.

**Closure effects.** In the production step, grant, deny and backdonate take their
economic effect only from a closed vote.

1. `lean:AppEvent.openBound` opens a question and records, before any ballot exists,
   the one thing its closure can authorize (`lean:EconomicTarget`):
   `lean:EconomicTarget.permission` fixes a collection identity;
   `lean:EconomicTarget.backdonation` fixes the per-member share itself. `lean:Reactivegas.bindable`
   requires a fresh question id (neither open nor ever closed) and, for permission,
   a present collection; for backdonation, a share above zero. The question must
   be one put to the admins together: one addressed to a single person cannot be
   bound.
2. When a bound question closes, by a ballot or by the consequences of a
   membership change, `lean:Reactivegas.syncAuth` mints one
   `lean:LiveAuth` carrying the record's question id, its verdict and the bound target.
   When the votes decided the question (`lean:Reactivegas.votesDecided`: they
   reached the threshold either way, also because a silent admin stopped
   counting), it replaces the unspent one for the same target. A question closed
   without them, withdrawn or left by an asker who goes, replaces nothing: its
   authorization is held only when there is none for that target
   (`lean:Reactivegas.Composition.syncAuth_about` and
   `lean:Reactivegas.Composition.syncAuth_keeps_unvoted`, laws). No production
   history holds two (`lean:Reactivegas.Composition.oneAnswerPerThing_of_history`,
   law). A spent authorization is not in the list: what it did stays done. A
   question still open replaces nothing.
3. `lean:AppEvent.grantPermission`, `lean:AppEvent.denyPermission` and `lean:AppEvent.backdonate`
   each spend one unspent authorization for their exact target under the verdict
   they need, atomically with the economic effect (`lean:Reactivegas.spendThen`,
   `lean:Reactivegas.denyByClosure`), and are refused without one:
   `lean:Reactivegas.Composition.apply_grant_spends`,
   `lean:Reactivegas.Composition.apply_deny_spends` and
   `lean:Reactivegas.Composition.apply_backdonate_spends` (laws). A
   `lean:AppEvent.denyPermission` also needs the no to be one the votes decided
   (`lean:Reactivegas.votedNo`, `lean:Reactivegas.Composition.deny_needs_votes`, law),
   and with one it always goes through
   (`lean:Reactivegas.Composition.voted_no_refunds`, law). The backdonation
   veto `lean:BackdonateAuth` is consulted after the spend and can only refuse.
4. Every unspent authorization of a production history is backed by a record in
   the closure log with the same question and verdict
   (`lean:Reactivegas.Composition.liveBacked_of_history`, law), so a state holding
   an authorization with no such record is in no production history
   (`lean:Reactivegas.ProductionHistory`). `lean:Reactivegas.pruneAuth` drops bindings and
   authorizations whose collection left, so a reused collection id inherits none
   (`lean:Reactivegas.Composition.authTargetsPresent_of_history`, law).

**Lifecycle.** A renounce by the proposer, and the proposer's departure from the
group, close the question negatively: the closure cause is
`lean:KelGroups.Vote.ClosureCause.renounced` or
`lean:KelGroups.Vote.ClosureCause.proposerDeparted`, the record keeps the question as
it stood, and the verdict is `lean:KelGroups.Vote.Verdict.negative`. Such a closure
decides nothing. The authorization it leaves cannot be spent, so the collection stands
with its pledges, its referente can cancel it, and the question can be asked again.

**A no of the votes.** Where the votes refuse a question bound to the
permission of a collection that is still present,
the escrow refunds when the negative authorization that closure mints is spent by
`lean:AppEvent.denyPermission`: the closure mints it
(`lean:Reactivegas.Composition.apply_mints_negative`), nothing but spending it, the
collection's departure or the votes deciding another question about the same
collection removes it (`lean:Reactivegas.Composition.apply_keeps_negative`),
spending it refunds every pledge to whoever made it, or to the common fund once
they are not a member
(`lean:Reactivegas.Composition.spend_refunds`, `lean:Reactivegas.Composition.apply_deny_refunds`),
and so no negative authorization for a permission is stranded before the votes
give a later answer about the collection
(`lean:Reactivegas.Composition.noStranding_of_history`), all laws. A negative
closure of a question bound to a backdonation share also mints an authorization,
which no event spends and pruning keeps (`lean:Reactivegas.pruneAuth`): it stays
in the list, authorizes nothing and holds no money. The two closures
themselves are finite witnesses (`lean:Reactivegas.Lifecycle.l1_holds` to
`lean:Reactivegas.Lifecycle.l6b_holds`), each paired with a mutant that the same check rejects (the theorems of
the same module whose names end in caught).

**Two refusals.** A renounce by a responsabile who is not the proposer
(`lean:KelGroups.Vote.VoteError.notProposer`) and a ballot on a permission question by a
responsabile who is not its named designee (`lean:KelGroups.Vote.VoteError.notDesignee`; a
permission question is one addressed to a single person, never one bound to money)
are refused by `lean:KelGroups.Vote.validateVoteEvent`, in the order not-responsabile,
question-not-found, then identity. A refused vote event is inert: the state-returning vote step gives back the
payload it was handed (`lean:KelGroups.Vote.inadmissible_is_noop`, law), the checked
step returns the error, and the production step records the event and counts it
for nothing (`lean:KelGroups.refused_event_counts_nothing`, law). The refusals leave the fold
as it was (`lean:Reactivegas.Lifecycle.refusal_fold_inert`, finite witness; the refusals
themselves: `lean:Reactivegas.Lifecycle.r1_holds`, `lean:Reactivegas.Lifecycle.r2_holds`,
`lean:Reactivegas.Lifecycle.order_holds`).

**No question is dropped.** Every question open before an admitted action is,
after it, still open or named by a closure record
(`lean:Reactivegas.Composition.apply_retains_open_questions`, law). The vote machine
writes the closure log only by appending to it.

**Threshold.** The vote machine takes its threshold as a parameter, never a
constant: `lean:KelGroups.Vote.Threshold` is a function from the number of present
responsabili to the required count, and `lean:KelGroups.Vote.verdictOf` and
`lean:KelGroups.Vote.sweepClosures` each take one explicitly. The production step
takes it from the group's own settings: the count of the rule the group was
founded with, or last configured with
(`lean:KelGroups.Sovereign.ThresholdRule.count`). There is no default, and two
corpora founded with different rules show the same votes ending differently.
Membership changes do not use it: they take a majority of the admins.

## Laws

Each entry gives the story, then what Lean proves. All of these are laws.

**Across membership changes** (every state a production history reaches,
`lean:Reactivegas.ProductionHistory`):

- **Money is conserved** (`lean:Reactivegas.history_conservation`): cash boxes
  minus accounts minus escrow is zero.
- **No member account goes negative**
  (`lean:Reactivegas.member_accounts_never_negative`, under the premise on the
  naming above; no account other than the common fund is negative even without
  it, `lean:Reactivegas.history_accounts_never_negative`).

**Over the 14-event vocabulary and** `lean:stepEvent`, under one view:

- **Only entitled actors act** (`lean:step_authorized`): every successful event is signed
  by a responsabile, except a pledge, which is signed by the pledging member
  (`lean:pledge_signed_by_owner`), and a correction, signed by that member or a
  responsabile.
- **Closure needs permission** (`lean:close_permission_to_close`): a successful close
  finds the permission flag set and no pending pledge (`lean:permissionToClose`).
  At the root the flag comes from a closed vote, not from one responsabile's
  signature (see "Votes").
- **Escrow at pledge** (`lean:pledge_escrow_debit`): the user's balance drops by
  exactly the amount and the collection holds a pending pledge of that amount for
  the user (`lean:escrowHeld`).
- **Closure spends the referente's cash box** (`lean:close_spends_referente`): the
  referente's cash box falls by the accepted pledges' total. A close needs no
  pending pledge, so that is the collection's whole escrow.
- **Double entry** (`lean:deposit_double_entry`, `lean:withdraw_double_entry`): a deposit or
  withdrawal moves the user's account and the signer's cash box by the same
  amount (`lean:doubleEntry`).
- **Conservation** (`lean:conservation_preserved`): every one of the 14 events
  preserves `lean:conservation`, the sum of cash boxes minus the sum of accounts minus
  the escrow of open collections being zero.
- **Solvency** (`lean:solvent_init`, `lean:solvent_preserved`, `lean:reach_solvent`,
  `lean:not_insolvent_of_reach`): no member's account goes below zero along any
  execution of `lean:Reach` (a fixed view in which the fund's key is not a member). The common fund may go negative, which is
  the stall, and is not insolvency (`lean:solvent`, `lean:insolvent`).
- **One pledge per member per collection** (`lean:uniquePledges`): a pledge by a
  member who already has one in the collection is refused
  (`lean:pledge_rejected_when_member`), and an accepted pledge keeps the property
  (`lean:pledge_preserves_allUnique`).

## Corpora

Three frozen corpora under `lean/corpus/` carry the model to other languages. The
exporter executable `corpusExport` is their sole writer; nothing else produces the
files.

| corpus | what it holds | what checks it |
| --- | --- | --- |
| economic | the seed traces of `lean:seedCorpus`: signed economic events through `lean:step` with their refusals | emitted again and compared byte for byte; read back and compared element by element with the live traces; key sets checked |
| integrated | `lean:Reactivegas.emitIntegratedCorpus`: signed actions through `lean:Reactivegas.apply`, with membership changes and their consequences | the same, plus the finite witness `lean:Reactivegas.checkIntegratedCorpus`, which replays the corpus and requires nine corrupted variants and every single flipped acceptance to fail |
| vote | `lean:Reactivegas.emitVoteCorpus`: vote events through the production step, with the refusal identity of each refused vote event, once for each of two founding threshold rules; a sidecar binds both files and states the backdonation veto | the same, plus the sidecar rules, the digest of the source inputs and a coverage check over the constructors of the vote vocabulary (`lean:Reactivegas.voteCorpusCoversDiscovered`) |

The hosted build re-verifies them in the step that runs `just lean-corpus-verify`:
re-emission compared with the committed files, their checksums, the live-binding
check, the key-set checks and [verify-vote-corpus](https://github.com/paolino/reactivegas/blob/master/scripts/verify-vote-corpus). Each is evidence
about a fixed exhibit, not a law.

**Finite-history validation.** `lean:Reactivegas.historyRefusal` validates one supplied
history of `lean:Reactivegas.apply` steps: it must start from the empty chain,
and every stored step must be what the step recomputes. A stored step says whether
the action counted and which membership changes it brought. Counting is not
recording: an action that is recorded and counts for nothing still grows the stored
chain and keeps its changes, such as a member heard again. Every aggregate of a
validated history is a production history
(`lean:Reactivegas.validated_is_production`, law).
`lean:Reactivegas.writerHistoryRefusal` does the same for a history of a writer's
steps (`lean:Reactivegas.writer_history_is_production`, law).
`lean:Reactivegas.traceRefusal` does the same for a supplied trace of
`lean:stepEvent` steps under one view. Each validates one history and decides nothing
about reachability: no bridge from a validated trace to `lean:Reach` is claimed, and
a state without a validated history is not thereby unreachable. The committed vote
corpora are validated as writer's histories inside [verify-vote-corpus](https://github.com/paolino/reactivegas/blob/master/scripts/verify-vote-corpus), each
under its founding rule, and planted defects (a changed post-state, a flipped
acceptance, a non-genesis start) must each be refused for their own reason. The elaboration-time fixtures are `lean:Reactivegas.fhHistory` and its
neighbours in the library build.

**Executed witnesses of the membership contract.**
`lean/Reactivegas/ContractTests.lean` runs one scenario per rule of membership
through `lean:Reactivegas.written`, from the empty chain: removal, grant and
revocation, leave, the last-admin guard, addition, silence, the group's
threshold, a refused application event, the three losses under a negative fund, the refusals that stay until a donation
cures the fund, and the naming premise. They are checked at elaboration time and
are finite witnesses, not laws.

## Group closure

`lean:canCloseGroup` states three conjuncts: every member's account is zero, there is
no open collection, every cash box is zero. It is a definition whose only other mention is
its equivalence with a Boolean mirror (`lean:canCloseGroup_corr`). No theorem or event
consumes it, and the model proves nothing about a group closing; closing a group
is not modelled.

## Whom a group buys from, and what

The money does not know what is bought. Beside it the model keeps a second state,
`lean:Reactivegas.Supply.State`: producers, offers, requests, what is known of
each open purchase, and what members said. `lean:Reactivegas.Buying.Buying` is the two together, and
an event is either one of the money or one of these. The one of these that moves money is the
order (`lean:Reactivegas.Buying.BuyingEvent.order`).

| Kept | What it is | Who changes it |
| --- | --- | --- |
| producers | a name, what is said of it, whether it is on the list, the open vote if there is one | before version 5: any member proposes; all the members vote. From version 5 [members say what they think](#members-say-what-they-think-of-a-producer) |
| offers | what a producer sells: goods with price, tax, measure and box, and the terms | any member adds one; nothing changes it afterwards |
| requests | what a member needs, from whom, and who joined with how much | any member asks, joins, leaves; who asked takes it back |
| purchases | the producer, the offer and the request an open purchase is about, and each member's order | the buyer stops and reopens the orders; each member writes their own |
| statements | what a member said of the group, a producer, an offer, a request or a purchase | any member; nothing else depends on them |
| names | what each member says they are called, and what the group is called | each member says their own, an admin says the group's; nothing else depends on them |
| contacts | how each member can be reached outside the group | each member writes their own; nothing else depends on them |
| openings | which purchases were opened, and how many times each name was used | opening a purchase |

**What is proved.**

- What moves the money: an event about producers, offers, requests or whether orders
  are taken leaves every account, cash box, pledge and vote on a purchase as it was;
  one that is of the money does to them what the money rules say; and an order moves
  only the signer's account and their own pledge on that purchase
  (`lean:Reactivegas.Buying.fold_money`, and `lean:Reactivegas.Buying.hook_money` for
  somebody leaving).
- In every state the members can reach, on every open purchase by an offer each has
  pledged what their order comes to, and nothing without one
  (`lean:Reactivegas.Buying.order_is_its_pledge`). Those states are
  `lean:Reactivegas.Buying.Reached`, and a group's history gives no other
  (`lean:Reactivegas.Buying.history_reached`). Somebody who leaves or is removed keeps
  order and pledge, as before.
- With less on the account than the difference, the order is refused
  (`lean:Reactivegas.Buying.short_account_cannot_order`).
- Paying the producer takes from the buyer's cash what the orders cost
  (`lean:Reactivegas.Buying.paying_spends_the_orders`).
- An order keeps what holds of the money: nothing is made or lost
  (`lean:Reactivegas.Buying.order_conserves`), no member's account and no pledge goes
  below zero (`lean:Reactivegas.Buying.order_keeps_solvent`), and each member has one
  pledge on a purchase (`lean:Reactivegas.Buying.order_keeps_one_row`, and in every
  reached state `lean:Reactivegas.Buying.reached_one_row`). The money of every reached
  state is sound (`lean:Reactivegas.Buying.moneySound_order`,
  `lean:Reactivegas.Buying.reached_moneySound`).
- A purchase is opened only from a producer on the list
  (`lean:Reactivegas.Buying.opened_from_the_list`,
  `lean:Reactivegas.Buying.no_purchase_without_producer`). The list is looked at then and
  never again: a producer going off the list leaves the open purchases as they were
  (`lean:Reactivegas.Supply.producers_keep_purchases`,
  `lean:Reactivegas.Supply.votes_keep_purchases`).
- Before version 5, a producer goes on the list, or off it, only with the yes of different members who
  count, more than half of those who do, the one signed last included
  (`lean:Reactivegas.Supply.list_moves_by_majority`,
  `lean:Reactivegas.Supply.listing_is_the_members`),
  and enough yes always move it (`lean:Reactivegas.Supply.enough_yes_moves`). Any member
  may propose and vote (`lean:Reactivegas.Supply.any_member_proposes`,
  `lean:Reactivegas.Supply.any_member_votes`), and being an admin weighs nothing
  (`lean:Reactivegas.Supply.admins_have_no_more_say`). A vote ends once more than
  half of those who count have said yes, or half have said no
  (`lean:Reactivegas.Supply.judge`), so at the latest when all of them have voted
  (`lean:Reactivegas.Supply.everybody_voted_ends`).
- Any member may write an offer, ask for something, join a request or say what they think
  (`lean:Reactivegas.Supply.any_member_offers`, `lean:Reactivegas.Supply.any_member_asks`,
  `lean:Reactivegas.Supply.any_member_joins`, `lean:Reactivegas.Supply.any_member_says`).
- An offer is found by its name as it was written, for ever
  (`lean:Reactivegas.Supply.offer_found_as_written`), and buying by it does not use it up
  (`lean:Reactivegas.Supply.offer_used_again`). What a member says is kept as said
  and does nothing else (`lean:Reactivegas.Supply.saying_only_says`).
- Every member can say what they are called, whatever the others are called
  (`lean:Reactivegas.Supply.can_be_called`): what they said last counts, and nobody else
  can say it for them (`lean:Reactivegas.Supply.called_as_they_say`). Whoever has left
  keeps the name in the history (`lean:Reactivegas.Supply.gone_keep_their_name`). Only an
  admin says what the group is
  called (`lean:Reactivegas.Supply.group_called_by_admins`); and a name changes nothing
  but the name (`lean:Reactivegas.Supply.calling_only_calls`). It proves nothing about who
  somebody is: whoever shows names shows two alike with the first letters of their
  identifiers.
- A purchase can be talked about from its opening on
  (`lean:Reactivegas.Supply.opened_is_talked_about`), also when it is paid or cancelled
  (`lean:Reactivegas.Supply.talked_about_when_over`), and not before
  (`lean:Reactivegas.Supply.not_talked_about_before`). A name can be used again once its
  purchase is over, so what is said is of one opening of that name, and stays with it
  when the name is used again
  (`lean:Reactivegas.Supply.talked_about_when_others_open`).
- Every member can write how they are reached, or nothing
  (`lean:Reactivegas.Supply.can_be_reached`, `lean:Reactivegas.Supply.contacts_taken_away`).
  What they wrote last counts, and nobody else writes it for them
  (`lean:Reactivegas.Supply.reached_as_they_say`); it changes nothing else
  (`lean:Reactivegas.Supply.reaching_only_reaches`). Unlike the name, it goes when they
  leave (`lean:Reactivegas.Supply.gone_are_not_reached`), though the history keeps it as
  it keeps everything. Nothing says it is theirs: that is nowhere checked.
- Nobody writes another member's order (`lean:Reactivegas.Buying.order_is_ones_own`).
- A request is picked up once (`lean:Reactivegas.Supply.picked_up_once`), stays as it was while that purchase is open
  (`lean:Reactivegas.Supply.held_request_untouched`), also when others are opened
  (`lean:Reactivegas.Supply.held_request_survives_opening`), is there again
  as it was when the purchase is called off
  (`lean:Reactivegas.Supply.called_off_gives_it_back`), and is gone when it is paid
  (`lean:Reactivegas.Supply.paid_request_is_gone`). Its name is never used twice
  (`lean:Reactivegas.Supply.used_name_refused`).
- What a quantity costs is the price times the quantity, to the nearest cent
  (`lean:Reactivegas.Supply.cost_is_nearest`).

**An order and its pledge are one thing.** In a purchase opened by an offer, ordering is
one signed action. It puts the member's whole order in place of the one before and moves
the difference between what it comes to and what they had pledged there, from their
account to the purchase or back. The pledge waits for the buyer, who accepts it again
after every change. No lines takes the order away and gives the money back, and an order
that costs nothing has no pledge. It is refused when the account does not cover the
difference, when the common fund is below zero and the order adds money, when the buyer
takes no orders, when the lines do not fit the offer, and when nothing would change.
Nobody pledges a sum by hand there and no amount is corrected, with one exception: the
buyer gives an accepted pledge back. The buyer's own order waits for nobody: it is
accepted as they sign it (`lean:Reactivegas.Buying.own_order_accepted`). Giving it back, like refusing one that waits, takes
the order away with it. A purchase without an offer takes no orders, and its pledges are
as they were.

**The last day to order.** A purchase has the instant from which nobody orders any more,
judged against the time its signer wrote in the action. From then on no order is placed,
changed or taken away, by the buyer neither
(`lean:Reactivegas.Buying.no_order_after_the_last_day`). Where there is no offer, nobody
pledges (`lean:Reactivegas.Buying.no_pledge_after_the_last_day`). Nobody changes, takes back
or refuses what they have there themselves, accepted or not
(`lean:Reactivegas.Buying.no_change_after_the_last_day`,
`lean:Reactivegas.Buying.no_refusing_ones_own_after_the_last_day`): the buyer moves the
day first. What the buyer does with what the others have there goes on
(`lean:Reactivegas.Buying.the_buyer_goes_on`). Only the buyer moves it, only later
(`lean:Reactivegas.Buying.the_last_day_moves_later`) and to an instant still to come, also
once it is over. The day the goods arrive is only said: it changes nothing else
(`lean:Reactivegas.Buying.arriving_only_says`).

Groups that opened a purchase by an offer before this rule did not write that orders are
pledges there; the program reads those openings, and the model does not have them. The
same holds for the rules that came later. A purchase opened before the buyer's own pledge
was accepted at once goes on asking for it until it ends; one opened before there was a
last day to order has none until its buyer says one; and a donation signed before
members gave from their own accounts was cash that an admin had received for the fund,
and stays that.

### A pledge is the most a member pays

This is version 3 of the money rules (`lean:Reactivegas.Buying.pledgeIsTheMost`). A
group has it once its admins adopt it, and until then goes on with the rules above. A
piece of cheese never weighs one kilogram: a member pledges the most they will pay for
it, and has the rest back when the purchase is closed.

```mermaid
flowchart LR
    pledge["Bruno pledges 15.00,<br/>set aside from his account"]
    goods["The piece comes<br/>to 13.40"]
    close["The buyer closes the purchase<br/>and writes 13.40 for Bruno"]
    paid["13.40 leaves the<br/>buyer's cash"]
    back["1.60 is on<br/>Bruno's account"]
    pledge --> goods --> close
    close --> paid
    close --> back
```

- **Closing says what each part came to**
  (`lean:Reactivegas.Buying.BuyingEvent.settle`): one figure for every accepted pledge
  and for nobody else, none below zero and none above the pledge
  (`lean:Reactivegas.Buying.fits`). Closing without the figures is refused
  (`lean:Reactivegas.Buying.no_closing_without_figures`).
- **Nobody pays more than they pledged** (`lean:Reactivegas.Buying.nobody_pays_more`).
  What was said to be spent leaves the buyer's cash, and nothing else does
  (`lean:Reactivegas.Buying.closing_spends_what_was_said`); in the same step the rest of
  each pledge is on the member's account again
  (`lean:Reactivegas.Buying.the_rest_comes_back`). For one who has left it goes to the
  common fund: that is how `lean:Reactivegas.Buying.returned` is written, and no theorem
  says it apart. Who pledged nothing there sees no change
  (`lean:Reactivegas.Buying.others_are_not_touched`).
- **Only the member changes their pledge**, up or down, until the last day to order
  (`lean:Reactivegas.Buying.only_the_member_changes`). One that was accepted then waits
  for the buyer again. Whatever somebody else signs, on a purchase that is still open a
  member has pledged what they had, or nothing
  (`lean:Reactivegas.Buying.nobody_else_touches_a_pledge`).
- It keeps the promises that every version owes
  (`lean:Reactivegas.Buying.pledgeIsTheMost_keeps`).

The conditions for closing are those there have always been: the admins said yes to the
purchase, no pledge waits, and the common fund is not below zero. The admins vote on
doing the purchase, not on its total: pledges go on while they vote, and a change of
one asks for no second vote.

The program refuses three more things from version 3 on, which the model does not have at
all: a purchase opened by an offer without writing that orders are pledges, one without
a last day to order, and a donation in cash. They are the older forms told above, and
only groups that have them already read them.

### The common fund goes back by what each member spent

This is version 4 of the money rules (`lean:Reactivegas.Buying.fundBySpending`). Before
it the admins voted an amount, and every member got the same: who joined yesterday as
much as who had bought for years. Now the whole fund goes back, to each in proportion
to what they spent since it was last shared out.

```mermaid
flowchart LR
    spent["Spent since the last time:<br/>Anna 300.00, Bruno 200.00,<br/>Carla 100.00, Dora nothing"]
    ask["An admin asks:<br/>the fund holds 60.00"]
    vote["The admins vote on<br/>30.00, 20.00 and 10.00"]
    pay["An admin pays:<br/>the fund is empty"]
    again["What is spent from the<br/>asking on counts next time"]
    spent --> ask --> vote --> pay --> again
```

- **What is counted** (`lean:Reactivegas.Buying.spends`) is what each part came to when a
  purchase was paid; nothing else counts. It is counted beside the money under
  every version (`lean:Reactivegas.Buying.counting`), which changes nothing they decide
  (`lean:Reactivegas.Buying.counting_judges_the_same`). So a group that adopts this
  version finds what its members have spent from the beginning
  (`lean:Reactivegas.Buying.counted_once_through_versions` says that each has one count).
  Who leaves is counted no more (`lean:Reactivegas.Buying.who_leaves_is_not_counted`).
- **Asking fixes everything** (`lean:Reactivegas.Buying.asked_spec`). The question holds the
  whole fund and what each member had spent
  (`lean:Reactivegas.Buying.toShare`); nobody writes an amount.
- **Each part** is the fund, times what the member spent, over what all spent, in whole
  cents (`lean:Reactivegas.Buying.partOf`, `lean:Reactivegas.Buying.in_proportion`). The
  parts never pass the fund (`lean:Reactivegas.Buying.parts_fit`), and what is left of it
  is less than a cent for each of them (`lean:Reactivegas.Buying.all_of_it_goes`). Who
  spent more never gets less (`lean:Reactivegas.Buying.more_spent_no_less`), and who
  spent nothing gets nothing (`lean:Reactivegas.Buying.nothing_spent_no_part`).
- **Nothing is paid without the vote** (`lean:Reactivegas.Buying.paid_only_when_agreed`), and
  **the last answer counts** (`lean:Reactivegas.Buying.only_the_last_answer`): once the admins
  have answered a newer question about the fund, yes or no, no older yes is paid.
  A question taken back is no answer (`lean:Reactivegas.Buying.answersNow`). The admins are
  asked one thing at a time (`lean:Reactivegas.Buying.one_question_at_a_time`), so which
  answer is the last is always plain.
- **The fund pays** (`lean:Reactivegas.Buying.the_fund_pays`): each member has their part more
  (`lean:Reactivegas.Buying.each_has_their_part`), and nobody else has
  (`lean:Reactivegas.Buying.others_are_paid_nothing`). The part of who left since the question
  stays in the fund, though they came back
  (`lean:Reactivegas.Buying.who_left_is_paid_nothing`).
- **What was paid for is taken off the count** (`lean:Reactivegas.Buying.each_euro_counts_once`),
  and what was spent after the question is left for the next time. Who left and came back is
  counted from their return, and nothing is taken off that
  (`lean:Reactivegas.Buying.who_came_back_counts_anew`). An answer to a question asked before
  the fund was last shared out pays nothing
  (`lean:Reactivegas.Buying.an_older_round_pays_nothing`,
  `lean:Reactivegas.Buying.older_answers_pay_nothing`).
- **What the rule does not stop.** The count is of what the buyer writes when closing a
  purchase. An admin who writes more than the goods came to spends that much on paper, and
  their part grows. The purchase, its amounts and who closed it are in everybody's
  history, and the admins see every part before they vote.
- **There are no equal shares any more** (`lean:Reactivegas.Buying.no_equal_share`), and the
  older versions do not have this one
  (`lean:Reactivegas.Buying.not_under_older_rules`).
- It keeps the promises that every version owes
  (`lean:Reactivegas.Buying.fundBySpending_keeps`).

### Members say what they think of a producer

This is version 5 of the money rules (`lean:Reactivegas.Buying.opinionsNotVotes`). Before it
the members voted producers onto a list, and nothing took one out of the group's state:
a joke stayed for ever. Now nobody votes on whom the group may buy from.

```mermaid
stateDiagram-v2
    direction LR
    [*] --> written : any member writes it down
    written --> written : a member says what they think
    written --> voting : any member proposes a change
    voting --> written : the admins say yes, and it reads so
    voting --> written : they say no, or it is withdrawn
    written --> [*] : an admin takes it off
    voting --> [*] : an admin takes it off
```

- **A producer is known by a number that is never used again**
  (`lean:Reactivegas.Producers.a_number_is_never_used_again`). Its name is part of what is
  written and can change. Offers, requests and purchases point to the number, and
  nothing that is thought, proposed or voted moves them
  (`lean:Reactivegas.Producers.nothing_else_moves`). Those a group knew under the older
  rules keep the name they had as their identifier, on the list or not.
- **An opinion decides nothing** (`lean:Reactivegas.Producers.an_opinion_decides_nothing`), and
  any producer known can be bought from (`lean:Reactivegas.Producers.known_is_enough`). Each
  member has one of each producer, the last they gave
  (`lean:Reactivegas.Buying.one_opinion_each`), and who leaves takes theirs along
  (`lean:Reactivegas.Producers.who_leaves_says_nothing`). It says which edition of the record it
  was about.
- **What is written changes only by the admins' vote**
  (`lean:Reactivegas.Producers.only_the_admins_change_a_record`), with as many yes as the
  group's own rule asks. Any member may propose; proposing is not a vote. There is one
  change at a time, and its vote ends at the latest when all who count have voted
  (`lean:Reactivegas.Producers.all_voted_ends`).
- **An admin alone takes one off** when nobody is buying from it
  (`lean:Reactivegas.Producers.an_admin_can_take_it_off`), and nothing of it is left: its record,
  what was thought of it, its offers, the requests for it and what was said about it
  (`lean:Reactivegas.Producers.nothing_is_left`). Nobody else can
  (`lean:Reactivegas.Producers.nobody_else_takes_off`). Open purchases go on whatever happens
  (`lean:Reactivegas.Producers.purchases_go_on`).
- **No money moves** by any of it (`lean:Reactivegas.Buying.producers_move_no_money`).
- **The members' vote on the list is gone** (`lean:Reactivegas.Buying.no_vote_on_a_list`), and
  the older versions know nothing of this
  (`lean:Reactivegas.Buying.opinions_not_under_older_rules`).
- It keeps the promises that every version owes
  (`lean:Reactivegas.Buying.opinionsNotVotes_keeps`).

**What stays outside.** Boxes, minimums and transport are written in the offer and
shown; no rule stops a purchase that misses them. What arrived, and prices that
change with the quantity, are not modelled
([#188](https://github.com/paolino/reactivegas/issues/188)).

## What is not implemented

Nothing that has landed on `master` is described above as pending. What is
absent:

- **Group closure as an event** and any theorem about it (`lean:canCloseGroup` is an
  unused definition).
- **A backdonation policy.** `lean:BackdonateAuth` is a veto only; the model supplies
  no product policy for it, and the probe `lean:Reactivegas.probeAuth` refuses
  everything.
- **A vote threshold default** (see "Threshold").
- **What arrived**, and prices that change with the quantity (previous section).
- **A bridge from a validated trace to `lean:Reach`** (see "Finite-history
  validation").

## Verifying

```sh
just lean                      # lake build, axiom, mirror and coverage checks
just design-citations          # every citation here resolves, none is missing
just design-citations-controls # the check is red for each defect it names
```

## How to cite this page

**Citation.** A citation is a code span made of the prefix lean: and the full
name of a declaration of the Lean library, for example `lean:KelGroups.GroupView`.
Some names have no namespace: the economic payload is `lean:State`, its event
vocabulary is `lean:Event`, and the transition is `lean:step`. The sealed production
root is `lean:Reactivegas.apply`. Cite by name; a line number is never a citation.

**What resolves.** `scripts/design-citations/check` imports every Lean module it
finds under `lean/` and asks the resulting Lean environment. A name resolves when
it is a declaration an author wrote in those modules, or in a module of the pinned
kelgroups membership model (the Sovereign modules) that they import: private
declarations, compiler-internal names, recursors and the eliminators Lean
derives for every inductive type do not count. Run it with `just design-citations`
after `just lean`; the hosted build runs it right after the Lean build.

**When a code span names a declaration.** Every code span that does not start
with the prefix is read as code, and a declaration it names must be cited instead.
The rule: take the identifier tokens of the span (each maximal run of identifier
characters and dots, and each dot-separated component of such a run); a token
names a declaration when it equals a trailing run of the components of some
declaration's name. The span is then refused, wherever the token sits: alone,
inside an expression, or after a variable and a dot. A bare field name or a bare
function name in code font is therefore refused, and is cited with its full name
instead, for example `lean:State.conti`. Lean decides, from the environment; no list is
kept. A word that happens to be a declaration name is written in plain text when
it is meant as a word.

**What the check refuses.** An unresolved citation; a code span that names a
declaration without the prefix; the prefix followed by a name outside a code
span; a fenced block tagged lean; a record that carries no citation; and a Lean
library that cannot be imported (not built, or a module missing). Each refusal
names the file, the line and the span, and the exit status is non-zero. Fenced
blocks of other kinds are not scanned and hold no declaration names.

**Controls.** `just design-citations-controls` builds each refusal from the record
itself in a throwaway copy (an unbuilt Lean tree, a renamed citation, a citation
written once more without the prefix, a record with no citation, a directory
with no page) and requires the checker to be red for that reason and green on
the real pages. The hosted build runs it beside the check.

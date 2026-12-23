# The group substrate and vote machine

This page describes what the economic machine sits on: who belongs to a group,
how a log of admitted actions is read, and the vote machine. The economic machine
has its own page, [the reactivegas state machine](state-machine.md), which also
explains the citation convention used here: every code span that starts with the
prefix lean: names a declaration of the built Lean library and is resolved by the
hosted build, and a code span naming a declaration without the prefix is refused.

The substrate has two sources.

- **Membership is kelgroups'.** The model imports it from the
  [kelgroups](https://github.com/paolino/kelgroups) repository at a pinned
  revision (`abe36481137aa0635c8415962603a0f1e2163193`, directory
  `lean/KelGroups/Sovereign`). It is not restated here or in this repository's
  Lean.
- **The interpretation of a log and the vote machine are this repository's**,
  under
  [`lean/GroupContract`](https://github.com/paolino/reactivegas/tree/master/lean/GroupContract).

This page describes the Lean model only and makes no claim about its
correspondence with any Haskell implementation. Claims say whether they rest on a
**law** (a theorem quantified over every state and event it names) or a **finite
witness** (a definition evaluated to `true` on one exhibit, or an
elaboration-time check). A witness shows one case.

## Who is a member

A member signs their own actions, each in their own log. A group action
(`lean:KelGroups.Sovereign.Action`) names its signer and its group, links into
the signer's log and into the group chain, and carries a payload
(`lean:KelGroups.Sovereign.Payload`). kelgroups decides which actions enter the
group chain. Who is a member and who is an admin is the replay of that chain
(`lean:KelGroups.Sovereign.roster`); nothing else stores or decides it. There is
no membership vote, no proposal and no pending membership store.

An action other than the founding one needs a signer who is a member
(`lean:KelGroups.Sovereign.Admissible`), and every action passes the core rules
(`lean:KelGroups.Sovereign.membershipOk`):

| payload | signed by | required | effect on the roster |
| --- | --- | --- | --- |
| `lean:KelGroups.Sovereign.Payload.genesis` | the creator | an empty chain, and the group identifier is the digest of the action itself | the creator is the only member and an admin |
| `lean:KelGroups.Sovereign.Payload.add` | an admin | the identity is not a member and its log is hosted | a member |
| `lean:KelGroups.Sovereign.Payload.remove` | an admin | the identity is a member | leaves both lists |
| `lean:KelGroups.Sovereign.Payload.grant` | an admin | a member who is not an admin | an admin |
| `lean:KelGroups.Sovereign.Payload.revoke` | an admin | an admin | a member without the role |
| `lean:KelGroups.Sovereign.Payload.leave` | the member who leaves | nothing further | leaves both lists |
| `lean:KelGroups.Sovereign.Payload.app` | a member | nothing further | none |

**Last admin.** No admitted action leaves members without an admin
(`lean:KelGroups.Sovereign.guardOk`; law over reachable states,
`lean:KelGroups.Sovereign.admin_guard`). So the last admin cannot leave, be
removed or be revoked while other members remain. When nobody else is left, the
last member may leave, and the group is empty.

Further laws of kelgroups: an action by a non-member of a founded group is
refused (`lean:KelGroups.Sovereign.nonmember_refused`); a key becomes a member
only by an addition or by founding
(`lean:KelGroups.Sovereign.member_gained_only_by_add`); add, remove, grant and
revoke are admitted only under an admin's signature
(`lean:KelGroups.Sovereign.admitted_admin_signer`); a leave removes its signer
and nobody else (`lean:KelGroups.Sovereign.leave_only_signer`).

## Reading a chain

The application's state is a function of the chain. A state
(`lean:KelGroups.GroupState`) is the admitted chain
(`lean:KelGroups.GroupState.chain`) and the application payload it gives
(`lean:KelGroups.GroupState.appFold`, a type parameter). The roster is not a
field.

Rules that read membership read a view (`lean:KelGroups.GroupView`): the member
keys and the admin keys, computed from the roster under the application's naming
of identities (`lean:KelGroups.groupView`, `lean:KelGroups.rosterView`).
`lean:KelGroups.GroupView.isAdmin` is the one notion of responsabile: listed as
an admin and a member.

An application supplies a bundle (`lean:KelGroups.Integration`): the naming of
identities, the reading of an application action's data, the initial payload, its
own rules (`lean:KelGroups.IntegratedAppFold`) and the consequences of a
membership change (`lean:KelGroups.BaseHook`).

**One step.** `lean:KelGroups.admitAction` returns nothing when kelgroups'
signer and membership rules refuse the action (`lean:KelGroups.Admits`), and then
nothing changes. Otherwise `lean:KelGroups.interpret` extends the chain and says
what the action did (`lean:KelGroups.Outcome`):

- A membership action is one change (`lean:KelGroups.BaseChange`): a member added
  or removed, an admin granted or revoked. A leave is the removal of its signer
  and the founding action the addition of its creator. The consequences run in
  the same step, on the views before and after
  (`lean:KelGroups.membership_action_runs_hook`, law). Their type returns a
  payload, so they have no way to refuse the change.
- An application action is offered to the application's rules. When they take it
  the payload is replaced by their result, which may equal the old one; when they
  refuse it, or cannot read its data, the chain still grows and the payload is as
  it was
  (`lean:KelGroups.refused_application_event`,
  `lean:KelGroups.unreadable_application_event`; laws). It never changes the
  roster (`lean:KelGroups.application_event_keeps_roster`, law).

**What the step does not check.** kelgroups admits an action when its signature
verifies, it follows the tip of the signer's log and the head of the group chain,
and the signer and membership rules accept it. The step of this model checks only
the signer and membership rules. With the other three given, and with the hosting
and the group chain of one kelgroups state, it accepts exactly what kelgroups admits
(`lean:KelGroups.admits_iff_admissible`,
`lean:KelGroups.admitAction_isSome_iff_admissible`; laws), and every chain
kelgroups can reach is a history of this model
(`lean:KelGroups.history_of_reachable`, law).

**Histories.** `lean:KelGroups.History` is what admitted actions reach from the
empty chain. Along a history the roster lists a member, and an admin, once
(`lean:KelGroups.history_listed_once`), and keeps an admin while it has members
(`lean:KelGroups.history_keeps_an_admin`). The view lists each key once provided
the naming gives different identities different keys
(`lean:KelGroups.history_view_listed_once`). All three are laws.

## The vote machine

The vote machine (`lean:KelGroups.Vote.applyVoteEventChecked`) is, by its own
module documentation, required of the substrate rather than a reproduction of
existing code. No claim of fidelity is made about it.

The vote payload (`lean:KelGroups.Vote.VoteState`) holds the open questions and an
append-only closure log of `lean:KelGroups.Vote.ClosureRecord`. It holds no membership:
the franchise (`lean:KelGroups.Vote.franchise`) is read from the view, so a
tally can never be evaluated against a stale membership. It has no clock and no
time-like field. Law, with a hypothesis (`lean:KelGroups.Vote.no_expiry`): along the
vote fold under one view, when an event leaves a question's recorded entry
unchanged, the question is still open afterwards and its verdict is open.

**Events.** The vote vocabulary (`lean:KelGroups.Vote.VoteEvent`) has three events:
`lean:KelGroups.Vote.VoteEvent.openQuestion`, `lean:KelGroups.Vote.VoteEvent.cast` and
`lean:KelGroups.Vote.VoteEvent.renounce`. There is no membership event in it: votes
decide economic questions, never who is a member.

**Questions.** A question (`lean:KelGroups.Vote.Question`) records its kind, its
proposer and two tallies. The kind (`lean:KelGroups.Vote.QuestionKind`) is
`lean:KelGroups.Vote.QuestionKind.collective`, tallied against the threshold, or
`lean:KelGroups.Vote.QuestionKind.permission`, which names exactly one designee. A
question opens with **empty tallies**: the proposer is not counted as an assent
(`lean:KelGroups.Vote.effectedState`). Opening never overwrites or revives an id that
is open or already decided.

**Ballots.** A responsabile holds one position per question
(`lean:KelGroups.Vote.placeBallot`): casting assent inserts into the assent list and
erases from the dissent list, and the reverse. A repeated cast changes neither
tally.

**Verdict.** `lean:KelGroups.Vote.verdictOf` is the only place a verdict is decided, and
it has three outcomes (`lean:KelGroups.Vote.Verdict`): positive, negative or open. For a
collective question it compares recorded assents with the threshold at the current
franchise size, then recorded dissents with the same threshold, else open. For a
permission question it never consults the threshold or a count: the designee's
recorded assent is positive, their recorded dissent negative, and neither leaves it
open.

**Threshold.** `lean:KelGroups.Vote.Threshold` is a function from the franchise size to the
required count, and every evaluation takes one explicitly. The model ships two
exhibits, `lean:KelGroups.Vote.legacyThreshold` (`(n+1)/2`) and
`lean:KelGroups.Vote.zeroThreshold` (constantly zero), and no default. The proposer's
opening is not an assent, so a question never closes at opening unless the
threshold is zero.

**Sweep.** `lean:KelGroups.Vote.sweepClosures` re-evaluates every open question against
the supplied view and threshold and closes, in one step, each that has reached a
verdict, moving it to the closure log with its cause. Closing is removal from the
open set plus an appended record, as one operation, so no question is erased without
a record. The sweep is idempotent (`lean:KelGroups.Vote.sweepClosures_idempotent`, law).
Along the vote fold under one view, a question still open has verdict open
(`lean:KelGroups.Vote.open_questions_are_open`, law), the open and closed sets
partition the question ids and no record has an open verdict
(`lean:KelGroups.Vote.questions_partition`, law).
Because the verdict reads the current franchise, a question can close after a
membership change although no ballot was cast; the consequences of a change run
the sweep on the view after it.

**Closure causes.** `lean:KelGroups.Vote.ClosureCause` has four constructors:
`lean:KelGroups.Vote.ClosureCause.tally`, `lean:KelGroups.Vote.ClosureCause.franchiseChange`,
`lean:KelGroups.Vote.ClosureCause.proposerDeparted` and
`lean:KelGroups.Vote.ClosureCause.renounced`. `lean:KelGroups.Vote.closureCause` decides between
the first two from the view: a closure whose deciding side holds a key the current
franchise no longer counts is a franchise change. The other two are written by
the vote machine itself: a proposer's renounce closes their question negatively
with cause renounced (`lean:KelGroups.Vote.effectedState`), and
`lean:KelGroups.Vote.closeProposerQuestions` closes every open question of a departing
proposer negatively with cause proposerDeparted, in open-set order, before the
sweep that follows their removal.

**Validation.** `lean:KelGroups.Vote.validateVoteEvent` is the one authorization decision,
exhaustive over the three events with no wildcard, so a new event cannot acquire a
default. Every event needs a signer who is a responsabile of the view
(`lean:KelGroups.Vote.VoteError.notResponsabile`). A cast or renounce then needs the
question to exist (`lean:KelGroups.Vote.VoteError.questionNotFound`). A cast on a
permission question by anyone but the named designee is refused
(`lean:KelGroups.Vote.VoteError.notDesignee`), and a renounce by anyone but the proposer is
refused (`lean:KelGroups.Vote.VoteError.notProposer`). A refused event reaches neither
effect nor sweep; the state-returning step gives back the payload it was handed
(`lean:KelGroups.Vote.inadmissible_is_noop`, law), and an unfranchised cast changes
nothing (`lean:KelGroups.Vote.unfranchised_cast_noop`, law).

**Representation invariants.** The fold preserves `lean:KelGroups.Vote.VoteWellFormed`
from the empty payload (`lean:KelGroups.Vote.foldVote_wellFormed`, law): tallies are free
of duplicates and disjoint (`lean:KelGroups.Vote.ballots_nodup_disjoint`, law), and every
key in a tally was once a cast from a responsabile
(`lean:KelGroups.Vote.franchise_of_tallies`, law). These laws are about the fold of
vote events from the empty payload under one view; a membership change is not one
of its events.

## Named gaps

- **No model of the logs themselves here.** Signatures, the logs and their links
  are kelgroups'; this model takes admitted actions.
- **Hosting in the simulator.** The simulator page takes every identity as
  hosted: kelgroups' refusal to add an identity whose log is not hosted is
  outside what the page models.
- **An application action's data is a number.** How the economic machine reads
  it belongs to the model (see the state machine page), not to any wire format.

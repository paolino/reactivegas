# The group substrate and vote machine

This is a model, not the released program: for what the program does, and where
it differs from this model, read [how the program works](program.md).

This page describes what the economic machine sits on: who belongs to a group,
how a log of admitted actions is read, and the vote machine. The economic machine
has its own page, [the reactivegas state machine](state-machine.md), which also
explains the citation convention used here: every code span that starts with the
prefix lean: names a declaration of the built Lean library and is resolved by the
hosted build, and a code span naming a declaration without the prefix is refused.

The substrate has two sources.

- **Membership is kelgroups'.** The model imports it from the
  [kelgroups](https://github.com/paolino/kelgroups) repository at a pinned
  revision (`339da6bef219d1696fa20fcfb882ad9845ca1479`, directory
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
(`lean:KelGroups.Sovereign.Action`) names its signer, its group and its time,
links into the signer's log and into the group chain, and carries a payload
(`lean:KelGroups.Sovereign.Payload`). kelgroups decides which actions enter the
group chain. Who is a member, who is an admin, who is present and which changes
are waiting for approval are all the replay of that chain
(`lean:KelGroups.Sovereign.replay`); nothing else stores or decides it.

The founding action states the group's settings
(`lean:KelGroups.Sovereign.Config`): after how long without signing a member
counts as silent, how long a change approved by those present waits, the vote
threshold (`lean:KelGroups.Sovereign.ThresholdRule`) and the version of the
application's rules, which never goes down.

An action other than the founding one needs a signer who is a member, and every
action passes the group rules (`lean:KelGroups.Sovereign.membershipOk`,
`lean:KelGroups.Sovereign.groupOk`):

| payload | signed by | required | effect |
| --- | --- | --- | --- |
| `lean:KelGroups.Sovereign.Payload.genesis` | the creator | an empty chain, valid settings | the creator is the only member and an admin |
| `lean:KelGroups.Sovereign.Payload.add` | an admin | the identity is not a member and was made for this group | a member |
| `lean:KelGroups.Sovereign.Payload.propose` | an admin, or any member for an election | the change makes sense on the group as it stands | an open proposal |
| `lean:KelGroups.Sovereign.Payload.approve` | someone with a say who has not approved it | the proposal is open | one approval more |
| `lean:KelGroups.Sovereign.Payload.withdraw` | whoever proposed it, and nobody else | the proposal is open | the proposal is gone, whoever had approved it |
| `lean:KelGroups.Sovereign.Payload.leave` | the member who leaves | they are not the last admin of a group with other members | leaves both lists |
| `lean:KelGroups.Sovereign.Payload.present` | a member | nothing further | a sign of presence |
| `lean:KelGroups.Sovereign.Payload.app` | a member | the application's rules accept it | the application's own data |
| `lean:KelGroups.Sovereign.Payload.come` | an admin, once for each address and server key | the group is not there already | one admin more says that the group comes there; once more than half of all admins have, it is there |

**Changes that are approved.** Removing a member, granting and revoking the
admin role, changing the settings and electing an admin are proposals
(`lean:KelGroups.Sovereign.Mutation`: `lean:KelGroups.Sovereign.Mutation.remove`,
`lean:KelGroups.Sovereign.Mutation.grant`, `lean:KelGroups.Sovereign.Mutation.revoke`,
`lean:KelGroups.Sovereign.Mutation.configure`,
`lean:KelGroups.Sovereign.Mutation.elect`), and so are moving the group to
another server (`lean:KelGroups.Sovereign.Mutation.move`) and accepting a new key
of its server (`lean:KelGroups.Sovereign.Mutation.accept`). Approving is separate
from proposing.

**Coming without a vote.** Where the old server is gone, no proposal can be made
there. The admins then say it at the new address
(`lean:KelGroups.Sovereign.Payload.come`): this is no proposal, and the group is
there only once more than half of all the admins, silent ones counted, have said
it. Until then nothing else happens to it.
A proposal other than an election takes effect at once when present admins
approving it make a majority of all admins
(`lean:KelGroups.Sovereign.passesFull`). When it has only a majority of the
present admins, it waits for the time the settings state and then takes effect
if nothing stopped it (`lean:KelGroups.Sovereign.passesPresent`,
`lean:KelGroups.Sovereign.advance`). A majority is half, rounded up
(`lean:KelGroups.Sovereign.majority`); the founding threshold is for application
questions, not for these. The proposer's own approval counts only when nobody
else could give one.

**No say on oneself.** With three or more admins, the admin a removal or a
revocation is about has no say on it
(`lean:KelGroups.Sovereign.Group.withSay`), and such a change never passes
without another admin's approval
(`lean:KelGroups.Sovereign.admin_concerned_cannot_decide`, law).

**Silence.** A member who has not signed anything for the time the settings state
goes silent, and is present again as soon as they sign. A silent admin keeps the
role but neither votes nor acts; a ballot they had already cast keeps counting.
While no admin is present the members present can elect one by majority; any admin's
signature cancels the election.

**Last admin.** No admitted action leaves members without an admin
(`lean:KelGroups.Sovereign.guardOk`; law over reachable states,
`lean:KelGroups.Sovereign.admin_guard`). So the last admin cannot leave, be
removed or be revoked while other members remain. When nobody else is left, the
last member may leave, and the group is empty.

Further laws of kelgroups: an action by a non-member of a founded group is
refused (`lean:KelGroups.Sovereign.nonmember_refused`); a key becomes a member
only by an addition or by founding
(`lean:KelGroups.Sovereign.member_gained_only_by_add`); an addition and a
proposal other than an election are admitted only under an admin's signature
(`lean:KelGroups.Sovereign.admitted_admin_signer`); a leave removes its signer
from both lists (`lean:KelGroups.Sovereign.leave_removes_signer`).

## Reading a chain

The application's state is a function of the chain. A state
(`lean:KelGroups.GroupState`) is the admitted chain
(`lean:KelGroups.GroupState.chain`) and the application payload it gives
(`lean:KelGroups.GroupState.appFold`, a type parameter). The roster is not a
field.

Rules that read membership read a view (`lean:KelGroups.GroupView`): the member
keys, the admin keys and the keys present, computed from the replayed group under
the application's naming of identities (`lean:KelGroups.groupView`,
`lean:KelGroups.keyedView`). `lean:KelGroups.GroupView.isAdmin` is the one notion of
responsabile: present, listed as an admin and a member.

An application supplies a bundle (`lean:KelGroups.Integration`): the naming of
identities, the identifier of a proposal, how far a signed time may lag, the
reading of an application action's data, the initial payload, its own rules
(`lean:KelGroups.IntegratedAppFold`) and the consequences of what happens to the
group (`lean:KelGroups.BaseHook`). Rules and consequences take views and return
payload, so neither can return a member list.

**One step.** `lean:KelGroups.admitAction` returns nothing when the group rules
refuse the action (`lean:KelGroups.Admits`), and then nothing changes. What an
action writes for the application is locked, so the server takes it without
reading it (`lean:KelGroups.serverJudge`). Otherwise `lean:KelGroups.interpret`
extends the chain and says what the action did (`lean:KelGroups.Outcome`): what
the application's rules refuse, or cannot read, is in the chain and counts for
nothing (`lean:KelGroups.refused_event_counts_nothing`); what they accept counts
(`lean:KelGroups.accepted_is_counted`), and what counts they accepted
(`lean:KelGroups.counted_was_accepted`); all laws.

**Reading a history.** A member's program has the rules by their version and goes
through the chain (`lean:KelGroups.reading`), in the form of kelgroups' own
reading model (`lean:KelGroups.Sovereign.Reading.read`). A program with the
application's rules shows the state of the history
(`lean:KelGroups.reader_with_the_rules`); about one action it shows that it
counts exactly when the history counts it
(`lean:KelGroups.shown_counted_iff_accepted`): a pledge of more than the member
has is shown as not counted; two programs that agree on the rules
they share come to the same state and count the same actions
(`lean:KelGroups.readers_agree`, `lean:KelGroups.readers_count_the_same`); and
nothing anybody writes stops a program that has every version the chain puts in
force (`lean:KelGroups.reading_never_stops`); all laws. Two things are left out:
the encryption itself, and that an action counts only if its signer saw the same
state as the reader.

**When the rules of the application change.** An application is a family of rules,
one set for each version (`lean:KelGroups.Versions`). A newer version is added
beside the older ones and changes none of them. The admins put it in force by the
same vote that changes any other setting of the group, and it can never go back
(`lean:KelGroups.NeverBack.replay_onward`, law).

```mermaid
flowchart LR
    added["A program with the<br/>newer rules comes out"]
    old["The group goes on<br/>with its own rules"]
    ready["Members say up to which<br/>version they are ready"]
    vote["The admins approve<br/>the newer version"]
    force["In force from<br/>the next action"]
    update["Who has not the newer rules<br/>updates before signing"]
    added --> old --> ready --> vote --> force --> update
```

- Each action is judged by the version in force at its place in the chain: after
  what the time that passed has brought, and before what the action itself changes
  (`lean:KelGroups.Versions.at_`,
  `lean:KelGroups.Versions.step_is_of_one_version`, law). The approval that puts
  the newer rules in force is itself judged by the older ones.
- A group that moves to another server keeps its version on the way: what was
  waiting when its server was lost is dropped, and no version comes into force that
  the arriving group does not have (`lean:KelGroups.NeverBack.judged_onward`, law).
- What was counted before stays counted, with the same result, in a program that
  has the newer rules too (`lean:KelGroups.Versions.past_does_not_move`, law). The
  same actions give the same state to everybody
  (`lean:KelGroups.Versions.same_actions_same_state`, law).
- A program that has every version the group went through shows its accounts
  (`lean:KelGroups.Versions.who_has_the_rules_is_shown`, law). One that has not
  shows nothing and signs nothing until it is updated: it never shows other
  accounts (`lean:KelGroups.Versions.nobody_is_shown_otherwise`,
  `lean:KelGroups.Versions.without_the_rules_nothing_is_signed`; laws).
- A version that the application has not is neither proposed nor approved
  (`lean:KelGroups.Versions.offers`, `lean:KelGroups.Versions.admitted_is_offered`,
  law): in force, it would leave the group with accounts that nobody can read. So a
  group that was founded always has rules that the application has, and its next
  action finds them (`lean:KelGroups.AlwaysRead.always_has_its_rules`,
  `lean:KelGroups.AlwaysRead.next_action_has_its_rules`; laws).
- A member's program can say up to which version it is ready. The admins read who
  has not said so before they vote (`lean:KelGroups.Versions.notReady`). It is
  only information: it moves nothing
  (`lean:KelGroups.Versions.word_moves_nothing`, law) and holds up no vote.

For the money, every version owes the same promises
(`lean:Reactivegas.Buying.Keeps`): the books add up, no account but the common
fund's goes below zero, and on an open purchase each member has set aside exactly
what they ordered (`lean:Reactivegas.Buying.Promised`). When each version keeps them, a
group keeps them through any number of changes
(`lean:Reactivegas.Buying.promise_holds_through_versions`,
`lean:Reactivegas.Buying.books_add_up_through_versions`; laws), and the change
itself moves no money (`lean:Reactivegas.Buying.baseHook_configured`, law).

The program has four versions of the money rules, 2 to 5. A new group starts with
the newest. One that is there already goes on with its own until its admins adopt a
newer one, the next or any after it. What each changes is told in the money rules:
[version 3](state-machine.md#a-pledge-is-the-most-a-member-pays),
[version 4](state-machine.md#the-common-fund-goes-back-by-what-each-member-spent) and
[version 5](state-machine.md#members-say-what-they-think-of-a-producer).

**What happens to a group.** One action can bring several things, in order
(`lean:KelGroups.BaseChange`): admins or members going silent and waits ending
since the last action, the signer coming back, and then the action's own effect
and the proposals it completes. The application is told each with the views
before and after it, and can refuse none
(`lean:KelGroups.action_runs_hooks`, law, for actions that carry no application
data).

**What the step does not check.** kelgroups admits an action when its signature
verifies, it follows the tip of the signer's log and the head of the group chain,
a founding action names the group by its founder, whose identity was made for
it, and the group rules accept it. The step of this model checks only the group
rules, told which identities were made for the group. The other checks are
assumed. With them given, it accepts exactly what kelgroups admits
(`lean:KelGroups.admits_iff_admissible`,
`lean:KelGroups.admitAction_of_admissible`; laws), and every chain kelgroups can
reach is a history of this model (`lean:KelGroups.history_of_reachable`, law).
An identity takes part in one group: on such a server nobody is a member in the
histories of two (`lean:KelGroups.member_of_one_group`, law).

**A group that moves.** The application's state is a function of the chain, so
moving a group moves no money. Once a server has recorded the move, and while it
is not waiting for the group to come back, whatever it is asked, short of being
given a copy of the group, the accounts stay as they were and the server does not
come to wait for it (`lean:KelGroups.moved_group_money_stands`). A server given a
copy holding all that was recorded has the same accounts
(`lean:KelGroups.moved_money_is_the_same`). Both are laws of the model's server,
which, given a copy the admins did not move to it, waits for them to say that the
group comes. Whoever runs the server has `reactivegas recover`. A copy holding
all that a server serving the group has, and more, is taken and the group goes on:
the model's server does the same. With `--over`, for a copy that lacks some of
what the server had, the server puts away what it had and waits, and the admins
say that the group comes: this too is in the model. One step is not: a group the
server does not have at all is served at once, and neither law speaks of it.

**Histories.** `lean:KelGroups.History` is what admitted actions reach from the
empty chain. Along a history the group keeps an admin while it has members
(`lean:KelGroups.history_keeps_an_admin`), admins are members and approvals come
from present signers (`lean:KelGroups.history_sound`), and the view lists each
key once provided the naming gives different identities different keys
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
decide economic questions, never who is a member. Who is a member is decided by
the proposals above.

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

**Verdict.** `lean:KelGroups.Vote.verdictOf` is the only place a verdict is decided,
and it has three outcomes (`lean:KelGroups.Vote.Verdict`): positive, negative or
open. For a collective question the admins who count are the present ones and the
silent ones who have voted on it (`lean:KelGroups.Vote.counted`): a ballot cast
keeps counting, and a silent admin who has not voted is dropped at once. It compares
all recorded assents with the threshold at the number who count, then all recorded
dissents with the same threshold, else open; while every admin is silent it stays
open. For a permission question it never consults the threshold or a count: the
designee's recorded assent is positive, their recorded dissent negative, and neither
leaves it open.

**Threshold.** `lean:KelGroups.Vote.Threshold` is a function from the number of
admins who count to the required count, and every evaluation takes one explicitly.
The model ships two exhibits, `lean:KelGroups.Vote.legacyThreshold` (`(n+1)/2`) and
`lean:KelGroups.Vote.zeroThreshold` (constantly zero), and no default. The
proposer's opening is not an assent, so a question never closes at opening unless
the threshold is zero.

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
`lean:KelGroups.Vote.ClosureCause.tally`,
`lean:KelGroups.Vote.ClosureCause.franchiseChange`,
`lean:KelGroups.Vote.ClosureCause.proposerDeparted` and
`lean:KelGroups.Vote.ClosureCause.renounced`. `lean:KelGroups.Vote.closureCause`
decides between the first two from the view: a closure whose deciding side holds a
key that no longer has the admin status is a franchise change. The other two are
written by the vote machine itself: a proposer's renounce closes their question
negatively with cause renounced (`lean:KelGroups.Vote.effectedState`), and
`lean:KelGroups.Vote.closeProposerQuestions` closes every open question of a
departing proposer negatively with cause proposerDeparted, in open-set order, before
the sweep that follows their removal.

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

# Spec: the membership contract for member-owned logs (#118)

A member signs their actions in their own log. kelgroups decides which actions
enter the group's chain and who is a member or an admin. The money and vote rules
of this repository read the same membership, and react to every change of it in
the step that admits it. The kelgroups declarations are imported from the pinned
revision, not restated.

An earlier version of this spec had one admin decide every membership change
alone; votes on them were restored. The other files in this folder record the
plan of that earlier version.

Below, `Sovereign.` stands for `KelGroups.Sovereign.` in the kelgroups model.

## Members and admins

| rule | carried by |
|---|---|
| One admin adds a member, with no vote. | `Sovereign.admitted_admin_signer`, `Sovereign.member_gained_only_by_add` |
| A member leaves by their own signature. The last admin cannot leave while other members remain. | `Sovereign.leave_admitted`, `Sovereign.leave_removes_signer`, `Sovereign.admin_guard`, `KelGroups.history_keeps_an_admin` |
| Removing another member and giving or ending the admin role are proposed. A proposal passes at once with the approvals of a majority of all the admins, half of them rounded up, or, after the wait, of a majority of the active ones. Proposing is not approving, and a proposer may approve their own proposal only when no other admin is active. | `Sovereign.passesFull_needs`, `Sovereign.passesPresent_needs`, `Sovereign.majority`, `Sovereign.membershipOk` |
| With three or more admins, the admin concerned by a removal or by the end of their admin role has no say and is not counted. Such a change needs the approval of an active admin other than that one, whoever proposed it. | `Sovereign.admin_concerned_cannot_decide` |
| Removing a member ends their admin role in the same step, with its money consequences. | `Reactivegas.economicCleanup`, `KelGroups.action_runs_hooks` |

## Time and silence

| rule | carried by |
|---|---|
| Every action carries a time, and the group's server is trusted for elapsed time. | `Sovereign.time_never_goes_back` (order only; the trust is an assumption) |
| An admin silent past the silence period stops counting until they sign again. Their role and their money are untouched. | `Sovereign.no_early_lapse_reachable`, `Sovereign.return_restores` |
| A removal or an admin change that passes only because someone is silent waits. A signature during the wait makes that admin count again. | `Sovereign.deadline_was_approved`, `Sovereign.return_restores` |
| With no active admin, a majority of the active members chooses a new one, after the wait. A signature of any admin cancels it. | `Sovereign.Mutation.elect`, `Sovereign.keeps`, `Sovereign.becomes_admin`, `Sovereign.admin_enacts` |
| Purchase votes drop silent admins at once, with no wait, both for passing and for rejecting. | `KelGroups.Vote.franchise`, `Reactivegas.base_change_can_close_without_ballot` |

A lone active admin can remove a silent one, after the wait.

## Settings of a group

| rule | carried by |
|---|---|
| Each group sets the threshold of its votes, the silence period and the waiting period when it is created. There are no defaults. | `Sovereign.Config`, `Sovereign.Config.valid` |
| The admins change them by the same majority as a removal. A change that passes only through silence waits under the old values. | `Sovereign.Mutation.configure`, `Sovereign.deadline_was_approved` |

Both periods must exceed the clock difference the server allows. They have no
upper limit, so a very long silence period lets silent admins count for that long.

## Money

| rule | carried by |
|---|---|
| An action the money rules refuse is refused by the server and not recorded. | `KelGroups.refused_event_not_recorded`, `KelGroups.recorded_event_applied` |
| Leaving and removal work while the common fund is negative. The leaver's balance moves to the fund; a former admin's open collections are cancelled, their pledges refunded and the cash box charged to the fund, which may go further negative. | the consequences have no way to refuse (`Reactivegas.economicCleanup` returns a state); witnesses in `lean/Reactivegas/ContractTests.lean` |
| While the fund is negative, withdrawals, pledges, pledge acceptance and purchase closure are refused. They are accepted again once it is no longer negative: a donation does that, and so can any other event that raises the fund, such as a member leaving with money in their account. | `Reactivegas.step_withdraw_inv`, `step_accept_inv`, `step_close_inv`, `step_pledge_inv` |
| When the votes decide a question about the permission of a purchase, or about an equal share of one amount, its answer replaces every unused answer about the same thing: at most one is held, that of the last question the votes decided. An answer already spent stays spent, and a question still open changes nothing. | `Reactivegas.Composition.syncAuth_about`, `Reactivegas.Composition.oneAnswerPerThing_of_history` |
| The votes decide a question when they reach the threshold either way, also because a silent admin stopped counting (closure causes `tally` and `franchiseChange`). A question withdrawn (`renounced`), or closed because the admin who asked left or was removed (`proposerDeparted`), is not the group's answer: an unused earlier answer stays. With no earlier one the closure leaves its no, so that a purchase nobody will vote on can still be closed. | `Reactivegas.votesDecided`, `Reactivegas.Composition.syncAuth_keeps_unvoted` |
| A refusal of a purchase that nobody has used yet is held until it is used, the purchase leaves, or the votes decide another question about it. | `Reactivegas.Composition.noStranding_of_history` |
| A no given after a purchase is marked ready leaves the mark: the buyer can still pay, and until then an admin can still cancel the purchase. Whether it should is not decided. | the money histories after a no on a ready purchase |
| A deposit or a withdrawal of zero is refused. | `Reactivegas.step_deposit_inv`, `Reactivegas.step_withdraw_inv` |
| No member account becomes negative. | `Reactivegas.member_accounts_never_negative` |
| Cash boxes minus accounts minus escrow is zero. | `Reactivegas.history_conservation` |
| The common fund is never a member. This is a premise on how identities are named, visible in every theorem that needs it. | `Reactivegas.ComuneNotAnIdentity` |

## Not in this model

Any member downloading the whole group, and moving the group to another server
by a vote of the admins: https://github.com/paolino/reactivegas/issues/126

## Proof

The Lean build and the repository checks pass. Each changed rule has an executed
witness through the production step and a break seen to fail.

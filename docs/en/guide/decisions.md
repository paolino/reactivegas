# How the group decides

- One admin alone can **add** a member. A member can **leave** alone, but the last
  admin cannot leave while there are other members.
- **Removing** a member, **making** or **unmaking** an admin and **changing the
  rules** need the approval of at least half of the admins: two of three or of
  four, three of five. The others approve: the person who proposed can approve
  only when no other admin is active. A sole admin approves alone.
- With three or more admins, **the admin who would be removed or unmade has no say**
  on it: their approval does not count, and at least half of the other admins must
  approve. Of three admins that is one of the two others, of four or five it is
  two. As always, not the one who proposed it. With two admins, the other one
  must agree while they are active. Whoever has no say is offered no **Approve**
  and is never among those waited for: the page and `group show` tell them that
  the others decide.
- An open proposal is judged against the admins the group has at that moment.
- **Paying for a purchase** and **sharing out the common fund** need the part of
  the admins chosen with `--majority`.

## What is said while waiting

The page and `group show` say what a decision still lacks, and what became of one
that did not take effect.

- A vote on a purchase says how many more yes it needs, who can still vote, which
  silent admins are counted because they voted, and which are not counted. When
  those who have not voted are not enough, it says either that a silent admin can
  still come back and say yes, or, if it cannot pass unless a no is changed, who
  said no, that the buyer can cancel, and that a silent admin who said no can be
  removed: their no goes with them.
- A proposal that will take effect with time says when. It waits for nobody.
- A proposal about somebody who is not in the group any more says that approving
  it changes nothing.
- Whoever made a proposal can withdraw it until it takes effect, also when others
  have approved it: **Withdraw the proposal**, under **Proposals**, or
  `group withdraw`. Nobody else can. It changes nothing, and the same proposal made
  again starts with no approvals. One that nobody answers stays open until then.
- A proposal that stops, for example because whoever made it withdrew it or is no
  admin any more, or that changes nothing, is said to have done so until you next sign
  something.
- A change of the rules is said in the same way, and so is who the members chose
  as an admin.

## Changing the rules

An admin changes the rules on the page, in **Group** under **Rules**, on the line
**Change the rules**. The three questions asked when the group was started are there, showing the rules in force: press
another answer, then **Propose the change**, which appears only when something
differs. The admins approve it under **Proposals**, and until then the rules stay
as they are. Proposing is not approving: an only admin presses **Approve** too. If
the rules changed while the admin was choosing, the page says so, signs nothing, and
the questions start again from the rules in force. A period set from the command line that is no
whole number of days is shown as it is, and is kept unless a number of days is
typed. A group that has moved to another server changes its rules there.

From the command line, `group change-rules` proposes the same: `--majority` takes
`more-than-1/2` (more than half), `at-least-2/3` (at least two thirds) or
`at-least-1/1` (all of them), of the admins who are active or have already voted on
the purchase, and `--silence` and `--wait` take a time, such as
`14d`. The command line needs your identity first: see
[Your identity in more than one place](identity.md).

## Newer rules for the money

Now and then a version of the program brings newer rules for the money. A group is never
moved to them by updating the program: its admins decide. The page then shows **There are
newer rules for the money**, in **Group** under **Rules**, with what they change and
**Propose the newer rules**. The admins answer under **Proposals**, as for any other rule.

From the moment the vote passes, everybody in the group is on the newer rules. What was
done until then stays as it is, purchases still open go on by the newer ones, and there is
no way back. A page or a program from before says that it has not these rules, and shows no
accounts until it is updated: reloading the page is enough.

No group can be moved to rules that do not exist yet: such a proposal is refused.

The newer rules of today say that
[a pledge is the most a member pays](buying.md#closing-a-purchase-what-was-not-spent-goes-back),
and that [the common fund goes back to who bought](money.md#the-common-fund), by how much
each spent. A group on rules older than both takes them together, with one vote. Groups
started from now on have them already. From the command line, `group new-rules` proposes
them.

## Leaving or being removed

Somebody who left or was removed reads nothing that is written afterwards. What
was written before, they could read, and may have kept.

Settle the money first. The page, before it asks you to confirm, and `group leave`
say how much goes to the common fund, which purchases are cancelled, and which
pledges stay in other people's purchases. Where pledges would stay behind,
`group leave` asks you to type yes first, unless you give `--yes`. If the figures change meanwhile, the
page shows them again and asks you to confirm again. Before anybody approves a
removal, the proposal says the same of whoever would be removed. Before anybody
approves the end of an admin's role, it says which cash is taken out of the
common fund and which purchases are cancelled.

From the command line, `group remove`, `group unmake-admin` and the `group
approve` that decides a removal or the end of a role say the same before they
sign. When something would be lost or stay behind, they ask you to type yes,
unless you give `--yes`.

- Whatever is left on a member's account when they leave or are removed goes to
  the common fund. Give it back with `money withdraw` before that.
- A pledge in somebody else's purchase stays in that purchase. If it comes back
  while its maker is not a member, because the purchase is cancelled or the pledge
  refused or lowered, it goes to the common fund, and the money history says whose
  it was. Somebody who has become a member again by then gets it on their account.
  So the accounts, the common fund and the open purchases always add up to the
  cash the admins hold.
- When somebody stops being an admin, the purchases they opened are cancelled,
  with every pledge returned, and the cash they still hold is taken out of the
  common fund. Another admin should take it over in **Cash between
  admins**, or with `money collect`, before that. If they paid from their own pocket instead, what the group owes them
  stays in the common fund: they should first take cash from another admin.
- When a former admin hands that cash back later, the admin who receives it
  records it on a member's account, and that member gives it to the common fund:
  **Give to the common fund**, or `money donate`.
- While the common fund is below zero, no new pledge can be made or accepted, no
  purchase can be paid, and no money can be given back to a member. A pledge
  already made can still be changed, upwards too. Cash can still be recorded,
  purchases cancelled, and members can give to the fund from their accounts, which
  is how it comes back above zero.

## When somebody disappears

An admin who does nothing in the group for the time given with `--silence` is
silent. They stay an admin and keep the cash they hold, and are waited for again
as soon as they do anything in the group, if only this:

```console
$ reactivegas group present
```

In a vote on a purchase or on sharing the common fund, a silent admin who has not
voted is not counted: the number of answers needed is reckoned without them. A
vote they had already cast keeps counting, yes or no, and they stay in that
number. So silence never turns noes into a yes. While every admin is silent, the
vote stays open. A vote held by the no of somebody who does not come back can be
changed only by them: the buyer can cancel the purchase, or the admins can remove
that admin, or end their role, which takes the no away.

A decision about members, admins or rules that passes *only* because somebody is
silent waits for the time given with `--wait` and five minutes more, so that they
can come back and be counted. The wait starts with the first signature after the
silence, not with the silence itself: while nobody signs, no wait starts.
`group show` says until when; coming back later than that changes
nothing. Votes on purchases do not wait.

If every admin is silent, the members choose a new one, and the page tells each
member so, under **Your account** in **Money**. Any member proposes one
who is active, themselves included, and the others approve. In the page, open that
person's line under **Members** in **Group**, press **Propose as the new admin**,
and the others press **Approve** under **Proposals**. A member who has been silent
can only be proposed by themselves: for the others to propose them, they first
press **Be counted again**, under **You are silent**. With commands (`me` is
yourself):

```console
$ reactivegas group choose-admin carla
$ reactivegas group approve LETTERS
```

It needs the approval of at least half of the active members, and then waits in
the same way. The person who proposed approves only when no other member is
active. Anything an admin does in the group in the meantime cancels it.
`new-key` is not such an action, because it changes the identity and not the
group.

Choose a silence time well longer than the waiting time, because whoever is
proposed must still be counting when the wait ends. With 30 days of silence and 3
of waiting, the members have 26 days and 23 hours to approve an election. The page
says that time for the periods you choose. `group create` says it once the group
is made, and `group change-rules` once the new rules are in force, as they are at
once for an only admin. All of them warn when nothing is left of it.


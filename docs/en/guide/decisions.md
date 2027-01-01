# How the group decides

- [How is a purchase voted on?](#votes)
- [How is somebody made an admin, or unmade?](#admins)
- [How is a member added or removed?](#members)
- [How are the rules changed?](#rules)
- [How do I leave?](#leaving)
- [An admin no longer answers: what can be done?](#silence)

Who decides what:

| What | Who |
|---|---|
| Adding a member | one admin alone |
| Leaving | each for themselves; the last admin cannot while there are other members |
| Removing a member, making or unmaking an admin, changing the rules | at least half of the admins: two of three or of four, three of five |
| Paying for a purchase, sharing out the common fund | the part of the admins the group chose in its **Rules** |

## Voting on a purchase {#votes}

The admins vote, and whoever opened the purchase is one of them. When a purchase waits for your vote, the page shows it among the things that
wait for you: open it and press **Yes** or **No**. You can change your answer while the vote
is open.

The vote ends as soon as there are enough yeses, even if not everybody has voted: if the
buttons are gone, the purchase says what the vote decided. While it is open it says how many
yeses are missing, and who can still vote.

If it can no longer pass unless a no changes, it says so: whoever voted no can change their
mind, and whoever opened the purchase can cancel it.

## Making or unmaking an admin {#admins}

1. In **Group**, open **Members** and then the person's name.
2. Press **Propose as admin**, or **Propose to end the admin role**.
3. The other admins open **Proposals** and press **Approve**.

Proposing is not approving: the others approve. Only when no other admin is active does the
person who proposed approve, so a sole admin opens **Proposals** and presses **Approve**
themselves.

As the admins become more, more approvals are needed: an open proposal is judged against the
admins the group has at that moment. If you make two, the second proposal may need the first
of them.

With three or more admins, the one who would be removed or unmade has no say on it: the page
tells them that the others decide. With two, the other one must agree while they are active.

Whoever made a proposal can take it back until it takes effect, with **Withdraw the
proposal**: nothing changes, and the same proposal made again starts from nothing. A proposal
nobody answers stays open.

## Adding or removing a member {#members}

One admin is enough to add: [how to invite](start-a-group.md#bring-in) is told apart.

To remove, an admin opens the person's name in **Members**, under **Group**, and presses
**Propose to remove**. The other admins answer in **Proposals**. Before they approve, the
proposal says what happens to that person's money and purchases.

## Changing the rules {#rules}

In **Group**, under **Rules**, an admin opens **Change the rules**. There are the three
questions asked when the group was made, with the answers of now: press another answer, then
**Propose the change**. The admins approve it in **Proposals**, and until then the rules stay
as they were.

## Newer rules for the money {#new-rules}

Now and then a version of the program brings newer rules for the money. A group never
takes them only because the program is newer: its admins decide. The page then shows
**There are newer rules for the money**, in **Group** under **Rules**, with what
they change and **Propose the newer rules**.

From the moment the vote passes, the whole group is on the newer rules. What was done before
stays as it is, the purchases still open go on with the new ones, and there is no way back.
An older page says that it does not have these rules, and shows no accounts until you reload it.

The newer rules of today say that [the pledge is the most a member
pays](buying.md#set-aside), and that [the common fund goes back to those who
bought](money.md#common-fund), by what each has spent. Groups made from now on have them already.

## Leaving or being removed {#leaving}

**Before you leave:**

1. Take your orders away. If the orders are closed, ask whoever opened the purchase to take
   orders again for as long as you need.
2. Ask an admin to give your cash back, and wait until they record it: your account should
   say 0.00 €.
3. If something you have paid for has yet to arrive, settle with the others who collects it: from
   outside you see the group no more.
4. In **You**, open **You in this group** and press **Leave the group**. The page first says
   what happens to your money, and then asks you to confirm.

An admin first hands the cash they hold to another admin, and whoever receives it records it. Then
they pay the purchases they opened: those not paid are cancelled when they leave, and the pledges go
back to the accounts.

Somebody who left or was removed reads nothing that is written afterwards. What was written
before, they could read, and may have kept.

**If money is left:**

- What is left on the account goes to the common fund.
- A pledge in an open purchase stays in that purchase. If it comes back, because the purchase
  is cancelled or costs less, it goes to the common fund; to somebody who has become a member
  again by then, it goes on their account.
- When somebody stops being an admin, the purchases they opened are cancelled, with the pledges
  returned, and the cash they still hold is taken out of the common fund. Another admin takes
  it over before that, in **Cash between admins**.
- Whoever paid for the group from their own pocket should first take cash from another admin:
  otherwise what the group owes them stays in the common fund.
- When a former admin hands the cash back later, the admin who receives it records it on a
  member's account, and that member presses **Give to the common fund**.

While the common fund is below zero nobody can pledge anything new, pay a purchase or give money
back. Cash can be recorded, purchases cancelled, and members can give to the fund: that is how
it comes back above zero.

## When somebody no longer answers {#silence}

The group chose, in its **Rules**, after how many days an admin who does nothing is no longer
waited for. They stay an admin and keep the cash they hold, and count again as soon as they do
anything in the group, or press **Be counted again**.

- **A vote on a purchase** goes on without them, if they have not voted. A vote they already
  cast keeps counting, yes or no: silence never turns a no into a yes. If their no stops
  everything, whoever opened the purchase can cancel it, or the admins can end their role, which
  takes the no away.
- **A decision about members, admins or rules** that passes only because they are silent waits
  for the days chosen for that, so that they can come back and have their say. The page says
  until when. The wait starts with the first thing somebody signs in the group after the silence.

**If every admin is silent**, the members choose a new one, and the page tells each of them so
in **Money**. In **Group**, under **Members**, a member opens the name of whoever they propose,
themselves included, and presses **Propose as the new admin**. The others press **Approve** in
**Proposals**: at least half of the active members are needed, and then the days chosen go by.
Anything an admin does in the group in the meantime cancels the choice.

A member who has been silent for long first presses **Be counted again**, and can then be proposed.

This is why the days of silence must be many more than those of waiting: whoever is proposed must
still count when the wait ends. 30 days of silence and 3 of waiting are fine, 2 and 2 are not.
When you choose the periods the page warns you if they are not enough.

## With commands {#commands}

The command line does the same things, and first needs your identity: see [Your identity in more
than one place](identity.md). `group show` says what each decision still needs, and until when
it waits.

- `group withdraw` takes a proposal back, `group approve` approves it.
- `group change-rules` proposes to change the rules: `--majority` takes `more-than-1/2`,
  `at-least-2/3` or `at-least-1/1` (everybody); `--silence` and `--wait` take a time, for
  example `14d`. A time that is not a whole number of days is shown by the page as it is.
  `group new-rules` proposes the newer rules for the money.
- `group leave`, `group remove`, `group unmake-admin` and `group approve` say what happens to
  the money, and when something would be lost they ask you to type yes, unless you give `--yes`.
- `money collect` takes over the cash of another admin, `money donate` gives to the common fund.
- `group present` makes a silent admin count again. `new-key` is not enough, because it changes
  the identity and not the group.

When every admin is silent, this proposes Carla (`me` is yourself) and approves it:

```console
$ reactivegas group choose-admin carla
$ reactivegas group approve LETTERS
```

A decision that passes only because somebody is silent waits for the time of `--wait` and five
minutes more. `group create` and `group change-rules` say how long the members then have to
choose an admin, and warn when nothing is left of it.

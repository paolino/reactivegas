# Buy together, and always know where the money is

Reactivegas is for a solidarity purchasing group (GAS, *gruppo di acquisto
solidale*): people who put money together, buy from producers they chose, and share
out what arrives. It keeps the accounts, in a page that opens on your phone.

**Were you invited?** Open the link you were sent and write your name: there is nothing to make
first. The steps are in [Your first purchase](guide/first-purchase.md).

```mermaid
flowchart LR
    cash["You give cash<br/>to an admin"] --> account["It is on<br/>your account"]
    account --> order["You order:<br/>your part is set aside"]
    order --> pay["The producer<br/>is paid"]
    vote["Meanwhile the admins<br/>say yes to the purchase"] --> pay
    pay --> goods["You collect<br/>your things"]
```

1. **You put money in.** You give cash to one of the group's admins, who records it.
   The page shows it on your account, to you and to everybody.
2. **You order.** Somebody opens a purchase from a producer the group has chosen. You
   say how much you want of each thing, and that part of your money is set aside.
3. **The group decides.** The admins vote on doing the purchase, not on how much it
   comes to, while people are still ordering. Only after a yes does the one who opened
   it pay the producer.
4. **You collect.** The goods are handed over in person. What you did not spend is
   still yours, for the next time or to have back: an admin gives it to you in cash,
   and if you leave the group you ask for it first.

Reactivegas moves no money itself: cash goes from hand to hand, and the page says at
every moment who holds how much, and for whom.

## What you can count on

- **Nobody changes the books in secret.** Everything is signed by who does it and stays
  written. Each phone works the accounts out again for itself, and refuses a history
  that does not hold together.
- **What you buy is the group's business.** Amounts and purchases are locked, and
  only the members open them. Whoever runs the server sees who the members are, and
  no money.
- **No order without its money.** You cannot order more than your account holds, so
  nobody is left to pay for somebody else.
- **The group goes on.** If an admin disappears, after the time the group has
  set the others go on without them; if they all do, the members choose a new one.
- **You are not tied to a server.** The group can leave with all its history, even if
  whoever runs the server does not help.

## Where to begin

- **Somebody sent you a link:** [your first purchase](guide/first-purchase.md), in
  seven steps.
- **You want a group of your own:** [start a group](guide/start-a-group.md).
- **You know the page already:** [what is new](guide/news.md).
- **You are in a group already:** [the page, screen by screen](guide/the-page.md),
  [buying together](guide/buying.md), [money](guide/money.md),
  [how the group decides](guide/decisions.md), [leaving](guide/leaving.md).
- **You changed phone, or lost it:** [your identity and your
  keys](guide/identity.md).
- **Something was refused, or a word is not clear:** [when the answer is
  no](guide/when-refused.md), [the words](guide/words.md).

## What you can do, and what stops you

| You are | You want to | You see when it is refused |
| --- | --- | --- |
| A member | see your money and pledge part of it to a purchase | your account does not hold enough |
| A member | write down a producer to buy from, and say what you think of one | the name is missing |
| A member | propose a change to what is written of a producer | the admins say no, and it stays as it was |
| An admin | take a producer off | a purchase from it is open |
| A member | write down a producer's offer from their price list | it cannot be read as an offer |
| A member | ask for something, or join what somebody asked | the group does not know its producer |
| A member | order from an offer and pledge what it comes to | your account does not hold enough: order less |
| An admin | record the cash a member gives you, or give back | you cannot do it on your own account: another admin records yours |
| The admin who opened a purchase (the *buyer*) | accept the pledges, ask for a vote, pay the supplier | the admins have not said yes, or a pledge is still waiting for your answer |
| An admin | bring in a member, or with the others remove one or make one an admin | the proposal waits for the other admins |
| A member whose admins have all disappeared | get an admin again | an admin is still active |
| Whoever runs the server | give a group a place, and choose who may create one | |

## How it fits together {#for-servers}

Every person has keys of their own, kept in their browser or on their computer,
and signs what they do. The server keeps those signed actions in one file. It
holds no password and no key it can use: a member can leave a copy of theirs there,
locked, which opens only with its password. The server also serves the web page, so
whoever uses the page trusts it to serve the real one.

What members write about money is locked with a key that only the members have.
Whoever runs the server sees who the members and admins are and who signed when,
not the amounts or the purchases, and, if you ask to be told when something waits for you,
when that is and not what it is.

```mermaid
flowchart TB
    browser["Web page<br/>keys in the browser"]
    cli["Command line<br/>keys in a folder"]
    server[("Group's server<br/>signed actions, money locked")]
    browser <-- "signed actions" --> server
    cli <-- "signed actions" --> server
```

The web page and the command line read everybody's actions and work the group
out for themselves, with the same rules. A history that does not hold together is
refused, not shown.

### For whoever runs a server

- [Your group and its server](guide/server.md): what a server can and cannot do, and
  how a group moves.
- [Installation](installation.md): download the program and run a server.
- [The command line](usage.md) and the [help of every command](help.md): all that the
  page does, for a terminal.
- [How the program works](design/program.md): what is stored, who checks what,
  and what a server has to be trusted for.
- [Releases](releases.md): what a release contains and how it is made.

### Where the code is

The group itself (members, admins, proposals, silence) is the
[kelgroups](https://github.com/paolino/kelgroups) library. The rules of the money
and of the votes are one Haskell library, compiled once for the program and once
for the web page. The code is in `coordinator/` and `web/`.

The 2021 program that this replaces is no longer released; its final state is the
tag [`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final).
The repository also holds a first [money library](https://github.com/paolino/reactivegas/blob/master/docs/money-custody.md),
which the released program does not use.

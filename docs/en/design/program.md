# How the program works

This page is for whoever runs a server, wants to know what it has to be trusted
for, or is about to change the code. It says what the released program does. The
[guides](../usage.md) say how to use it.

| You want to know | Short answer |
| --- | --- |
| Where are my keys? | In your browser or in a folder on your computer. The signed histories hold public keys only. A server gets your private keys only as a copy you choose to leave there, locked with a password. |
| Who works out the balances? | Whoever is reading: your page or your command, from the signed actions. |
| Who applies the rules? | The server when it accepts an action, and every reader again. |
| What can the server do to me? | Refuse, stop answering, or show the group as it was earlier. It cannot sign for you, as long as the page or command you use does what this page says. |
| What do I trust it for? | The web page it serves, which handles your keys in your browser, and showing the latest history. |

## The parts

```mermaid
flowchart TB
    page["Web page<br/>keys in the browser"]
    cli["Command line<br/>keys in a folder"]
    server["Server<br/>checks every action"]
    histories[("Signed histories")]
    aside[("Locked identity copies,<br/>allowed founders")]
    page -- "reads histories, sends actions" --> server
    cli -- "reads histories, sends actions" --> server
    server -- "appends what it accepts" --> histories
    server -- "keeps beside the group" --> aside
    server -. "serves" .-> page
```

The rules are written once, in Haskell. The server and the command line run them
natively, and the page runs the same code compiled to WebAssembly. Membership,
admins, proposals and silence come from the
[kelgroups](https://github.com/paolino/kelgroups) library; money, purchases and
the votes on them are in the program's own rules, in the `coordinator` folder.
The page is in the `web` folder.

The server also serves the web page. Whoever runs a server chooses which page it
serves, and reading the histories back does not show what a page does with your
keys. The command line is a program you install yourself.

The server keeps each person's signed history: their keys and every action they
signed, in order. No balance is kept as something to be believed. The group and
its money are what those actions give when they are replayed from the first one.

The other two stores are not part of the group. A locked copy of an identity can
be opened by whoever has the name of the copy and its password; whoever holds the
server's files can try passwords against it. Every server keeps a list of allowed
founders, and only one that gives groups on request obeys it. Losing either loses
no group.

## One action

"You" is the page or the command line, acting for you. It replays everything
with the rules and shows nothing that does not hold together. A refused action
records nothing, and the server answers with a name and a detail. For the money
rules the detail is a sentence saying why; for the group rules it can be only a
code. The page and the command line may put their own words for a name.

```mermaid
sequenceDiagram
    participant R as You
    participant S as Server
    R->>S: what is new?
    S-->>R: signed histories
    Note over R: replay and check
    R->>S: a signed action
    Note over S: check it
    S-->>R: recorded, or refused
    R->>S: read again
```

The server checks the signature, the time, the order, the group rules and the
money rules.

Every action names the one before it, so two people cannot both write the next
step: the second is refused, reads again and signs again on its own.

The time in an action must not be before the group's last action, nor after the
server's clock, nor more than five minutes old. Silences and deadlines that fell
before that time are applied first.

So the history records a silence or a passed deadline only with the next action.
A reader does not wait for it: it works them out up to its own clock, and can
show somebody as silent, or a vote as decided, before anything has recorded it.

A reader checks signatures and rules. It does not remember what it saw before, so
it cannot tell that a server is showing the group as it was earlier.

## A purchase

```mermaid
stateDiagram-v2
    direction TB
    state "Pledging" as collecting
    state "Voting" as voting
    state "Said yes" as yes
    state "Ready to be paid" as ready
    state "Said no" as no
    state "Paid" as paid
    state "Cancelled" as cancelled
    [*] --> collecting : opened
    collecting --> voting : ask
    voting --> yes : yes
    voting --> no : no
    no --> voting : ask again
    yes --> voting : ask again
    yes --> ready : use the yes
    ready --> paid : pay
    collecting --> cancelled : cancel
    voting --> cancelled : cancel
    yes --> cancelled : cancel
    ready --> cancelled : cancel
    no --> cancelled : close
    paid --> [*]
    cancelled --> [*]
```

An admin opens a purchase and is its buyer. Any admin asks for the vote; the
buyer pays, and can cancel at any point before that, a running vote included;
after a no, any admin can close it. A cancelled purchase returns its pledges.

A vote moves no money. When it ends it leaves one permission, for that purchase
and that answer, and a later action spends it. After a no, that action closes the
purchase. After a yes, paying takes two recorded actions: any admin uses the yes,
which marks the purchase ready, and the buyer pays, which moves the cash. The
page and the command that pays send both. If the second is refused, the first stays, and
the next attempt needs no new vote. The same holds for sharing out the common
fund: the vote fixes the amount for each member, and a second action returns it.

The buyer can pay or cancel only when no pledge is waiting for an answer. Closing
after a no returns every pledge, waiting ones included.

Only the last answer counts. Asking again changes nothing while the vote is
open; when it ends, its answer replaces the one not used yet, for that purchase
or for that amount. An answer already used stays used: a new answer takes back
neither the ready mark nor a payment, though a no given after the mark still
lets an admin cancel a purchase that is not paid yet. The command can ask again
after a yes; the page offers it only after a no. A question withdrawn, or asked
by an admin who then leaves or is removed, is not an answer: an unused earlier
one stays.

Only admins who are present can vote, and the number of answers needed is the
group's threshold of the admins present now, never less than one. A vote already
cast keeps counting when the one who cast it stops being an admin or leaves. The
votes of a silent admin are not counted until they return, and while every admin
is silent the question stays open.

## When the members or admins change

The money rules are told of every change and cannot refuse it.

```mermaid
flowchart TB
    gone["Leaves or is removed"]
    admin{"An admin?"}
    wind["Their purchases cancelled,<br/>their cash charged to<br/>the common fund"]
    account["Their account goes<br/>to the common fund"]
    lost["Loses the role,<br/>stays a member"]
    same["Their purchases cancelled,<br/>their cash charged to<br/>the common fund"]
    kept["Their account<br/>stays theirs"]
    gone --> admin
    admin -- "yes" --> wind
    wind --> account
    admin -- "no" --> account
    lost --> same
    same --> kept
```

A cancelled purchase returns its pledges. After any change the open votes are
counted again, so one can end without a new vote being cast: with fewer admins
present, the votes already there can be enough. With none cast it stays open. An
admin who is silent when they lose the role loses the votes they had cast.
Somebody who leaves also has the questions they asked closed as refused.

The common fund can go below zero this way. While it is below zero no pledge is
made or accepted, no purchase is paid and no money is given back to a member; a
donation brings it up again.

An admin who has gone silent keeps the role and the cash. Their ballots are not
counted until they return, and another admin can take their cash over.

Who may remove whom, how long a decision waits and how a group without admins
gets one again are the group's rules:
[kelgroups group rules](https://github.com/paolino/kelgroups/blob/e30907c62cceeca23016bb31246fcd6dda9251ed/docs/docs/group-rules.md),
at the version this program is built with.

## Where the Lean model differs

Two other pages here describe a model written in Lean, where properties of the
money rules are proved: [the money model](state-machine.md) and
[the group and votes](kelgroups-vote-machine.md). The model takes the group rules
from kelgroups at revision `9975c95`. The program's tests replay histories judged
by the money model and require the same answer at every step. The model also
writes one history of actions signed although the money rules refuse them, which
it records and counts for nothing; no test of the program replays it yet. The
model and the program differ here:

| Subject | Program | Lean model |
| --- | --- | --- |
| Group rules | those of kelgroups at `92ac6b7`, where the server reads what members write and refuses what the money rules refuse | those of kelgroups at `9975c95`, where only members read it |
| A step the compared histories mark refused | the server refuses it | either the group rules refuse it, and nothing is recorded, or only the money rules do: then the writer's own program would not have signed it, and the server would have recorded it |
| What a member's program makes of the history | the server reads it, so there is no such reading | leaves out the encryption, and that an action counts only if its signer saw the same state as the reader |
| Size of an amount | above 1,000,000,000,000 it is refused | no upper limit |
| Sharing out the common fund | a share that was voted is paid | one more check can refuse it; the compared histories set it to allow every share |
| Reasons for a refusal | the server answers with a name and a detail, which for the group rules can be only a code | the money step only refuses; the group and vote layers name some reasons; the tests compare what is accepted and what follows, not reasons |

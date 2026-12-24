# How the program works

This page is for whoever runs a server, wants to know what it has to be trusted
for, or is about to change the code. It says what the released program does. The
[guides](../usage.md) say how to use it.

| You want to know | Short answer |
| --- | --- |
| Where are my keys? | In your browser or in a folder on your computer. The server never has them. |
| Who works out the balances? | Whoever is reading: your page or your command, from the signed actions. |
| Who applies the rules? | The server when it accepts an action, and every reader again. |
| What can the server do to me? | Refuse, stop answering, or show the group as it was earlier. It cannot sign for you. |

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

The server keeps each person's signed history: their keys and every action they
signed, in order. No balance is kept as something to be believed. The group and
its money are what those actions give when they are replayed from the first one.

The other two stores are not part of the group. A locked copy of an identity is
kept for its owner, who alone can open it. The list of allowed founders exists
only on a server that gives groups on request. Losing either loses no group.

## One action

"You" is the page or the command line, acting for you. It replays everything
with the rules and shows nothing that does not hold together. A refused action
comes back with a name and a reason, and nothing is recorded.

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
before that time are applied first. Nothing is decided while nobody acts.

A reader checks signatures and rules. It does not remember what it saw before, so
it cannot tell that a server is showing the group as it was earlier.

## A purchase

```mermaid
stateDiagram-v2
    direction TB
    state "Pledging" as collecting
    state "Voting" as voting
    state "Said yes" as yes
    state "Said no" as no
    state "Paid" as paid
    state "Cancelled" as cancelled
    [*] --> collecting : opened
    collecting --> voting : ask
    voting --> yes : yes
    voting --> no : no
    no --> voting : ask again
    yes --> paid : pay
    collecting --> cancelled : cancel
    yes --> cancelled : cancel
    no --> cancelled : close
    paid --> [*]
    cancelled --> [*]
```

An admin opens a purchase and is its buyer. Any admin asks for the vote; the
buyer pays or cancels; after a no, any admin closes it. A cancelled purchase
returns its pledges.

A vote moves no money. When it ends it leaves one permission, for that purchase
and that answer, and a later action spends it: paying after a yes, closing after
a no. The same holds for sharing out the common fund: the vote fixes the amount
for each member, and a second action returns it.

The buyer can pay or cancel only when no pledge is waiting for an answer. Closing
after a no returns every pledge, waiting ones included.

One known fault: a later vote does not replace the result of an earlier one
([issue 136](https://github.com/paolino/reactivegas/issues/136)).

Only admins who are present vote, and the group's threshold is taken from their
number.

## When the members or admins change

The money rules are told of every change and cannot refuse it.

```mermaid
flowchart TB
    gone["A member leaves<br/>or is removed"]
    admin{"Were they<br/>an admin?"}
    lost["An admin loses<br/>the role"]
    wind["Purchases cancelled,<br/>pledges returned,<br/>their cash charged<br/>to the common fund"]
    account["Their account goes<br/>to the common fund"]
    gone --> admin
    admin -- "yes" --> wind
    wind -- "then" --> account
    admin -- "no" --> account
    lost -- "the same, for the role" --> wind
```

After any change the open votes are counted again, so a vote can end although
nobody voted, because the number of admins changed.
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
[the group model](kelgroups-vote-machine.md). The program's tests replay
histories judged by the money model and require the same answer at every step.
The model and the program differ here:

| Subject | Program | Lean model |
| --- | --- | --- |
| Common fund below zero | leaving and losing the admin role still happen | both are refused |
| Silent admins, waiting decisions, electing an admin when all are silent | yes | not modelled |
| Removing an admin among three or more | the one concerned has no say | they count as any other |
| Leaving | the member signs it alone | a removal the admins vote |
| A refusal | has a name and a reason | has no reason |

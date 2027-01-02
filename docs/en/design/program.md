# How the program works

This page is for whoever runs a server, wants to know what it has to be trusted
for, or is about to change the code. It says what the released program does. The
[guides](../usage.md) say how to use it.

| You want to know | Short answer |
| --- | --- |
| Who can read the money? | The members of the group. The server cannot. |
| Where are my keys? | In your browser or in a folder on your computer. The signed histories hold public keys only. A server gets your private keys only as a copy you choose to leave there, locked with a password. |
| Who works out the balances? | Whoever is reading: your page or your command, from the signed actions. |
| Who applies the rules? | The rules about members and admins: the server, and every reader again. The rules of the money: every reader, and not the server. |
| What can the server do to me? | Refuse, stop answering, or show the group as it was earlier, which you are told if you had read what is missing, and can prove if the server had signed it. It cannot sign for you or read the money, as long as the page or command you use does what this page says. |
| What does it learn when I am told something waits? | That something waits for you, from who acted, and which browser you asked to be told on. Not what it is. The service of the browser's maker learns that a notice came, and cannot read it. |
| What do I trust it for? | The web page it serves, which handles your keys in your browser, showing the latest history, and telling nobody else who the members are. |

## The parts

```mermaid
flowchart TB
    page["Web page<br/>keys in the browser"]
    cli["Command line<br/>keys in a folder"]
    server["Server<br/>checks who signs, when,<br/>and the rules about members"]
    histories[("Signed histories")]
    aside[("Locked identity copies,<br/>allowed founders,<br/>the owner's public key,<br/>which browsers to tell")]
    page -- "reads histories, sends actions" --> server
    cli -- "reads histories, sends actions" --> server
    server -- "appends what it accepts" --> histories
    server -- "keeps beside the group" --> aside
    server -. "serves" .-> page
```

The rules of the money are written once, in Haskell. The command line runs them
natively and the page runs the same code compiled to WebAssembly. The server does
not run them. Membership, admins, proposals, silence and the key of the group
come from the [kelgroups](https://github.com/paolino/kelgroups) library, which the
server runs too. The money, the purchases and the votes on them are in the
program's own rules, in the `coordinator` folder. The page is in the `web`
folder.

The server also serves the web page. Whoever runs a server chooses which page it
serves, and reading the histories back does not show what a page does with your
keys. The command line is a program you install yourself.

A person has another identity in each group. The server keeps the signed history
of each identity: its keys and every action it signed, in order. No balance is kept as something to be believed. The group and
its money are what those actions give when they are replayed from the first one.

The other two stores are not part of the group. A locked copy of an identity can
be opened by whoever has the name of the copy and its password; whoever holds the
server's files can try passwords against it. Every server keeps a list of allowed
founders, and only one that gives groups on request obeys it. Losing either loses
no group.

Whoever runs the server allows founders with a command on it, or from the page. For
the page they start the server with a PIN: the first key sent with it speaks for the
owner from then on, and the PIN is spent. The server keeps that key's public half and
a slow digest of each PIN that was used, so that none opens anything again. The key
is made each time from the secret of the owner's browser, their password and the name
of the server (Argon2id, 64 megabytes), and is kept nowhere: neither the browser nor
the password is enough alone. Each act is signed with the name of the server and the
time: it counts within five minutes, once, and only on a server of that name. After twenty
wrong PINs none is taken until the server starts again. The key signs nothing in any
group.

The page outlives its server. The browser keeps the files the page is made of and,
for each group, what the group has come to: its state as the rules leave it, the last
action, what the page tells of the past, and the rows of money, of closed purchases and
of what was not counted, each on the disk by itself and read when it is on show. This
is open to whoever reads the browser's data. The browser of an admin also keeps every
signed action, what is written for the buying still locked; a member's keeps none of
them, since the server and the admins do. The server is asked first, always: what is kept is used only
when it gives nothing, for the page's files, and does not answer, for the group. The
files are sent compressed, and a release that takes more than a few seconds to arrive
opens the next time. If the server takes nothing more from the page that is kept, the
page says so and offers to wait for the whole new release and open it. A
group shown from the browser's copy is judged by the same rules, and nothing can be
signed on it. A server that shows less than the browser has does not replace the
copy. No member goes on with less alone: more than half of the admins they knew have
to stand by it, and then they are asked. A server that says someone is not a member
does not take their copy away.

The page asks the server only for what came after what it has. In one request it says
how much of each member's history is in the browser, and it gets the rest, all of the
same moment. The rules go on from what the group had come to, and take the new actions
one after the other; the outcome is the one of the whole history
([proved of the library's model](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/lean/KelGroups/Sovereign/Checkpoint.lean#L210)),
and the tests read every group they build both
ways and compare all that the page is told. Then the new state and its rows are written
together, or not at all, and the new actions are forgotten. Two windows of one browser
write only on the state they began from: the one that comes second reads again. Where the
two make no one history, or the group
or the history of anybody in it ends elsewhere than the server says, the server lost
something or went on otherwise: nothing is kept of that reading, and the group is read
again from the server alone.

Who opens a group for the first time asks for its history some hundred actions at a time.
Each part is read, what the group had come to is written, and the part is forgotten, so
that a long history is never in memory whole. Where it stops, by a lost connection or a
closed page, it goes on the next time. Nothing read so far is shown or taken as the
person's own until the end: only there can be said whether something they had seen is
missing, and whether there is something to ask them. A part is read as it is in the whole
history
([proved of the model](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/lean/KelGroups/Sovereign/CheckpointKeys.lean#L104)),
and the tests read every group they build in parts too, and compare. A server of an
earlier release gives the history whole, as before, and so is it read where the browser
keeps nothing or what it had and what the server shows do not fit together.

Who comes back after a long time reads what they missed in parts too, some hundred
actions each. They have a state already, and each part takes its place as soon as it is
read, as if they had connected at that moment: the same is asked, and the same is
refused. Where a part has something to ask them, where something they had seen is missing
from it, or where the group waits for its admins or has moved, nothing of it is kept, and
all that is new is read at once.

The commands do the same. They keep what the group had come to in a small database for
each group, in the folder with the person's keys, and write it whole or not at all: two
commands at the same moment leave one group.

The server works from the disk too. It keeps every signed action, and beside them, in the
same file, what each group had come to; it writes the two together, or not at all. It
answers from that state, sends the histories from the disk some hundred events at a time,
and has at most 32 groups in memory, without their past. When it starts it goes on from
the state only if the same version wrote it and nothing was added to the actions since;
otherwise, or with `--check`, it judges every action again from the first and makes the
state anew. It is the same that the page does, and rests on
[the same proof](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/lean/KelGroups/Sovereign/Checkpoint.lean#L210).

A change of key is an event in the member's own history and no action of the group, so a
server put back to an older copy can show every action and still take what the replaced
key signs. Page and commands remember the last event they read of each one's history. A
server that does not have it any more has lost something, by the same rule as for an
action: whose old key is back is said, and nothing is signed there
([proved of the model](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/lean/KelGroups/Sovereign/GoingBack.lean#L159)).

## Who reads what

What the members write for the buying is locked with a key of the group that only
the members have: amounts, purchases, pledges, the votes on purchases and on the
common fund and who asked for them, and also the producers and the votes on them,
their offers, what is asked for, what is ordered, what the members write to
each other and how they say they can be reached. The rest is open to whoever holds the server's file.

| | The members | The server, and whoever has its file |
| --- | --- | --- |
| Amounts, purchases, pledges, votes on them | yes | no |
| Producers, offers, requests, orders, statements, contacts | yes | no |
| Who the members and admins are | yes | yes |
| Proposals about members and rules, and the rules | yes | yes |
| Who signed, when, and in which order | yes | yes |
| Roughly how long each action is | yes | yes |

The server answers only members, but whoever runs it has the file, which is why
the table speaks of the file.

What is not claimed:

- Who may write is not covered by the two locks. Signatures are Ed25519, which a
  large quantum computer would forge: who has one can sign as any member from
  then on.
- Whoever keeps the file now and later breaks both X25519 and ML-KEM-768 reads
  everything in it.

Two things are told to whoever asks. Whether the owner of an identifier left a
copy of their identity here, and when it last changed: the program needs it before
it can sign in. And a refused sign-in says why, so that a person
is not left to guess: that the server has no history of the identifier that
asked (`notHere`), or that the key used is one of the last sixteen the
identifier had before (`olderKey`). So anyone who knows an identifier can learn
whether this server has a history of it, and with that whether its group, or a
request to join that group, is here. An identifier is known only to those it was
shown to. That a key was had before is told only to whoever holds it.

## The key of the group

A new group has a key. It is kept in the history itself, locked once for each
member, and each member's page or command opens its own copy with the member's
key. There is no other password, and nothing more to back up.

Each copy is behind two locks: X25519, which a large quantum computer would
break, and ML-KEM-768, the [FIPS 203](https://csrc.nist.gov/pubs/fips/203/final)
standard made to withstand one. It opens only with both, so breaking one of them
alone reads nothing. Both secrets come from the member's one secret, and the
public half of the second is written in the member's identity, and again each
time its key is replaced.

```mermaid
sequenceDiagram
    participant A as Anna, admin
    participant S as Server
    participant C as Carla, new
    A->>S: add Carla, with a new key locked once for each member
    Note over S: one copy for each member, and for nobody else?
    C->>S: the history, please
    S-->>C: every action, what is about buying still locked
    Note over C: open her copy, then each earlier key, back to the first action
```

A new key is made after somebody comes, leaves, is removed or replaces their own
key. Whoever signs next brings it, whatever the action is; when a member is
added, that action is the addition itself. Nothing already written is locked
again: each key opens the one before it.

So a newcomer reads everything, from the first action. Somebody who left or was
removed can still read what was written before, if they kept it or get the
server's file, and cannot read what is written after. A key that was replaced
reads nothing written from the next action on, if the server shows the others that
it was replaced: a server that hides it can keep the old key reading.

A copy is made from the group's key by a fixed recipe, so whoever opens theirs
can make the others again and see whether they are right. A new key with a wrong
copy counts for nobody who can open their own. A newcomer whose copy is wrong
reads nothing until somebody else signs, which brings another key. Whoever lets
somebody in could also give a key that leaves out what the others have: the
newcomer then sees other accounts, until somebody else signs. From then on their
program judges the whole history again with the keys it has found, and shows what
everybody sees; what they signed meanwhile may count for nothing. The server
cannot make these checks, because it has no key.

A newcomer first has only the word of whoever let them in for the keys they
open the history with. More than half of the admins sign for them, and nobody
signs anything apart: what an admin does next is locked with the key that admin
has, and says what accounts they saw, so if it opens and agrees for the newcomer
that admin signed for both. The page and the command that shows the group say how
many have and who is missing, until it is enough. The newcomer is held back in
nothing. This is
[proved of the model](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/lean/KelGroups/Sovereign/Countersigned.lean),
as long as at most half of the admins would sign for what is false.

The library's page on
[groups only their members can read](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/docs/docs/locked-groups.md)
says how this is built, and what is proved about it.

## What the server signs

A server has a signing key of its own. It makes one the first time it starts and
keeps it beside the group's file, and it says the public half to whoever asks, at
/server. The history of a group names the key the group accepts: the first
action holds the key of the server the group was founded on, and a vote of the
admins changes it, either with a move, which names an address and a key, or alone.

With each answer about a group the server signs one line: the group, how many
actions it has recorded, the identifier of the last one, and the time.

```mermaid
flowchart TB
    answer["The server's answer:<br/>the actions, and the signed line"]
    key{"Signed with the key<br/>the group accepted?"}
    fits{"Does the line fit<br/>the actions shown?"}
    keep["Kept, with the actions it covers"]
    said["The reader is told,<br/>and can go on"]
    before{"Are all the actions of<br/>the last line kept still there?"}
    proof["The two answers together<br/>are the proof"]
    answer --> key
    key -- yes --> fits
    key -- no --> said
    fits -- yes --> before
    fits -- no --> said
    before -- yes --> keep
    before -- no --> proof
```

The line cannot stop a server from refusing an action, or from hiding one it
never signed for: a refusal leaves nothing signed. What it does is make a loss
provable to anybody who has the group: the line was signed with the key in the
group's own history. The answer to an action just sent carries such a line too, so
an action taken and then not shown is provable as well. A server that shows less
and has another key is not accused: it may have been started from an older copy.

## One action

"You" is the page or the command line, acting for you. It opens and replays
everything with the rules, and shows nothing that does not hold together.

A server gives a group to its members only, so you first sign in: you prove with
your key that you are one of them.

```mermaid
sequenceDiagram
    participant R as You
    participant S as Server
    R->>S: sign in as a member
    R->>S: what is new?
    S-->>R: signed histories
    Note over R: replay, open what is locked, check
    Note over R: allowed by the money rules?
    R->>S: a signed action, what it says about buying locked
    Note over S: signer, time, order, members' rules, key
    S-->>R: recorded, or refused
    R->>S: read again
```

An action the rules of the money do not allow is not signed, and you are told
why. The server checks the signature, the time, the order, the rules about
members and admins, and that a new key comes with a copy for each member. It takes
nothing about buying that is not locked, and it cannot judge what is.

So a program that was changed, or is faulty, can get an action recorded that
breaks the rules of the money. Every reader finds this by itself: the action
stays in the history, counts for nothing for anybody, and is shown under
"Recorded and not counted" with who signed it. Each action also carries, locked,
a fingerprint of the accounts its signer saw: one signed on other accounts counts
for nothing too. A new version therefore reads a group made by an earlier one exactly
as that one did: what it adds is not in the fingerprint until somebody uses it, and a
rule that changes holds for what is signed from then on. The program's tests keep a
group as each such version made it. There is one exception, made before any group in use
had such an action: a purchase cancelled on a vote that nobody's answer had decided,
because who asked took it back or left, no longer counts as cancelled, and what was
signed after it, by who saw it cancelled, does not count either.

The reverse does not hold. From the first action with something new in it, an earlier
program shows other accounts, and what is signed there counts for nothing. So each page
and program says with its requests how far it reads (`Reactivegas-Reads`), and the server
takes no action from one that reads less than itself, and opens no reading for it. A page
left open while the server was replaced says that it has to be reloaded, and nothing is
signed on accounts that are not those of the others.

```mermaid
flowchart TB
    recorded["Action recorded<br/>by the server"]
    opens{"Opens with the<br/>group's key?"}
    saw{"Signer saw the<br/>same accounts?"}
    rules{"Allowed by the<br/>money rules?"}
    counts["Counts"]
    not["Recorded and<br/>not counted"]
    recorded --> opens
    opens -- "yes" --> saw
    opens -- "no" --> not
    saw -- "yes" --> rules
    saw -- "no" --> not
    rules -- "yes" --> counts
    rules -- "no" --> not
```

The rules of the money have a version, voted like the other settings. A program
that does not have the version in force says so and shows no accounts.

Every action names the one before it, so two people cannot both write the next
step: the second is refused, reads again and signs again on its own.

The time in an action must not be before the group's last action, nor after the
server's clock, nor more than five minutes old. Whoever signs on a device whose
clock is ahead by no more than that goes by the time the server says. Silences and deadlines that fell
before that time are applied first.

So the history records a silence or a passed deadline only with the next action.
A reader does not wait for it: it works them out up to its own clock, and can
show somebody as silent, or a vote as decided, before anything has recorded it.

A reader checks signatures and rules, and remembers the actions it has read of
each group. When the server no longer has one of them, it says so and nothing is
signed until the server has it again, or until more than half of the admins the
person knew choose to go on without it (see
[When actions are missing](../guide/server.md#when-actions-are-missing)). A first
reading, or one from a new browser or computer, has nothing to compare with.

A group made by a version from before the money was locked is not read: its
server file is not opened, and the group has to start again. A group made with
the first version of the money rules, the one tried out before any release, is
not read either: the program says so, and the group is started again.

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

A purchase is from a producer the group knows. Any member writes one down and says
what they think of it, the admins vote on changes to what is written, and one of them
takes it off; before version 5 of the money rules the members vote it onto a list and
off it instead. A member writes down what a
producer sells and at what price, as an offer. Any member asks for what they need,
others join, and an admin answers the request with a purchase. In a purchase by an
offer each member orders what they want; the order says what it comes to, and the
pledge is what moves the money.

An admin opens a purchase and is its buyer. Any admin asks for the vote; the
buyer pays, and can cancel at any point before that, a running vote included;
after a no, any admin can close it. A cancelled purchase returns its pledges,
each to whoever made it, or to the common fund once they are not a member.

A vote moves no money. When it ends it leaves one permission, for that purchase
and that answer, and a later action spends it. After a no, that action closes the
purchase. After a yes, paying takes two recorded actions: any admin uses the yes,
which marks the purchase ready, and the buyer pays, which moves the cash. The
page and the command that pays send both. If the second is refused, the first stays, and
the next attempt needs no new vote. The same holds for sharing out the common
fund: what each member gets is fixed when the vote is asked for, and a second action
pays it.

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

Only admins who are present can vote. A vote already cast keeps counting when
the one who cast it goes silent, stops being an admin or leaves. The number of
answers needed is the group's threshold of the admins who count in that vote,
never less than one: those present, and the silent ones who have voted. A silent
admin who has not voted is not counted, and while every admin is silent the
question stays open.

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
to count, the votes already there can be enough. With none cast it stays open.
An admin who is silent when they lose the role loses the votes they had cast.
Somebody who leaves also has the questions they asked closed as refused.

A pledge of somebody who leaves, in a purchase of somebody else, stays in that
purchase. If it comes back while they are not a member, the purchase cancelled or
the pledge refused or lowered, it goes to the common fund, and the money history
says whose it was. So the accounts of the members, the common fund and what is in
open purchases always add up to the cash the admins hold.

The common fund can go below zero this way. While it is below zero no pledge is
made or accepted, no purchase is paid and no money is given back to a member; a
donation brings it up again.

An admin who has gone silent keeps the role and the cash. Their ballots are not
counted until they return, and another admin can take their cash over.

Who may remove whom, how long a decision waits and how a group without admins
gets one again are the group's rules:
[kelgroups group rules](https://github.com/paolino/kelgroups/blob/084b51d77e58fd515675ba1e515076ec7c299593/docs/docs/group-rules.md),
at the version this program is built with.

An election has one consequence of those rules that the program states wherever the
two periods are chosen. The approval that completes it starts the wait, which ends
five minutes and the waiting time after that approval: the five minutes are what
the time of an action may be behind the server's clock. The person proposed must
still be counting then, and counts for the silence time after the last thing they
did in the group. So the approvals must come within the silence time, less the
waiting time and five minutes, of that last thing; later, the election is dropped.
The program calls this the time members have to approve
(`Reactivegas.Waiting.electionTime`) and warns when it is zero or less. At exactly
zero an election still passes when the one proposed is the only member counting and
approves it themselves, since that approval is their last action.

## Where the Lean model differs

Two other pages here describe a model written in Lean, where properties of the
money rules are proved: [the money model](state-machine.md) and
[the group and votes](kelgroups-vote-machine.md). The model takes the group rules
from kelgroups at the revision the program is built with; a check
fails when the two differ. The program's tests replay histories judged by the
money model and require the same answer at every step. The model also writes one
history of actions signed although the money rules refuse them, which it records
and counts for nothing. The program's tests sign those actions on a group and
require that each action carries the signer, the time and the content the model
says, that the program shows it as the model says, and that the same money and
members follow. The tests check each history as it is written, not that no line was taken
out or repeated: the hosted checks hold the file, comparing it byte for byte with
what the model writes. A step those histories mark refused is refused either by
the group rules, and nothing is recorded, or only by the money rules: your
program would not sign it. The model and the program differ here:

| Subject | Program | Lean model |
| --- | --- | --- |
| What a member's program makes of the history | opens what is locked, and counts an action only if its signer saw the same accounts as the reader | leaves both out |
| Size of an amount | above 1,000,000,000,000 it is refused | no upper limit |
| Returning an equal share of the common fund, before version 4 of the money rules | a share that was voted is paid | one more check can refuse it; the compared histories set it to allow every share |
| Reasons for a refusal | a name and a sentence or a code, from your program for the money and from the server for the rest | the money step only refuses; the group and vote layers name some reasons; the tests compare what is accepted and what follows, not reasons |

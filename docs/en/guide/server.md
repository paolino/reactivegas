# Your group and its server

The server puts what members sign in order. It decides nothing: it cannot sign for a
member, cannot change what was signed, and cannot read amounts or purchases. What it
can do is refuse an action, be late with it, or show an older group than the one it
has.

So the server signs what it says. With every answer it signs how many actions the
group has and which is the last, with the key the group accepted when it was founded
or moved. Your browser and the command line check that signature and keep the last
one.

- If the server later shows a group without an action it had signed, you have the
  proof: see [When actions are missing](#when-actions-are-missing).
- If it does not sign, or signs with another key, the page says so under **The server
  of this group**, and the commands say so too. You can go on, but you could not
  prove what it loses.
- If it refuses what you sign, it cannot be made to take it. The group has its way
  out: every member's browser [has a copy of the whole group](#take-a-copy-of-the-whole-group),
  and the admins can [move it](#move-it) or [go on
  elsewhere](#if-the-server-stops-helping-you).

Whoever runs the server can stop your group there, but cannot keep it. Where the
admins are one or two and one of them runs the server, the others cannot reach
more than half without them: whoever runs another server starts the group from the
copy, as in [If the old server is gone](#if-the-old-server-is-gone).

## What to keep ready

Three things are enough to start again, even if the server is lost tonight:

- the file of the group, downloaded by an admin after the latest news: **Download the
  whole group**, in **Group**, under **This group**;
- the file with your identity, and its password: [You, Your identity](identity.md);
- a way to reach the others outside this page.

## If the server stops helping you

Dora buys with her neighbours. Their group is on a server that a friend of theirs
runs. One Monday the server does not answer, and the friend does not either. The
admins, Anna, Bruno and Carla, can take the group to another server without
either of them.

```mermaid
stateDiagram-v2
    [*] --> Served: on the friend's server
    Served --> Silent: the server stops answering
    Silent --> Waiting: a member gives the file to a new server
    Waiting --> Waiting: half of the admins or fewer have signed
    Waiting --> Open: more than half of all the admins have signed
    Open --> [*]: everybody goes on there
```

**What Dora sees.** Her browser still shows the group as she last read it, under
**The server does not answer**. Nothing can be signed. An admin reads there what
to do next; Dora, who is no admin, reads whom to talk to.

**Anna takes the group to a new server.** On the old page she presses **Save the
group to a file**, or has the file from before. Any member can do this step. An
admin also saves their identity to a file, in **You** under **Your identity**:
the browser keeps it for the old address only, and they sign with it at the new
one. A server that takes groups on request has to say yes first: send whoever runs
it the identifier of the group.

At the new address Anna opens **Start a group from its file**, chooses the file and
presses **Start the group here**. The group does
not open yet: it waits.

**The admins sign.** Each admin opens the new address and their identity file.
There they read where the group comes from, when the copy was last signed, who the
admins are, who has signed and how many must still. An admin who knows that this is
where the group goes presses **Sign: the group goes on here**. More than half of
all the admins must sign, silent ones included: with two admins both, with three
two. So Carla, who is away, holds nobody up. Then the group opens, with balances,
purchases, votes and admins as in the copy.

With the commands, the member who has the file starts it, and each admin, in their
own folder, signs:

```console
$ reactivegas group start choir.group --server https://new.example.org
$ reactivegas group come --server https://new.example.org
```

Before you sign, compare the copies: who saved the group last, and after which
movement. Give the longest copy there is, before anybody signs. Until then a longer one can
still be given; after the first signature no other copy is taken. What was signed
on the old server after the copy is not in it: sign it again.

**Dora follows.** She opens the new address with the identity file she saved on
the old page. The file carries what her browser had seen there, and the page
compares. The group came by the admins' signatures and not by a vote, so before
going on she reads, once: from which server it came and when, who the admins are
there, and who of the admins she knew is not. She presses **Go on anyway** or
**Choose another group**. If something she had seen is not there, she reads that too,
and can go on only if [more than half of the admins she knew](#when-actions-are-missing)
chose it.
Nothing of hers is replaced unless she goes on. A file saved by an earlier release
says only which server the group was on: there is nothing to compare, and she
reads the rest all the same.

The question is about the arrival. It is asked even if a vote has since moved the
group on, and not of somebody who was first let in after it. On the server the group has
left by a vote nothing is asked: there is nothing to go on with there.

While the group still waits she is asked nothing. She reads there how far it is, and
what the copy brought there lacks of what she had seen.

```console
$ reactivegas group follow --server https://new.example.org
```

The command asks the same before it goes on (`--yes` answers for you). It refuses
when actions you have seen are not there and the admins you knew did not choose it, and it keeps
a whole copy of the group as `group download` writes it.

**What nothing can prevent.** Anybody who was an admin in some copy of the group
can take that copy to a server and sign there. The page you read at a new address
comes from whoever runs that server, so it can be made to say nothing. Give your
identity file only to an address you have from somebody you know, and when in
doubt ask an admin you know, outside the page. The commands are your own program.

**If the old server comes back**, it knows nothing of signatures given elsewhere,
and still takes actions. What is signed there is not in the group on the new
server: go on at the new one.

## When actions are missing

A server restored from a backup, or given an older file, no longer has what was
signed since. Your browser, and the command line in its folder, remember the
actions they have read of each group. When the server no longer has one of them,
they say so before anything is signed: from which day, and how many. Whoever runs
the server, or another member, may have them.

Only the server where you saw them is said to have lost them. Another one, for
example after you open a file saved at a new address, is said not to have
everything you had seen.

Nothing is signed until the server has them again, or until the admins choose to go
on without them. No browser goes back by itself, and nobody can make one go back
alone: neither you, nor one admin, nor whoever runs the server.

**The server has less than before, and nothing was signed since.** Somebody who has
the actions gives the group in a file to whoever runs the server, who loads it:

```console
$ reactivegas recover choir.group --data group.db --server https://gas.example.org
```

The server takes a copy that has everything it has, and more. Nobody is asked
anything: everything is there again.

**Something was signed on what was left, or nobody has the actions any more.** Then
there are two histories, or one that is shorter for good, and the admins choose which
one the group goes on with. Whoever runs the server starts the group over from the copy
they chose, and writes what the server had to a file, so that nothing is thrown away:

```console
$ reactivegas recover chosen.group --data group.db --server https://gas.example.org --over before.group
```

The server then waits. More than half of the admins of that copy must sign that the group
goes on from there: in the page **Sign: the group goes on here**, with the commands
`reactivegas group come`. Whoever is missing something reads it before signing.

Then everybody who had seen what is not there is asked once: how many actions, from
which day, what of their own money was in them, and who the admins are. They go on with
**Go on anyway**, or `reactivegas group follow`. You are asked only if more than half of the admins **you
knew** stand by it, having signed for it or signed something after it. Otherwise your
browser stays with what it has, and says why.

What is left out is not part of the group any more. Nobody signs it again for you: if
it is still wanted, whoever had signed it signs it again.

If the server had signed that the group had those actions, that signature is the
proof that it lost them or hides them. In the page press **Save the proof**; the
command line writes it by itself to a file in its folder and says where. Give it to
the other members: it has what the server signed then and what it shows now. It is
the same when the server signs that it recorded what you have just signed, and then
shows the group without it.

A server with another key signed nothing of what is missing: somebody may have
started the group there from an older copy, because the first server was lost. The
page and the command say so, and **Save what the other signed** keeps the word of the
first server, which proves that the actions were there.

Your browser may still [have the group with those actions](#take-a-copy-of-the-whole-group).
An admin's browser keeps them all, and the page then says so: press **Save the group
to a file** and give the file to whoever runs the server. If you go on with what the admins
chose, the copy in the browser follows the group: save the one it has first, if you want to keep it.

- Reading a group for the first time, or from a new browser or computer, you
  cannot know that something is missing, and nothing is said.
- If you were added after the backup was made, you are no longer let in. The page
  and the command say so, and that you had read the group before.
- A group that its admins moved is not missing anything: open it at its new
  address.
- `reactivegas group follow` onto a server that holds less than you had seen says
  so, how many actions and from which day, and goes on there only if the admins
  you knew chose it.

## Moving a group to another server

A group does not depend on the server it is on. Any member can take the whole of it,
and the admins can move it.

### Take a copy of the whole group

In the page open **Group** and press **Download the whole group**, under **This
group**. With the commands:

```console
$ reactivegas group download choir.group
```

The file has every signed action of the group. The money in it is
locked, for the members alone to read. Whoever has it can see who the members are and
start the group again on a server; nobody can sign with it, and it has none of the
names you gave to others. It is what to keep in case the server is lost, together with
[your identity in a file](identity.md).

Your browser keeps what the group has come to, renewed every time you read it: the
accounts, the purchases, and what happened to your money. From then on it asks the
server only for what is new, so a group opens as quickly after ten years as after ten
days. It keeps the page as well. If the server does not answer, open the same address
in that browser: under **The server does not answer** you see the group as you last
read it. Nothing can be signed until a server answers.

The browser of an admin also keeps every signed action, and so does the server. There
**Save the group to a file** gives the same file as the download, also when the server
does not answer or has no trace of the group: with it the group can start again
elsewhere. A member who wants the whole of it downloads it.

What the browser keeps can be read by whoever uses that computer, as the page itself. In
**Group**, under **The copy of the group**, press **Remove it from this browser** if the
computer is not yours: no copy is kept there until you ask for one again.

A browser may throw away what a page keeps, for example when the disk is full or, in
Safari, when you have not opened the page for a week. So an admin does well to
download the group to a file now and then.

If a server was put back to an older copy, somebody who had replaced their key may have
the old one there again, and whoever took it could sign with it. Everybody who had read
the change is told: the page says **An old key is back**, and the commands say whose. They
sign nothing on that server until it has the change again. Whoever runs the server gives
it a newer copy of the group with `recover`.

### Move it

If the old server still works, vote there. Agree on who proposes: two proposals alike
split the approvals. Everybody saves their own identity to a file. After the vote one
person alone downloads the group and brings it to the new address; the others go there
with their identity.

The admins decide, as for every proposal. In the page an admin opens **Move the group
to another server**, a line under **This group** in **Group**, writes the new
address, presses **Move the group**, reads what will happen and presses **Propose
the move**; the admins approve it under **Proposals**.
An admin who is the only active one approves their own proposal. With the commands,
where the only active admin's proposal passes at once:

```console
$ reactivegas group move https://gas.example.org
```

The vote names the new server by its address and by the key it signs with, which the
page and the command ask it for. If it does not answer from where you are, whoever
runs it reads the key at `https://gas.example.org/server`: write it where the page
asks, or give it with `--key KEY`. Also when it answers, ask whoever runs it whether
the key is theirs: it is the one the page and the proposal show.

Before the admins vote to go back to a server the group once left, compare what
that server holds of each member with your copy: somebody who changed their key
there, and has signed elsewhere since, keeps the group out, by mistake or on
purpose.

From the moment it passes, the old server records nothing more for the group, and
tells its members where it went.

### Start it on the new server

Somebody gives the new server the group. In the page, open the new address, open
**Start a group from its file**, choose the file and press **Start the group here**.
Give a file downloaded after the vote: the old server still gives it. The file of the
group begins with `reactivegas-group`: the one with your identity is another, and does
not do here. A file from
before the vote leaves the group waiting until the admins sign, as in [If the
server stops helping you](#if-the-server-stops-helping-you).
With the commands, the first member who follows the group does it:

```console
$ reactivegas group follow
```

If the old server has gone since the vote, give the file you downloaded after it:
`reactivegas group follow --copy choir.group`.

A server that takes in new groups on request takes in a moved one in the same way.
Ask first: send whoever runs it the identifier of the group, and wait for their yes.
The page shows the address to write to when you press **Start the group here**.

### Go on there

Each member goes on with the identity they had, and everything is as it was:
balances, open purchases, votes and admins. With the commands `group follow` does it.

In the page, a browser keeps your identity for one address only. On the old page,
first save it to a file, in **You** under **Your identity**. Then follow the old
page's link to
the new address, and open the file there with **Bring here the identity you have elsewhere**: on the first page it is under **You already have an identity**. A copy of your identity left on the old server stays there: leave a new one
on the new server.

Until the group has been started there, the new address says that the group is not on
that server. A group of yours that did not move stays where it was: under **Your
groups** the new server lists it with the address it is on and a link to it.

### If the old server is gone

The admins can take it elsewhere by their own signatures, as in [If the server
stops helping you](#if-the-server-stops-helping-you). If they cannot, whoever runs
a server can start the group from a copy without them, on the computer where the
server keeps its file:

```console
$ reactivegas recover choir.group --data group.db --server https://gas.example.org
```

Members then go on with `reactivegas group follow --server https://gas.example.org`,
or open that address and their identity file. What was signed after the copy was
downloaded is not in it: whoever had seen it does not go on until somebody gives the server
a later copy, or until the admins sign that the group [goes on without
it](#when-actions-are-missing).

That server signs with a key the group has not accepted, and the page and the
command say so until the admins accept it. Ask whoever runs the server whether the
key shown is theirs. Then an admin presses **Propose to accept this key** in
**Group**, or gives `reactivegas group accept-server`, and the admins approve it as
any proposal.


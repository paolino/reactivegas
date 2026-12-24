# Usage

A buying group puts money together, pledges it to purchases, and decides by the
votes of its admins. Every action is signed by the person who does it. Members of
one group can use the web page or the command line. The page has
what a group does every day. Some rarer actions, such as proposing a change of the
group's rules, are only in the command line.

## Who is who

- A **member** has an account with the group.
- An **admin** is a member who can also hold the group's cash, open purchases
  and vote.
- The **buyer** of a purchase is the admin who opened it: they accept the pledges
  and pay the supplier.

## With the web page

Open the server's address in a browser: `http://localhost:8080` on the computer
that runs `reactivegas serve --port 8080 --data group.db`, or the address you were
given.

1. Press **Create my identity**. You have one secret, kept in that browser, and you
   get a separate identifier in each group you are in.
2. The first person chooses the three rules under **Start a new group**, presses
   **Create the group**, and sends the others the address the page has now: it
   contains the group.
3. The others open that address, create their identity and press **Ask to join**.
   The page writes a request: each sends theirs to an admin.
4. The admin pastes it under **Members**, presses **Add**, looks at who it is and
   presses **Add them**.

Only the members of a group can read it. Whoever is not one, or no longer is, sees
nothing of it.

| To | Press |
| --- | --- |
| make a member an admin | **Propose as admin** beside their name, then **Approve** under **Proposals**: the other admins, or you when you are the only one |
| put a member's cash on their account | **They gave me cash**, under **Record cash** |
| start a purchase | **Open**, under **Open a purchase** |
| take part in a purchase | **Pledge**; the buyer answers with **Accept** |
| pay for a purchase | the buyer presses **Ask the admins to vote**, the admins **Vote yes** or **Vote no**, the buyer **Pay the supplier** |
| give the pledges back | **Close it and return the pledges**, after a no |
| see what the others did | **Read again** |
| go to another of your groups | **Open**, under **Your groups** |

Your secret is in that browser, for that address. Clearing the browser's data loses
it, and an admin of each group then has to add your new identifier. See [your identity
in more than one place](#your-identity-in-more-than-one-place) to avoid that, and to
use the page from other browsers.

## With the command line

Each person sets up their own identity. The secret stays on their computer.

```console
$ reactivegas join --server https://gas.example.org
```

The first person creates the group and chooses its three rules. The command prints
the identifier of the group:

```console
$ reactivegas group create --majority more-than-1/2 --silence 14d --wait 3d
```

Who wants to join asks with that identifier. The command prints a request, to send
to an admin, who adds them with it:

```console
$ reactivegas join --server https://gas.example.org --group FO_ySEdt7pGQY8r_jKot-BEzwtklGanuS-KpeGCjulb-
$ reactivegas group add reactivegas-request:eyJldmVudCI6...
$ reactivegas group show
```

The admin sees the identifier before adding, and is asked to confirm. They can give
it a name only they see, with `reactivegas name`.

## One person, many groups

In each group you have another identifier: two groups cannot tell, from what they
read, that you are the same person. The server keeps the list of your groups, sealed
with your secret, so that on another computer or browser they are all there.

To be recognised in a new group by the people of one you are in, say so when you ask
to join: choose it in the page under **A group of yours whose members should
recognise you**, or add `--introduce GROUP`. An admin of the new group who is also in
that one reads *This is Bruno, as you know them*. To them, your two identifiers are
then one person.

`reactivegas group list` shows your groups, `reactivegas group use` chooses the one
you work in, and `reactivegas group name` gives it a name only you see.

## From election to refund

```console
$ reactivegas group make-admin bruno       # while you are the only admin it is done

$ reactivegas money deposit bruno 50       # an admin takes Bruno's cash

$ reactivegas purchase open oil            # an admin opens it and is its buyer
$ reactivegas purchase pledge oil 20       # members pledge from their account
$ reactivegas purchase accept oil bruno    # the buyer accepts each pledge

$ reactivegas purchase ask oil             # the buyer asks the admins to vote
$ reactivegas purchase vote oil yes        # each admin votes
$ reactivegas purchase pay oil             # paid from the buyer's cash

$ reactivegas purchase cancel oil          # or: cancelled, every pledge returned
```

An action the rules do not allow is refused with its reason and is not recorded.

Once there are other admins, `group make-admin` opens a proposal, and
`group show` lists it. Another admin approves it by its first letters:

```console
$ reactivegas group approve FKq
```

## How decisions are made

- One admin alone can **add** a member. A member can **leave** alone, but the last
  admin cannot leave while there are other members.
- **Removing** a member, **making** or **unmaking** an admin and **changing the
  rules** need the approval of at least half of the admins: two of three or of
  four, three of five. The others approve: the person who proposed can approve
  only when no other admin is active. A removed admin is no longer an admin.
- With three or more admins, **the admin who would be removed or unmade has no say**
  on it: their approval does not count, and at least half of the other admins must
  approve. Of three admins that is one of the two others, of four or five it is two.
  As always, not the one who proposed it. With two admins, the other one must agree.
- An open proposal is judged against the admins the group has at that moment.
- **Paying for a purchase** needs the part of the admins chosen with `--majority`.

## When somebody disappears

An admin who does nothing in the group for the time given with `--silence` stops
counting in votes. They stay an admin and keep their money, and count again as
soon as they do anything in the group, if only this:

```console
$ reactivegas group present
```

A decision about members, admins or rules that passes *only* because somebody is
silent waits for the time given with `--wait` and five minutes more, so that they
can come back and be counted. `group show` says until when; coming back later than
that changes nothing. Votes on purchases do not wait.

If every admin is silent, the members choose a new one:

```console
$ reactivegas group choose-admin carla
```

This passes with at least half of the active members after the same wait. Anything
an admin does in the group in the meantime cancels it. `new-key` is not such an
action, because it changes the identity and not the group.

## Your keys

Your secret is in one file, readable by you alone. Copy it to a safe place:
nobody can give it back to you. If a device is lost or stolen, use the copy to
replace the keys:

```console
$ reactivegas new-key
```

This replaces your key in every group. If it cannot in one of them, say because its
server does not answer, it says which: run it again when it can. The lost device
signs nothing from then on where the key was replaced. Copy the file again: the
earlier copy no longer works either.

### Your identity in more than one place

The same identity can be used from several computers and browsers. How is your
choice, and you can change it at any time. In the page everything is under **Your
identity**; the commands do the same, and open what the page wrote.

| Where | How, in the page | How, with commands | What it risks |
|---|---|---|---|
| only here | nothing to do | nothing to do | lost with this browser or computer |
| in a file | **Save to a file** | `identity save FILE` | whoever has the file can try passwords on it |
| on the server | **Leave a copy on the server** | `identity upload NAME` | whoever gets the server's data can try passwords on it |

The file and the copy are locked with a password before they leave your computer. The
server cannot open the copy. But passwords can be tried on both for as long as
somebody likes, without you knowing. A short password is found. Several random words
are not, and the page can suggest six. Nobody can recover a password you forget.

Elsewhere, open it under **I already have an identity**, or with:

```console
$ reactivegas identity load anna.identity --server https://gas.example.org
$ reactivegas identity download anna --server https://gas.example.org
```

You go on as the same member of all your groups, with the names you gave to the
others: the groups you joined after you saved the file are on the server's list.

When you replace your keys, the copy on the server gets the new secret too: that is
why its name and password are asked for. If another device changes the copy in the
same moment and the new secret is not in it, you are told, and leave it again from the
device where you replaced the keys. A file never gets the new secret, and no longer
works: save it again. Your other browsers must open the copy, or the new file, once
more.

To stop using the copy, press **Delete the copy on the server** (`identity
delete-copy`): nobody can open it any more. The browsers and computers where you had
already opened it, or a file, keep signing as you. To go back to one device only,
delete the copy and your files, then replace your keys on the device you keep: the
others sign nothing any more.

The program does not believe the server: it rebuilds the group from everybody's
signed actions each time, and refuses to show one that does not hold together.

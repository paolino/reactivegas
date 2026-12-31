# Your identity and your keys

The same identity can be used from several computers and browsers. How is your
choice, and you can change it at any time. In the page everything is in **You**,
under **Your identity**, one line for each thing you can do; the commands do the
same, and open what the page wrote.

| Where | How, in the page | How, with commands | What it risks |
|---|---|---|---|
| only here | nothing to do | nothing to do | lost with this browser or computer |
| in a file | **With a file**, then **Save to a file** | `identity save FILE` | whoever has the file can try passwords on it |
| on the server | **With a name and a password**, then **Leave a copy on the server** | `identity upload NAME` | anybody can try names and passwords on it, twenty wrong ones an hour |

The file and the copy are locked with a password before they leave your computer. The
server cannot open the copy. Whoever has the file can try passwords on it for as long as
they like, without you knowing, and so can whoever runs the server on the copy. Anybody
else asks the server, which answers one address only twenty wrong names or passwords an
hour. A short password is found. Several random words are not, and the page can suggest
six. Nobody can recover a password you forget.

Elsewhere, open it with **Bring here the identity you have elsewhere**, on the first
page under **You already have an identity**, or with the commands. If the identity you
had is not there, it may be in another browser: messaging and mail apps often open
pages in a browser of their own.

```console
$ reactivegas identity load anna.identity --server https://gas.example.org
$ reactivegas identity download anna --server https://gas.example.org
```

You go on as the same member of all your groups, with the names you gave to the
others: the groups you joined after you saved the file are on the server's list.

A file saved while you were still waiting to be added does not hold your request:
`join --server URL --group GROUP` writes it again, for the same identifier. When the
server has given your place to somebody else and you had said who you are in another
group, it cannot be written again, and no second identifier is made: send the request
from the computer or browser where you asked, or ask anew from a new folder
(`--home FOLDER`), in the page from another browser or profile.

The server keeps nothing of a waiting place it has given away. So the page, opened at
the group's address with such a file, says that the server has no trace of your
identity. Either your place went to somebody else: press **Send your request to an admin**.
Or the group is not on that server, because the admins have just moved it there: start
it from its file.

A computer or browser can end up holding two identifiers of yours for one group, as
when one request never left it and you asked again elsewhere. The one that is a member
is used. With none, the one the server knows is used, and the one that never reached it
is not sent, also after both have travelled in a file or a copy.

A key that was replaced elsewhere is said first: with no member among the identities
and one of them on an old key, you are told that, and no request is offered for
another. Replacing the key again says for which group it could not. With several
identities for the group it also says which one keeps the old key, and which other
one got the new one. If it was not you who replaced the old one, tell an admin.

If more than one is a member, the page and the commands say so. An admin can take one out with
`group remove`. What is on an account goes to the common fund when its member is
removed, so the admin first records it as given back, and then as received on the one
that stays. Money in a pledge is not on the account. Before that, wait until its
purchases are paid or cancelled, or bring the pledges to 0 yourself, from the identity
that made them. A buyer can also **Refuse** one that waits.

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
## Your keys

Your secret is in one file, `identity.json`, readable by you alone. It is in
`~/.local/share/reactivegas`, or in the folder given with `--home`. Copy it to a
safe place: nobody can give it back to you. If a device is lost or stolen, use
the copy to replace your keys:

```console
$ reactivegas new-key
```

This replaces your key in every group. If it cannot in one of them, say because its
server does not answer, it says which: run it again when it can. The lost device
signs nothing from then on where the key was replaced. Copy the file again: the
earlier copy no longer works either. In the web page the same is in **You**, under
**Your identity**: open **Replace your key** and press **Replace it now**. If
you have left a copy on the server, first write its name and its password there,
above the button: the copy gets the new key, and without them nothing is replaced.
If you are waiting for a group, the page replaces the key of the identity you asked
with too. A yes stays good, and the group starts with the new key.

Do it at once. Whoever has a copy of your identity (the folder, the browser's data,
or the file or the copy on the server with its password) can act as you, read what
you read, and replace the key before you do. So replace it from any device you still
have, as soon as you know.

If somebody did it before you, you are told that the key was replaced elsewhere, and
nothing you have signs any more. Ask an admin to remove the old member and to add you
again with a new identity: with commands in a new folder (`--home`), in the page in
another browser or another profile of this one. What is on an account goes to the
common fund when its member is removed, so the admin first records it as given back,
and then as received on the new account.

An admin's identity is harder to remove. With three admins or more, the others can.
With two, the other one can do it only after the stolen identity has been silent for
the time the group has set. A group's only admin cannot be removed while it keeps
acting.

## One person, many groups

In each group you have another identifier: two groups cannot tell, from what they
read, that you are the same person. The server keeps the list of your groups, sealed
with your secret, so that on another computer or browser they are all there.

To be recognised in a new group by the people of one you are in, say so when you ask
to join. In the page, if you came by a link, open **Be recognised by the people of
another group** and choose the group; if you write the group's identifier, choose
it under **A group of yours whose members should recognise you**. With the
commands, add `--introduce GROUP`. An admin of the new group who is also
in that one reads *This is Bruno, as you know them*. To them, your two identifiers
are then one person.

`reactivegas group list` shows your groups, `reactivegas group use` chooses the one
you work in, and `reactivegas group name` gives it a name only you see. Asking to
join another group does not change the one you work in.


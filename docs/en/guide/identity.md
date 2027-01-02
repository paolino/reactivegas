# Your identity and your keys

What you sign counts because it is signed with a secret only you have. The secret is in the
browser where you made the identity: nobody can give it back to you if you lose it.

- [How do I avoid losing it?](#keep)
- [I have a new phone](#new-phone)
- [I lost a device, or somebody may have my identity](#lost)
- [I want to take the copy off the server](#delete-copy)
- [I am in several groups](#many-groups)

In the page everything is in **You**, under **Your identity**.

## Keeping it elsewhere too {#keep}

| Where | What you press | What it risks |
|---|---|---|
| only here | nothing | lost with this browser or phone |
| in a file | **With a file**, then **Save to a file** | whoever has the file can try passwords on it |
| on the server | **With a name and a password**, then **Leave a copy on the server** | anybody can try names and passwords on it, twenty wrong ones an hour |

The file and the copy are locked with a password before they leave your phone, and the server
cannot open the copy. Whoever has the file, or runs the server, can try passwords for as long as
they like: a short one is found, several random words are not. The page can suggest six. Nobody
can recover a password you forget.

Keep the file outside the phone too, for example on a computer or in your mail: if the phone
breaks, a file that is only there is lost with it.

## On a new phone {#new-phone}

1. On the old phone, save it to a file or leave a copy on the server, as above.
2. On the new phone open the page of Reactivegas you usually use, and press **You already have an
   identity**. Choose the file, or write the name and the password of the copy: your groups are
   there again.

You are the same member, in all your groups, with the names you gave to the others. You can use the
two phones together.

**Is the old phone lost?** It still signs as you. On the new one, in this order: open the identity,
[replace the key](#lost), and only then save a file, because those of before are worth nothing now.

Do not make a new identity: you would be another member, without your money. If you have done so
already, an admin can [move the money and take one out](#two-members).

If the identity is not in the browser where you thought it was, it may be in another one: messaging
and mail apps often open pages in a browser of their own.

**No old phone, no file and no copy?** Nobody can give you that identity back. Ask to join again with
a new one, and tell an admin: they [move the money and take the old member out](#two-members).

## If you lost it, or somebody else may have it {#lost}

Do it at once, from a device you still have: whoever has your identity can act as you, and replace
the key before you do.

1. In **You**, under **Your identity**, open **Replace your key**.
2. If you left a copy on the server, write its name and its password there: the copy gets the new
   key.
3. Press **Replace it now**.

If somebody may know the password of the copy, change that first: under **With a name and a
password** leave the copy again, with the same name and a new password. Then replace the key, and
write the new password.

From then on the lost device signs nothing, and receives nothing new from the groups. Whoever can
open it can still read what was there. A file saved earlier no longer works: save it again. Your
other browsers must open the copy, or the new file, once more. If it was not possible in one of your
groups, the page says which: do it again later.

**Somebody did it before you?** The page says that the key was replaced elsewhere, and nothing you
have signs any more. Ask an admin to [move your money and take the old member out](#two-members), and
to add you with a new identity, which you make in another browser or another profile of this one.

An admin's identity is harder to remove. With three admins or more, the others can. With two, the
other one can only after the stolen identity has been silent for the days the group has set. A
group's only admin cannot be removed while it keeps acting.

## Twice in the same group {#two-members}

If you are two members of the group, the page says so. An admin:

1. waits until the purchases of the old one are paid or cancelled, or whoever opened them presses
   **Refuse** on the pledges that wait: money in a pledge is not on the account;
2. records what is on the old account as given back, and then as received on the new one;
3. proposes to remove the old member. Anything left on its account would go to the common fund.

While both are there, your browser uses the one that is a member.

## Taking the copy off the server {#delete-copy}

Press **Delete the copy on the server**: nobody can open it any more. The devices where you had
already opened it keep signing as you. To go back to one only, delete the copy and your files, then
[replace the key](#lost) on the one you keep.

## One person, many groups {#many-groups}

In each group you have another identifier: two groups cannot tell, from what they
read, that you are the same person. The server keeps the list of your groups, locked
with your secret, so that they are all there on another phone.

To be recognised in a new group by the people of one you are in, say so when you ask
to join: if you came by a link, open **Be recognised by the people of
another group** and choose the group; if you write the group's identifier, choose
it under **A group of yours whose members should recognise you**. An admin of the new group who is
also in that one reads *This is Bruno, as you know them*.

## Rare cases

- A file saved while you were still waiting to be added does not hold your request. If the page says
  that the server has no trace of your identity, press **Send your request to an admin**. If instead
  the admins have just moved the group there, start it from its file.
- If two of your devices change the copy in the same moment and the new key is not in it, the page
  says so: leave it again from where you replaced the key.

## With commands {#commands}

The commands do the same, and open what the page wrote. Your secret is in one file,
`identity.json`, readable by you alone, in `~/.local/share/reactivegas` or in the folder given with
`--home`.

- `identity save FILE` saves it to a file, `identity upload NAME` leaves a copy on the server,
  `identity delete-copy` deletes it.
- `new-key` replaces the key in every group, and says where it cannot.
- `join --server URL --group GROUP` writes a request again, for the same identifier. If your place
  went to somebody else, ask from a new folder. `--introduce GROUP` has you recognised by the people
  of a group of yours.
- `group list` shows your groups, `group use` chooses the one you work in, `group name` gives it a
  name only you see.

To open a file or the copy elsewhere:

```console
$ reactivegas identity load anna.identity --server https://gas.example.org
$ reactivegas identity download anna --server https://gas.example.org
```

The program does not believe the server: it rebuilds the group from everybody's
signed actions each time, and refuses to show one that does not hold together.

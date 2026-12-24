# Installation

This page is for whoever runs a group's server or wants to use the command line.
Members who use the web page need only a browser and the server's address.

One program is the server, the command line and the web page. It runs on Linux
(x86-64) with nothing installed.

## Download

Take the archive of the [latest release](https://github.com/paolino/reactivegas/releases),
unpack it anywhere and run the program inside:

```console
$ tar -xzf reactivegas-<version>-linux-x86_64.tar.gz
$ ./reactivegas/bin/reactivegas --version
```

Keep the `reactivegas` folder whole: the program finds its libraries and the web
page beside it. The other pages write the command as `reactivegas`. To have it
under that name in your terminal:

```console
$ export PATH="$PWD/reactivegas/bin:$PATH"
```

To check that an archive is the one of its release, see [Releases](releases.md).

## Run a server

```console
$ reactivegas serve --port 8080 --data group.db
```

It runs until you stop it. Open `http://localhost:8080` on the same computer and
you have the web page.

Everything the group signs is kept in the file given with `--data`. Copy that
file to make a backup. That file holds no passwords and no private keys, and what
members write about money is locked in it: whoever has it can read who the members
and admins are and who signed when, but not the amounts or the purchases, and
cannot sign for a member.

A file made by a version from before the money was locked is not read: the server
does not start on it, and says `is not read by this version`. Start with a new
file: the group has to start again. The command line does not take an identity
file kept by that version either, and asks for another folder (`--home`).

Members can leave [a locked copy of their identity](usage.md#your-identity-in-more-than-one-place)
on the server. The copies are in `group.db.copies`, beside the file of the group, with the
sealed list of each member's groups: copy that too, or after a loss those members
cannot open theirs. The server cannot read them,
but whoever has the file can try passwords on them: keep it as you would keep keys.

## Let others reach it

The server listens on every network address of the computer, without
encryption. For people outside your own computer, put a web server with a
certificate (nginx, Caddy, Traefik) in front, passing everything to the port,
and let the port itself be reached only from that web server:

```nginx
location / {
    proxy_pass http://127.0.0.1:8080;
    proxy_set_header Host $host;
    client_max_body_size 64m;
}
```

Then tell the server the name members reach it under, as it is in the address. It
takes a sign-in only under a name it was given, and without one only the computer
it runs on can sign in:

```console
$ reactivegas serve --port 8080 --data group.db --name gas.example.org
```

Members then open the `https://` address. Over plain `http://` from another
computer, the page's **Copy** buttons cannot copy, and ask you to select the text.

Every action carries the time of the device that signs it. The server refuses one
that is in the future or more than five minutes old, so keep the clocks right.

## Run a server for other groups

One server can hold any number of groups. On a public one, give your email address,
and only the people you allow can create a group:

```console
$ reactivegas serve --port 8080 --data group.db --ask-at you@example.org
```

Everybody else finds a form in the page, **Ask for a new group**. They write the
group's name, who they are, the history of the group, where it is and why they
want to switch. The page then opens an email to you from their own mail program;
the server does not see it. The email ends with the identifier of the first
admin.

When you have talked and agreed, allow that identifier, on the server:

```console
$ reactivegas founder allow IDENTIFIER --data group.db
```

That person presses **They said yes: look again** in the page and can now create
one group. `founder disallow` takes back a permission that was not used, and
`founder list` shows who was allowed. The members of the groups already there
notice nothing. The permissions are in `group.db.founders`, beside the file of
the groups: copy it too.

A group that [moves to your server](usage.md#moving-a-group-to-another-server) is let
in the same way: they send you the identifier of the group, you allow it, and then
they choose its file in the page or follow it with the command. A group whose old
server is gone and whose admins did not move it starts only with
`reactivegas recover`, which you run yourself.

A request to the server can be of 256 kilobytes at most, which leaves room for a
group of about a thousand members, and the file of a group that moves in of 64 megabytes: a web server in front must let that through, as
`client_max_body_size` does above. Each identity has one locked copy
at most. For people who never signed anything in a group the server keeps 1000 copies and 1000 lists of
groups, and one identity starts at most 50 lists: none of these is ever deleted, since a copy may be
somebody's only backup, so when the room is full a newcomer is told and can save to a file, and members
are not touched.

Of the identities that wait to be added the server keeps 200 for each group, and 2000 that name no
group it has. When that room is full the one that has waited longest gives way to the newcomer, and is
taken again by their own program, or with the request an admin has. Who was removed from a group can still
change their key there, 100 times at most, until added again.

How many requests somebody can make in a minute is for the web server in front to limit.

## Build from source

With [Nix](https://nixos.org/download.html), with flakes enabled:

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator' --accept-flake-config
$ ./result/bin/reactivegas --help
```

`--accept-flake-config` lets Nix use the project's cache of built programs.
Without the cache the first build may compile a Haskell compiler, which takes a
long time.

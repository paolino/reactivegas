# Installation

One program is the server, the command line and the web page. It runs on Linux
(x86-64) with nothing installed. You need it to run a group's server, or to use
the command line; members who use the web page only need a browser.

## Download

Take the archive of the [latest release](https://github.com/paolino/reactivegas/releases),
unpack it anywhere and run the program inside:

```console
$ tar -xzf reactivegas-<version>-linux-x86_64.tar.gz
$ ./reactivegas/bin/reactivegas --version
```

Keep the `reactivegas` folder whole: the program finds its libraries and the web
page beside it. To check that an archive is the one of its release, see
[Releases](releases.md).

## Run a server

```console
$ reactivegas serve --port 8080 --data group.db
```

Everything the group signs is kept in the file given with `--data`. Copy that
file to make a backup. The server holds no keys and no passwords: it cannot act
for a member, and whoever has the file can read the group but not change it.

Members can leave [a locked copy of their identity](usage.md#your-identity-in-more-than-one-place)
on the server. The copies are in `group.db.copies`, beside the file of the group, with the
sealed list of each member's groups: copy that too, or after a loss those members
cannot open theirs. The server cannot read them,
but whoever has the file can try passwords on them: keep it as you would keep keys.

The web page is served at the same address. For people outside your network, put
a web server with a certificate (nginx, Caddy, Traefik) in front, passing
everything to the port:

```nginx
location / {
    proxy_pass http://127.0.0.1:8080;
    proxy_set_header Host $host;
}
```

Then tell the server the name members reach it under, as it is in the address. It
takes a sign-in only under a name it was given, and without one nobody can read a
group:

```console
$ reactivegas serve --port 8080 --data group.db --name gas.example.org
```

Every action carries the time of the device that signs it. The server refuses one
that is in the future or more than five minutes old, so keep the clocks right.

## Run a server for other groups

One server can hold any number of groups. On a public one, give your email address,
and only the people you allow can create a group:

```console
$ reactivegas serve --port 8080 --data group.db --ask-at you@example.org
```

Everybody else finds a form in the page, **Ask for a new group**. They write who they
are, the history of the group, where it is and why they want to switch, and the page
opens an email to you from their own mail program. The server does not see it. The
email ends with the identifier of the first admin.

When you have talked and agreed, allow that identifier, on the server:

```console
$ reactivegas founder allow <identifier> --data group.db
```

That person can now create one group. `founder disallow` takes back a permission that
was not used, and `founder list` shows who was allowed. The members of the groups
already there notice nothing. The permissions are in `group.db.founders`, beside the
file of the groups: copy it too.

A request to the server can be of 64 kilobytes at most. Each identity has one locked copy
at most, and the server keeps 1000 for people who never signed anything in a group. How many requests somebody
can make in a minute is for the web server in front to limit.

## Build from source

With [Nix](https://nixos.org/download.html):

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator'
$ ./result/bin/reactivegas --help
```

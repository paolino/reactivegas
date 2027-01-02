# Installation

This page is for whoever runs a group's server or wants to use the command line.
Members who use the web page need only a browser and the server's address.

One program is the server, the command line and the web page. It runs on Linux
(x86-64) with nothing installed.

## Download

Take the archive of the [latest release](https://github.com/paolino/reactivegas/releases),
unpack it anywhere and run the program inside:

```console
$ tar -xzf reactivegas-v<version>-linux-x86_64.tar.gz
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

To try it on your own computer:

```console
$ reactivegas serve --port 8080 --data group.db
```

It runs until you stop it. Open `http://localhost:8080` on the same computer and
you have the web page.

On starting it says the whole path of the file given with `--data`, where
everything the groups sign is kept. When that file is new it says so too: **the
server then starts with no group**. If there should be some, stop it and give
`--data` the file that holds them: a path like `group.db` means a file in the
folder you start the program from.

A file made by a version from before the money was locked is not read: the server
does not start on it, and says `is not read by this version`. Start with a new
file: the group has to start again. The command line does not take an identity
file kept by that version either, and asks for another folder (`--home`).

## Keep it running

For others to use it, the server has to start with the computer and after a
failure. These steps are for a Linux computer with systemd, a name that leads to
it (`gas.example.org` below) and the archive unpacked into `/opt`:

```console
$ sudo tar -xzf reactivegas-v<version>-linux-x86_64.tar.gz -C /opt
$ sudo useradd --system reactivegas
$ sudo mkdir -p /var/lib/reactivegas /var/backups/reactivegas
$ sudo chown reactivegas: /var/lib/reactivegas /var/backups/reactivegas
$ sudo chmod 700 /var/lib/reactivegas /var/backups/reactivegas
```

Both folders are for that user alone: whoever can read the
[locked copies of identities](#what-to-keep) can try passwords on them.

Write this as `/etc/systemd/system/reactivegas.service`, with your own name after
`--name`:

```ini
[Unit]
Description=Reactivegas
After=network-online.target
Wants=network-online.target

[Service]
User=reactivegas
UMask=0077
ExecStart=/opt/reactivegas/bin/reactivegas serve --listen 127.0.0.1 --port 8080 --data /var/lib/reactivegas/group.db --name gas.example.org
Restart=on-failure
RestartSec=5

[Install]
WantedBy=multi-user.target
```

```console
$ sudo systemctl daemon-reload
$ sudo systemctl enable --now reactivegas
$ sudo journalctl -u reactivegas -n 5
```

The last command shows what the server said on starting: check the path of the
file.

`--listen 127.0.0.1` takes requests from this computer only, so that nobody
reaches the server without going through the web server below. Without it the
server listens on every network address of the computer, without encryption.

`--name` is the name members reach the server under, as it is in the address. The
server takes a sign-in only under a name it was given: with `--name` set, open it
and use the command line with `https://gas.example.org`, also on the server
itself.

## Let others reach it

Put a web server with a certificate in front. This is the whole of it for nginx,
with nginx and certbot installed (on Debian or Ubuntu:
`sudo apt install nginx certbot python3-certbot-nginx`). First get the certificate:

```console
$ sudo certbot certonly --nginx -d gas.example.org --deploy-hook "systemctl reload nginx"
```

Then write this as `/etc/nginx/conf.d/reactivegas.conf` and run
`sudo systemctl reload nginx`:

```nginx
limit_req_zone $binary_remote_addr zone=reactivegas:10m rate=10r/s;

server {
    listen 80;
    listen [::]:80;
    server_name gas.example.org;
    return 301 https://$host$request_uri;
}

server {
    listen 443 ssl;
    listen [::]:443 ssl;
    server_name gas.example.org;

    ssl_certificate     /etc/letsencrypt/live/gas.example.org/fullchain.pem;
    ssl_certificate_key /etc/letsencrypt/live/gas.example.org/privkey.pem;

    location / {
        limit_req zone=reactivegas burst=300 nodelay;
        limit_req_status 429;
        proxy_pass http://127.0.0.1:8080;
        proxy_set_header Host $host;
        proxy_set_header X-Forwarded-For $remote_addr;
        client_max_body_size 64m;
    }
}
```

Nothing but nginx's ports, 80 and 443, needs to be open to the outside.

Then open `https://gas.example.org` in a browser: you have the web page, and can
[start a group](guide/start-a-group.md). The address is what members need.

The limit says how fast one address may ask: 300 requests at once, then 10 a
second. Keep it that large or larger. Reading the page of a group asks for every
member's history, and a group of forty members stays well inside it; a small
limit leaves members with a page that does not load. A member who is asked to
wait reads: "The server is busy or limits how often it is asked". Members behind
the same address, as in one house, share the limit, and a script that signs one
thing after another is asked to wait.

Every action carries the time of the device that signs it. The server refuses one
that is in the future or more than five minutes old. A device whose clock is ahead
by no more than five minutes signs at the time the server says; further ahead, it
is told to set the clock right.

## Run a server for other groups

One server can hold any number of groups. On a public one, give your email
address, and only the people you allow can create a group. You allow them from the
page, once you have shown it with a PIN that you are the one who runs the server.
Choose a PIN of at least 6 letters or numbers, and with it in place of `PIN` add `--ask-at` and `--owner-pin`
to the end of the `ExecStart` line of the service file,

```ini
ExecStart=/opt/reactivegas/bin/reactivegas serve --listen 127.0.0.1 --port 8080 --data /var/lib/reactivegas/group.db --name gas.example.org --ask-at you@example.org --owner-pin PIN
```

and restart:

```console
$ sudo systemctl daemon-reload
$ sudo systemctl restart reactivegas
```

### Become its manager

1. Open the address of your server with `/#owner` at the end, as in
   `https://gas.example.org/#owner`, in the browser you will use for this.
2. Write **The PIN of the server**, choose a password, and press **Become the
   manager**.

From then on the server does what your password and that browser sign together, and
nobody else's word. The PIN is spent: you can take it out of the service file. After
20 wrong PINs the server takes none until it is started again, with any PIN that was not
used. Whoever can log in to the server sees the options of its programs. If others can, write
`REACTIVEGAS_OWNER_PIN=` and the PIN in a file that only root reads, and name the file
after `EnvironmentFile=` in the service file instead.

The password is asked each time you allow a group, and is kept nowhere. If you forget
it, or lose the browser, start the server with **a new PIN** and do the two steps
again: the groups stay, and the earlier browser can allow nobody any more. A restored
backup brings back who managed the server when it was made, and forgets the PINs used
since: start it with a new one. The
identity that makes the key is the one of that browser: with [its file or its
copy](guide/identity.md) and the same password you manage the
server from another browser too.

It is a power over who can create a group on your server. Inside the groups you have
no more than anybody else, and you cannot read them unless you are a member.

### Allow a group

For a group of your own there is nothing to write: in that browser the page asks for
your manager password and begins. Everybody else finds a form in the page, **Ask for a new group**. They write the
group's name, who they are, the history of the group, where it is and why they
want to switch. The page then opens an email to you from their own mail program;
the server does not see it. The email says which page to come back to, and ends with
a link for you and the identifier of the first admin. The page has them make their
identity and choose how to keep it before it offers the form.

When you have talked and agreed, open the link in the browser you manage the server
from. The page shows who asks: check that it is the identifier in the email, write
your password and press **Allow**. Then answer the email. **Not now** changes nothing.

At `/#owner` you find who was allowed and who has created their group, and **Take
back** for a permission that was not used.

The same can be done on the server, without the page:

```console
$ sudo -u reactivegas /opt/reactivegas/bin/reactivegas founder allow IDENTIFIER --data /var/lib/reactivegas/group.db
```

That person presses **You got a yes? Look again** in the page and can now create
one group. `founder disallow` takes back a permission that was not used, and
`founder list` shows who was allowed. The members of the groups already there
notice nothing.

**To say no, do nothing**: no group is created without your permission, and the
program sends no refusal, so answer their email yourself. A permission that was
used cannot be taken back: the program has no command that removes a group.

A group that [moves to your server](guide/server.md#moving-a-group-to-another-server) is let
in the same way: they send you the identifier of the group, you allow it, and then
they choose its file in the page or follow it with the command. A group whose old
server is gone and whose admins did not move it starts only with
`reactivegas recover`, which you run yourself.

A request to the server can be of 256 kilobytes at most, which leaves room for a
group of about a thousand members. A step of somebody's identity can be of 8
kilobytes, and the file of a group that moves in of 64 megabytes: a web server in
front must let that through, as
`client_max_body_size` does in the file for nginx. Each identity has one locked copy
at most. For people who never signed anything in a group the server keeps 1000 copies and 1000 lists of
groups, and one identity starts at most 50 lists: none of these is ever deleted, since a copy may be
somebody's only backup, so when the room is full a newcomer is told and can save to a file, and members
are not touched. What a short link stands for is kept locked, at most 20000 of them, 300 in an
hour from one address, each until 90 days after it was last opened.

Of the identities that wait to be added the server keeps 200 for each group, and 2000 that name no
group it has. When that room is full the one that has waited longest gives way to the newcomer, and is
taken again by their own program, or with the request an admin has. Who was removed from a group can still
change their key there, 100 times at most, until added again.

## What to keep

| What | Where, as above |
| --- | --- |
| The groups and everything signed | `/var/lib/reactivegas/group.db` |
| The locked copies of members' identities, the list of each member's groups, and what short links stand for | `/var/lib/reactivegas/group.db.copies` |
| Who may create a group | `/var/lib/reactivegas/group.db.founders` |
| On which browsers members asked to be told something, not in the backup: opening the page writes it again | `/var/lib/reactivegas/group.db.alerts` |
| How the server is started (`--name`, `--ask-at`) | `/etc/systemd/system/reactivegas.service` |
| The web server | `/etc/nginx/conf.d/reactivegas.conf` |

The first three are what a backup copies. The files hold no passwords and no
private keys, and what members write about money is locked in them: whoever has
them can read who the members and admins are and who signed when, but not the
amounts or the purchases, and cannot sign for a member. The server cannot read
the [copies of identities](guide/identity.md)
either, but whoever has `group.db.copies` can try passwords on them: keep backups
as you would keep keys. A certificate can be obtained again.

To [tell members that something waits for them](guide/the-page.md#alerts)
the server calls the services of the browsers over HTTPS: `fcm.googleapis.com`,
`updates.push.services.mozilla.com`, `*.push.apple.com` and `*.notify.windows.com`, and no
other address. It needs the certificates a system usually has (the package `ca-certificates`),
which a bare container lacks. Where it cannot reach them, only the notices are missing, and
the server's log says so.

## Back up

While the server runs:

```console
$ sudo -u reactivegas /opt/reactivegas/bin/reactivegas backup \
    --data /var/lib/reactivegas/group.db --to /var/backups/reactivegas/$(date +%F)
```

It writes the three files into the folder, opens each one to check it, and says
what it wrote. The files, and the folder it makes, can be read only by the user
who runs it. It never writes over an earlier backup. Do not copy the files of a
running server yourself: such a copy can fail to open.

To do it every night, write this line in `/etc/cron.d/reactivegas-backup`:

```text
30 3 * * * reactivegas /opt/reactivegas/bin/reactivegas backup --data /var/lib/reactivegas/group.db --to /var/backups/reactivegas/$(date +\%F)
```

Keep a copy of the backups on another computer: a backup on the same disk goes
with it. Take the copy with `sudo`, and keep it where only you can read it.

## Restore a backup

A backup holds what was signed up to the moment it was made. What was signed
afterwards is not in it, and members who had seen it sign nothing until the server
has it again: their own page or command says so. Whoever has the group with those
actions, an admin above all, gives it to you in a file, and you load it with
`reactivegas recover` before anything else is signed. If nobody has them, the admins
choose to go on without: see [When actions are
missing](guide/server.md#when-actions-are-missing). Permissions to create a group are
given again.

```console
$ sudo systemctl stop reactivegas
$ sudo mkdir /var/lib/reactivegas/before-restore
$ sudo sh -c 'mv /var/lib/reactivegas/group.db* /var/lib/reactivegas/before-restore/'
$ sudo sh -c 'cp /var/backups/reactivegas/2026-12-24/* /var/lib/reactivegas/'
$ sudo sh -c 'chown reactivegas: /var/lib/reactivegas/group.db*'
$ sudo systemctl start reactivegas
```

Move all the old files away, also any whose name ends in `-journal`: left beside
a restored file, one of those can damage it. Then open the page and check that
the group shows what you expect.

The server goes on from what each group had come to, which it keeps in the same
file beside the signed actions, and does not read them all again at each start. If
you fear that the disk damaged the file, add `--check` to the `ExecStart` line once:
the server then reads every action again from the first, and stops if one is not as
it was signed. A new version always does so the first time it starts.

## Change to a new version

1. Back up. If the version you run has no `backup` command, stop the server
   first and copy the three files.
2. Note which version you run: `/opt/reactivegas/bin/reactivegas --version`
   shows the version and the commit it was built from.
3. Stop the server, put the old program aside and unpack the new one:

    ```console
    $ sudo systemctl stop reactivegas
    $ sudo mv /opt/reactivegas /opt/reactivegas.old
    $ sudo tar -xzf reactivegas-v<version>-linux-x86_64.tar.gz -C /opt
    $ sudo systemctl start reactivegas
    $ sudo journalctl -u reactivegas -n 5
    ```

4. The server should say it listens, with the path of your file and nothing about
   the file being new. If it says `is not read by this version`, the file is of a
   version the new one does not read: stop the server, move `/opt/reactivegas.old`
   back and start it again.

Keep the old folder until members have signed something with the new version.
Members reload the page. Who uses the command line gets the new program after the server
has it, not before: a program newer than its server reads the group and signs nothing there.

## Build from source

With [Nix](https://nixos.org/download.html), with flakes enabled:

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator' --accept-flake-config
$ ./result/bin/reactivegas --help
```

`--accept-flake-config` lets Nix use the project's cache of built programs.
Without the cache the first build may compile a Haskell compiler, which takes a
long time.

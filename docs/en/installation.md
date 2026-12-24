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

The web page is served at the same address. For people outside your network, put
a web server with a certificate (nginx, Caddy, Traefik) in front, passing
everything to the port:

```nginx
location / {
    proxy_pass http://127.0.0.1:8080;
}
```

Every action carries the time of the device that signs it. The server refuses one
that is in the future or more than five minutes old, so keep the clocks right.

## Build from source

With [Nix](https://nixos.org/download.html):

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator'
$ ./result/bin/reactivegas --help
```

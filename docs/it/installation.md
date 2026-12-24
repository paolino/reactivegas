# Installazione

Un solo programma fa da server, da riga di comando e da pagina web. Gira su Linux
(x86-64) senza installare altro. Serve a chi tiene il server del gruppo o vuole
usare la riga di comando; a chi usa la pagina web basta un browser.

## Scaricare

Prendi l'archivio dell'[ultima versione](https://github.com/paolino/reactivegas/releases),
aprilo dove vuoi e avvia il programma che contiene:

```console
$ tar -xzf reactivegas-<versione>-linux-x86_64.tar.gz
$ ./reactivegas/bin/reactivegas --version
```

La cartella `reactivegas` va tenuta intera: il programma trova lì accanto le sue
librerie e la pagina web. Per verificare che un archivio sia quello della sua
versione, vedi [Releases](../en/releases.md) (in inglese).

## Avviare un server

```console
$ reactivegas serve --port 8080 --data gruppo.db
```

Tutto ciò che il gruppo firma sta nel file indicato con `--data`. Per farne una
copia di sicurezza basta copiare quel file. Il server non ha chiavi né password:
non può agire al posto di un membro, e chi possiede il file può leggere il gruppo
ma non cambiarlo.

La pagina web è allo stesso indirizzo. Per chi sta fuori dalla tua rete, mettici
davanti un server web con un certificato (nginx, Caddy, Traefik) che passi tutto
alla porta:

```nginx
location / {
    proxy_pass http://127.0.0.1:8080;
}
```

Ogni azione porta l'ora del dispositivo che la firma. Il server rifiuta quelle nel
futuro o più vecchie di cinque minuti: tieni giusti gli orologi.

## Costruire dai sorgenti

Con [Nix](https://nixos.org/download.html):

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator'
$ ./result/bin/reactivegas --help
```

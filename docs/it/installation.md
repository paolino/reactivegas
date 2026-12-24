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

I membri possono lasciare sul server [una copia chiusa della loro identità](usage.md#la-tua-identita-in-piu-posti).
Le copie stanno in `gruppo.db.copies`, accanto al file del gruppo, con l'elenco
sigillato dei gruppi di ogni membro: copia anche quello, o
dopo una perdita quei membri non potranno aprire la loro. Il server non le può leggere, ma
chi ha il file può provarci delle password: custodiscilo come si custodiscono le chiavi.

La pagina web è allo stesso indirizzo. Per chi sta fuori dalla tua rete, mettici
davanti un server web con un certificato (nginx, Caddy, Traefik) che passi tutto
alla porta:

```nginx
location / {
    proxy_pass http://127.0.0.1:8080;
    proxy_set_header Host $host;
}
```

Poi di' al server con quale nome lo raggiungono i membri, come sta nell'indirizzo.
Accetta un accesso solo con un nome che gli è stato dato, e senza nessuno può
leggere un gruppo:

```console
$ reactivegas serve --port 8080 --data gruppo.db --name gas.example.org
```

Ogni azione porta l'ora del dispositivo che la firma. Il server rifiuta quelle nel
futuro o più vecchie di cinque minuti: tieni giusti gli orologi.

## Un server per altri gruppi

Un server può contenere quanti gruppi vuoi. Su uno pubblico, indica il tuo indirizzo
email, e solo le persone che autorizzi potranno creare un gruppo:

```console
$ reactivegas serve --port 8080 --data gruppo.db --ask-at tu@example.org
```

Gli altri trovano nella pagina un modulo, **Ask for a new group**. Scrivono chi sono,
la storia del gruppo, dove si trova e perché vogliono passare a questo sistema, e la
pagina apre un'email per te dal loro programma di posta. Il server non la vede.
L'email finisce con l'identificativo del primo responsabile.

Quando vi siete parlati e siete d'accordo, autorizza quell'identificativo, sul server:

```console
$ reactivegas founder allow <identificativo> --data gruppo.db
```

Quella persona può ora creare un gruppo. `founder disallow` ritira un permesso non
usato, e `founder list` mostra chi è stato autorizzato. I membri dei gruppi che ci
sono già non notano nulla. I permessi stanno in `gruppo.db.founders`, accanto al file
dei gruppi: copia anche quello.

Una richiesta al server può essere al massimo di 64 kilobyte. Ogni identità ha al massimo
una copia chiusa, e il server ne tiene 1000 per chi non ha mai firmato nulla in un gruppo. Quante richieste si
possono fare in un minuto lo limita il server web che sta davanti.

## Costruire dai sorgenti

Con [Nix](https://nixos.org/download.html):

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator'
$ ./result/bin/reactivegas --help
```

# Installazione

Questa pagina è per chi tiene il server di un gruppo o vuole usare la riga di
comando. A chi usa la pagina web bastano un browser e l'indirizzo del server.

Un solo programma fa da server, da riga di comando e da pagina web. Gira su Linux
(x86-64) senza installare altro. Il programma parla inglese; la pagina italiano o inglese, secondo la lingua del browser.

## Scaricare

Prendi l'archivio dell'[ultima versione](https://github.com/paolino/reactivegas/releases),
aprilo dove vuoi e avvia il programma che contiene:

```console
$ tar -xzf reactivegas-<versione>-linux-x86_64.tar.gz
$ ./reactivegas/bin/reactivegas --version
```

La cartella `reactivegas` va tenuta intera: il programma trova lì accanto le sue
librerie e la pagina web. Le altre pagine scrivono il comando come `reactivegas`.
Per averlo con quel nome nel terminale:

```console
$ export PATH="$PWD/reactivegas/bin:$PATH"
```

Per verificare che un archivio sia quello della sua versione, vedi
[Releases](releases.md) (in inglese).

## Avviare un server

```console
$ reactivegas serve --port 8080 --data gruppo.db
```

Resta in funzione finché non lo fermi. Apri `http://localhost:8080` sullo stesso
computer e hai la pagina web.

Tutto ciò che il gruppo firma sta nel file indicato con `--data`. Per farne una
copia di sicurezza basta copiare quel file. Il file non contiene password né chiavi
private, e ciò che i membri scrivono sul denaro vi è chiuso: chi lo possiede può
leggere chi sono i membri e i responsabili e chi ha firmato quando, ma non le cifre
né gli acquisti, e non può firmare al posto di un membro.

Un file fatto da una versione di prima che il denaro fosse chiuso non viene letto:
il server non si avvia, e dice `is not read by this version`. Si parte con un
file nuovo: il gruppo deve ricominciare. La riga di comando non accetta nemmeno il
file dell'identità tenuto da quella versione, e chiede un'altra cartella
(`--home`).

I membri possono lasciare sul server [una copia chiusa della loro identità](usage.md#la-tua-identita-in-piu-posti).
Le copie stanno in `gruppo.db.copies`, accanto al file del gruppo, con l'elenco
sigillato dei gruppi di ogni membro: copia anche quello, o
dopo una perdita quei membri non potranno aprire la loro. Il server non le può leggere, ma
chi ha il file può provarci delle password: custodiscilo come si custodiscono le chiavi.

## Farlo raggiungere dagli altri

Il server risponde su tutti gli indirizzi di rete del computer, senza cifratura.
Per chi sta fuori dal tuo computer, mettici davanti un server web con un
certificato (nginx, Caddy, Traefik) che passi tutto alla porta, e fai in modo che
la porta sia raggiungibile solo da quel server web:

```nginx
location / {
    proxy_pass http://127.0.0.1:8080;
    proxy_set_header Host $host;
    client_max_body_size 64m;
}
```

Poi di' al server con quale nome lo raggiungono i membri, come sta nell'indirizzo.
Accetta un accesso solo con un nome che gli è stato dato, e senza può entrare solo
il computer su cui gira:

```console
$ reactivegas serve --port 8080 --data gruppo.db --name gas.example.org
```

I membri aprono poi l'indirizzo `https://`. Con un semplice `http://` da un altro
computer, i pulsanti **Copia** della pagina non possono copiare, e chiedono di
selezionare il testo.

Ogni azione porta l'ora del dispositivo che la firma. Il server rifiuta quelle nel
futuro o più vecchie di cinque minuti: tieni giusti gli orologi.

## Un server per altri gruppi

Un server può contenere quanti gruppi vuoi. Su uno pubblico, indica il tuo indirizzo
email, e solo le persone che autorizzi potranno creare un gruppo:

```console
$ reactivegas serve --port 8080 --data gruppo.db --ask-at tu@example.org
```

Gli altri trovano nella pagina un modulo, **Chiedi un nuovo gruppo**. Scrivono il nome
del gruppo, chi sono, la sua storia, dove si trova e perché vogliono passare a
questo sistema. La pagina apre allora un'email per te dal loro programma di posta:
il server non la vede. L'email finisce con l'identificativo del primo
responsabile.

Quando vi siete parlati e siete d'accordo, autorizza quell'identificativo, sul server:

```console
$ reactivegas founder allow IDENTIFICATIVO --data gruppo.db
```

Quella persona preme nella pagina **Hanno detto sì: guarda di nuovo** e può ora creare un
gruppo. `founder disallow` ritira un permesso non usato, e `founder list` mostra
chi è stato autorizzato. I membri dei gruppi che ci sono già non notano nulla. I
permessi stanno in `gruppo.db.founders`, accanto al file dei gruppi: copia
anche quello.

Un gruppo che [si sposta sul tuo server](usage.md#spostare-un-gruppo-su-un-altro-server) viene
accolto allo stesso modo: ti mandano l'identificativo del gruppo, lo autorizzi, e poi
scelgono il suo file nella pagina o lo seguono con il comando. Un gruppo il cui vecchio
server non c'è più e che i responsabili non hanno spostato riparte solo con
`reactivegas recover`, che esegui tu.

Una richiesta al server può essere al massimo di 256 kilobyte, che bastano per un
gruppo di circa mille membri, e il file di un gruppo che si sposta di 64 megabyte: il server web che sta davanti deve lasciarlo passare, come fa
`client_max_body_size` qui sopra. Ogni identità ha al massimo
una copia chiusa. Per chi non ha mai firmato nulla in un gruppo il server tiene 1000 copie e 1000 elenchi
di gruppi, e una stessa identità ne apre al massimo 50: nessuno di questi viene mai cancellato, perché una
copia può essere l'unica di qualcuno, quindi quando il posto è pieno chi arriva viene avvisato e può
salvare su un file, e i membri non ne sono toccati.

Delle identità che aspettano di essere aggiunte il server ne tiene 200 per ogni gruppo, e 2000 che non
nominano un gruppo che ha. Quando il posto è pieno, quella che aspetta da più tempo lo lascia a chi
arriva, e viene ripresa dal suo programma, o con la richiesta che ha un responsabile. Chi è stato tolto da
un gruppo può ancora cambiare lì la sua chiave, al massimo 100 volte, finché non viene aggiunto di nuovo.

Quante richieste si possono fare in un minuto lo limita il server web che sta davanti.

## Costruire dai sorgenti

Con [Nix](https://nixos.org/download.html), con i flake abilitati:

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator' --accept-flake-config
$ ./result/bin/reactivegas --help
```

`--accept-flake-config` lascia che Nix usi la cache del progetto con i programmi
già compilati. Senza la cache la prima compilazione può dover compilare un
compilatore Haskell, e ci vuole molto tempo.

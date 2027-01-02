# Installazione

Questa pagina è per chi tiene il server di un gruppo o vuole usare la riga di
comando. A chi usa la pagina web bastano un browser e l'indirizzo del server.

Un solo programma fa da server, da riga di comando e da pagina web. Gira su Linux
(x86-64) senza installare altro. Il programma parla inglese; la pagina italiano o inglese, secondo la lingua del browser.

## Scaricare

Prendi l'archivio dell'[ultima versione](https://github.com/paolino/reactivegas/releases),
aprilo dove vuoi e avvia il programma che contiene:

```console
$ tar -xzf reactivegas-v<versione>-linux-x86_64.tar.gz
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

Per provarlo sul tuo computer:

```console
$ reactivegas serve --port 8080 --data gruppo.db
```

Resta in funzione finché non lo fermi. Apri `http://localhost:8080` sullo stesso
computer e hai la pagina web.

All'avvio dice il percorso intero del file indicato con `--data`, dove sta tutto
ciò che i gruppi firmano. Quando quel file è nuovo dice anche quello
(`This file is new`): **il server parte allora senza nessun gruppo**. Se ce ne
dovrebbero essere, fermalo e indica con `--data` il file che li contiene: un
percorso come `gruppo.db` è un file nella cartella da cui avvii il programma.

Un file fatto da una versione di prima che i soldi fossero chiusi non viene letto:
il server non si avvia, e dice `is not read by this version`. Si parte con un
file nuovo: il gruppo deve ricominciare. La riga di comando non accetta nemmeno il
file dell'identità tenuto da quella versione, e chiede un'altra cartella
(`--home`).

## Tenerlo in funzione

Perché gli altri possano usarlo, il server deve partire con il computer e dopo un
guasto. Questi passi sono per un computer Linux con systemd, un nome che porta a
quel computer (qui sotto `gas.example.org`) e l'archivio aperto in `/opt`:

```console
$ sudo tar -xzf reactivegas-v<versione>-linux-x86_64.tar.gz -C /opt
$ sudo useradd --system reactivegas
$ sudo mkdir -p /var/lib/reactivegas /var/backups/reactivegas
$ sudo chown reactivegas: /var/lib/reactivegas /var/backups/reactivegas
$ sudo chmod 700 /var/lib/reactivegas /var/backups/reactivegas
```

Le due cartelle sono solo di quell'utente: chi può leggere le
[copie chiuse delle identità](#che-cosa-conservare) può provarci delle password.

Scrivi questo in `/etc/systemd/system/reactivegas.service`, con il tuo nome dopo
`--name`:

```ini
[Unit]
Description=Reactivegas
After=network-online.target
Wants=network-online.target

[Service]
User=reactivegas
UMask=0077
ExecStart=/opt/reactivegas/bin/reactivegas serve --listen 127.0.0.1 --port 8080 --data /var/lib/reactivegas/gruppo.db --name gas.example.org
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

L'ultimo comando mostra ciò che il server ha detto all'avvio: controlla il
percorso del file.

`--listen 127.0.0.1` accetta richieste solo da questo computer, così nessuno
raggiunge il server senza passare dal server web descritto sotto. Senza, il server
risponde su tutti gli indirizzi di rete del computer, senza cifratura.

`--name` è il nome con cui i membri raggiungono il server, come sta
nell'indirizzo. Il server accetta un accesso solo con un nome che gli è stato
dato: con `--name`, aprilo e usa la riga di comando con
`https://gas.example.org`, anche sul server stesso.

## Farlo raggiungere dagli altri

Mettici davanti un server web con un certificato. Questo è tutto ciò che serve con
nginx, con nginx e certbot installati (su Debian o Ubuntu:
`sudo apt install nginx certbot python3-certbot-nginx`). Prima prendi il certificato:

```console
$ sudo certbot certonly --nginx -d gas.example.org --deploy-hook "systemctl reload nginx"
```

Poi scrivi questo in `/etc/nginx/conf.d/reactivegas.conf` ed esegui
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

All'esterno devono essere aperte solo le porte di nginx, 80 e 443.

Poi apri `https://gas.example.org` in un browser: c'è la pagina web, e puoi
[creare un gruppo](guide/start-a-group.md). L'indirizzo è quello che serve ai
membri.

Il limite dice quanto in fretta può chiedere un indirizzo: 300 richieste insieme,
poi 10 al secondo. Tienilo almeno così largo. Leggere la pagina di un gruppo
chiede la storia di ogni membro, e un gruppo di quaranta membri ci sta largamente;
con un limite stretto la pagina non si carica. Il membro a cui si chiede di
aspettare legge: «Il server è occupato o limita le richieste». I membri dietro lo
stesso indirizzo, come in una stessa casa, si dividono il limite, e a uno script
che firma una cosa dopo l'altra si chiede di aspettare.

Ogni azione porta l'ora del dispositivo che la firma. Il server rifiuta quelle nel
futuro o più vecchie di cinque minuti. Un dispositivo con l'orologio avanti di non
più di cinque minuti firma all'ora che dice il server; se è più avanti, gli si dice
di regolarlo.

## Un server per altri gruppi

Un server può contenere quanti gruppi vuoi. Su uno pubblico, indica il tuo indirizzo
email, e solo le persone che autorizzi potranno creare un gruppo. Le autorizzi dalla
pagina, dopo averle mostrato con un PIN che il server lo gestisci tu. Scegli il PIN,
almeno 6 lettere o numeri, mettilo al posto di `PIN` e aggiungi `--ask-at` e `--owner-pin` in fondo alla riga
`ExecStart` del file del servizio,

```ini
ExecStart=/opt/reactivegas/bin/reactivegas serve --listen 127.0.0.1 --port 8080 --data /var/lib/reactivegas/gruppo.db --name gas.example.org --ask-at tu@example.org --owner-pin PIN
```

e riavvia:

```console
$ sudo systemctl daemon-reload
$ sudo systemctl restart reactivegas
```

### Diventarne il gestore { #become-its-manager }

1. Apri l'indirizzo del tuo server con `/#owner` in fondo, per esempio
   `https://gas.example.org/#owner`, nel browser che userai per questo.
2. Scrivi **Il PIN del server**, scegli una password e premi **Diventa il gestore**.

Da quel momento il server fa ciò che la tua password e quel browser firmano insieme, e
non ascolta nessun altro. Il PIN è consumato: puoi toglierlo dal file del servizio. Dopo
20 PIN sbagliati il server non ne accetta altri finché non viene riavviato, con un PIN
mai usato. Chi può entrare nel server vede le opzioni dei suoi programmi. Se altri possono, scrivi
`REACTIVEGAS_OWNER_PIN=` e il PIN in un file che legge solo root, e indica il file dopo
`EnvironmentFile=` nel file del servizio.

La password ti viene chiesta ogni volta che autorizzi un gruppo, e non è conservata da
nessuna parte. Se la dimentichi, o perdi il browser, avvia il server con **un PIN
nuovo** e rifai i due passi: i gruppi restano, e il browser di prima non può più
autorizzare nessuno. Una copia di sicurezza ripristinata riporta chi gestiva il server
quando fu fatta, e dimentica i PIN usati dopo: avvialo con uno nuovo. L'identità che crea la chiave è quella di quel browser: con [il
suo file o la sua copia](guide/identity.md) e la stessa password
gestisci il server anche da un altro browser.

È un potere su chi può creare un gruppo sul tuo server. Dentro i gruppi non ne hai più
degli altri, e non puoi leggerli se non ne sei un membro.

### Autorizzare un gruppo

Per un gruppo tuo non c'è niente da scrivere: in quel browser la pagina ti chiede la
password di gestore e comincia. Gli altri trovano nella pagina un modulo, **Chiedi un nuovo gruppo**. Scrivono il nome
del gruppo, chi sono, la sua storia, dove si trova e perché vogliono passare a
questo sistema. La pagina apre allora un'email per te dal loro programma di posta:
il server non la vede. L'email dice a quale pagina tornare e finisce con un link per te
e con l'identificativo del primo responsabile. Prima di offrire il modulo, la pagina fa
creare l'identità e scegliere come conservarla.

Quando vi siete parlati e siete d'accordo, apri il link nel browser da cui gestisci il
server. La pagina mostra chi chiede: controlla che sia l'identificativo dell'email,
scrivi la tua password e premi **Autorizza**. Poi rispondi all'email. **Non ora** non
cambia nulla.

A `/#owner` trovi chi è stato autorizzato e chi ha già creato il suo gruppo, e **Togli**
per un permesso non usato.

Lo stesso si può fare sul server, senza la pagina:

```console
$ sudo -u reactivegas /opt/reactivegas/bin/reactivegas founder allow IDENTIFICATIVO --data /var/lib/reactivegas/gruppo.db
```

Quella persona preme nella pagina **Hai avuto un sì? Guarda di nuovo** e può ora creare un
gruppo. `founder disallow` ritira un permesso non usato, e `founder list` mostra
chi è stato autorizzato. I membri dei gruppi che ci sono già non notano nulla.

**Per dire di no, non fare niente**: nessun gruppo nasce senza il tuo permesso, e
il programma non manda rifiuti, quindi rispondi tu alla loro email. Un permesso
usato non si può ritirare: il programma non ha un comando che tolga un gruppo.

Un gruppo che [si sposta sul tuo server](guide/server.md#spostare-un-gruppo-su-un-altro-server) viene
accolto allo stesso modo: ti mandano l'identificativo del gruppo, lo autorizzi, e poi
scelgono il suo file nella pagina o lo seguono con il comando. Un gruppo il cui vecchio
server non c'è più e che i responsabili non hanno spostato riparte solo con
`reactivegas recover`, che esegui tu.

Una richiesta al server può essere al massimo di 256 kilobyte, che bastano per un
gruppo di circa mille membri, e il file di un gruppo che si sposta di 64 megabyte: il server web che sta davanti deve lasciarlo passare, come fa
`client_max_body_size` nel file di nginx. Ogni identità ha al massimo
una copia chiusa. Per chi non ha mai firmato nulla in un gruppo il server tiene 1000 copie e 1000 elenchi
di gruppi, e una stessa identità ne apre al massimo 50: nessuno di questi viene mai cancellato, perché una
copia può essere l'unica di qualcuno, quindi quando il posto è pieno chi arriva viene avvisato e può
salvare su un file, e i membri non ne sono toccati. Quello che dice un link corto sta chiuso sul server: 20000 al
massimo, 300 all'ora da uno stesso indirizzo, ognuno fino a 90 giorni dopo l'ultima volta che è stato aperto.

Delle identità che aspettano di essere aggiunte il server ne tiene 200 per ogni gruppo, e 2000 che non
nominano un gruppo che ha. Quando il posto è pieno, quella che aspetta da più tempo lo lascia a chi
arriva, e viene ripresa dal suo programma, o con la richiesta che ha un responsabile. Chi è stato tolto da
un gruppo può ancora cambiare lì la sua chiave, al massimo 100 volte, finché non viene aggiunto di nuovo.

## Che cosa conservare

| Che cosa | Dove, come sopra |
| --- | --- |
| I gruppi e tutto ciò che è stato firmato | `/var/lib/reactivegas/gruppo.db` |
| Le copie chiuse delle identità dei membri, l'elenco dei gruppi di ognuno, e quello che dicono i link corti | `/var/lib/reactivegas/gruppo.db.copies` |
| Chi può creare un gruppo | `/var/lib/reactivegas/gruppo.db.founders` |
| Su quali browser i membri hanno chiesto di essere avvisati, non nella copia di sicurezza: aprire la pagina lo riscrive | `/var/lib/reactivegas/gruppo.db.alerts` |
| Come si avvia il server (`--name`, `--ask-at`) | `/etc/systemd/system/reactivegas.service` |
| Il server web | `/etc/nginx/conf.d/reactivegas.conf` |

I primi tre sono quelli che una copia di sicurezza copia. I file non contengono
password né chiavi private, e ciò che i membri scrivono sui soldi vi è chiuso:
chi li possiede può leggere chi sono i membri e i responsabili e chi ha firmato
quando, ma non le cifre né gli acquisti, e non può firmare al posto di un membro.
Il server non può leggere nemmeno le
[copie delle identità](guide/identity.md), ma chi ha
`gruppo.db.copies` può provarci delle password: custodisci le copie di sicurezza
come si custodiscono le chiavi. Un certificato si può ottenere di nuovo.

Per [avvisare i membri che qualcosa li aspetta](guide/the-page.md#alerts)
il server chiama in HTTPS i servizi dei browser: `fcm.googleapis.com`,
`updates.push.services.mozilla.com`, `*.push.apple.com` e `*.notify.windows.com`, e nessun
altro indirizzo. Gli servono i certificati che un sistema ha di solito (il pacchetto
`ca-certificates`), e che un container spoglio non ha. Dove non li raggiunge, mancano solo gli
avvisi, e il registro del server lo dice.

## Fare una copia di sicurezza

Mentre il server è in funzione:

```console
$ sudo -u reactivegas /opt/reactivegas/bin/reactivegas backup \
    --data /var/lib/reactivegas/gruppo.db --to /var/backups/reactivegas/$(date +%F)
```

Scrive i tre file nella cartella, apre ognuno per controllarlo e dice che cosa ha
scritto. I file, e la cartella che crea, li può leggere solo
l'utente che lo esegue. Non scrive mai sopra una copia precedente. Non copiare da te i file di un
server in funzione: una copia così può non aprirsi.

Per farla ogni notte, scrivi questa riga in `/etc/cron.d/reactivegas-backup`:

```text
30 3 * * * reactivegas /opt/reactivegas/bin/reactivegas backup --data /var/lib/reactivegas/gruppo.db --to /var/backups/reactivegas/$(date +\%F)
```

Tieni una copia delle copie di sicurezza su un altro computer: una copia sullo
stesso disco se ne va con lui. Prendi la copia con `sudo` e tienila dove puoi
leggerla solo tu.

## Ripristinare una copia di sicurezza

Una copia contiene ciò che era stato firmato fino al momento in cui è stata fatta.
Ciò che è stato firmato dopo non c'è, e i membri che l'avevano visto non firmano nulla
finché il server non ce l'ha di nuovo: lo dicono la loro pagina e il loro comando. Chi ha
il gruppo con quelle azioni, soprattutto un responsabile, te lo dà in un file, e tu lo
carichi con `reactivegas recover` prima che si firmi altro. Se non le ha nessuno, i
responsabili scelgono di andare avanti senza: vedi [Quando mancano delle
azioni](guide/server.md#when-actions-are-missing). I permessi di creare un gruppo vanno
dati di nuovo.

```console
$ sudo systemctl stop reactivegas
$ sudo mkdir /var/lib/reactivegas/prima-del-ripristino
$ sudo sh -c 'mv /var/lib/reactivegas/gruppo.db* /var/lib/reactivegas/prima-del-ripristino/'
$ sudo sh -c 'cp /var/backups/reactivegas/2026-12-24/* /var/lib/reactivegas/'
$ sudo sh -c 'chown reactivegas: /var/lib/reactivegas/gruppo.db*'
$ sudo systemctl start reactivegas
```

Sposta via tutti i file vecchi, anche quelli il cui nome finisce in `-journal`:
lasciato accanto a un file ripristinato, uno di quelli lo può rovinare. Poi apri
la pagina e controlla che il gruppo mostri ciò che ti aspetti.

Il server riparte da dove ogni gruppo era arrivato, che tiene nello stesso file
accanto alle azioni firmate, e non le rilegge tutte a ogni avvio. Se temi che il
disco abbia rovinato il file, aggiungi per una volta `--check` alla riga
`ExecStart`: il server allora rilegge ogni azione dalla prima, e si ferma se una non
è come è stata firmata. Una versione nuova lo fa sempre al suo primo avvio.

## Passare a una versione nuova

1. Fai una copia di sicurezza. Se la versione in funzione non ha il comando
   `backup`, prima ferma il server e copia i tre file.
2. Annota quale versione hai: `/opt/reactivegas/bin/reactivegas --version` mostra
   la versione e il commit da cui è costruita.
3. Ferma il server, metti da parte il programma vecchio e apri quello nuovo:

    ```console
    $ sudo systemctl stop reactivegas
    $ sudo mv /opt/reactivegas /opt/reactivegas.old
    $ sudo tar -xzf reactivegas-v<versione>-linux-x86_64.tar.gz -C /opt
    $ sudo systemctl start reactivegas
    $ sudo journalctl -u reactivegas -n 5
    ```

4. Il server deve dire che è in ascolto, con il percorso del tuo file e nulla sul
   file nuovo. Se dice `is not read by this version`, il file è di una versione che
   quella nuova non legge: ferma il server, rimetti al suo posto
   `/opt/reactivegas.old` e riavvialo.

Tieni la cartella vecchia finché i membri non hanno firmato qualcosa con la
versione nuova. I membri ricaricano la pagina. Chi usa la riga di comando prende il
programma nuovo dopo il server, non prima: un programma più nuovo del suo server legge
il gruppo e lì non firma nulla.

## Costruire dai sorgenti

Con [Nix](https://nixos.org/download.html), con i flake abilitati:

```console
$ nix build 'github:paolino/reactivegas?dir=coordinator' --accept-flake-config
$ ./result/bin/reactivegas --help
```

`--accept-flake-config` lascia che Nix usi la cache del progetto con i programmi
già compilati. Senza la cache la prima compilazione può dover compilare un
compilatore Haskell, e ci vuole molto tempo.

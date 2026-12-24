# Uso

Un gruppo d'acquisto mette insieme il denaro, lo impegna negli acquisti e decide
con i voti dei suoi responsabili. Ogni azione è firmata da chi la compie. La
pagina web e la riga di comando fanno le stesse cose; qui si mostra la riga di
comando. Il programma parla inglese.

## Chi è chi

- Un **membro** (*member*) ha un conto presso il gruppo.
- Un **responsabile** (*admin*) è un membro che può anche tenere la cassa, aprire
  acquisti e votare.
- Il **referente** di un acquisto è il responsabile che l'ha aperto: accetta gli
  impegni e paga il fornitore.

## Cominciare

Ognuno crea la propria identità. Le chiavi restano sul suo computer.

```console
$ reactivegas join --server https://gas.example.org
```

Il comando stampa un identificativo: dallo a un responsabile, che ti aggiunge. La
prima persona crea il gruppo e ne sceglie le tre regole:

```console
$ reactivegas group create --majority more-than-1/2 --silence 14d --wait 3d
$ reactivegas group add FG7BeHWjUlugZG0npxV3pC1Q2zsLTcFWt1xBqp16n9PF
$ reactivegas name FG7BeHWjUlugZG0npxV3pC1Q2zsLTcFWt1xBqp16n9PF bruno
```

Il nuovo membro apre il gruppo con l'identificativo stampato da `group create`:

```console
$ reactivegas group use FO_ySEdt7pGQY8r_jKot-BEzwtklGanuS-KpeGCjulb-
$ reactivegas group show
```

## Dall'elezione al rimborso

```console
$ reactivegas group make-admin bruno       # se sei l'unico responsabile, è fatto

$ reactivegas money deposit bruno 50       # un responsabile riceve i contanti di Bruno

$ reactivegas purchase open oil            # un responsabile lo apre e ne è referente
$ reactivegas purchase pledge oil 20       # i membri impegnano denaro del conto
$ reactivegas purchase accept oil bruno    # il referente accetta ogni impegno

$ reactivegas purchase ask oil             # il referente chiede l'assenso
$ reactivegas purchase vote oil yes        # ogni responsabile vota
$ reactivegas purchase pay oil             # pagato dalla cassa del referente

$ reactivegas purchase cancel oil          # oppure: annullato, impegni restituiti
```

Un'azione che le regole non permettono è rifiutata con il motivo e non resta
registrata.

Quando ci sono altri responsabili, `group make-admin` apre una proposta, che
`group show` elenca. Un altro responsabile la approva dalle prime lettere:

```console
$ reactivegas group approve FKq
```

## Come si decide

- Un responsabile da solo può **aggiungere** un membro. Un membro può **andarsene**
  da solo, ma l'ultimo responsabile non può finché ci sono altri membri.
- **Togliere** un membro, **nominare** o **revocare** un responsabile e **cambiare
  le regole** richiede l'approvazione di almeno metà dei responsabili: due su tre o
  su quattro, tre su cinque. Approvano gli altri: chi ha proposto può approvare solo
  se nessun altro responsabile è attivo. Un responsabile tolto dal gruppo non è più
  responsabile.
- Una proposta aperta si giudica sui responsabili che il gruppo ha in quel momento.
- **Pagare un acquisto** richiede la parte di responsabili scelta con `--majority`.

## Quando qualcuno sparisce

Un responsabile che non fa nulla nel gruppo per il tempo indicato con `--silence`
smette di contare nei voti. Resta responsabile, il suo denaro non si tocca, e torna
a contare appena fa qualcosa nel gruppo, anche solo questo:

```console
$ reactivegas group present
```

Una decisione su membri, responsabili o regole che passa *solo* perché qualcuno
tace aspetta il tempo indicato con `--wait` e cinque minuti in più, così chi tace
può tornare ed essere contato. `group show` dice fino a quando: tornare dopo non
cambia nulla. I voti sugli acquisti non aspettano.

Se tutti i responsabili tacciono, i membri ne scelgono uno nuovo:

```console
$ reactivegas group choose-admin carla
```

Passa con almeno metà dei membri attivi dopo la stessa attesa. Qualunque cosa un
responsabile faccia nel gruppo nel frattempo la annulla. `new-key` non basta, perché
cambia l'identità e non il gruppo.

## Le tue chiavi

La tua identità è in un solo file, leggibile solo da te. Copialo in un posto
sicuro: nessuno può restituirtelo. Se perdi un dispositivo o te lo rubano, usa la
copia per sostituire la chiave:

```console
$ reactivegas new-key
```

La pagina web tiene le sue chiavi nel browser. Il programma non si fida del server:
ricostruisce ogni volta il gruppo dalle azioni firmate di tutti, e rifiuta di
mostrarne uno che non torna.

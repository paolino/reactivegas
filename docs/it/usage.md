# Uso

Un gruppo d'acquisto mette insieme il denaro, lo impegna negli acquisti e decide
con i voti dei suoi responsabili. Ogni azione è firmata da chi la compie. In un
gruppo ognuno può usare la pagina web o la riga di comando. La pagina ha
quello che un gruppo fa ogni giorno. Alcune azioni più rare, come proporre un cambio
delle regole del gruppo, sono solo nella riga di comando. Il programma parla inglese.

## Chi è chi

- Un **membro** (*member*) ha un conto presso il gruppo.
- Un **responsabile** (*admin*) è un membro che può anche tenere la cassa, aprire
  acquisti e votare.
- Il **referente** di un acquisto è il responsabile che l'ha aperto: accetta gli
  impegni e paga il fornitore.

## Con la pagina web

Apri nel browser l'indirizzo del server: `http://localhost:8080` sul computer dove
gira `reactivegas serve --port 8080 --data group.db`, oppure l'indirizzo che ti
hanno dato.

1. Premi **Create my identity**. La pagina mostra il tuo identificativo.
2. La prima persona sceglie le tre regole sotto **Start a new group**, preme
   **Create the group** e manda agli altri l'indirizzo che la pagina ha adesso:
   contiene il gruppo.
3. Gli altri aprono quell'indirizzo, creano la propria identità e danno il loro
   identificativo a un responsabile, che lo scrive sotto **Members** e preme **Add**.

| Per | Premi |
| --- | --- |
| nominare un responsabile | **Propose as admin** accanto al nome, poi **Approve** sotto **Proposals**: gli altri responsabili, o tu se sei l'unico |
| mettere sul conto i contanti di un membro | **They gave me cash**, sotto **Record cash** |
| aprire un acquisto | **Open**, sotto **Open a purchase** |
| partecipare a un acquisto | **Pledge**; il referente risponde con **Accept** |
| pagare un acquisto | il referente preme **Ask the admins to vote**, i responsabili **Vote yes** o **Vote no**, il referente **Pay the supplier** |
| restituire gli impegni | **Close it and return the pledges**, dopo un no |
| vedere cosa hanno fatto gli altri | **Read again** |

Le tue chiavi stanno in quel browser, per quell'indirizzo. Cancellare i dati del
browser fa perdere l'identità, e un responsabile deve poi aggiungere quella nuova.
Per evitarlo, e per usare la pagina da altri browser, vedi [la tua identità in più
posti](#la-tua-identita-in-piu-posti).

## Con la riga di comando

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
- Con tre o più responsabili, **chi verrebbe tolto o revocato non decide su di sé**:
  la sua approvazione non conta, e deve approvare almeno metà degli altri
  responsabili. Con tre responsabili ne basta uno degli altri due, con quattro o
  cinque ne servono due. Come sempre, non chi ha proposto. Con due responsabili,
  l'altro deve essere d'accordo.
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

Da quel momento il dispositivo perso non firma più nulla. Copia di nuovo il file:
nemmeno la copia di prima funziona più.

### La tua identità in più posti { #la-tua-identita-in-piu-posti }

La stessa identità si può usare da più computer e browser. Il modo lo scegli tu, e
puoi cambiarlo quando vuoi. Nella pagina è tutto sotto **Your identity**; i comandi
fanno lo stesso, e aprono quello che ha scritto la pagina.

| Dove | Come, nella pagina | Come, con i comandi | Che cosa rischi |
|---|---|---|---|
| solo qui | niente da fare | niente da fare | si perde con questo browser o computer |
| in un file | **Save to a file** | `identity save FILE` | chi ha il file può provarci delle password |
| sul server | **Leave a copy on the server** | `identity upload NAME` | chi ottiene i dati del server può provarci delle password |

Il file e la copia vengono chiusi con una password prima di lasciare il tuo computer.
Il server non può aprire la copia. Però su entrambi si possono provare password
quanto si vuole, senza che tu lo sappia. Una password corta si trova. Più parole a
caso no, e la pagina può proporne sei. Nessuno può recuperare una password che
dimentichi.

Altrove, aprila sotto **I already have an identity**, oppure con:

```console
$ reactivegas identity load anna.identity --server https://gas.example.org
$ reactivegas identity download anna --server https://gas.example.org
```

Continui come lo stesso membro, con i nomi che hai dato agli altri. Il gruppo si apre
con il suo indirizzo, o con `group use`.

Quando sostituisci la chiave, anche la copia sul server riceve quella nuova: per
questo ti vengono chiesti il suo nome e la sua password. Se nello stesso momento un altro
dispositivo cambia la copia e la chiave nuova non c'è, te lo diciamo, e la lasci di nuovo
dal dispositivo dove hai sostituito la chiave.
Un file non riceve mai la chiave nuova, e non funziona più: salvalo di nuovo. I tuoi altri
browser devono aprire ancora una volta la copia, o il file nuovo.

Per non usare più la copia, premi **Delete the copy on the server** (`identity
delete-copy`): nessuno la può più aprire. I browser e i computer dove l'avevi già aperta,
o dove hai aperto un file, continuano a firmare come te. Per tornare a un dispositivo
solo, cancella la copia e i tuoi file, poi sostituisci la chiave sul dispositivo che
tieni: gli altri non firmano più nulla.

La pagina web tiene le sue chiavi nel browser. Il programma non si fida del server:
ricostruisce ogni volta il gruppo dalle azioni firmate di tutti, e rifiuta di
mostrarne uno che non torna.

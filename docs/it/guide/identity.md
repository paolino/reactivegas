# La tua identità e le tue chiavi

La stessa identità si può usare da più computer e browser. Il modo lo scegli tu, e
puoi cambiarlo quando vuoi. Nella pagina è tutto in **Tu**, sotto **La tua identità**, una riga per ogni cosa che
puoi fare; i comandi fanno lo stesso, e aprono quello che ha scritto la pagina.

| Dove | Come, nella pagina | Come, con i comandi | Che cosa rischi |
|---|---|---|---|
| solo qui | niente da fare | niente da fare | si perde con questo browser o computer |
| in un file | **Con un file**, poi **Salva in un file** | `identity save FILE` | chi ha il file può provarci delle password |
| sul server | **Con un nome e una password**, poi **Lascia una copia sul server** | `identity upload NAME` | chiunque può provarci nomi e password, venti sbagliati l'ora |

Il file e la copia vengono chiusi con una password prima di lasciare il tuo computer.
Il server non può aprire la copia. Chi ha il file può provarci password quanto vuole,
senza che tu lo sappia, e lo stesso può chi gestisce il server con la copia. Chiunque
altro deve chiedere al server, che a uno stesso indirizzo risponde solo a venti nomi o
password sbagliati l'ora. Una password corta si trova. Più parole a caso no, e la pagina
può proporne sei. Nessuno può recuperare una password che dimentichi.

Altrove, aprila con **Porta qui l'identità che hai altrove**, sulla prima pagina sotto
**Hai già un'identità**, oppure con i comandi:

```console
$ reactivegas identity load anna.identity --server https://gas.example.org
$ reactivegas identity download anna --server https://gas.example.org
```

Continui come lo stesso membro di tutti i tuoi gruppi, con i nomi che hai dato agli
altri: i gruppi in cui sei entrato dopo aver salvato il file sono nell'elenco sul
server.

Un file salvato mentre aspettavi ancora di essere aggiunto non contiene la tua
richiesta: `join --server URL --group GRUPPO` la scrive di nuovo, per lo stesso
identificativo. Quando il server ha dato il tuo posto a un altro e tu avevi detto chi
sei in un altro gruppo, non si può riscrivere, e non viene creato un secondo
identificativo: manda la richiesta dal computer o dal browser da cui l'hai chiesta,
oppure chiedi di nuovo da una cartella nuova (`--home CARTELLA`), nella pagina da un
altro browser o profilo.

Di un posto in attesa dato a un altro il server non conserva nulla. Perciò la pagina,
aperta all'indirizzo del gruppo con un file così, dice che il server non ha traccia
della tua identità. O il tuo posto è andato a qualcun altro: premi
**Manda la tua richiesta a un responsabile**. Oppure il gruppo non è su quel server, perché i
responsabili l'hanno appena spostato lì: fallo ripartire dal suo file.

Un computer o un browser può trovarsi con due tuoi identificativi per lo stesso
gruppo, per esempio quando una richiesta non ne è mai uscita e l'hai rifatta altrove.
Si usa quello che è membro. Se non lo è nessuno, si usa quello che il server conosce,
e quello che non ci è mai arrivato non viene mandato, anche dopo che tutti e due sono
passati per un file o per una copia.

Una chiave sostituita altrove viene detta per prima: se nessuna identità è membro e
una ha una chiave vecchia, è questo che ti viene detto, e non ti viene proposta la
richiesta di un'altra. Sostituendo ancora la chiave, ti viene detto per quale gruppo
non si è potuto. Con più identità per il gruppo ti viene detto anche quale tiene la
chiave vecchia, e quale altra ha preso quella nuova. Se la vecchia non l'hai
sostituita tu, avvisa un responsabile.

Se è membro più di una, la pagina e i comandi lo dicono. Un responsabile può
toglierne uno con `group remove`. Quello che c'è su un conto va alla cassa comune
quando il suo membro viene tolto, quindi il responsabile prima lo registra come
restituito, e poi come ricevuto su quello che resta. I soldi impegnati in un
acquisto non sono sul conto. Prima, aspetta che i suoi acquisti siano pagati o
annullati, oppure porta tu a 0 gli impegni, con l'identità che li ha presi. Il referente
può anche premere **Rifiuta** su quelli in attesa.

Quando sostituisci le chiavi, anche la copia sul server riceve il segreto nuovo: per
questo ti vengono chiesti il suo nome e la sua password. Se nello stesso momento un
altro dispositivo cambia la copia e il segreto nuovo non c'è, te lo diciamo, e la
lasci di nuovo dal dispositivo dove hai sostituito le chiavi. Un file non riceve mai
il segreto nuovo, e non funziona più: salvalo di nuovo. I tuoi altri browser devono
aprire ancora una volta la copia, o il file nuovo.

Per non usare più la copia, premi **Cancella la copia sul server** (`identity
delete-copy`): nessuno la può più aprire. I browser e i computer dove l'avevi già aperta,
o dove hai aperto un file, continuano a firmare come te. Per tornare a un dispositivo
solo, cancella la copia e i tuoi file, poi sostituisci le chiavi sul dispositivo che
tieni: gli altri non firmano più nulla.

Il programma non si fida del server: ricostruisce ogni volta il gruppo dalle azioni
firmate di tutti, e rifiuta di mostrarne uno che non torna.
## Le tue chiavi

Il tuo segreto è in un solo file, `identity.json`, leggibile solo da te. Sta in
`~/.local/share/reactivegas`, o nella cartella indicata con `--home`. Copialo in un
posto sicuro: nessuno può restituirtelo. Se perdi un dispositivo o te lo rubano,
usa la copia per sostituire le chiavi:

```console
$ reactivegas new-key
```

Il comando sostituisce la tua chiave in ogni gruppo. Se in uno non ci riesce, per
esempio perché il suo server non risponde, dice quale: ripetilo quando si può. Da
quel momento il dispositivo perso non firma più nulla dove la chiave è stata
sostituita. Copia di nuovo il file: nemmeno la copia di prima funziona più. Nella
pagina web la stessa cosa è in **Tu**, sotto **La tua identità**: apri
**Sostituisci la tua chiave** e premi **Sostituiscila adesso**. Se hai lasciato una
copia sul server, prima scrivi lì il suo nome e la sua password, sopra il pulsante:
la copia riceve la chiave nuova, e senza non si sostituisce nulla. Se aspetti un
gruppo, la pagina sostituisce anche la chiave dell'identità con cui l'hai chiesto:
il sì resta valido e il gruppo comincia con la chiave nuova.

Fallo subito. Chi ha una copia della tua identità (la cartella, i dati del browser,
oppure il file o la copia sul server con la sua password) può agire al tuo posto,
leggere quello che leggi tu e sostituire la chiave prima di te. Quindi sostituiscila
da un dispositivo che hai ancora, appena lo sai.

Se qualcuno l'ha fatto prima di te, ti viene detto che la chiave è stata sostituita
altrove, e niente di quello che hai firma più. Chiedi a un responsabile di togliere
il vecchio membro e di aggiungerti di nuovo con un'identità nuova: con i comandi in
una cartella nuova (`--home`), nella pagina in un altro browser o in un altro
profilo di questo. Quello che sta su un conto passa alla cassa comune quando il
membro viene tolto, quindi il responsabile prima lo registra come restituito, e poi
come ricevuto sul conto nuovo.

L'identità di un responsabile è più difficile da togliere. Con tre responsabili o
più, gli altri possono farlo. Con due, l'altro può farlo solo dopo che l'identità rubata ha
taciuto per il tempo fissato dal gruppo. L'unico responsabile di un gruppo non si
può togliere finché continua ad agire.

## Una persona, tanti gruppi

In ogni gruppo hai un identificativo diverso: due gruppi non possono capire, da ciò
che leggono, che sei la stessa persona. Il server tiene l'elenco dei tuoi gruppi,
sigillato con il tuo segreto, così su un altro computer o browser ci sono tutti.

Per farti riconoscere in un gruppo nuovo da chi sta in uno dei tuoi, dillo quando
chiedi di entrare. Nella pagina, se sei arrivato con un link, apri **Fatti
riconoscere dalle persone di un altro gruppo** e scegli il gruppo; se scrivi
l'identificativo del gruppo, sceglilo sotto **Un tuo gruppo i cui membri devono
riconoscerti**. Con i comandi, aggiungi `--introduce GRUPPO`. Un responsabile del gruppo
nuovo che sta anche in quello legge *È Bruno, che conosci nel gruppo…*. Per lui i
tuoi due identificativi sono allora una sola persona.

`reactivegas group list` mostra i tuoi gruppi, `reactivegas group use` sceglie quello
in cui lavori, e `reactivegas group name` gli dà un nome che vedi solo tu. Chiedere
di entrare in un altro gruppo non cambia quello in cui lavori.


# Il gruppo e il suo server

Il server mette in ordine quello che i membri firmano. Non decide nulla: non può
firmare al posto di un membro, non può cambiare quello che è firmato, e non può
leggere le cifre né gli acquisti. Può rifiutare un'azione, metterci tempo, o mostrare
un gruppo più vecchio di quello che ha.

Per questo il server firma quello che dice. A ogni risposta firma quante azioni ha il
gruppo e qual è l'ultima, con la chiave che il gruppo ha accettato quando è stato
fondato o spostato. Il tuo browser e la riga di comando controllano la firma e tengono
l'ultima.

- Se poi il server mostra il gruppo senza un'azione che aveva firmato, hai la prova:
  vedi [Quando mancano delle azioni](#when-actions-are-missing).
- Se non firma, o firma con un'altra chiave, la pagina lo dice sotto **Il server di
  questo gruppo**, e lo dicono anche i comandi. Puoi andare avanti, ma non potresti
  provare quello che perde.
- Se rifiuta quello che firmi, non si può obbligarlo a prenderlo. Il gruppo ha la sua
  via d'uscita: il browser di ogni membro
  [ha una copia di tutto il gruppo](#prendere-una-copia-di-tutto-il-gruppo), e i
  responsabili possono [spostarlo](#spostarlo) o [continuare
  altrove](#if-the-server-stops-helping-you).

Chi gestisce il server può fermare il tuo gruppo lì, ma non può tenerselo. Dove i
responsabili sono uno o due e uno di loro gestisce il server, gli altri non possono
superare la metà senza quella persona: chi gestisce un altro server fa ripartire il
gruppo dalla copia, come in [Se il vecchio server non c'è
più](#se-il-vecchio-server-non-ce-piu).

## Che cosa tenere pronto

Tre cose bastano a ripartire, anche se il server si perde stanotte:

- il file del gruppo, scaricato da un responsabile dopo le ultime novità: **Scarica tutto
  il gruppo**, in **Gruppo**, sotto **Questo gruppo**;
- il file della tua identità, con la sua password: [Tu, La tua identità](identity.md);
- un modo per trovare gli altri fuori da questa pagina.

## Se il server smette di aiutare { #if-the-server-stops-helping-you }

Dora compra insieme ai vicini. Il loro gruppo sta su un server che gestisce una
persona amica. Un lunedì il server non risponde, e neanche chi lo gestisce. I
responsabili, Anna, Bruno e Carla, possono portare il gruppo su un altro server
senza l'uno e senza l'altro.

```mermaid
stateDiagram-v2
    state "Sul server di sempre" as Servito
    state "Il server non risponde" as Muto
    state "In attesa sul nuovo server" as Attesa
    state "Aperto sul nuovo server" as Aperto
    [*] --> Servito
    Servito --> Muto: il server smette di rispondere
    Muto --> Attesa: un membro dà il file a un nuovo server
    Attesa --> Attesa: ha firmato la metà dei responsabili, o meno
    Attesa --> Aperto: ha firmato più della metà di tutti i responsabili
    Aperto --> [*]: tutti continuano là
```

**Che cosa vede Dora.** Il suo browser mostra ancora il gruppo come l'ha letto
l'ultima volta, sotto **Il server non risponde**. Non si può firmare nulla. Un
responsabile legge lì che cosa fare adesso; Dora, che non è responsabile, legge con
chi parlare.

**Anna porta il gruppo su un nuovo server.** Sulla vecchia pagina preme **Salva il
gruppo in un file**, oppure ha il file di prima. Questo passo lo può fare qualsiasi
membro. Un responsabile salva in un file anche la propria identità, in **Tu** sotto
**La tua identità**: il browser la tiene solo per il vecchio indirizzo, e sul nuovo
serve per firmare. Un server che accoglie gruppi su richiesta deve prima dire di sì:
manda a chi lo gestisce l'identificativo del gruppo.

Al nuovo indirizzo Anna apre **Fai ripartire un gruppo dal suo file**, sceglie il file e preme **Fai ripartire il gruppo qui**. Il gruppo
non si apre ancora: aspetta.

**I responsabili firmano.** Ogni responsabile apre il nuovo indirizzo e il file
della propria identità. Lì legge da dove viene il gruppo, quando è stata firmata
l'ultima volta la copia, chi sono i responsabili, chi ha firmato e quanti ne
mancano. Chi sa che è qui che va il gruppo preme **Firma: il gruppo continua qui**.
Deve firmare più della metà di tutti i responsabili, contando anche chi non firma da
tempo: con due responsabili tutti e due, con tre due. Così Carla, che è via, non
ferma nessuno. Allora il gruppo si apre, con conti, acquisti, voti e responsabili
come nella copia.

Con i comandi, il membro che ha il file lo fa ripartire, e ogni responsabile, nella
propria cartella, firma:

```console
$ reactivegas group start coro.group --server https://new.example.org
$ reactivegas group come --server https://new.example.org
```

Prima di firmare confrontate le copie: chi ha salvato il gruppo per ultimo, e dopo
quale movimento. Dai la copia più lunga che c'è, prima che qualcuno firmi. Fino ad allora se ne può
dare una più lunga; dopo la prima firma non se ne prende un'altra. Quello che è
stato firmato sul vecchio server dopo la copia non c'è: firmalo di nuovo.

**Dora segue.** Apre il nuovo indirizzo con il file dell'identità salvato sulla
vecchia pagina. Il file porta con sé quello che il suo browser aveva visto là, e la
pagina confronta. Il gruppo è arrivato con le firme dei responsabili e non con un
voto, perciò prima di continuare legge, una volta: da quale server viene e quando,
chi sono lì i responsabili, e quali di quelli che conosceva non lo sono. Preme **Continua
lo stesso** o **Scegli un altro gruppo**. Se manca qualcosa che aveva visto, legge anche
quello, e può continuare solo se l'ha scelto [più di metà dei responsabili che
conosceva](#when-actions-are-missing). Niente di suo viene sostituito se non continua. Un file salvato da una
versione precedente dice solo su quale server stava il gruppo: non c'è niente da
confrontare, e il resto lo legge lo stesso.

La domanda riguarda l'arrivo. Viene fatta anche se nel frattempo un voto ha
spostato ancora il gruppo, e non a chi è stato aggiunto solo dopo. Sul server che il
gruppo ha lasciato con un voto non si chiede nulla: lì non c'è niente con cui
continuare.

Mentre il gruppo ancora aspetta non le viene chiesto nulla. Lì legge a che punto è, e che
cosa manca, nella copia portata lì, di quello che aveva visto.

```console
$ reactivegas group follow --server https://new.example.org
```

Il comando chiede lo stesso prima di continuare (`--yes` risponde per te). Rifiuta
quando mancano azioni che avevi visto e i responsabili che conoscevi non l'hanno scelto, e tiene
una copia di tutto il gruppo come la scrive `group download`.

**Quello che niente può impedire.** Chi è stato responsabile in una copia del gruppo
può portare quella copia su un server e firmare là. La pagina che leggi a un nuovo
indirizzo viene da chi gestisce quel server, perciò si può far sì che non dica
nulla. Dai il file della tua identità solo a un indirizzo che hai da qualcuno che
conosci, e se hai un dubbio chiedi a un responsabile che conosci, fuori dalla
pagina. I comandi sono un programma tuo.

**Se il vecchio server torna**, delle firme date altrove non sa nulla, e prende
ancora azioni. Quello che si firma lì non è nel gruppo sul nuovo server: continua su
quello nuovo.

## Quando mancano delle azioni { #when-actions-are-missing }

Un server ripristinato da una copia, o a cui è stato rimesso un file più vecchio,
non ha più quello che è stato firmato dopo. Il tuo browser, e la riga di comando
nella sua cartella, ricordano le azioni che hanno letto di ogni gruppo. Quando il
server non ne ha più una, lo dicono prima che si firmi qualcosa: da quale giorno,
e quante. Chi gestisce il server, o un altro membro, potrebbe averle.

Si dice che le ha perse solo del server su cui le avevi viste. Di un altro, per
esempio dopo aver aperto un file salvato a un nuovo indirizzo, si dice che non ha
tutto quello che avevi visto.

Non si firma nulla finché il server non le ha di nuovo, o finché i responsabili non
scelgono di andare avanti senza. Nessun browser torna indietro da solo, e nessuno da solo
può farlo tornare indietro: né tu, né un responsabile, né chi gestisce il server.

**Il server ha meno di prima, e dopo non è stato firmato nulla.** Chi ha le azioni dà il
gruppo in un file a chi gestisce il server, che lo carica:

```console
$ reactivegas recover coro.group --data gruppo.db --server https://gas.example.org
```

Il server accetta una copia che ha tutto quello che ha lui, e di più. A nessuno viene
chiesto nulla: c'è di nuovo tutto.

**Su quello che era rimasto si è firmato altro, o le azioni non le ha più nessuno.** Allora
ci sono due storie, o una che è più corta per sempre, e i responsabili scelgono con quale il
gruppo va avanti. Chi gestisce il server fa ripartire il gruppo dalla copia che hanno
scelto, e scrive in un file quello che il server aveva, così non si butta via nulla:

```console
$ reactivegas recover scelta.group --data gruppo.db --server https://gas.example.org --over prima.group
```

Il server allora aspetta. Più di metà dei responsabili di quella copia deve firmare che il
gruppo continua da lì: nella pagina **Firma: il gruppo continua qui**, con i comandi
`reactivegas group come`. A chi manca qualcosa viene detto prima di firmare.

Poi, a chiunque avesse visto quello che non c'è, viene chiesto una volta: quante azioni, da
quale giorno, quali dei suoi soldi c'erano, e chi sono i responsabili. Prosegue con **Continua
lo stesso**, o con `reactivegas group follow`. Te lo si chiede solo se lo sostiene più di metà dei responsabili
**che conoscevi tu**, avendo firmato per questo o avendo firmato qualcosa dopo. Altrimenti il
tuo browser resta con quello che ha, e dice perché.

Quello che resta fuori non fa più parte del gruppo. Nessuno lo firma di nuovo al posto tuo: se
serve ancora, lo firma di nuovo chi l'aveva firmato.

Se il server aveva firmato che il gruppo aveva quelle azioni, quella firma è la prova
che le ha perse o le nasconde. Nella pagina premi **Salva la prova**; la riga di
comando la scrive da sola in un file nella sua cartella, e dice dove. Dalla agli altri
membri: ha quello che il server aveva firmato allora e quello che mostra adesso. È lo
stesso quando il server firma di aver registrato quello che hai appena firmato, e poi
mostra il gruppo senza.

Un server con un'altra chiave non ha firmato nulla di quello che manca: qualcuno può
aver fatto ripartire il gruppo lì da una copia più vecchia, perché il primo server è
andato perso. La pagina e il comando lo dicono, e **Salva quello che l'altro ha
firmato** conserva la parola del primo server, che prova che le azioni c'erano.

Il tuo browser può avere ancora
[il gruppo con quelle azioni](#prendere-una-copia-di-tutto-il-gruppo). Il browser di un
responsabile le tiene tutte, e allora la pagina lo dice: premi **Salva il gruppo in un
file** e dai il file a chi gestisce il server. Se prosegui con quello che i responsabili hanno
scelto, la copia nel browser segue il gruppo: prima salva quella che ha, se vuoi tenerla.

- Se leggi un gruppo per la prima volta, o da un browser o un computer nuovo, non
  puoi sapere che manca qualcosa, e non viene detto nulla.
- Se ti hanno aggiunto dopo la copia, non entri più. La pagina e il comando lo
  dicono, e dicono che il gruppo l'avevi già letto.
- A un gruppo che i suoi responsabili hanno spostato non manca nulla: aprilo al
  nuovo indirizzo.
- `reactivegas group follow` verso un server che ha meno di quello che avevi
  visto lo dice, quante azioni e da quale giorno, e prosegue lì solo se l'hanno
  scelto i responsabili che conoscevi.

## Spostare un gruppo su un altro server

Un gruppo non dipende dal server su cui sta. Ogni membro può prenderselo tutto, e i
responsabili possono spostarlo.

### Prendere una copia di tutto il gruppo

Nella pagina apri **Gruppo** e premi **Scarica tutto il gruppo**, sotto **Questo
gruppo**. Con i comandi:

```console
$ reactivegas group download coro.group
```

Il file ha ogni azione firmata del gruppo. Quello che si dice dei soldi è chiuso, e lo
leggono solo i membri. Chi ha il file può vedere chi sono i membri e far
ripartire il gruppo su un server; nessuno può firmare con esso, e non ci sono i nomi che hai
dato agli altri. È quello da conservare nel caso il server vada perso, insieme alla
[tua identità in un file](identity.md).

Il tuo browser tiene il punto a cui è arrivato il gruppo, rinnovato ogni volta che lo
leggi: i conti, gli acquisti, e che cosa è successo ai tuoi soldi. Da lì in poi chiede al
server solo quello che c'è di nuovo, e così un gruppo si apre in fretta dopo dieci anni
come dopo dieci giorni. Tiene anche la pagina. Se il server non risponde, apri lo stesso
indirizzo in quel browser: sotto **Il server non risponde** vedi il gruppo come l'hai
letto l'ultima volta. Non si può firmare nulla finché un server non risponde.

Il browser di un responsabile tiene anche ogni azione firmata, come il server. Lì **Salva
il gruppo in un file** ti dà lo stesso file, anche quando il server non risponde o del
gruppo non ha traccia: con quello il gruppo può ripartire altrove. Un membro che lo vuole
tutto lo scarica.

Quello che il browser tiene lo può leggere chi usa quel computer, come la pagina stessa.
In **Gruppo**, sotto **La copia del gruppo**, premi **Toglila
da questo browser** se il computer non è tuo: lì non resta nessuna copia finché non la
chiedi di nuovo.

Un browser può buttare via quello che una pagina conserva, per esempio se il disco è
pieno o, in Safari, se non apri la pagina per una settimana. Perciò è bene che un
responsabile scarichi ogni tanto il gruppo in un file.

Se un server è stato riportato a una copia più vecchia, chi aveva cambiato chiave può avere
lì di nuovo quella vecchia, e chi l'avesse presa potrebbe usarla per firmare. Chi aveva
letto il cambio viene avvisato: la pagina dice **È tornata una chiave vecchia**, e i comandi
dicono di chi. Su quel server non firmano nulla finché il cambio non c'è di nuovo. Chi
gestisce il server gli dà una copia più nuova del gruppo con `recover`.

### Spostarlo

Se il vecchio server funziona ancora, votate lì. Mettetevi d'accordo su chi propone: due
proposte uguali dividono le approvazioni. Ognuno salva la propria identità in un file.
Dopo il voto una persona sola scarica il gruppo e lo porta al nuovo indirizzo; gli altri
ci vanno con la loro identità.

Decidono i responsabili, come per ogni proposta. Nella pagina un responsabile apre
**Sposta il gruppo su un altro server**, una riga sotto **Questo gruppo** in
**Gruppo**, scrive il nuovo indirizzo, preme **Sposta il gruppo**, legge che cosa succederà e preme **Proponi
lo spostamento**; i responsabili approvano sotto **Proposte**. Chi è l'unico responsabile attivo approva
la propria proposta. Con i comandi, dove la proposta dell'unico responsabile attivo
passa subito:

```console
$ reactivegas group move https://gas.example.org
```

Il voto nomina il nuovo server con il suo indirizzo e con la chiave con cui firma, che
la pagina e il comando gli chiedono. Se da dove sei non risponde, chi lo gestisce
legge la chiave su `https://gas.example.org/server`: scrivila dove la pagina la
chiede, o dalla con `--key KEY`. Anche quando risponde, chiedi a chi lo gestisce se la
chiave è la sua: è quella che la pagina e la proposta mostrano.

Prima che i responsabili votino di tornare su un server da cui il gruppo era già
andato via, confronta con la tua copia quello che quel server tiene di ogni membro:
chi là ha cambiato la chiave, e da allora ha firmato altrove, tiene fuori il gruppo,
per errore o apposta.

Da quando passa, il vecchio server non registra più nulla per il gruppo, e dice ai
membri dove è andato.

### Farlo ripartire sul nuovo server

Qualcuno dà il gruppo al nuovo server. Nella pagina, apri il nuovo indirizzo, apri
**Fai ripartire un gruppo dal suo file**, scegli il
file e premi **Fai ripartire il gruppo qui**. Dai un file scaricato dopo il voto: il
vecchio server lo dà ancora. Il file del gruppo comincia con `reactivegas-group`: quello
della tua identità è un altro, e qui non va bene. Con un file di prima del voto il gruppo resta in attesa
finché i responsabili non firmano, come in [Se il server smette di
aiutare](#if-the-server-stops-helping-you). Con i comandi lo fa il primo membro che
segue il gruppo:

```console
$ reactivegas group follow
```

Se dopo il voto il vecchio server non c'è più, dai il file che hai scaricato dopo il
voto: `reactivegas group follow --copy coro.group`.

Un server che accoglie nuovi gruppi su richiesta accoglie allo stesso modo un gruppo
che si sposta. Chiedi prima: manda a chi lo gestisce l'identificativo del gruppo e
aspetta il suo sì. La pagina mostra l'indirizzo a cui scrivere quando premi **Fai
ripartire il gruppo qui**.

### Continuare là

Ogni membro continua con l'identità che aveva, e tutto resta com'era: conti, acquisti
aperti, voti e responsabili. Con i comandi ci pensa `group follow`.

Nella pagina, un browser tiene la tua identità per un solo indirizzo. Sulla vecchia
pagina prima salvala in un file, in **Tu** sotto **La tua identità**. Poi segui il collegamento
della vecchia pagina fino al nuovo indirizzo e apri là il file con **Porta qui l'identità che hai altrove**: sulla prima pagina sta sotto **Hai già un'identità**. Una copia della tua identità lasciata sul vecchio server resta
là: lasciane una nuova sul nuovo server.

Finché il gruppo non è ripartito là, il nuovo indirizzo dice che il gruppo non è su
quel server. Un tuo gruppo che non si è spostato resta dov'era: sotto **I tuoi
gruppi** il nuovo server lo elenca con l'indirizzo su cui sta e un collegamento.

### Se il vecchio server non c'è più { #se-il-vecchio-server-non-ce-piu }

I responsabili possono portarlo altrove con le loro firme, come in [Se il server
smette di aiutare](#if-the-server-stops-helping-you). Se non possono, chi gestisce un
server può far ripartire il gruppo da una copia senza di loro, sul computer dove il
server tiene il suo file:

```console
$ reactivegas recover coro.group --data gruppo.db --server https://gas.example.org
```

I membri continuano poi con `reactivegas group follow --server https://gas.example.org`,
oppure aprono quell'indirizzo e il file della loro identità. Quello che è stato firmato
dopo che la copia è stata scaricata non c'è: chi l'aveva visto non prosegue finché qualcuno non
dà al server una copia più lunga, o finché i responsabili non firmano che il gruppo [va avanti
senza](#when-actions-are-missing).

Quel server firma con una chiave che il gruppo non ha accettato, e la pagina e il
comando lo dicono finché i responsabili non la accettano. Chiedi a chi gestisce il
server se la chiave mostrata è la sua. Poi un responsabile preme **Proponi di
accettare questa chiave** in **Gruppo**, o dà `reactivegas group accept-server`, e i
responsabili approvano come ogni proposta.


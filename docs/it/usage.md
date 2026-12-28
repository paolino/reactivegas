# Uso

Questa pagina porta un gruppo di acquisto da zero a un acquisto pagato. Il gruppo
mette insieme il denaro, lo impegna negli acquisti e decide con i voti dei suoi
responsabili. Ogni azione è firmata da chi la compie.

Serve l'indirizzo del server del gruppo: chiedilo a chi lo tiene, o
[avviane uno](installation.md). Poi puoi usare la
[pagina web](#con-la-pagina-web) o la [riga di comando](#con-la-riga-di-comando);
i membri di uno stesso gruppo possono usare l'una o l'altra. La pagina ha tutto
quello che fa un gruppo.

La pagina parla italiano o inglese: segue la lingua del browser, la puoi cambiare
con la scelta in alto (in un gruppo è sotto **Tu**), e la scelta resta in quel browser. Qui i nomi dei pulsanti
sono quelli della pagina in italiano. Il programma parla inglese.

## Chi è chi

- Un **membro** (*member*) ha un conto presso il gruppo: quanto il gruppo gli
  deve.
- Un **responsabile** (*admin*) è un membro che può anche tenere i contanti del
  gruppo, aprire acquisti e votare.
- Il **referente** (*buyer*) di un acquisto è il responsabile che l'ha aperto:
  accetta gli impegni e paga il fornitore.

Ci sono due cose da non confondere. I **contanti del gruppo** sono quelli che un
responsabile tiene in mano per gli altri. La **cassa comune** è denaro di tutto il
gruppo, non di un membro.

## Un acquisto, dall'inizio alla fine

```mermaid
stateDiagram-v2
    direction TB
    state "Raccolta degli impegni" as collecting
    state "I responsabili votano" as voting
    state "Il voto ha detto sì" as yes
    state "Il voto ha detto no" as no
    state "Pagato al fornitore" as paid
    state "Annullato, impegni restituiti" as cancelled
    [*] --> collecting : un responsabile lo apre
    collecting --> voting : un responsabile chiede il voto
    voting --> yes : abbastanza sì
    voting --> no : i responsabili dicono no
    no --> voting : un responsabile richiede
    yes --> paid : il referente paga
    collecting --> cancelled : il referente annulla
    voting --> cancelled : il referente annulla
    yes --> cancelled : il referente annulla
    no --> cancelled : un responsabile lo chiude
    paid --> [*]
    cancelled --> [*]
```

I membri possono impegnare denaro finché l'acquisto non è pagato o annullato. Il
referente deve prima accettare o rifiutare ogni impegno: finché ce n'è uno in
attesa, non si può né pagare né annullare. Fa eccezione l'acquisto bocciato dai
responsabili: allora qualunque responsabile può chiuderlo, e ogni impegno torna
indietro, anche quelli in attesa. L'impegno di chi ha lasciato il gruppo va invece
alla cassa comune: vedi [Andarsene o essere tolti](#andarsene-o-essere-tolti).

Quando si chiede di nuovo ai responsabili, la risposta di prima vale finché il nuovo
voto non finisce. Poi la nuova risposta prende il suo posto. Se la nuova domanda
cade prima, perché il responsabile che l'ha fatta se ne va o viene tolto, resta la
risposta di prima. Un pagamento già fatto resta fatto. Se un pagamento si è fermato a
metà e poi i responsabili dicono no, il referente può ancora finirlo, e qualunque
responsabile può ancora annullare l'acquisto.

## Con la pagina web

Alla pagina serve Safari 16.4 o successivo (su iPhone, iOS 16.4), Chrome 91 o
successivo, oppure Firefox 89 o successivo; un browser più vecchio lo dice.

Apri nel browser l'indirizzo del server. Sul computer dove gira
`reactivegas serve --port 8080 --data gruppo.db` è `http://localhost:8080`.

Per chi arriva la prima volta la prima pagina ha due entrate: **Crea la mia
identità**, e **Ho un invito**, dove puoi incollare il link che ti hanno mandato.
Chi ne aveva già una trova sotto **Ho già un'identità**. Il tasto della tastiera per andare
avanti preme il pulsante che appartiene al campo in cui stai scrivendo. Dove un
campo ha due strade, come i contanti dati o ripresi, il tasto non fa nulla: premi
quella che intendi. Se arriva una novità mentre un dito o un tasto è ancora giù su
un pulsante, non viene premuto nulla: leggi che cosa c'è adesso e premi di nuovo.

### Entrare con un link

Qualcuno di un gruppo ti ha mandato un link. Ti basta il browser del telefono.

1. Apri il link nel browser che userai per il gruppo: la tua identità resta lì. Se
   la tua app di messaggi apre i link in una finestra sua, copia il link e aprilo
   nel tuo browser.
2. Scrivi **Il tuo nome** e premi il pulsante sotto: **Chiedi di entrare**, oppure,
   quando il link dice chi ti invita, per esempio **Chiedi a Anna di farti
   entrare**. Senza un nome la pagina lo chiede una volta; premi di nuovo per
   andare avanti senza.
3. Il telefono propone i suoi modi di mandare qualcosa: mandalo a chi ti ha
   invitato. È la tua richiesta, in forma di link. Dove il telefono non propone
   nulla, il link viene copiato, oppure mostrato perché tu lo copi: incollalo in un
   messaggio e mandalo. Se chi ti ha invitato non è un responsabile, può girarlo a
   uno di loro.
4. Aspetta. Finché il telefono non ha preso la richiesta per mandarla, la pagina
   dice **Manca un passo**, con **Manda la richiesta**. Una copia non è un invio:
   dopo, la pagina continua a dirti di incollare il link in un messaggio e mandarlo,
   anche quando la riapri, finché non ti aggiungono. Quando il telefono l'ha mandata
   puoi chiudere la pagina: riaprendola, nello stesso browser, vedi che sei in
   attesa, e **Mandala di nuovo** rimanda la richiesta. Quando un responsabile ti ha
   aggiunto, la pagina mostra il gruppo. Se prima apri la tua identità su un altro
   telefono, **Manda la mia richiesta a un responsabile** la manda da lì.

Il responsabile può chiederti i primi caratteri del tuo identificativo: la pagina lo
mostra mentre aspetti. Per impegnare denaro in un acquisto devi averne sul conto:
dai dei contanti a un responsabile, che li registra. La tua identità sta solo in quel
browser finché non la salvi: vedi [la tua identità in più
posti](#la-tua-identita-in-piu-posti).

### Creare un gruppo

Prima crei la tua identità e scegli come conservarla; solo dopo viene il gruppo.

#### Prima, la tua identità

1. Premi **Crea la mia identità**. La tua identità è un solo segreto, tenuto in
   quel browser: chi lo ha agisce al tuo posto (in **La tua identità** c'è il resto).
   In ogni gruppo di cui fai parte ha un identificativo diverso: un codice lungo che
   lì sta per te, finché non dici come ti chiami.
2. Scegli come vuoi ritrovarla su un altro telefono, o se questo browser la
   dimentica. Del gruppo non ti si chiede ancora niente.
   - **Con un nome e una password**: scrivili e premi **Lascia una copia sul
     server**. Se il telefono o il browser tiene le password per te, si offre di
     tenere queste. **Mostra** ti fa leggere quello che scrivi, e **Suggerisci una
     password** scrive sei parole al posto tuo.
   - **Con un file**: scegli una password e premi **Salva in un file**.
   - **Ci penso dopo**: premi **Avanti**. Se il browser la perde prima che tu lo
     faccia, è persa, e nessuno può ridartela. La trovi in **Tu**, sotto **La tua
     identità**.

La pagina si ricorda che hai scelto e non lo chiede più. Se la chiudi prima di
scegliere, torna a questa schermata con la stessa identità.

#### Poi, il gruppo

Finché non sei in nessun gruppo, la pagina tiene aperto quello per cui sei lì. Il
resto è una riga ciascuno, che si apre quando la premi: **Fai ripartire un gruppo
dal suo file**, **La tua identità**, che dice quando è solo in questo browser, e,
quando una richiesta è in corso, **Chiedi di entrare in un gruppo**. Prima di
allora, chiedere di entrare in un gruppo e chiederne uno nuovo sono aperti tutti
e due.

Dove chiunque può creare un gruppo, la pagina offre **Crea un nuovo gruppo**: passa
a [una domanda alla volta](#una-domanda-alla-volta).

Dove il server dà un gruppo solo su richiesta, trovi **Chiedi un nuovo gruppo**:

1. Vi presentate con un'email, chi gestisce il server risponde, e poi torni e scegli
   tre regole del gruppo.
2. Compila il modulo e premi **Scrivi l'email**, oppure **Copia il testo** e
   mandalo tu. L'email dice a quale pagina tornare e finisce con il tuo
   identificativo. Quello che hai scritto resta in quel browser finché non ti
   rispondono. Se hai già parlato con chi gestisce il server, sotto il modulo c'è il
   tuo identificativo: manda quello.
3. Il sì è per la tua identità: torna a quella pagina con lei, nello stesso browser,
   oppure prima apri lì il tuo file o la tua copia. Premi **Hanno detto sì: guarda
   di nuovo**. La pagina dice che il sì è arrivato e che cosa manca. Se quel
   browser aveva già chiesto con un'altra identità, le tiene tutte e due e usa
   quella che ha il sì.

#### Una domanda alla volta

Premi **Comincia**. Ogni schermata chiede una cosa, dice perché, fa un esempio e ha
**Indietro**. Sotto una regola, **Come si conta** apre la definizione esatta. Le
risposte restano in quel browser finché il gruppo non è creato.

1. **Come si chiama il gruppo?** Il nome lo vedranno tutti quelli che ne fanno
   parte. C'è già quello scritto nella richiesta. Puoi lasciarlo vuoto e scriverlo
   più tardi.
2. **Chi deve dire sì prima che un acquisto sia pagato?** **Più della metà**, **Due
   terzi** (almeno due terzi) o **Tutti**, dei responsabili attivi o che hanno già
   votato. Chi smette di farsi sentire dopo aver votato resta contato.
3. **Quando si smette di aspettare un responsabile che tace?** **7 giorni**, **14
   giorni**, **30 giorni**, oppure **Altro** e un numero di giorni.
4. **Quanto tempo c'è per tornare?** **1 giorno**, **3 giorni**, **7 giorni**,
   oppure **Altro** e un numero di giorni.

Niente è già scelto. Se non sai: più della metà, 14 giorni e 3 giorni. I
responsabili possono cambiare tutto più tardi.

L'ultima schermata dice a parole che cosa hai scelto. Sotto il pulsante, **Se tutti
i responsabili smettono di firmare** dice quanto tempo hanno poi i membri per
approvare un'elezione (vedi [Quando qualcuno sparisce](#quando-qualcuno-sparisce)).
Se le risposte non lasciassero tempo per farne una, la pagina lo dice senza che tu
lo chieda. Premi **Crea il gruppo**.

La pagina dice che il gruppo è creato. Ora invita gli altri (vedi [Far entrare le persone](#far-entrare-le-persone)).

### La pagina di un gruppo

La pagina di un gruppo ha cinque parti. La barra porta dall'una all'altra: è in basso
su un telefono o un tablet, e a sinistra sullo schermo di un computer.

Ogni parte è un elenco, e ogni riga apre una cosa sola. Il pulsante in alto a
sinistra, con il nome dell'elenco, ci riporta. Su un tablet o un computer l'elenco
resta accanto a quello che hai aperto.

| Parte | Che cosa c'è |
| --- | --- |
| **Acquisti** | gli acquisti aperti, **Cosa chiedono i membri**, **Chiedi qualcosa**, **Apri un acquisto** per un responsabile, e **Acquisti conclusi**. In alto ci sono i tuoi soldi: premili per andare a **Soldi** |
| **Produttori** | i voti sui produttori, i **Produttori** con quello che ognuno offre, **Proponi un produttore** |
| **Soldi** | **Il tuo conto**, **Registra contanti** per un responsabile, **Cassa comune**, **Cosa ha mosso il tuo conto** |
| **Gruppo** | **Membri**, **Proposte**, **Bacheca**, **Regole**, **Questo gruppo**, e **Registrato, ma non conta** quando c'è qualcosa |
| **Tu** | **Come ti chiami**, **Tu in questo gruppo** (se sei responsabile o membro, **Un altro gruppo**, **Lascia il gruppo**), **La tua identità**, **I tuoi gruppi**, **La copia del gruppo**, e la lingua |

Il tasto indietro del telefono, o del browser, porta alla schermata di prima: la
parte in cui eri, il gruppo da cui vieni, o la domanda precedente quando crei un
gruppo.

Quello che aspetta te viene per primo nell'elenco, sotto **Tocca a te**, e la sua
riga dice perché: un impegno a cui rispondere, un voto cominciato, il tuo nome. Un
acquisto lo ripete quando lo apri. La barra mostra su ogni parte quante cose aspettano
lì:

- in **Acquisti**, un acquisto che aspetta il tuo voto, la tua risposta a un impegno
  o il tuo pagamento;
- in **Produttori**, il tuo voto su un produttore;
- in **Soldi**, il tuo voto sulla divisione della cassa comune;
- in **Gruppo**, una proposta da approvare, oppure **Sei in silenzio** con il pulsante
  **Ci sono**: per un responsabile rimasto in silenzio, e per un membro solo mentre
  nessun responsabile conta;
- in **Tu**, il tuo nome, finché non l'hai detto.

La pagina si aggiorna da sola: guarda ogni venti secondi finché la tieni in vista, e
quando ci torni. Aspetta mentre la stai toccando, così nulla si sposta sotto il
dito. Dove non può ancora mostrare il gruppo, per esempio mentre aspetti di essere
aggiunto, **Rileggi** guarda subito.

Quello che la pagina risponde quando premi qualcosa è sempre nello stesso posto,
subito sotto il titolo: verde se è fatto, rosso se non lo è, con il perché. Spinge in
giù la pagina, non copre niente, e resta finché non lo chiudi, apri altro o premi un
altro pulsante. **un momento…**, e la riga che dice che il server non risponde, sono
nel titolo stesso.

Di' una volta come ti chiami: in **Tu**, sotto **Come ti chiami**, scrivi il tuo nome
e premi **Dillo al gruppo**. Se hai dato un nome quando hai chiesto di entrare, è già
scritto, e resta in cima a ogni parte finché non lo dici. Da lì tutti nel gruppo ti
vedono con quel nome. Finché non lo fai, gli altri vedono le prime lettere del tuo
identificativo; il responsabile che ti ha aggiunto dal tuo link vede il nome con cui
hai chiesto di entrare. Puoi cambiarlo quando vuoi, in **Tu**. Un responsabile dice
allo stesso modo come si chiama il gruppo, sotto **Questo gruppo** in **Gruppo**.

Ognuno scrive il proprio nome e nessuno lo controlla, quindi un nome non prova chi è
una persona. Due persone con lo stesso nome compaiono con alcune lettere del loro
identificativo tra parentesi, come `Maria (FKgLcp)`, e così chi si fa chiamare "io",
"tu", "me" o "you". Chi è responsabile viene avvisato prima di aggiungere la
seconda. Se preferisci vedere qualcuno con un nome tuo,
premi la sua riga sotto **Membri**, scrivilo e premi **Salva**: lo vedi solo tu, e
resta comunque si chiami dopo. Chi non è responsabile può fare lo stesso con il nome
del gruppo, sotto **Questo gruppo**.

Se la pagina si è chiusa prima di mostrare il gruppo, riaprila. Un gruppo già creato
è nella lista **I tuoi gruppi**: premi **Apri**. Dove chiunque può creare un gruppo,
premendo di nuovo **Crea il gruppo** si apre quello stesso gruppo, qualunque cosa tu
scelga questa volta, e la pagina dice le regole che ha. Dove per un gruppo nuovo
serve un permesso, la pagina dice subito che il gruppo è stato creato, e la sua
lettera ne chiede uno nuovo. Dopo che hai visto il gruppo, **Crea il gruppo** ne
avvia un altro.

### Da chi si compra, e che cosa

Un acquisto è sempre da un produttore della lista del gruppo. La lista è dei membri,
non dei responsabili: in **Produttori**, chiunque scrive un nome sotto **Proponi un
produttore** e dice chi è, e tutti i membri votano **Sì** o **No**. Serve il sì di
più della metà dei membri attivi o che hanno già votato; quando metà dice no, il voto è finito e la
lista resta com'era. Per toglierne uno si fa lo stesso, dalla sua riga, con **Proponi
di toglierlo dalla lista**: gli acquisti già aperti vanno avanti. Uno che non è nella
lista ha **Proponi di metterlo nella lista**. Mentre i membri votano, la riga del
produttore dice che si sta votando. A chi dà l'ultimo voto la pagina dice che cosa è
stato deciso, e sotto il produttore resta una frase su come è finita l'ultima
votazione, con il numero dei sì e dei no.

A un acquisto si arriva in tre modi, e un gruppo può usarli tutti:

- **Con le cifre.** Un responsabile lo apre, ogni membro scrive quanti soldi mette, e
  che cosa si compra lo si decide altrove.
- **Con un'offerta.** Qualcuno scrive una volta sola che cosa vende il produttore, e a
  che prezzo. Da lì in poi ogni membro scrive quanto vuole di ogni articolo; la pagina
  fa il conto, e un solo pulsante ordina e impegna: nessuno può ordinare più di quello
  che ha sul conto.
- **Da una richiesta.** Chiunque scrive di che cosa ha bisogno sotto **Chiedi
  qualcosa**, e può scegliere **Con quale offerta** e quanto di ogni articolo. Gli
  altri premono **Lo voglio anch'io**. Il responsabile che se ne occupa
  preme **Apri l'acquisto** e ne diventa il referente; se la richiesta non nomina
  un'offerta, la sceglie lì. Se poi l'acquisto è annullato, la richiesta è di nuovo lì
  per chiunque.

Un'offerta non obbliga nessuno, non si può cambiare, e vale per tutti gli acquisti che
volete. Per aggiungerne una, apri la riga del produttore e poi **Aggiungi
un'offerta**:

- **Dal listino del produttore, con un'intelligenza artificiale**: premi **Copia le
  istruzioni per l'intelligenza artificiale**, incollale in quella che usi insieme al
  listino, incolla la sua risposta in **La risposta dell'intelligenza artificiale** e
  premi **Leggila**. Le stesse istruzioni sono una
  [skill](https://github.com/paolino/reactivegas/blob/master/skills/reactivegas-offer/SKILL.md)
  per gli assistenti che le accettano.
- **Scrivila a mano**: un articolo alla volta, poi **Aggiungi**. Devi dire se il
  prezzo scritto ha già l'IVA dentro o è senza; "4%" e "14,50 €" vanno bene. Il
  modulo resta aperto per l'articolo dopo. Un prezzo con l'IVA dentro
  costa quanto hai scritto qualunque sia la quantità, anche quando il prezzo senza
  IVA non è un numero intero di centesimi: l'offerta lo scrive esatto. 9,99 € al
  chilo con il 4% dentro è tenuto come 9,99 € per 1.040 g senza IVA, mostrato come
  9,99 € al chilo, e 1,5 kg costano 14,99 €. Un prezzo troppo grande per essere
  scritto così viene rifiutato: scrivilo senza IVA.

I giorni in cui l'offerta vale, il trasporto e l'ordine minimo si possono scrivere
sotto **Giorni, trasporto e ordine minimo**, comunque siano arrivati gli articoli.
Di una risposta dell'intelligenza artificiale tagliata a metà la pagina dice che è
tagliata: copiala tutta e incollala di nuovo.

In tutti e due i casi la pagina mostra poi che cosa ha capito, con l'IVA già nei
prezzi: confrontalo con il listino, perché l'offerta è firmata con il tuo nome.
**Togli** leva un articolo, **Ricomincia** li leva tutti. Poi scrivi **Nome
dell'offerta** e premi **Aggiungi l'offerta**: fino ad allora non è salvato niente.
Un'offerta passata l'ultimo giorno lo dice: "I suoi giorni sono passati: chiedi al
produttore se questi prezzi valgono ancora."

In un acquisto con un'offerta, l'ordine e il suo impegno sono una cosa sola. **Ordina e
impegna** prende dal tuo conto quanto fa l'ordine; non puoi ordinare più di quello che hai
sul conto, e allora la pagina dice quanto hai e il pulsante non c'è. Se cambi idea, scrivi
altre quantità e premi **Cambia l'ordine e impegna**: la differenza torna sul tuo conto o
ne esce. Il referente poi accetta il tuo ordine con i suoi soldi, e lo accetta di nuovo
ogni volta che lo cambi. **Togli il mio ordine** ti restituisce tutto, anche quando era già
accettato.

Se la tua richiesta diceva quanto, le quantità sono già nei campi e l'acquisto ti
aspetta sotto **Tocca a te**: se sul conto c'è abbastanza, un tocco ordina e impegna.

L'acquisto dice che cosa chiede l'offerta per l'ordine intero: ordine minimo,
cartoni, trasporto. Quando qualche ordine è coperto da un impegno accettato,
confronta quello che andrebbe ora al produttore: quanto manca all'ordine minimo,
poi quanto manca al trasporto gratis, oppure che il trasporto è gratis. Il costo è
detto solo dove lo si pagherebbe. A quello che paghi non si aggiunge niente: come
dividere il trasporto lo decidete tra voi. Di un'offerta passata l'ultimo giorno si dice che i suoi
giorni sono passati, dove la scegli e nell'acquisto. Sotto una quantità in chili o
litri di una cosa venduta a cartoni la pagina dice che parte di un cartone è.

**Tutti gli ordini** somma quello che va chiesto al produttore, dice quanti cartoni
sono e quanto manca al prossimo, e lo copia per il tuo messaggio al produttore. Si
chiedono gli ordini che il referente ha accettato e quelli che non costano nulla; chi
resta fuori è nominato.
Sotto ogni nome c'è che cosa prende, prima e dopo il pagamento, e **Copia chi prende
cosa** lo copia per il giorno in cui arriva la roba. **Chiudi gli ordini** ferma l'elenco mentre aspetti la risposta.

Il referente vede, accanto ad **Accetta** e **Rifiuta**, che cosa c'è in ogni ordine.
Rifiutarlo restituisce i suoi soldi. Anche un ordine già accettato si può togliere: premi
la sua riga, poi **Togli l'ordine**, che restituisce i soldi anche lui. In tutti e due i
casi chi aveva ordinato lo viene a sapere, e può ordinare di nuovo. Non si paga niente finché un ordine aspetta di essere
accettato, e nemmeno se uno cambia mentre stai per pagare: la pagina allora ti chiede di
rileggerli.

Un acquisto con un'offerta aperto prima della versione 2.0.0-alpha.7 continua com'era: lì
l'ordine e l'impegno si firmano separati, e la pagina dice quando sono diversi e che cosa
premere.

Sotto un produttore, un'offerta o una richiesta chiunque può premere **Di' qualcosa
in proposito**, e nella **Bacheca** in **Gruppo** trova **Scrivi a
tutti**. Ciò che è scritto resta lì con il suo nome, e non decide nulla.

### Far entrare le persone

1. Nella parte **Gruppo**, sotto **Membri** (o, finché nel gruppo ci sei solo tu, in
   cima ad **Acquisti**, sotto **Invita gli altri**), premi **Invita qualcuno**. Se non hai ancora detto come ti chiami, scrivi **Il tuo
   nome** sopra il pulsante: l'invito dice chi lo manda. Dice anche come si chiama il gruppo, se
   ha un nome. Il telefono propone i suoi modi di
   mandare il link; dove non può, il link viene copiato, oppure mostrato perché tu
   lo copi, e la pagina dice quale delle due. Un link solo serve a tutti: puoi
   mandarlo nella chat del gruppo, e ognuno ti rimanda la sua richiesta.
2. Chi apre il link scrive il proprio nome e preme il pulsante che ti chiede di
   farlo entrare. Così si crea la sua identità, se non ne ha, e la sua richiesta
   diventa un link, che ti rimanda allo stesso modo.
3. Apri il suo link nel browser in cui usi il gruppo. La pagina va alla parte
   **Gruppo** e mostra chi chiede: premi **Aggiungi la persona**, oppure **Non ora**.
   Aprire il link non aggiunge nessuno. Se la pagina dice che questo browser non è nel gruppo (certe
   app di messaggi aprono i link in una finestra loro), copia il link dal messaggio e
   aprilo nel tuo browser.
4. La pagina di chi ha chiesto mostra il gruppo dopo che lo hanno aggiunto: entro
   una ventina di secondi se è aperta, altrimenti la prossima volta che la apre. Se l'invito diceva il tuo
   nome, lo legge sulla tua riga sotto **Membri**, finché non dici come ti chiami o non
   scrive un altro nome per te. Il nome con cui ha chiesto di entrare è già scritto in
   **Tu**: con **Dillo al gruppo** lo vedono tutti.

Prima di aggiungere qualcuno, chiedigli di leggerti i primi caratteri del suo
identificativo, che vede sullo schermo. Un link dice quello che ci ha scritto chi
l'ha fatto: il nome che porta non prova nulla.

Solo un responsabile aggiunge. A un membro che apre una richiesta la pagina lo dice,
e gli permette di girarla a un responsabile. Un link tagliato da un messaggio dice
di non essere intero, o apre solo il gruppo quando non ne resta altro: fattelo
rimandare.

Anche l'indirizzo del gruppo vale come invito, senza nomi, e una richiesta si può
passare a mano. Chi chiede apre **Manda la richiesta a mano** e preme **Copia la
richiesta**; il responsabile apre **Aggiungi qualcuno con la sua richiesta o il suo
identificativo**, sotto **Membri**, la incolla, preme **Aggiungi**, guarda chi è e
preme **Aggiungi la persona**. Chi ha solo l'identificativo del gruppo, per esempio
da qualcuno che usa la riga di comando, lo scrive nella pagina sotto **Chiedi di
entrare in un gruppo** e preme **Chiedi di entrare**.

### I tuoi contanti

Nessuno registra i propri contanti: quelli di un responsabile li registra un altro
responsabile. Se sei l'unico, prima nomina responsabile un membro: in **Gruppo**,
apri la sua riga sotto **Membri**, premi **Proponi come responsabile**, poi **Approva** sotto
**Proposte**. Poi dai a quella persona i tuoi contanti.

Il messaggio dopo un pulsante che riguarda il denaro dice quanto e di chi, perché non
sia preso per la risposta a un altro. Un messaggio che dice che una cosa è fatta
sparisce al pulsante dopo, o da solo dopo un po'.

### Chi legge il gruppo

Un gruppo lo leggono solo i suoi membri. A chi non lo è, o non lo è più, il server
non dà nulla. Ciò che si scrive sul denaro è chiuso con una chiave, quindi non lo
legge nemmeno chi tiene il server: vede chi sono i membri e i responsabili, le
proposte su membri e regole, e chi ha firmato quando (vedi, in inglese,
[chi legge che cosa](design/program.md#who-reads-what)).

Ciò che è chiuso resta chiuso anche davanti a un grande computer quantistico, che
romperebbe una delle due serrature sulla chiave del gruppo e non l'altra. La firma
non è protetta allo stesso modo (vedi, in inglese,
[chi legge che cosa](design/program.md#who-reads-what)).

Un nuovo membro legge per prima cosa **Sei dentro**: il gruppo, e che cosa fare.
Legge tutto dall'inizio. Finché non firma qualcosa un membro diverso da voi due, in
**Soldi** c'è, chiuso, **Finora quello che vedi lo ha firmato solo Anna**, e
`group show` lo dice in inglese. Tutta la storia te l'ha data chi ti ha fatto
entrare, e nessun altro l'ha ancora confermata. In un gruppo di due resta.

A chi diventa responsabile la pagina dice in cima che cosa può fare adesso: **Ora
sei responsabile**, finché non preme **Ho capito**.

### Che cosa si preme

Una riga segnata *responsabili* ha pulsanti che vedono solo i responsabili.

| Per | Parte | Premi |
| --- | --- | --- |
| nominare un responsabile (*responsabili*) | **Gruppo** | la sua riga sotto **Membri**, poi **Proponi come responsabile**; poi **Approva** sotto **Proposte**: gli altri responsabili, o tu se sei l'unico |
| registrare i contanti che un membro ti dà (*responsabili*) | **Soldi** | scegli il membro sotto **Registra contanti**, scrivi la cifra, **Mi ha dato contanti** |
| restituire denaro a un membro (*responsabili*) | **Soldi** | lo stesso, poi **Ho restituito contanti** |
| prendere in consegna i contanti di un altro responsabile (*responsabili*) | **Soldi** | scegli quel responsabile sotto **Registra contanti**, scrivi la cifra, **Mi ha consegnato i contanti del gruppo** |
| proporre un produttore | **Produttori** | il suo nome sotto **Proponi un produttore**, poi **Proponi** |
| votare su un produttore | **Produttori** | **Sì** o **No** |
| scrivere che cosa offre un produttore | **Produttori** | la riga del produttore, poi **Aggiungi un'offerta** |
| chiedere qualcosa | **Acquisti** | che cosa ti serve sotto **Chiedi qualcosa**, il produttore, poi **Chiedi al gruppo** |
| aprire un acquisto (*responsabili*) | **Acquisti** | scrivine il nome sotto **Apri un acquisto**, scegli il produttore e, se c'è, l'offerta, poi **Apri**; oppure **Apri l'acquisto** in una richiesta |
| ordinare, dove c'è un'offerta | **Acquisti** | nell'acquisto, **Il tuo ordine**, quanto vuoi di ogni articolo, poi **Ordina e impegna** |
| partecipare a un acquisto | **Acquisti** | dove non c'è un'offerta, nell'acquisto, **Il tuo impegno**, una cifra e **Impegna**; **Cambia il mio impegno (0 lo ritira)** finché è in attesa |
| rispondere a un impegno, da referente | **Acquisti** | **Accetta** o **Rifiuta** |
| togliere un ordine già accettato, da referente | **Acquisti** | nell'acquisto, **Tutti gli ordini**, la riga dell'ordine, poi **Togli l'ordine** |
| cambiare un impegno già accettato dove non c'è un'offerta, da referente | **Acquisti** | nell'acquisto, **Chi si è impegnato**, la riga dell'impegno, scrivi la **Nuova cifra** e **Cambia questo impegno** |
| mettere ai voti un acquisto (*responsabili*) | **Acquisti** | **Chiedi il voto ai responsabili** |
| votare (*responsabili*) | **Acquisti** | **Vota sì** o **Vota no** |
| richiedere il voto dopo un no (*responsabili*) | **Acquisti** | **Chiedi il voto ai responsabili**, nell'acquisto |
| pagare il fornitore, da referente | **Acquisti** | **Paga il fornitore**, dopo un sì: il pulsante dice quanto |
| rinunciare a un acquisto | **Acquisti** | nell'acquisto, **Ferma questo acquisto**: il referente preme **Annulla l'acquisto**, quando nessun impegno è in attesa; dopo un no, un responsabile qualsiasi preme **Chiudi e restituisci gli impegni** |
| dare alla cassa comune (*responsabili*) | **Soldi** | sotto **Cassa comune**, una cifra e **Registra una donazione** |
| dividere parte della cassa comune fra tutti (*responsabili*) | **Soldi** | una cifra in **Restituisci a ogni membro**, **Chiedi il voto ai responsabili**, poi **Vota sì**, poi **Restituisci ora** |
| proporre di togliere un membro o di revocare un responsabile (*responsabili*) | **Gruppo** | la sua riga sotto **Membri**, poi **Proponi di toglierlo** o **Proponi di revocare il ruolo**; gli altri premono **Approva** sotto **Proposte** |
| vedere che cosa ha mosso il tuo denaro | **Soldi** | **Cosa ha mosso il tuo conto**, dal più recente; per la cassa comune, premi **Cosa ha mosso la cassa comune** sotto **Cassa comune** |
| vedere che cosa si è comprato | **Acquisti** | **Acquisti conclusi**: ogni acquisto e quanto ha pagato ciascuno |
| farti di nuovo aspettare dopo un silenzio (*responsabili*; i membri solo mentre nessun responsabile conta) | **Gruppo** | **Ci sono**, sotto **Sei in silenzio** |
| dire come ti chiami | **Tu** | il tuo nome sotto **Come ti chiami**, poi **Dillo al gruppo** |
| dire come si chiama il gruppo (*responsabili*) | **Gruppo** | il suo nome sotto **Questo gruppo**, poi **Dillo al gruppo** |
| passare a un altro dei tuoi gruppi | **Tu** | **Apri** accanto al gruppo, sotto **I tuoi gruppi** |
| entrare in un altro gruppo o crearne uno | **Tu** | **Un altro gruppo**, sotto **Tu in questo gruppo** |
| lasciare il gruppo | **Tu** | **Lascia il gruppo**, poi **Sì, lascio**: prima la pagina dice che cosa succede al denaro (vedi [Andarsene o essere tolti](#andarsene-o-essere-tolti)) |

Le cifre si scrivono `12.50` o `12,50`, con il segno € prima o dopo, se vuoi.

Per tornare indietro:

| Per | Dove | Premi |
| --- | --- | --- |
| ritirare un produttore che hai proposto | il voto, in **Produttori** | **Ritira la proposta** |
| cambiare che cosa hai chiesto in una richiesta | la richiesta, in **Acquisti** | **Cambia quello che voglio** |
| uscire da una richiesta a cui ti sei unito | la richiesta | **Non lo voglio più** |
| ritirare una richiesta tua | la richiesta | **Ritira la richiesta** |
| ritirare un impegno ancora in attesa, dove non c'è un'offerta | l'acquisto | 0, poi **Cambia il mio impegno (0 lo ritira)** |
| togliere il tuo ordine, e riaverne i soldi | l'acquisto | svuota tutte le quantità, poi **Togli il mio ordine** |
| riaprire gli ordini, da referente | **Tutti gli ordini**, nell'acquisto | **Riapri gli ordini** |

La pagina dice che cosa è cambiato senza di te, e anche `group show` dice le prime
tre di queste cose, in inglese:

- Se gli impegni cambiano dopo che i responsabili hanno cominciato a votare,
  l'acquisto mostra il totale su cui hanno votato accanto a quello di adesso.
- Se il referente cambia il tuo impegno o lo rifiuta, l'acquisto dice chi è stato, da
  quanto a quanto, finché non fai qualcosa nel gruppo.
- Se un voto passa perché un responsabile era in silenzio da troppo tempo per
  contare, l'acquisto lo nomina.
- Una proposta che non puoi approvare dice di chi aspetta l'approvazione.

Mentre leggi, altri possono agire. **Accetta**, **Rifiuta**, un impegno cambiato,
un voto, **Paga il fornitore**, chiudere o annullare un acquisto e prendere in
consegna dei contanti rileggono prima il gruppo. Se quello che il pulsante
mostrava non è più così, per esempio la cifra di un impegno o il totale, non si
firma nulla: la pagina mostra il gruppo com'è e dice che cosa è cambiato, e chi
ha pagato o chiuso.

Se scrivi più contanti di quelli che il responsabile tiene e premi **Mi ha
consegnato i contanti del gruppo**, la pagina dice le due cifre e registra solo dopo
**Registra comunque**.

Il tuo segreto sta in quel browser, per quell'indirizzo. Cancellare i dati del
browser lo fa perdere, e un responsabile di ogni gruppo deve poi aggiungere il tuo
identificativo nuovo. Per evitarlo, e per usare la pagina da altri browser, vedi [la
tua identità in più posti](#la-tua-identita-in-piu-posti).

Un browser può anche perderlo da solo: Safari cancella ciò che una pagina ha
conservato dopo sette giorni in cui usi Safari senza aprirla. Finché non hai salvato
un file o lasciato una copia sul server, la pagina lo dice sotto **La tua identità**,
in **Tu**.

## Con la riga di comando

I comandi qui sotto seguono tre persone, Anna, Bruno e Carla, da un gruppo vuoto
a un acquisto pagato. Puoi eseguirli tutti su un solo computer: `--home` dà a
ognuno una cartella per le sue chiavi. Nell'uso vero ognuno esegue i propri
comandi sul proprio computer, e `--home` non serve.

Serve il programma, con il nome `reactivegas` in ogni terminale che usi: vedi
[Installazione](installation.md#scaricare).

Avvia il server in un terminale:

```console
$ reactivegas serve --port 8080 --data gruppo.db
```

ed esegui il resto in un altro, in una cartella vuota.

### Le identità e il gruppo

Anna si prepara, crea il gruppo e ne sceglie le tre regole: quanti responsabili
devono dire sì a un acquisto, dopo quanto tempo senza fare nulla un responsabile
è in silenzio, e quanto aspetta una decisione che passa solo perché qualcuno
tace. I tempi sono in minuti, ore o giorni (`30m`, `12h`, `14d`), e devono essere
tutti e due più di cinque minuti.

```console
$ reactivegas --home anna join --server http://localhost:8080
$ group=$(reactivegas --home anna group create --majority more-than-1/2 --silence 14d --wait 3d | tail -n 1)
```

L'ultima riga che `group create` stampa è l'identificativo del gruppo. Chi vuole
entrare lo chiede con quello, e riceve una richiesta da mandare a un responsabile:
è l'ultima riga che il comando stampa.

Se `group create` viene interrotto prima di stampare l'identificativo, ripetilo:
quando il gruppo era stato creato, lo dice e mostra le regole in vigore adesso, che i
responsabili possono aver cambiato nel frattempo. Il `group create` successivo avvia
un altro gruppo.

```console
$ bruno_chiede=$(reactivegas --home bruno join --server http://localhost:8080 --group $group | tail -n 1)
$ carla_chiede=$(reactivegas --home carla join --server http://localhost:8080 --group $group | tail -n 1)
```

In questo gruppo ognuno ha un identificativo, che `whoami` stampa. Qui li mettiamo
in variabili della shell:

```console
$ anna=$(reactivegas --home anna whoami)
$ bruno=$(reactivegas --home bruno whoami)
$ carla=$(reactivegas --home carla whoami)
```

Anna li aggiunge: il comando mostra chi chiede, e lei risponde `yes` (lo chiede
anche quando riceve un identificativo; `--yes` risponde in anticipo). Poi dà loro
nomi che vede solo lei:

```console
$ reactivegas --home anna group add $bruno_chiede
$ reactivegas --home anna group add $carla_chiede
$ reactivegas --home anna name $bruno bruno
$ reactivegas --home anna name $carla carla
```

Anna nomina Bruno responsabile. Finché è l'unica responsabile, è fatto subito:

```console
$ reactivegas --home anna group make-admin bruno
```

### Come si chiamano

Un membro dice una volta come si chiama, a tutto il gruppo, e un responsabile
dice come si chiama il gruppo:

```console
$ reactivegas --home bruno name me Bruno
$ reactivegas --home anna name group "Il coro"
```

Ogni elenco mostra un membro con il nome che gli hai dato tu con `name`;
altrimenti con quello che ha detto; altrimenti con le prime lettere del suo
identificativo. Due membri che dicono lo stesso nome, e uno che dice «io» o
«tu», compaiono con quelle lettere subito dopo. Dove un comando chiede un membro
va bene anche il nome che ha detto, se lo ha detto uno solo: se sono in due, il
comando li elenca e scrivi uno dei due nomi che mostra.

### Il denaro entra

Un responsabile registra i contanti che un membro gli dà. Vanno sul conto del
membro, e il responsabile tiene i contanti:

```console
$ reactivegas --home anna money deposit bruno 50
$ reactivegas --home anna money deposit carla 100.50
```

Nessuno registra i propri contanti. Quelli di Anna li registra Bruno, che prima dà
un nome agli altri:

```console
$ reactivegas --home bruno name $anna anna
$ reactivegas --home bruno name $carla carla
$ reactivegas --home bruno money deposit anna 30
```

### Da chi si compra

Un acquisto è da un solo produttore, e quel produttore deve essere
nell'elenco del gruppo. L'elenco lo decidono tutti i membri, responsabili o no,
con un voto a testa: più della metà dei membri attivi o che hanno già votato; la
votazione finisce senza cambiare niente quando metà di loro dice di no. Anna propone il mulino, e
questo vale come il suo sì; con quello di Bruno sono due su tre:

```console
$ reactivegas --home anna producer propose mill "Farina del mulino sul fiume"
$ reactivegas --home bruno producer vote mill yes
$ reactivegas --home carla producer list
```

Con `producer change mill` si chiede di toglierlo dall'elenco, o di rimetterlo,
e i membri votano allo stesso modo. Un acquisto già aperto va avanti, e
`group show` dice che il suo produttore non è più nell'elenco.

Ogni membro può dire che cosa pensa di un produttore, di un'offerta, di una
richiesta o di altro. Quello che si dice è firmato e resta:

```console
$ reactivegas --home carla say "La farina era buona" --producer mill
```

### Un acquisto

Anna lo apre e ne è referente. I membri impegnano denaro dal loro conto, e Anna
accetta ogni impegno:

```console
$ reactivegas --home anna purchase open oil --from mill
$ reactivegas --home bruno purchase pledge oil 20
$ reactivegas --home carla purchase pledge oil 30
$ reactivegas --home anna purchase accept oil bruno
$ reactivegas --home anna purchase accept oil carla
```

Poi votano i responsabili. Con due responsabili, più della metà vuol dire tutti e
due:

```console
$ reactivegas --home anna purchase ask oil
$ reactivegas --home anna purchase vote oil yes
$ reactivegas --home bruno purchase vote oil yes
$ reactivegas --home anna purchase pay oil
```

L'acquisto si paga con i contanti che tiene il referente. Anna prende poi in consegna i
contanti che tiene Bruno:

```console
$ reactivegas --home anna money collect bruno 30
```

### Un acquisto a cui si rinuncia

Il referente può annullare, e ogni impegno torna sul suo conto. Dopo un no, può
farlo qualsiasi responsabile. L'impegno di chi non è più tra i membri va alla
cassa comune.

```console
$ reactivegas --home anna purchase open wine --from mill
$ reactivegas --home carla purchase pledge wine 10
$ reactivegas --home anna purchase accept wine carla
$ reactivegas --home anna purchase cancel wine
```

### Vedere come stanno le cose

```console
$ reactivegas --home anna group show
```

Elenca i membri con i loro conti e i contanti che tiene ogni responsabile, la
cassa comune, gli acquisti e le proposte aperte, le votazioni sui produttori,
quello che è stato chiesto, le offerte, quello che è stato detto al gruppo, e le
regole del gruppo. Dopo i
comandi qui sopra, Bruno ha 30.00 € sul conto, Carla 70.50 €, Anna 30.00 €, e Anna tiene
130.50 € in contanti, che è la somma dei tre. La riga di Anna dice `me`, perché è
lei che guarda.

### Che cosa ha mosso il denaro

```console
$ reactivegas --home bruno money history
$ reactivegas --home bruno purchase history
```

Il primo elenca che cosa ha mosso il conto di Bruno, dal più recente: il
giorno, la cifra, il conto dopo e che cosa è successo. Aggiungi il nome di un
membro per il suo, o `--fund` per la cassa comune. Il secondo elenca gli
acquisti pagati o annullati, con quanto ha pagato o riavuto ciascuno. Tutto si
ricava dalla storia firmata che ogni membro legge già.

### La cassa comune

Il denaro dato al gruppo nel suo insieme va nella cassa comune. I responsabili
possono votare di restituirne la stessa cifra a ogni membro.

```console
$ reactivegas --home anna money donate 6
$ reactivegas --home anna share ask 2
$ reactivegas --home anna share vote 2 yes
$ reactivegas --home bruno share vote 2 yes
$ reactivegas --home anna share pay 2
```

Prima di chiedere ai responsabili, la pagina e `share ask` dicono se la quota in
tutto supera la cassa comune. Si può chiedere lo stesso, per una donazione che sta
arrivando, ma non si restituisce nulla finché la cassa non li ha.

Per restituire in contanti a un membro denaro del suo conto:

```console
$ reactivegas --home anna money withdraw carla 10
```

### Le proposte

Ora che i responsabili sono due, togliere un membro, nominare o revocare un
responsabile e cambiare le regole sono proposte che l'altro approva. Per aggiungere
un membro, e per andarsene, non serve nessun altro. Qui Anna propone Carla come
responsabile:

```console
$ reactivegas --home anna group make-admin carla
```

Il comando stampa le proposte aperte, ognuna con un codice di dieci caratteri. Bruno approva con
quelle, scritte al posto di `LETTERE`:

```console
$ reactivegas --home bruno group approve LETTERE
```

Il resto di questa pagina scrive i comandi come ognuno li esegue sul proprio
computer, senza `--home`. Se hai seguito i tre su un solo computer, aggiungi a
ognuno `--home`, con la cartella di chi agisce.

### Chiedere un acquisto

Un membro a cui serve qualcosa lo chiede, e gli altri dicono che cosa
prenderebbero. Non si muove denaro e nessuno si impegna:

```console
$ reactivegas request make bread --from mill "Farina per l'inverno"
$ reactivegas request join bread "Due chili per me"
$ reactivegas request list
```

Un responsabile che la raccoglie apre un acquisto che le risponde:

```console
$ reactivegas purchase open flour --from mill --for bread
```

Quando è pagato la richiesta sparisce; se l'acquisto è annullato, la richiesta
torna libera. Chi l'ha fatta può ritirarla con `request take-back`, e chi si è
unito può uscirne con `request leave`, finché nessun acquisto le risponde.

### Ordinare da un'offerta

Un'offerta è l'elenco dei beni e dei prezzi di un produttore. Si scrive in un
file, per esempio `spring.json`:

```json
{
  "note": "Prezzi di primavera",
  "from": "2026-03-01",
  "terms": { "minAmount": 5000 },
  "goods": [
    { "code": "flour", "title": "Flour type 0", "measure": "gram",
      "price": 120, "per": 1000, "tax": 400, "box": 10000 },
    { "code": "eggs", "title": "Eggs", "measure": "piece",
      "price": 30, "per": 1, "tax": 1000 }
  ]
}
```

I prezzi sono in centesimi senza imposta, per la quantità in `per`; `tax` è in
centesimi di punto percentuale, quindi 400 è il 4%. Una `measure` è `piece`
(pezzi), `gram` (grammi) o `millilitre` (millilitri), e `box` è quanto il
produttore mette in una confezione. Tra i `terms` si possono dare
`minBoxes`, `minAmount`, `transport` e `freeFrom`, somme in centesimi.

Il file può essere quello che ha risposto un'intelligenza artificiale: quello che
sta prima della prima `{` e dopo l'ultima `}` non conta, e parole attorno o
righe di apici inversi non danno fastidio. Un'offerta con l'ultimo giorno passato
si prende lo stesso, e viene detto che è passata.

Ogni membro può controllare un file, senza firmare niente, e dare l'offerta al
gruppo. Dopo non cambia più: prezzi nuovi sono un'offerta nuova, con un altro
nome.

```console
$ reactivegas offer check spring.json
$ reactivegas offer add spring --from mill spring.json
$ reactivegas offer show spring
```

Un responsabile apre un acquisto da quell'offerta, e ogni membro dice quanto
vuole di ogni bene, con il suo codice:

```console
$ reactivegas purchase open spring-order --from mill --by spring
$ reactivegas purchase order spring-order flour=2kg eggs=6
$ reactivegas purchase orders spring-order
```

Il programma calcola la somma e la impegna insieme all'ordine: se il tuo conto non basta,
l'ordine è rifiutato. Ordinare di nuovo sostituisce l'ordine, con la differenza, e `--none`
lo toglie e ne restituisce i soldi. Chi ha aperto l'acquisto accetta o rifiuta ogni ordine
con `purchase accept` e `purchase refuse`, lo accetta di nuovo quando è cambiato, e ne toglie
uno accettato con `purchase change spring-order 0 --member NAME`. `purchase orders` elenca
che cosa vuole ogni membro, poi che cosa chiedere al produttore, cioè quello che è stato
accettato e quello che non costa nulla, e nomina chi resta fuori. Il referente
non accetta più modifiche con `purchase stop-orders spring-order`, e torna ad
accettarle con `purchase take-orders spring-order`.

Un acquisto con un'offerta aperto con un programma prima di 2.0.0-alpha.7 continua com'era:
lì un ordine non muove denaro, l'impegno sì, e quando un impegno accettato non è quanto fa
l'ordine lo dicono `purchase orders` e `group show`, con quello che lo sistema.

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

## Spostare un gruppo su un altro server

Un gruppo non dipende dal server su cui sta. Ogni membro può prenderselo tutto, e i
responsabili possono spostarlo.

### Prendere una copia di tutto il gruppo

Nella pagina apri **Gruppo** e premi **Scarica tutto il gruppo**, sotto **Questo
gruppo**. Con i comandi:

```console
$ reactivegas group download coro.group
```

Il file ha ogni azione firmata del gruppo. Il denaro è chiuso, e lo
leggono solo i membri. Chi ha il file può vedere chi sono i membri e far
ripartire il gruppo su un server; nessuno può firmare con esso, e non ci sono i nomi che hai
dato agli altri. È quello da conservare nel caso il server vada perso, insieme alla
[tua identità in un file](#la-tua-identita-in-piu-posti).

Il tuo browser tiene da solo una copia così, e la rinnova ogni volta che leggi il
gruppo. Tiene anche la pagina. Se il server non risponde, apri lo stesso indirizzo in
quel browser: sotto **Il server non risponde** vedi il gruppo come l'hai letto l'ultima
volta, e **Salva il gruppo in un file** ti dà lo stesso file. Lo stesso pulsante c'è
quando il server risponde ma del gruppo non ha traccia. Non si può firmare nulla
finché un server non risponde. In **Tu**, sotto **La copia del gruppo**, premi **Toglila
da questo browser** se il computer non è tuo: lì non resta nessuna copia finché non la
chiedi di nuovo.

Un browser può buttare via quello che una pagina conserva, per esempio se il disco è
pieno o, in Safari, se non apri la pagina per una settimana. Perciò è bene che un
responsabile scarichi ogni tanto il gruppo in un file.

### Spostarlo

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
chiede, o dalla con `--key KEY`.

Prima che i responsabili votino di tornare su un server da cui il gruppo era già
andato via, confronta con la tua copia quello che quel server tiene di ogni membro:
chi là ha cambiato la chiave, e da allora ha firmato altrove, tiene fuori il gruppo,
per errore o apposta.

Da quando passa, il vecchio server non registra più nulla per il gruppo, e dice ai
membri dove è andato.

### Farlo ripartire sul nuovo server

Qualcuno dà il gruppo al nuovo server. Nella pagina, apri il nuovo indirizzo, apri
**Il file del gruppo** sotto **Fai ripartire un gruppo dal suo file**, scegli il
file e premi **Fai ripartire il gruppo qui**. Dai un file scaricato dopo il voto: il
vecchio server lo dà ancora. Con un file di prima del voto il gruppo resta in attesa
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
della vecchia pagina fino al nuovo indirizzo e apri là il file con **Porta qui l'identità che ho altrove**: sulla prima pagina sta sotto **Ho già un'identità**. Una copia della tua identità lasciata sul vecchio server resta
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
dopo che la copia è stata scaricata non c'è.

Quel server firma con una chiave che il gruppo non ha accettato, e la pagina e il
comando lo dicono finché i responsabili non la accettano. Chiedi a chi gestisce il
server se la chiave mostrata è la sua. Poi un responsabile preme **Proponi di
accettare questa chiave** in **Gruppo**, o dà `reactivegas group accept-server`, e i
responsabili approvano come ogni proposta.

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

Al nuovo indirizzo Anna apre **Il file del gruppo** sotto **Fai ripartire un gruppo
dal suo file**, sceglie il file e preme **Fai ripartire il gruppo qui**. Il gruppo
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

Dai la copia più lunga che c'è, prima che qualcuno firmi. Fino ad allora se ne può
dare una più lunga; dopo la prima firma non se ne prende un'altra. Quello che è
stato firmato sul vecchio server dopo la copia non c'è: firmalo di nuovo.

**Dora segue.** Apre il nuovo indirizzo con il file dell'identità salvato sulla
vecchia pagina. Il file porta con sé quello che il suo browser aveva visto là, e la
pagina confronta. Il gruppo è arrivato con le firme dei responsabili e non con un
voto, perciò prima di continuare legge, una volta: da quale server viene e quando,
chi sono lì i responsabili, e quali di quelli che conosceva non lo sono. Preme **Lo
so, continua** o **Non questo**. Se manca qualcosa che aveva visto, legge anche
quello. Niente di suo viene sostituito se non continua. Un file salvato da una
versione precedente dice solo su quale server stava il gruppo: non c'è niente da
confrontare, e il resto lo legge lo stesso.

La domanda riguarda l'arrivo. Viene fatta anche se nel frattempo un voto ha
spostato ancora il gruppo, e non a chi è stato aggiunto solo dopo. Sul server che il
gruppo ha lasciato con un voto non si chiede nulla: lì non c'è niente con cui
continuare.

Un sì detto mentre il gruppo ancora aspetta vale solo per quello che manca, nella
copia portata lì. Quando il gruppo riapre, le viene chiesto dell'arrivo. Se invece
riapre con un voto, da una copia diversa da quella che le era stata mostrata, le
viene chiesto di nuovo di quello che manca. Non a un responsabile che ha già firmato
lì perché il gruppo venisse.

```console
$ reactivegas group follow --server https://new.example.org
```

Il comando chiede lo stesso prima di continuare (`--yes` risponde per te). Rifiuta
quando mancano azioni che avevi visto, a meno che non aggiungi `--anyway`, e tiene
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

## Che cosa può fare il server { #what-the-server-can-do }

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

## Quando mancano delle azioni { #when-actions-are-missing }

Un server ripristinato da una copia, o a cui è stato rimesso un file più vecchio,
non ha più quello che è stato firmato dopo. Il tuo browser, e la riga di comando
nella sua cartella, ricordano le azioni che hanno letto di ogni gruppo. Quando il
server non ne ha più una, lo dicono prima che si firmi qualcosa: da quale giorno,
e quante. Chi gestisce il server, o un altro membro, potrebbe averle.

Si dice che le ha perse solo del server su cui le avevi viste. Di un altro, per
esempio dopo aver aperto un file salvato a un nuovo indirizzo, si dice che non ha
tutto quello che avevi visto: la pagina chiede prima di continuare, e con la riga di
comando si continua lì con `reactivegas group follow --server INDIRIZZO --anyway`.

Non si firma nulla finché non prosegui con quello che il server ha adesso:

- nella pagina, **Prosegui senza**;
- con la riga di comando, `reactivegas group go-on`.

Quello che manca non fa parte del gruppo: se serve ancora, firmalo di nuovo.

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
[il gruppo con quelle azioni](#prendere-una-copia-di-tutto-il-gruppo). Allora la pagina lo
dice: premi **Salva il gruppo in un file** prima di proseguire, e dai il file a chi
gestisce il server. Dopo **Prosegui senza** la copia nel browser segue il server.

- Se leggi un gruppo per la prima volta, o da un browser o un computer nuovo, non
  puoi sapere che manca qualcosa, e non viene detto nulla.
- Se ti hanno aggiunto dopo la copia, non entri più. La pagina e il comando lo
  dicono, e dicono che il gruppo l'avevi già letto.
- A un gruppo che i suoi responsabili hanno spostato non manca nulla: aprilo al
  nuovo indirizzo.
- `reactivegas group follow` verso un server che ha meno di quello che avevi
  visto lo dice, quante azioni e da quale giorno, e prosegue lì solo con
  `--anyway`.

## Quando la risposta è no

Un'azione che le regole non permettono è rifiutata con il motivo e con che cosa si
può fare, e non resta registrata. La pagina lo dice nella sua lingua, il programma
in inglese. Per esempio, un impegno più grande del conto:

```text
Refused: The account does not hold enough. Use a smaller amount, or first have an admin other than yourself record more cash on it. A group's only admin first makes a second one, with reactivegas group make-admin NAME (balanceTooLow)
```

Restituire, o alzare un impegno accettato, oltre quello che c'è sul conto di un altro
membro dà invece:

```text
Refused: That member's account does not hold enough. Use a smaller amount, or first record more of their cash on it, with reactivegas money deposit NAME AMOUNT (memberBalanceTooLow)
```

### Registrato, ma non conta

Può capitare che la pagina, in **Gruppo**, abbia una sezione **Registrato, ma non conta**, e
`group show` la stessa sezione in inglese, "Recorded and not counted". Ogni riga
dice chi ha firmato un'azione, quanto tempo fa e che cosa non va: non si apre con
la chiave del gruppo, chi l'ha firmata vedeva altri conti, o non rispetta le regole
del denaro. Per esempio:

```text
Recorded and not counted
  bruno, less than a minute ago: it breaks the rules of the money
```

Un'azione così non cambia niente, per nessuno, e i conti che vedi sono giusti
senza. Un programma che funziona come deve non ne firma. Chiedi alla persona
indicata: ricarica la pagina, o prende l'ultima versione del programma, e ripete
l'azione se la voleva fare.

## Come si decide

- Un responsabile da solo può **aggiungere** un membro. Un membro può **andarsene**
  da solo, ma l'ultimo responsabile non può finché ci sono altri membri.
- **Togliere** un membro, **nominare** o **revocare** un responsabile e **cambiare
  le regole** richiede l'approvazione di almeno metà dei responsabili: due su tre o
  su quattro, tre su cinque. Approvano gli altri: chi ha proposto può approvare solo
  se nessun altro responsabile è attivo. Un responsabile unico approva da solo.
- Con tre o più responsabili, **chi verrebbe tolto o revocato non decide su di sé**:
  la sua approvazione non conta, e deve approvare almeno metà degli altri
  responsabili. Con tre responsabili ne basta uno degli altri due, con quattro o
  cinque ne servono due. Come sempre, non chi ha proposto. Con due responsabili,
  l'altro deve essere d'accordo finché è attivo. A chi non decide non si offre
  **Approva**, e non è mai fra quelli che si aspettano: la pagina e `group show`
  gli dicono che decidono gli altri.
- Una proposta aperta si giudica sui responsabili che il gruppo ha in quel momento.
- **Pagare un acquisto** e **dividere la cassa comune** richiedono la parte di
  responsabili scelta con `--majority`.

## Che cosa si dice mentre si aspetta

La pagina e `group show` dicono che cosa manca ancora a una decisione, e che fine
ha fatto quella che non ha avuto effetto.

- Il voto su un acquisto dice quanti sì mancano, chi può ancora votare, quali
  responsabili sono in silenzio ma contati perché hanno votato, e quali non sono
  contati. Quando chi non ha votato non basta, dice che un responsabile in
  silenzio può ancora tornare e dire sì, oppure, se non può passare senza che un
  no cambi, chi ha detto no, che il referente può annullare, e che un responsabile
  in silenzio che ha detto no si può togliere: il suo no se ne va con lui.
- Una proposta che avrà effetto col tempo dice quando. Non aspetta nessuno.
- Una proposta su qualcuno che non è più nel gruppo dice che approvarla non cambia
  niente.
- Di una proposta che si ferma, per esempio perché chi l'ha fatta non è più
  responsabile, o che non cambia niente, lo si dice finché non firmi di nuovo
  qualcosa.
- Un cambiamento delle regole si dice allo stesso modo, e così chi i membri hanno
  scelto come responsabile.

## Cambiare le regole

Un responsabile cambia le regole nella pagina, in **Gruppo** sotto **Regole**, alla
riga **Cambia le regole**. Ci sono le tre domande fatte quando il gruppo è stato creato, con le regole in vigore: premi
un'altra risposta, poi **Proponi il cambiamento**, che compare solo quando
qualcosa è diverso. I responsabili lo approvano sotto **Proposte**, e fino ad
allora le regole restano quelle di prima. Proporre non è approvare: anche un
responsabile solo preme **Approva**. Se le regole sono cambiate mentre il
responsabile sceglieva, la pagina lo dice, non firma nulla, e le domande ripartono
dalle regole in vigore. Un tempo
fissato dalla riga di comando che non è un numero intero di giorni è mostrato
com'è, e resta se non si scrive un numero di giorni. Un gruppo che si è spostato
su un altro server cambia le regole là.

Dalla riga di comando, `group change-rules` propone la stessa cosa: `--majority`
prende `more-than-1/2` (più della metà), `at-least-2/3` (almeno due terzi) o
`at-least-1/1` (tutti), dei responsabili attivi o che hanno già votato
sull'acquisto, e `--silence` e `--wait` prendono un tempo, per esempio
`14d`. La riga di comando ha prima bisogno della tua identità: vedi
[La tua identità in più posti](#la-tua-identita-in-piu-posti).

## Andarsene o essere tolti

Chi se n'è andato o è stato tolto non legge niente di quello che si scrive dopo.
Quello che era scritto prima lo poteva leggere, e può averlo tenuto.

Prima sistema il denaro. La pagina, prima di chiedere conferma, e `group leave`
dicono quanto passa alla cassa comune, quali acquisti vengono annullati e quali
impegni restano negli acquisti di altri. Se restano impegni, `group leave` chiede
prima di scrivere yes, a meno di dare `--yes`. Se nel frattempo le cifre cambiano, la
pagina te le mostra di nuovo e chiede un'altra conferma. Prima che qualcuno
approvi di togliere un membro, la proposta dice le stesse cose di chi verrebbe
tolto. Prima che qualcuno approvi di revocare il ruolo di un responsabile, dice
quali contanti escono dalla cassa comune e quali acquisti vengono annullati.

Dalla riga di comando, `group remove`, `group unmake-admin` e il `group approve`
che decide una rimozione o la fine di un ruolo dicono le stesse cose prima di
firmare. Quando qualcosa andrebbe perso o resterebbe indietro, chiedono di
scrivere yes, a meno di dare `--yes`.

- Quello che resta sul conto di un membro quando se ne va o viene tolto passa alla
  cassa comune. Restituiscilo prima con `money withdraw`.
- Un impegno nell'acquisto di un altro resta in quell'acquisto. Se torna indietro
  quando chi l'ha preso non è più tra i membri, perché l'acquisto è annullato o
  l'impegno rifiutato o ridotto, va alla cassa comune, e la storia del denaro dice
  di chi era. Chi nel frattempo è tornato membro lo ritrova sul suo conto. Così i
  conti, la cassa comune e gli acquisti aperti fanno sempre il totale dei contanti
  che i responsabili tengono.
- Quando qualcuno smette di essere responsabile, gli acquisti che ha aperto sono
  annullati, con tutti gli impegni restituiti, e i contanti che tiene ancora sono
  tolti dalla cassa comune. Un altro responsabile deve prenderli in consegna prima,
  con `money collect`. Se invece ha pagato di tasca sua, quel credito resta alla
  cassa comune: prima di lasciare il ruolo si faccia consegnare i contanti da un
  altro responsabile.
- I contanti che un responsabile consegna dopo aver lasciato il ruolo si
  registrano come donazione: chi li riceve li scrive sotto **Cassa comune**,
  **Registra una donazione**, oppure usa `money donate`.
- Finché la cassa comune è sotto zero non si possono fare né accettare impegni
  nuovi, pagare acquisti o restituire denaro a un membro. Un impegno già fatto si
  può ancora cambiare, anche al rialzo. Si possono ancora registrare contanti,
  annullare acquisti e fare donazioni, ed è così che torna sopra zero.

## Quando qualcuno sparisce

Un responsabile che non fa nulla nel gruppo per il tempo indicato con `--silence`
è in silenzio. Resta responsabile, tiene i contanti che ha, e torna a essere
aspettato appena fa qualcosa nel gruppo, anche solo questo:

```console
$ reactivegas group present
```

Nel voto su un acquisto, o sulla divisione della cassa comune, un responsabile in
silenzio che non ha votato non è contato: il numero di risposte che servono si
calcola senza di lui. Un voto già dato continua a contare, sì o no, e chi l'ha
dato resta in quel numero. Così il silenzio non trasforma mai dei no in un sì.
Finché tacciono tutti i responsabili, il voto resta aperto. Un voto fermo sul no
di chi non torna può cambiarlo solo quella persona: il referente può annullare
l'acquisto, oppure i responsabili possono toglierla, o revocarle il ruolo, e il
no se ne va.

Una decisione su membri, responsabili o regole che passa *solo* perché qualcuno
tace aspetta il tempo indicato con `--wait` e cinque minuti in più, così chi tace
può tornare ed essere contato. L'attesa comincia con la prima firma dopo il
silenzio, non con il silenzio stesso: finché nessuno firma, nessuna attesa
comincia. `group show` dice fino a quando: tornare dopo non cambia nulla. I
voti sugli acquisti non aspettano.

Se tutti i responsabili tacciono, i membri ne scelgono uno nuovo, e la pagina lo
dice a ogni membro, sotto **Il tuo conto** in **Soldi**. Un membro ne
propone uno attivo, anche se stesso, e gli altri approvano. Nella pagina si apre la
riga di quella persona sotto **Membri** in **Gruppo**, si preme **Proponi come nuovo
responsabile**, e gli altri premono **Approva** sotto **Proposte**. Un membro che è
rimasto in silenzio può essere proposto solo da sé stesso: perché lo propongano gli
altri, prima preme **Ci sono**, sotto **Sei in silenzio**. Con i comandi
(`me` sei tu):

```console
$ reactivegas group choose-admin carla
$ reactivegas group approve LETTERE
```

Serve l'approvazione di almeno metà dei membri attivi, e poi si aspetta allo
stesso modo. Chi ha proposto approva solo se nessun altro membro è attivo.
Qualunque cosa un responsabile faccia nel gruppo nel frattempo la annulla.
`new-key` non basta, perché cambia l'identità e non il gruppo.

Scegli un tempo di silenzio molto più lungo di quello di attesa, perché la persona
proposta deve contare ancora quando l'attesa finisce. Con 30 giorni di silenzio e
3 di attesa, i membri hanno 26 giorni e 23 ore per approvare un'elezione. La pagina
dice questo tempo per i periodi che scegli. `group create` lo dice a gruppo
creato, e `group change-rules` quando le nuove regole sono in vigore, come subito
succede a un responsabile unico. Tutti avvertono quando non ne resta niente.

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
pagina web la stessa cosa è in **Tu**, sotto **La tua identità**: apri **Se hai
perso un dispositivo** e premi **Sostituisci la mia chiave**. Se hai lasciato una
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

### La tua identità in più posti { #la-tua-identita-in-piu-posti }

La stessa identità si può usare da più computer e browser. Il modo lo scegli tu, e
puoi cambiarlo quando vuoi. Nella pagina è tutto in **Tu**, sotto **La tua identità**, una riga per ogni cosa che
puoi fare; i comandi fanno lo stesso, e aprono quello che ha scritto la pagina.

| Dove | Come, nella pagina | Come, con i comandi | Che cosa rischi |
|---|---|---|---|
| solo qui | niente da fare | niente da fare | si perde con questo browser o computer |
| in un file | **Con un file**, poi **Salva in un file** | `identity save FILE` | chi ha il file può provarci delle password |
| sul server | **Con un nome e una password**, poi **Lascia una copia sul server** | `identity upload NAME` | chi ottiene i dati del server può provarci delle password |

Il file e la copia vengono chiusi con una password prima di lasciare il tuo computer.
Il server non può aprire la copia. Però su entrambi si possono provare password
quanto si vuole, senza che tu lo sappia. Una password corta si trova. Più parole a
caso no, e la pagina può proporne sei. Nessuno può recuperare una password che
dimentichi.

Altrove, aprila con **Porta qui l'identità che ho altrove**, sulla prima pagina sotto
**Ho già un'identità**, oppure con i comandi:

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
**Manda la mia richiesta a un responsabile**. Oppure il gruppo non è su quel server, perché i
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
restituito, e poi come ricevuto su quello che resta. Il denaro impegnato in un
acquisto non è sul conto. Prima, aspetta che i suoi acquisti siano pagati o
annullati, oppure che il referente ritiri gli impegni: **Rifiuta** quelli in attesa, o
porta a 0 quelli accettati.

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

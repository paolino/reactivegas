# Come decide il gruppo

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
- Chi ha fatto una proposta può ritirarla finché non ha effetto, anche se altri
  l'hanno approvata: **Ritira la proposta**, sotto **Proposte**, oppure
  `group withdraw`. Nessun altro può. Non cambia niente, e la stessa proposta fatta
  di nuovo riparte senza approvazioni. Una a cui nessuno risponde resta aperta fino
  ad allora.
- Di una proposta che si ferma, per esempio perché chi l'ha fatta l'ha ritirata o non
  è più responsabile, o che non cambia niente, lo si dice finché non firmi di nuovo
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
[La tua identità in più posti](identity.md).

## Regole più nuove per il denaro

Ogni tanto una versione del programma porta regole più nuove per il denaro. Un gruppo non
ci passa mai solo perché il programma è aggiornato: decidono i suoi responsabili. La pagina
mostra allora **Ci sono regole più nuove per il denaro**, in **Gruppo** sotto
**Regole**, con quello che cambiano e **Proponi le regole nuove**. I responsabili
rispondono sotto **Proposte**, come per ogni altra regola.

Da quando il voto passa, tutto il gruppo è sulle regole nuove. Quello che si è fatto prima
resta com'è, gli acquisti ancora aperti vanno avanti con le nuove, e non si torna indietro.
Una pagina o un programma di prima dice che non ha queste regole, e non mostra i conti
finché non è aggiornato: basta ricaricare la pagina.

Nessun gruppo può passare a regole che non esistono ancora: una proposta così è rifiutata.

Le regole nuove di oggi dicono che
[l'impegno è il massimo che un membro paga](buying.md#chiudere-un-acquisto-quello-che-non-si-spende-torna-indietro),
e che [la cassa comune torna a chi ha comprato](money.md#la-cassa-comune), secondo quanto
ognuno ha speso. Un gruppo con regole più vecchie di tutte e due le prende insieme, con un
voto solo. I gruppi creati da adesso in poi le hanno già. Dalla riga di comando le propone
`group new-rules`.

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
  in **Contanti tra responsabili** o con `money collect`. Se invece ha pagato di tasca sua, quel credito resta alla
  cassa comune: prima di lasciare il ruolo si faccia consegnare i contanti da un
  altro responsabile.
- Se chi ha lasciato il ruolo consegna quei contanti più tardi, il responsabile che
  li riceve li registra sul conto di un membro, e quel membro li dà alla cassa
  comune: **Dai alla cassa comune**, oppure `money donate`.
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


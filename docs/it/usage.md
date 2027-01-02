# La riga di comando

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

## Le identità e il gruppo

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

## Come si chiamano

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

## I soldi entrano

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

## Da chi si compra

Un acquisto è da un solo produttore che il gruppo conosce. Qualunque membro ne
scrive uno, e chiunque dice se comprerebbe da lui, e perché. Questo non vieta
nulla: serve ai responsabili, che votano ogni acquisto:

```console
$ reactivegas --home anna producer propose mill "Farina del mulino sul fiume"
$ reactivegas --home bruno producer think mill yes "La farina si conserva bene"
$ reactivegas --home carla producer list
```

Quello che c'è scritto di un produttore cambia con il voto dei responsabili, anche
il nome. La modifica la propone qualunque membro, con `--name`, `--about`, una riga a
parte con `--line TITOLO=TESTO`, o `--no-line TITOLO` per lasciarne fuori una:

```console
$ reactivegas --home bruno producer change mill --line "qualità=ottima"
$ reactivegas --home anna producer vote mill yes
```

Un responsabile ne toglie uno da solo con `producer remove mill`, e se ne vanno
anche le sue offerte, le richieste per lui e quello che se n'è detto; non mentre c'è un
acquisto aperto da lui. In un gruppo ancora su regole più vecchie i membri votano invece
un elenco, con `producer propose`, `change` e `vote`, finché i responsabili non
adottano quelle nuove.

Ogni membro può dire che cosa pensa di un produttore, di un'offerta, di una
richiesta o di altro. Quello che si dice è firmato e resta:

```console
$ reactivegas --home carla say "La farina era buona" --producer mill
```

Su un acquisto, aperto o concluso, si chiede e si risponde allo stesso modo, con
`--purchase`. Lo leggono tutti, e non cambia nessun ordine. Ogni membro può anche
scrivere come trovarlo fuori dal gruppo; `contact list` lo mostra a tutti i membri, e
`contact remove` lo toglie, anche se la storia del gruppo lo conserva:

```console
$ reactivegas --home anna contact set phone "+39 000 0000000"
$ reactivegas --home bruno contact list
```

## Un acquisto

Anna lo apre e ne è referente. I membri impegnano soldi dal loro conto, e Anna
accetta ogni impegno:

```console
$ reactivegas --home anna purchase open oil --from mill --until 2027-01-31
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
$ reactivegas --home anna purchase pay oil bruno=18.50 carla=30
```

`purchase take-back oil` ritira una votazione che hai chiesto, finché è aperta: allora non
decide niente, e la si può chiedere di nuovo.

Le cifre dicono quanto è costata ogni parte: dei 20 € impegnati da Bruno, 1,50 € tornano
subito sul suo conto. Con `--as-pledged` al posto delle cifre si è speso tutto. L'acquisto
si paga con i contanti che tiene il referente. Anna prende poi in consegna i
contanti che tiene Bruno:

```console
$ reactivegas --home anna money collect bruno 30
```

## Un acquisto a cui si rinuncia

Il referente può annullare, e ogni impegno torna sul suo conto. Dopo un no, può
farlo qualsiasi responsabile. L'impegno di chi non è più tra i membri va alla
cassa comune.

```console
$ reactivegas --home anna purchase open wine --from mill --until 2027-01-31
$ reactivegas --home carla purchase pledge wine 10
$ reactivegas --home anna purchase accept wine carla
$ reactivegas --home anna purchase cancel wine
```

## Vedere come stanno le cose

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

## Che cosa ha mosso i soldi

```console
$ reactivegas --home bruno money history
$ reactivegas --home bruno purchase history
```

Il primo elenca che cosa ha mosso il conto di Bruno, dal più recente: il
giorno, la cifra, il conto dopo e che cosa è successo. Aggiungi il nome di un
membro per il suo, o `--fund` per la cassa comune; con `--cash` un responsabile vede che
cosa ha mosso i contanti che tiene. Il secondo elenca gli
acquisti pagati o annullati, con quanto ha pagato o riavuto ciascuno. Tutto si
ricava dalla storia firmata che ogni membro legge già.

## La cassa comune

I soldi dati al gruppo nel suo insieme vanno nella cassa comune. Ogni membro dà dal
proprio conto, mai più di quello che c'è, e nessun responsabile deve fare niente.

I responsabili possono votare di dividerla fra i membri. Va tutta ai membri, e a
ognuno in proporzione a quanto ha speso negli acquisti dall'ultima volta che è stata
divisa; la prima volta si conta dall'inizio del gruppo. Se Anna ha speso 300 €, Bruno
200 € e Carla 100 €, e la cassa ha 60 €, ricevono 30 €, 20 € e 10 €. Dora, che non
ha ancora comprato niente, non riceve niente.

```console
$ reactivegas --home carla money donate 6
$ reactivegas --home anna share show
$ reactivegas --home anna share ask
$ reactivegas --home anna share vote yes
$ reactivegas --home bruno share vote yes
$ reactivegas --home anna share pay
```

Conta come speso quello che ogni parte è costata quando un acquisto è stato pagato:
non l'impegno in un acquisto aperto, né quello che si è versato o donato. Gli importi
sono fissati quando si chiede ai responsabili. Quello che entra nella cassa dopo ci
resta, e quello che si spende dopo conta per la volta seguente. La parte di chi se n'è
andato resta nella cassa, e così i pochi centesimi che non si possono dividere.

Un gruppo con le regole di prima restituisce invece la stessa cifra a ogni membro, con
`--each`: `share ask --each 2`. I suoi responsabili possono adottare le regole nuove.

Per restituire in contanti a un membro soldi del suo conto:

```console
$ reactivegas --home anna money withdraw carla 10
```

## Le proposte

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

## Chiedere un acquisto

Un membro a cui serve qualcosa lo chiede, e gli altri dicono che cosa
prenderebbero. Non si muovono soldi e nessuno si impegna:

```console
$ reactivegas request make bread --from mill "Farina per l'inverno"
$ reactivegas request join bread "Due chili per me"
$ reactivegas request list
```

Un responsabile che la raccoglie apre un acquisto che le risponde:

```console
$ reactivegas purchase open flour --from mill --for bread --until 2027-01-31
```

Quando è pagato la richiesta sparisce; se l'acquisto è annullato, la richiesta
torna libera. Chi l'ha fatta può ritirarla con `request take-back`, e chi si è
unito può uscirne con `request leave`, finché nessun acquisto le risponde.

## Ordinare da un'offerta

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
$ reactivegas purchase open spring-order --from mill --by spring --until 2027-01-31
$ reactivegas purchase order spring-order flour=2kg eggs=6
$ reactivegas purchase orders spring-order
```

Il programma calcola la somma e la impegna insieme all'ordine: se il tuo conto non basta,
l'ordine è rifiutato. Ordinare di nuovo sostituisce l'ordine, con la differenza, e `--none`
lo toglie e ne restituisce i soldi. Chi ha aperto l'acquisto accetta o rifiuta ogni ordine
con `purchase accept` e `purchase refuse`, lo accetta di nuovo quando è cambiato, e alla fine
dice che di uno mancante non si è speso niente (`purchase pay spring-order NAME=0`): i suoi
soldi tornano indietro. Con le regole più vecchie il referente toglie un ordine accettato con
`purchase change spring-order 0 --member NAME`. Il suo ordine, o il suo
impegno, è accettato quando lo firma. `purchase orders` elenca
che cosa vuole ogni membro, poi che cosa chiedere al produttore, cioè quello che è stato
accettato e quello che non costa nulla, e nomina chi resta fuori. Il referente
non accetta più modifiche con `purchase stop-orders spring-order`, e torna ad
accettarle con `purchase take-orders spring-order`.

`--until` dice l'ultimo giorno per ordinare, o per impegnarsi dove non c'è un'offerta: quel
giorno è compreso, dove sei tu. Dopo nessuno ordina più, e quello che c'è va avanti.
`--arrives` dice il giorno in cui arriva la merce, quando si sa. Tutti e due si possono dire
di nuovo: l'ultimo giorno si sposta solo più avanti.

```console
$ reactivegas purchase until spring-order 2027-02-07
$ reactivegas purchase arrives spring-order 2027-02-20
$ reactivegas purchase arrives spring-order --not-known
```

Un acquisto con un'offerta aperto con un programma prima di 2.0.0-alpha.7 continua com'era:
lì un ordine non muove soldi, l'impegno sì, e quando un impegno accettato non è quanto fa
l'ordine lo dicono `purchase orders` e `group show`, con quello che lo sistema.


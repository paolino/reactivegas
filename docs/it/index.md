# Comprare insieme, sapendo sempre dove sono i soldi

Reactivegas è per un gruppo di acquisto solidale (GAS): persone che mettono insieme i
soldi, comprano da produttori scelti da loro e si dividono quello che arriva. Tiene i
conti, in una pagina che si apre sul telefono.

**Ti hanno invitato?** Apri il link che ti hanno mandato e scrivi il tuo nome: non serve creare
niente prima. I passi sono in [Il tuo primo acquisto](guide/first-purchase.md).

```mermaid
flowchart LR
    cash["Dai i contanti<br/>a un responsabile"] --> account["Sono sul<br/>tuo conto"]
    account --> order["Ordini: la tua parte<br/>è messa da parte"]
    order --> pay["Il produttore<br/>è pagato"]
    vote["Intanto i responsabili<br/>dicono sì all'acquisto"] --> pay
    pay --> goods["Ritiri<br/>le tue cose"]
```

1. **Metti i soldi.** Dai dei contanti a un responsabile del gruppo, che li registra.
   La pagina li mostra sul tuo conto, a te e a tutti.
2. **Ordini.** Qualcuno apre un acquisto da un produttore scelto dal gruppo. Dici
   quanto vuoi di ogni cosa, e quella parte dei tuoi soldi è messa da parte.
3. **Il gruppo decide.** I responsabili votano se fare l'acquisto, non quanto costa,
   mentre si sta ancora ordinando. Solo dopo un sì chi l'ha aperto paga il produttore.
4. **Ritiri.** La merce si consegna di persona. Quello che non hai speso resta tuo,
   per la prossima volta o per riaverlo: te lo ridà in contanti un responsabile, e se
   lasci il gruppo glielo chiedi prima.

Reactivegas non sposta soldi: i contanti passano di mano in mano, e la pagina dice in
ogni momento chi ne ha quanti, e per chi.

## Su che cosa puoi contare

- **Nessuno cambia i conti di nascosto.** Ogni cosa è firmata da chi la fa e resta
  scritta. Ogni telefono rifà i conti per proprio conto, e rifiuta una storia che non
  torna.
- **Quello che compri riguarda il gruppo.** Cifre e acquisti sono chiusi a chiave, e
  li aprono solo i membri. Chi tiene il server vede chi sono i membri, e non i soldi.
- **Nessun ordine senza i suoi soldi.** Non puoi ordinare più di quanto hai sul conto,
  così nessuno si trova a pagare per un altro.
- **Il gruppo va avanti.** Se un responsabile sparisce, dopo il tempo scelto dal
  gruppo gli altri vanno avanti senza; se spariscono tutti, i membri ne scelgono uno nuovo.
- **Non sei legato a un server.** Il gruppo può andarsene con tutta la sua storia,
  anche se chi tiene il server non aiuta.

## Da dove cominciare

- **Ti hanno mandato un link:** [il tuo primo acquisto](guide/first-purchase.md), in
  sette passi.
- **Vuoi un gruppo tuo:** [creare un gruppo](guide/start-a-group.md).
- **Conosci già la pagina:** [le novità](guide/news.md).
- **Sei già in un gruppo:** [la pagina, una schermata alla volta](guide/the-page.md),
  [comprare insieme](guide/buying.md), [i soldi](guide/money.md),
  [come decide il gruppo](guide/decisions.md), [andarsene](guide/leaving.md).
- **Hai cambiato telefono, o l'hai perso:** [la tua identità e le tue
  chiavi](guide/identity.md).
- **Ti è stato rifiutato qualcosa, o una parola non è chiara:** [quando la risposta è
  no](guide/when-refused.md), [le parole](guide/words.md).

## Che cosa puoi fare, e che cosa ti ferma

| Sei | Vuoi | Quando è rifiutato |
| --- | --- | --- |
| Un membro | vedere i tuoi soldi e impegnarne una parte in un acquisto | il tuo conto non basta |
| Un membro | scrivere un produttore da cui comprare, e dire cosa ne pensi | manca il nome |
| Un membro | proporre una modifica a quello che c'è scritto di un produttore | i responsabili dicono no, e resta com'era |
| Un responsabile | togliere un produttore | c'è un acquisto aperto da lui |
| Un membro | scrivere l'offerta di un produttore dal suo listino | non si riesce a leggerla come un'offerta |
| Un membro | chiedere qualcosa, o unirti a una richiesta | il gruppo non conosce il produttore |
| Un membro | ordinare da un'offerta e impegnare quanto fa | il tuo conto non basta: ordina di meno |
| Un responsabile | registrare i contanti che un membro ti dà, o restituirglieli | non puoi farlo sul tuo conto: il tuo lo registra un altro responsabile |
| Il responsabile che ha aperto un acquisto (il *referente*) | accettare gli impegni, chiedere il voto, pagare il fornitore | i responsabili non hanno detto sì, o un impegno aspetta ancora la tua risposta |
| Un responsabile | aggiungere un membro, o insieme agli altri toglierne uno o nominare un responsabile | la proposta aspetta gli altri responsabili |
| Un membro i cui responsabili sono tutti spariti | avere di nuovo un responsabile | un responsabile è ancora attivo |
| Chi tiene il server | dare posto a un gruppo, e scegliere chi può crearne uno | |

## Come stanno insieme le parti {#for-servers}

Ogni persona ha le sue chiavi, nel suo browser o sul suo computer, e firma ciò che
fa. Il server conserva quelle azioni firmate in un file. Non ha password né chiavi
che possa usare: un membro può lasciarci una copia chiusa della sua, che si apre
solo con la sua password. Il server dà anche la pagina web, quindi chi usa la pagina
si fida che sia quella vera.

Ciò che i membri scrivono sui soldi è chiuso con una chiave che hanno solo i
membri. Chi tiene il server vede chi sono i membri e i responsabili e chi ha
firmato quando, non le cifre né gli acquisti e, se chiedi di essere avvisato
quando qualcosa aspetta te, quando succede e non che cosa è.

```mermaid
flowchart TB
    browser["Pagina web<br/>chiavi nel browser"]
    cli["Riga di comando<br/>chiavi in una cartella"]
    server[("Server del gruppo<br/>azioni firmate, soldi chiusi")]
    browser <-- "azioni firmate" --> server
    cli <-- "azioni firmate" --> server
```

La pagina web e la riga di comando leggono le azioni di tutti e ricostruiscono il
gruppo da sé, con le stesse regole. Una storia che non torna viene rifiutata, non
mostrata.

### Per chi tiene un server

- [Il gruppo e il suo server](guide/server.md): che cosa può e non può fare un server, e
  come si sposta un gruppo.
- [Installazione](installation.md): scaricare il programma e avviare un server.
- [La riga di comando](usage.md) e l'[aiuto di ogni comando](help.md): tutto quello che
  fa la pagina, per un terminale.
- [How the program works](design/program.md): che cosa viene conservato, chi
  controlla che cosa e per che cosa ci si deve fidare del server (in inglese).
- [Releases](releases.md): che cosa contiene una versione e come si fa (in inglese).

### Dov'è il codice

Il gruppo (membri, responsabili, proposte, silenzio) è la libreria
[kelgroups](https://github.com/paolino/kelgroups). Le regole dei soldi e dei voti
sono una sola libreria Haskell, compilata una volta per il programma e una per la
pagina web. Il codice è in `coordinator/` e `web/`.

Il programma del 2021 che questo sostituisce non viene più rilasciato; il suo
stato finale è il tag
[`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final).
Il repository contiene anche una prima
[libreria dei soldi](https://github.com/paolino/reactivegas/blob/master/docs/money-custody.md),
che il programma rilasciato non usa (in inglese).

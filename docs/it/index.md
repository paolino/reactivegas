# Reactivegas

Reactivegas serve a un gruppo di acquisto solidale (GAS) che compra insieme con
denaro versato in anticipo. Tiene i conti: quanto ha versato ogni membro, quanto è
impegnato in ogni acquisto, quale responsabile ha i contanti e che cosa il gruppo
ha deciso. I contanti si passano sempre di mano: Reactivegas registra chi ha dato
quanto a chi, e non sposta denaro.

## Ti hanno mandato un link: il tuo primo acquisto

Ti basta il browser del telefono.

1. Apri il link nel browser che userai da qui in poi: la tua identità resta lì. Se
   la tua app di messaggi lo apre in una finestra sua, copia il link e aprilo nel
   tuo browser.
2. Scrivi **Il tuo nome** e premi il pulsante sotto: **Chiedi a Anna di farti
   entrare**, con il nome di chi ti ha invitato, oppure **Chiedi di entrare**.
3. Il telefono propone i suoi modi di mandare qualcosa: mandalo a chi ti ha
   invitato. È la tua richiesta di essere aggiunto. Dove il telefono non propone
   nulla, il link viene copiato, oppure mostrato perché tu lo copi: incollalo in un
   messaggio e mandalo.
4. Aspetta che ti aggiungano. La pagina allora mostra il gruppo, da sola se la
   tieni aperta. Chi ti aggiunge può chiederti i primi caratteri del tuo
   identificativo, che la pagina mostra mentre aspetti. Appena sei dentro, premi
   **Dillo al gruppo** sotto **Come ti chiami**, così gli altri vedono il tuo nome.
5. Dai dei contanti a un responsabile: la pagina dice a chi. Se vedi solo delle
   lettere, chiedi a chi ti ha invitato chi è. Quando il responsabile li ha
   registrati, in cima alla pagina compaiono come **i tuoi soldi**.
6. Quando un responsabile ha aperto un acquisto, lo trovi in **Acquisti**. Se ha un
   elenco di cose, scrivi quanto vuoi di ognuna e premi **Ordina e impegna**. Se non
   ce l'ha, scrivi una cifra e premi **Impegna**. (**Ordina senza impegnare** vuol
   dire che i tuoi soldi ancora non bastano: danne degli altri, poi premi **Ordina e
   impegna**.)
7. La tua parte è finita. Il responsabile che ha aperto l'acquisto accetta il tuo
   impegno, i responsabili votano, e il fornitore viene pagato. Poi lo trovi sotto
   **Acquisti conclusi**; la merce si consegna di persona.

Un numero su **Produttori**, nella barra in basso, è un voto che aspetta te: aprilo e
premi **Sì** o **No**. La tua identità sta solo in questo browser, quindi non
cancellare i dati del browser; per metterla al sicuro, apri **Tu** e salvala sotto
**La tua identità**. Se il gruppo lo tieni tu, manda questa pagina a chi inviti.

## Che cosa puoi fare, e che cosa ti ferma

| Sei | Vuoi | Quando è rifiutato |
| --- | --- | --- |
| Un membro | vedere il tuo denaro e impegnarne una parte in un acquisto | il tuo conto non basta |
| Un membro | proporre un produttore da cui comprare, e votare su uno | metà dei membri attivi o che hanno già votato dice no, e la lista resta com'era |
| Un membro | scrivere l'offerta di un produttore dal suo listino | non si riesce a leggerla come un'offerta |
| Un membro | chiedere qualcosa, o unirti a una richiesta | non si apre un acquisto finché il produttore non è nella lista |
| Un membro | ordinare da un'offerta e impegnare quanto fa | il tuo conto non basta: puoi comunque ordinare |
| Un responsabile | registrare i contanti che un membro ti dà, o restituirglieli | non puoi farlo sul tuo conto: il tuo lo registra un altro responsabile |
| Il responsabile che ha aperto un acquisto (il *referente*) | accettare gli impegni, chiedere il voto, pagare il fornitore | i responsabili non hanno detto sì, o un impegno aspetta ancora la tua risposta |
| Un responsabile | aggiungere un membro, o insieme agli altri toglierne uno o nominare un responsabile | la proposta aspetta gli altri responsabili |
| Un membro i cui responsabili sono tutti spariti | avere di nuovo un responsabile | un responsabile è ancora attivo |
| Chi tiene il server | dare posto a un gruppo, e scegliere chi può crearne uno | |

## Come stanno insieme le parti

Ogni persona ha le sue chiavi, nel suo browser o sul suo computer, e firma ciò che
fa. Il server conserva quelle azioni firmate in un file. Non ha password né chiavi
che possa usare: un membro può lasciarci una copia chiusa della sua, che si apre
solo con la sua password. Il server dà anche la pagina web, quindi chi usa la pagina
si fida che sia quella vera.

Ciò che i membri scrivono sul denaro è chiuso con una chiave che hanno solo i
membri. Chi tiene il server vede chi sono i membri e i responsabili e chi ha
firmato quando, non le cifre né gli acquisti.

```mermaid
flowchart TB
    browser["Pagina web<br/>chiavi nel browser"]
    cli["Riga di comando<br/>chiavi in una cartella"]
    server[("Server del gruppo<br/>azioni firmate, denaro chiuso")]
    browser <-- "azioni firmate" --> server
    cli <-- "azioni firmate" --> server
```

La pagina web e la riga di comando leggono le azioni di tutti e ricostruiscono il
gruppo da sé, con le stesse regole. Una storia che non torna viene rifiutata, non
mostrata.

## Le parole

| Parola | Nel programma | Significato |
| --- | --- | --- |
| membro | member | chi ha un conto nel gruppo |
| responsabile | admin | un membro che può anche tenere i contanti del gruppo, aprire acquisti e votare |
| referente | buyer | il responsabile che ha aperto un acquisto |
| produttore | producer | da chi compra il gruppo, in una lista che votano tutti i membri |
| offerta | offer | che cosa vende un produttore, e a che prezzo |
| richiesta | request | qualcosa che un membro chiede al gruppo di comprare |
| ordine | order | quanto vuoi di ogni articolo di un'offerta |
| conto | account | quanto il gruppo ti deve |
| impegno | pledge | la parte del tuo conto messa da parte per un acquisto |
| raccolta | collecting pledges | il tempo in cui un acquisto raccoglie gli impegni |
| cassa comune | common fund | il denaro del gruppo nel suo insieme |
| proposta | proposal | un cambiamento che i responsabili devono approvare |

## Dove andare

- [Uso](usage.md): da un gruppo vuoto a un acquisto pagato, nella pagina o con i comandi.
- [Installazione](installation.md): scaricare il programma e avviare un server.
- [Comandi](help.md): l'aiuto di ogni comando.
- [How the program works](design/program.md): che cosa viene conservato, chi
  controlla che cosa e per che cosa ci si deve fidare del server (in inglese).
- [Releases](releases.md): che cosa contiene una versione e come si fa (in inglese).

## Dov'è il codice

Il gruppo (membri, responsabili, proposte, silenzio) è la libreria
[kelgroups](https://github.com/paolino/kelgroups). Le regole del denaro e dei voti
sono una sola libreria Haskell, compilata una volta per il programma e una per la
pagina web. Il codice è in `coordinator/` e `web/`.

Il programma del 2021 che questo sostituisce non viene più rilasciato; il suo
stato finale è il tag
[`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final).
Il repository contiene anche una prima
[libreria del denaro](https://github.com/paolino/reactivegas/blob/master/docs/money-custody.md),
che il programma rilasciato non usa (in inglese).

# Reactivegas

Reactivegas serve a un gruppo di acquisto solidale (GAS) che compra insieme con
denaro versato in anticipo. Tiene i conti: quanto ha versato ogni membro, quanto è
impegnato in ogni acquisto, quale responsabile ha i contanti e che cosa il gruppo
ha deciso. I contanti si passano sempre di mano: Reactivegas registra chi ha dato
quanto a chi, e non sposta denaro.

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

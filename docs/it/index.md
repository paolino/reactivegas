# Reactivegas

Un sistema open-source per la gestione delle attività economiche dei gruppi di acquisto solidale (GAS).

## Panoramica

Reactivegas è costruito sul principio della **modificazione distribuita dello stato**, dividendo l'amministrazione del gruppo di acquisto tra pari. Il sistema enfatizza:

- **Pagamenti prepagati** - I membri depositano fondi prima degli acquisti, eliminando i pagamenti individuali al momento della transazione
- **Indipendenza bancaria** - Distribuisce le funzioni di cassa tra i membri del gruppo attraverso la tecnologia informatica
- **Autogoverno** - I responsabili amministrano il gruppo attraverso il consenso, senza amministratori esterni

## Come Funziona

I membri accedono alle attività economiche del gruppo attraverso qualsiasi responsabile che possa riconoscerli come titolari di un credito nei confronti del GAS. Il numero dei responsabili è inferiore al totale dei membri.

### Servizio di Sportello Distribuito

Tutti i responsabili possono assistere i membri nelle transazioni economiche. I responsabili degli acquisti mantengono l'autorità sulla raccolta degli ordini per i loro specifici acquisti.

### Gestione Distribuita della Cassa

I responsabili detengono fisicamente porzioni dei crediti dei membri. I flussi di cassa avvengono attraverso:

- Depositi dei membri
- Esecuzione degli acquisti
- Transazioni di regolamento tra responsabili

### Costruzione del Consenso

I responsabili dichiarano pubblicamente le operazioni economiche, mantenendo il sistema sincronizzato con le attività reali del gruppo. Il sistema fornisce:

- **Certificazione degli eventi** - Verifica crittografica degli eventi economici
- **Programmazione di eventi aperti** - Programmazione delle attività future
- **Costruzione parallela dello stato** - Sincronizzazione distribuita dello stato tra i responsabili

## Concetti Chiave

| Termine | Descrizione |
|---------|-------------|
| Responsabile | Un pari che gestisce le attività del gruppo |
| Utente | Un membro del gruppo di acquisto |
| Accredito | Saldo creditore dell'utente con il gruppo |
| Saldo | Saldo del conto del responsabile |
| Impegno | Impegno economico per gli acquisti |
| Acquisto | Un ordine di acquisto del gruppo |
| Anagrafe | Registro di utenti e responsabili |
| Movimento | Una transazione o cambio di stato |
| Dichiarazione | Un'operazione economica certificata |

## Dove andare

- [Installazione](installation.md): scaricare il programma, avviare un server.
- [Uso](usage.md): da un gruppo vuoto a un acquisto pagato.
- [Comandi](help.md): l'aiuto di ogni comando.

## Come è fatto

I membri firmano le proprie azioni e il server si limita a conservarle. Il gruppo
(membri, responsabili, proposte, silenzio) è la libreria
[kelgroups](https://github.com/paolino/kelgroups); le regole del denaro e dei voti
sono una sola libreria Haskell, compilata una volta per il programma e una per la
pagina web, così che entrambi decidano allo stesso modo. Il codice è in
`coordinator/` e `web/`.

Il programma del 2021 che questo sostituisce è nel resto del repository e non viene
più rilasciato; il suo stato finale è il tag
[`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final).

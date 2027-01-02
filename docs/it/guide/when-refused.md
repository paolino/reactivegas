# Quando la risposta è no

Un'azione che le regole non permettono è rifiutata, e non resta registrata. La pagina dice il
motivo e che cosa si può fare. I casi più comuni:

| La pagina dice | Che cosa fare |
|---|---|
| che sul conto non c'è abbastanza | ordina di meno, o dai prima dei contanti a un responsabile, che li registra |
| che gli ordini sono chiusi | chiedi a chi ha aperto l'acquisto di riaprirli, o di spostare l'ultimo giorno |
| che qualcosa è cambiato da quando l'hai letto | rileggi e premi di nuovo: nel frattempo ha firmato qualcun altro |
| che l'orologio del dispositivo è avanti | mettilo all'ora giusta nelle impostazioni del telefono |
| che il server non risponde | guarda la connessione e premi **Rileggi**: quello che non è stato registrato non vale |
| che la linea è caduta mentre mandavi | guarda nel gruppo se c'è: un ordine o un voto mandato due volte conta una volta sola |

## Registrato, ma non conta

Può capitare che la pagina, in **Gruppo**, abbia una sezione **Registrato, ma non conta**. Ogni riga
dice chi ha firmato un'azione, quanto tempo fa e che cosa non va: non si apre con
la chiave del gruppo, chi l'ha firmata vedeva altri conti, o non rispetta le regole
dei soldi.

Un'azione così non cambia niente, per nessuno, e i conti che vedi sono giusti
senza. Un programma che funziona come deve non ne firma. Chiedi alla persona
indicata: ricarica la pagina, o prende l'ultima versione del programma, e ripete
l'azione se la voleva fare.

## Con i comandi {#commands}

Il programma dice il motivo in inglese. Per esempio, un impegno più grande del conto:

```text
Refused: The account does not hold enough. Use a smaller amount, or first have an admin other than yourself record more cash on it. A group's only admin first makes a second one, with reactivegas group make-admin NAME (balanceTooLow)
```

Restituire, o alzare un impegno accettato, oltre quello che c'è sul conto di un altro
membro dà invece:

```text
Refused: That member's account does not hold enough. Use a smaller amount, or first record more of their cash on it, with reactivegas money deposit NAME AMOUNT (memberBalanceTooLow)
```

`group show` dice sotto "Recorded and not counted" le azioni che non contano:

```text
Recorded and not counted
  bruno, less than a minute ago: it breaks the rules of the money
```

# Quando la risposta è no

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

## Registrato, ma non conta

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


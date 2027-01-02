# When the answer is no

An action the rules do not allow is refused, and is not recorded. The page says why, and what can
be done. The most common cases:

| The page says | What to do |
|---|---|
| that the account does not hold enough | order less, or first give cash to an admin, who records it |
| that the orders are closed | ask whoever opened the purchase to take orders again, or to move the last day |
| that something changed since you read it | read again and press again: somebody else signed in the meantime |
| that the device's clock is ahead | set the right time in the phone's settings |
| that the server does not answer | look at the connection and press **Read again**: what was not recorded does not count |
| that the line went down while you were sending | look in the group whether it is there: an order or a vote sent twice counts once |

## Recorded and not counted

Now and then the page, in **Group**, has a section called **Recorded and not counted**. Each line
says who signed an action, how long ago, and what is wrong with it: it does not open with the key of
the group, whoever signed it saw other accounts, or it breaks the rules of the money.

Such an action changes nothing, for anybody, and the accounts you see are right
without it. A program that works as it should never signs one. Ask the person
named: they reload the page, or get the latest version of the program, and do the
action again if it was meant.

## With commands {#commands}

The program says the reason. For example, a pledge larger than the account:

```text
Refused: The account does not hold enough. Use a smaller amount, or first have an admin other than yourself record more cash on it. A group's only admin first makes a second one, with reactivegas group make-admin NAME (balanceTooLow)
```

Money given back, or an accepted pledge raised, past what is on another member's
account says instead:

```text
Refused: That member's account does not hold enough. Use a smaller amount, or first record more of their cash on it, with reactivegas money deposit NAME AMOUNT (memberBalanceTooLow)
```

`group show` lists under the same words the actions that do not count:

```text
Recorded and not counted
  bruno, less than a minute ago: it breaks the rules of the money
```

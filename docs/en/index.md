# Reactivegas

Reactivegas is for a solidarity purchasing group (GAS, *gruppo di acquisto
solidale*) that buys together with money paid in advance. It keeps the accounts:
what each member has paid in, what is pledged to each purchase, which admin holds
the cash, and what the group decided. Cash is still handed over in person:
Reactivegas records who gave what to whom, and moves no money itself.

## What you can do, and what stops you

| You are | You want to | You see when it is refused |
| --- | --- | --- |
| A member | see your money and pledge part of it to a purchase | your account does not hold enough |
| A member | propose a producer to buy from, and vote on one | half of the members who are active or have already voted say no, and the list stays as it was |
| A member | write down a producer's offer from their price list | it cannot be read as an offer |
| A member | ask for something, or join what somebody asked | no purchase can be opened while its producer is not on the list |
| A member | order from an offer and pledge what it comes to | your account does not hold enough: you can still order |
| An admin | record the cash a member gives you, or give back | you cannot do it on your own account: another admin records yours |
| The admin who opened a purchase (the *buyer*) | accept the pledges, ask for a vote, pay the supplier | the admins have not said yes, or a pledge is still waiting for your answer |
| An admin | bring in a member, or with the others remove one or make one an admin | the proposal waits for the other admins |
| A member whose admins have all disappeared | get an admin again | an admin is still active |
| Whoever runs the server | give a group a place, and choose who may create one | |

## How it fits together

Every person has keys of their own, kept in their browser or on their computer,
and signs what they do. The server keeps those signed actions in one file. It
holds no password and no key it can use: a member can leave a copy of theirs there,
locked, which opens only with its password. The server also serves the web page, so
whoever uses the page trusts it to serve the real one.

What members write about money is locked with a key that only the members have.
Whoever runs the server sees who the members and admins are and who signed when,
not the amounts or the purchases.

```mermaid
flowchart TB
    browser["Web page<br/>keys in the browser"]
    cli["Command line<br/>keys in a folder"]
    server[("Group's server<br/>signed actions, money locked")]
    browser <-- "signed actions" --> server
    cli <-- "signed actions" --> server
```

The web page and the command line read everybody's actions and work the group
out for themselves, with the same rules. A history that does not hold together is
refused, not shown.

## The words

| Word | In Italian | Meaning |
| --- | --- | --- |
| member | membro | somebody with an account in the group |
| admin | responsabile | a member who can also hold the group's cash, open purchases and vote |
| buyer | referente | the admin who opened a purchase |
| producer | produttore | whom the group buys from, on a list all the members vote |
| offer | offerta | what a producer sells, and at what price |
| request | richiesta | something a member asks the group to buy |
| order | ordine | how much of each thing in an offer you want |
| account | conto | what the group owes you |
| pledge | impegno | part of your account set aside for a purchase |
| collecting pledges | raccolta | the time when a purchase takes pledges |
| common fund | cassa comune | money of the group as a whole |
| proposal | proposta | a change that the admins must approve |

## Where to go

- [Usage](usage.md): from an empty group to a paid purchase, in the page or by commands.
- [Installation](installation.md): download the program and run a server.
- [Commands](help.md): the help of every command.
- [How the program works](design/program.md): what is stored, who checks what,
  and what a server has to be trusted for.
- [Releases](releases.md): what a release contains and how it is made.

## Where the code is

The group itself (members, admins, proposals, silence) is the
[kelgroups](https://github.com/paolino/kelgroups) library. The rules of the money
and of the votes are one Haskell library, compiled once for the program and once
for the web page. The code is in `coordinator/` and `web/`.

The 2021 program that this replaces is no longer released; its final state is the
tag [`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final).

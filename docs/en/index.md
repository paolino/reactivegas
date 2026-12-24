# Reactivegas

An open-source system for managing the economic activities of solidarity purchasing groups (GAS - Gruppo di Acquisto Solidale).

## Overview

Reactivegas is built on the principle of **distributed state modification**, dividing the administration of the purchasing group among peers. The system emphasizes:

- **Prepaid payments** - Members deposit funds before purchases, eliminating individual payments at transaction time
- **Banking independence** - Distributes cashier functions among group members through information technology
- **Self-governance** - Managers administer their group through consensus, without external administrators

## How It Works

Members access the group's economic activities through any of the administrators (*responsabili*) who can recognize them as holders of credit with the GAS. The number of administrators is smaller than total membership.

### Distributed Counter Service

All managers can assist members with economic transactions. Purchase managers retain authority over order collection for their specific acquisitions.

### Distributed Cash Management

Managers physically hold portions of member credits. Cash flows through:

- Member deposits
- Purchase executions
- Inter-manager settlement transactions

### Consensus Building

Managers (*responsabili*) publicly declare economic operations, keeping the system synchronized with actual group activities. The system provides:

- **Event certification** - Cryptographic verification of economic events
- **Open event scheduling** - Programming of future activities
- **Parallel state construction** - Distributed state synchronization among administrators

## Key Concepts

| Italian Term | English | Description |
|--------------|---------|-------------|
| Responsabile | Administrator/Manager | A peer who manages group activities |
| Utente | User/Member | A member of the purchasing group |
| Accredito | Credit | User's credit balance with the group |
| Saldo | Balance | Administrator's account balance |
| Impegno | Commitment | Economic commitment/pledge for purchases |
| Acquisto | Purchase | A group purchase order |
| Anagrafe | Registry | User and administrator registry |
| Movimento | Movement | A transaction or state change |
| Dichiarazione | Declaration | A certified economic operation |

## Where to go

- [Installation](installation.md): download the program, run a server.
- [Usage](usage.md): from an empty group to a paid purchase.
- [Commands](help.md): the help of every command.

## How it is built

Members sign their own actions and the server only stores them. The group itself
(members, admins, proposals, silence) is the
[kelgroups](https://github.com/paolino/kelgroups) library; the rules of the money
and of the votes are one Haskell library, compiled once for the program and once
for the web page, so that both decide the same. The code is in `coordinator/` and
`web/`.

The 2021 program this replaces is in the rest of the repository and is no longer
released; its final state is the tag
[`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final).

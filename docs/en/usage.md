# Usage

This page takes a buying group from nothing to a paid purchase. The group puts
money together, pledges it to purchases, and decides by the votes of its admins.
Every action is signed by the person who does it.

You need the address of the group's server: ask whoever runs it, or
[run one](installation.md). You can then use the [web page](#with-the-web-page)
or the [command line](#with-the-command-line); members of one group can use
either. The page has everything a group does.

## Who is who

- A **member** has an account with the group: what the group owes them.
- An **admin** is a member who can also hold the group's cash, open purchases
  and vote.
- The **buyer** of a purchase is the admin who opened it: they accept the pledges
  and pay the supplier.

There are two kinds of money to tell apart. The **group's cash** is what an admin
holds in their hands for the others. The **common fund** belongs to the whole
group, not to one member.

## A purchase, from start to end

```mermaid
stateDiagram-v2
    direction TB
    state "Collecting pledges" as collecting
    state "The admins are voting" as voting
    state "The vote said yes" as yes
    state "The vote said no" as no
    state "Paid to the supplier" as paid
    state "Cancelled, pledges returned" as cancelled
    [*] --> collecting : an admin opens it
    collecting --> voting : an admin asks for a vote
    voting --> yes : enough admins say yes
    voting --> no : the admins say no
    no --> voting : an admin asks again
    yes --> voting : an admin asks again, from the command line
    yes --> paid : the buyer pays
    collecting --> cancelled : the buyer cancels
    voting --> cancelled : the buyer cancels
    yes --> cancelled : the buyer cancels
    no --> cancelled : an admin closes it
    paid --> [*]
    cancelled --> [*]
```

Members can pledge until the purchase is paid or cancelled. The buyer has to
accept or refuse every pledge first: while one is waiting, neither paying nor
cancelling is possible. The exception is a purchase the admins have voted down: any
admin can then close it, and every pledge is returned, waiting ones too. A pledge
of somebody who has left goes to the common fund instead: see
[Leaving or being removed](#leaving-or-being-removed).

When the admins are asked again, the earlier answer stands until the new vote
ends. Then the new answer replaces it. If the new question is dropped before
that, because the admin who asked leaves or is removed, the earlier answer
stays. A payment already made stays made. If a payment stopped
half way and the admins then say no, the buyer can still finish it, and any admin
can still cancel the purchase.

## With the web page

The page speaks English or Italian, after the language of the browser; the choice
at the top changes it (in a group it is under **You**), and stays in that browser.

The page needs Safari 16.4 or later (on an iPhone, iOS 16.4), Chrome 91 or
later, or Firefox 89 or later; an older browser is told so.

Open the server's address in a browser. On the computer that runs
`reactivegas serve --port 8080 --data group.db` it is `http://localhost:8080`.
For somebody new the first page has two ways in: **Make my identity**, and **I have an invitation**,
where you can paste the link you were sent. Somebody who had an identity finds
**I already have an identity** below. The keyboard's key to go on presses the
button that belongs to the field you are writing in. Where a field has two ways to
go, such as cash given or taken back, the key does nothing: press the one you mean.
If news arrives while a finger or a key is still down on a button, nothing is
pressed: read what is there now and press again.

### Join by a link

Somebody in a group sent you a link. You need nothing but your phone's browser.

1. Open the link in the browser you will use for the group: your identity is kept
   there. If your messaging app opens links in a window of its own, copy the link
   and open it in your browser.
2. Write **Your name** and press the button under it: **Ask to join**, or, when the
   link says who invites you, for example **Ask Anna to let you in**. With no name
   written the page asks for it once; press again to go without one.
3. Your phone offers ways to send something: send it to whoever invited you. It is
   your request, as a link. Where the phone offers nothing, the link is copied, or
   shown for you to copy: paste it into a message and send it. If whoever invited you
   is not an admin, they can send it on to one.
4. Wait. Until the phone's own way of sending has taken the request, the page says
   **One step left**, with **Send the request**. A copy is not sent: after it the page
   goes on telling you to paste the link into a message and send it, also when you
   open the page again, until you are added. Once the phone has sent it you can close
   the page: opening it again, in the same browser, shows that you are waiting, and
   **Send it again** sends the request once more. When an admin has added you, the
   page shows the group. If you open your identity on another phone before that,
   **Send my request to an admin** sends the request from there.

The admin may ask you for the first characters of your identifier: the page shows
it while you wait. To pledge to a purchase you need money on your account: give
cash to an admin, who records it. Your identity is only in that browser until you
save it: see [your identity in more than one place](#your-identity-in-more-than-one-place).

### Start a group

First you make your identity and choose how to keep it; only then comes the group.

#### First, your identity

1. Press **Make my identity**. Your identity is one secret, kept in that browser:
   whoever has it acts as you (**Your identity** says more of it). In each group you
   are in it has a separate identifier: a long code that stands for you there,
   until you say what you are called.
2. Choose how you want to have it back on another phone, or if this browser forgets
   it. Nothing of a group is asked yet.
   - **With a name and a password**: write both and press **Leave a copy on the
     server**. If your phone or browser keeps passwords for you, it offers to keep
     these. **Show** lets you read what you are writing, and **Suggest a password**
     writes six words for you.
   - **With a file**: choose a password and press **Save to a file**.
   - **I will see to it later**: press **Go on**. If the browser loses it before you
     do, it is gone, and nobody can give it back. You find it in **You**, under
     **Your identity**.

The page remembers that you chose, and does not ask again. If you close it before
choosing, it comes back to this screen with the same identity.

#### Then, the group

While you are in no group, the page keeps open what you are there for. The rest is
one line each, which opens when you press it: **Start a group from its file**,
**Your identity**, which says when it is only in this browser, and, once a request
is under way, **Ask to join a group**. Before that, asking to join a group and
asking for a new one are both open.

Where anybody can start a group, the page offers **Start a new group**: go on to
[one question at a time](#one-question-at-a-time).

Where the server gives groups only on request, you find **Ask for a new group**:

1. You introduce yourselves by email, whoever runs the server answers, and then you
   come back and choose three rules of the group.
2. Fill in the form and press **Write the email**, or **Copy the text** and send it
   yourself. The email says which page to come back to, and ends with your
   identifier. What you wrote stays in that browser until you are answered. If you
   have already talked with whoever runs the server, your identifier is under the
   form: send them that.
3. The yes is for your identity: come back to that page with it, in the same
   browser, or open your file or your copy there first. Press **They said yes: look
   again**. The page says that the yes came, and what is left. If that browser
   already asked with another identity, it keeps both and uses the one with the yes.

#### One question at a time

Press **Begin**. Each screen asks one thing, says why, gives an example, and has
**Back**. Under a rule, **How it is counted** opens the exact definition. The
answers are kept in that browser until the group is created.

1. **What is the group called?** Everybody in it will see the name. The one you
   wrote in the request is there already. You can leave it empty and write it later.
2. **Who must agree before a purchase is paid?** **More than half**, **Two thirds**
   (at least two thirds) or **Everyone**, of the admins who are active or have
   already voted on it. An admin who goes quiet after voting stays counted.
3. **When is a quiet admin no longer waited for?** **7 days**, **14 days**, **30
   days**, or **Other** and a number of days.
4. **How long do they have to come back?** **1 day**, **3 days**, **7 days**, or
   **Other** and a number of days.

Nothing is chosen for you. If you are not sure: more than half, 14 days and 3 days.
The admins can change all of this later.

The last screen says in words what you chose. Under the button, **If all the admins
stop signing** says how long the members then have to approve an election (see
[When somebody disappears](#when-somebody-disappears)). Where your answers would
leave no time for one, the page says so without being asked. Press **Create the
group**.

The page says that the group exists. Now invite the others (see [Bring people in](#bring-people-in)). While you are the
only one, **Purchases** starts with **Invite the others**.

### The page of a group

The page of a group has five parts. The bar goes from one to another: it is at the
bottom of a phone or a tablet, and on the left of a computer's screen.

A part is a list, and each line of it opens one thing alone. The button at the top
left, with the name of the list, goes back to it. On a tablet or a computer the list
stays beside what you opened.

| Part | What is there |
| --- | --- |
| **Purchases** | the open purchases, **What members ask for**, **Ask for something**, **Open a purchase** for an admin, and **Purchases that are over**. At the top is your money: press it to go to **Money** |
| **Producers** | the votes on producers, the **Producers** with what each one offers, **Propose a producer** |
| **Money** | **Your account**, **Record cash** for an admin, **Common fund**, **What moved your account** |
| **Group** | **Members**, **Proposals**, **Notice board**, **Rules**, **This group**, and **Recorded and not counted** when there is something in it |
| **You** | **What you are called**, **You in this group** (whether you are an admin or a member, **Another group**, **Leave the group**), **Your identity**, **Your groups**, **The copy of the group**, and the language |

The back button of your phone, or of the browser, goes to the screen before: the
part you were in, the group you came from, or the question before when you start a
group.

What waits for you comes first in the list, under **Waiting for you**, and its line
says why: a pledge to answer, a vote that has started, your name. A purchase says it
again when you open it. The bar shows on each part how many things wait there:

- in **Purchases**, a purchase that waits for your vote, your answer to a pledge or
  your payment;
- in **Producers**, your vote on a producer;
- in **Money**, your vote on sharing the common fund;
- in **Group**, a proposal to approve, or **You are silent** with the button
  **I am here**: for an admin who has been silent, and for a member only while no
  admin counts;
- in **You**, your name, until you have said it.

The page updates itself: it looks every twenty seconds while you have it in view,
and when you come back to it. It waits while you are touching the page, so that
nothing moves under your finger. Where it cannot show the group yet, such as while
you wait to be added, **Read again** looks at once.

What the page answers when you press something is always in the same place, right
under the title: green when it was done, red when it was not, with why. It pushes the
page down, covers nothing, and stays until you close it, open something else or press
another button. **working…**, and the line that says the server gives no answer, are
in the title itself.

Say once what you are called: in **You**, under **What you are called**, write your
name and press **Tell the group**. If you gave a name when you asked to join, it is
already written there, and stays at the top of every part until you say it. Everybody
in the group then sees you by it. Until you do, the others see the first letters of
your identifier; the admin who added you from your link sees the name you asked
with. You can change it when you like, in **You**. An admin says what the group is
called in the same way, under **This group** in **Group**.

Everybody writes their own name and nobody checks it, so a name proves nothing about
who somebody is. Two people who go by the same name are shown with letters of their
identifiers in brackets, as in `Maria (FKgLcp)`, and so is somebody who calls
themselves "me", "you", "io" or "tu". An admin is told before adding a second one.
If you would rather see somebody by a name of your own, press their line under **Members**, write it and press **Save**: only you see
it, and it stays whatever they call themselves later. Who is not an admin can do the
same with the name of the group, under **This group**.

If the page closed before the group showed, open it again. A group that was made is
listed under **Your groups**: press **Open**. Where anybody may start a group,
pressing **Create the group** again opens that same group, whatever you choose this
time, and says the rules it has. Where a new group needs a permission, the page
says at once that the group was made, and its letter asks for a new one. After you
have seen the group, **Create the group** starts another.

### Whom you buy from, and what

A purchase is always from a producer on the group's list. The list belongs to the
members, not to the admins: in **Producers**, any member writes a name under **Propose
a producer** and says who they are, and all the members vote **Yes** or **No**. It
needs the yes of more than half of the members who are active or have already voted on
it; once half of them say no, the vote is over and the list stays as it was. Taking
one off the list goes the same way, from
its line, with **Propose to take it off the list**: purchases already open from it go
on. One that is not on the list has **Propose to put it on the list**. While the
members vote, the producer's line says it is being voted. Who casts the last vote is
told what was decided, and the producer keeps a sentence saying how the latest vote
on it ended, with the number of yes and no.

There are three ways to a purchase, and a group can use them all:

- **By amounts.** An admin opens it, each member writes how much money they put in,
  and what is bought with it is agreed elsewhere.
- **By an offer.** Somebody writes down once what the producer sells, and at what
  price. From then on each member writes how much they want of each thing; the page
  works out what it comes to, and one button orders and pledges it: nobody can order
  more than their account holds.
- **From a request.** Any member writes what they need under **Ask for something**,
  and can choose **By which offer** and how much of each thing. Others press **I want it too**. An admin who takes it on presses **Open the
  purchase** and becomes its buyer, choosing the offer there if the request names
  none. If the purchase is then cancelled, the request is there again for anybody.

An offer binds nobody, cannot be changed, and can be used for as many purchases as
you like. To add one, open the producer's line and **Add an offer**:

- **From the producer's price list, with an AI**: press **Copy the instructions for
  the AI**, paste them into the AI you use together with the price list, paste its
  answer in **The answer of the AI** and press **Read it**. The same instructions are a
  [skill](https://github.com/paolino/reactivegas/blob/master/skills/reactivegas-offer/SKILL.md)
  for the assistants that take them.
- **Write it by hand**: one thing at a time, then **Add this**. Say whether the price
  you wrote has the tax in it or is without it; "4%" and "14,50 €" are taken. The
  form stays open for the next thing. A price with the tax in it costs what you wrote
  however much is ordered, also when the price without tax is no whole number of
  cents: the offer writes it exactly. €9.99 a kilo with 4% in it is kept as €9.99
  for 1,040 g without tax, shown as €9.99 a kilo, and 1.5 kg cost €14.99. A price
  too large to be written that way is refused: write it without the tax.

The days the offer holds, the delivery and the least order can be written under
**Days, delivery and least order**, whichever way the things came in. An answer of
the AI that is cut short is said to be cut: copy all of it and paste it again.

Either way the page then shows what it understood, with the tax in the prices: check
it against the price list, because the offer is signed with your name. **Take away**
removes a thing, **Start again** drops them all. Then write **Name of the offer** and
press **Add the offer**: until then nothing is saved. An offer past its last day
says so: "Its days are over: ask the producer if these prices still hold."

In a purchase by an offer, an order and its pledge are one thing. **Order and pledge**
takes what the order comes to from your account; you cannot order more than your account
holds, and then the page says how much you have and shows no button. To change your mind,
write other quantities and press **Change the order and pledge**: the difference goes
back to your account or comes from it. The buyer then accepts your order with its money,
and accepts it again each time you change it. **Take my order away** gives you all of it
back, also when it was accepted already.

If your request said how much, the quantities are already in the fields and the
purchase waits for you under **Waiting for you**: when your account holds enough, one press
orders and pledges.

The purchase says what the offer asks of a whole order: least order, boxes,
delivery. Once some order is covered by an accepted pledge, it compares what would
go to the producer now: how much is short of the least order, then how much is
missing for free delivery, or that delivery is free. The charge is said only where
it would be paid. Nothing is added to what you pay: how to share the
delivery is for you to agree on. An offer
past its last day is said to be over where you choose it and in the purchase. Under
a quantity in kilos or litres sold in boxes the page says what part of a box it is.

**All the orders** adds up what is to be asked of the producer, says how many boxes it
makes and how much is missing to the next one, and copies it for your message to the
producer. Asked for are the orders the buyer accepted and those that cost
nothing; who is left out is named. Under each name is what they take, before and after paying, and **Copy who
takes what** copies it for the day the goods arrive. **Take no more orders** closes the list while you wait for the answer.

The buyer sees, beside **Accept** and **Refuse**, what each order is of. Refusing one
gives its money back. An order already accepted can be taken out too: press its line, then
**Take the order out**, which gives the money back too. Either way whoever had ordered is
told, and can order again. Nothing is paid while an order waits to be accepted, or when one
changes while you are about to pay: the page then asks you to read them again.

A purchase by an offer opened before version 2.0.0-alpha.7 goes on as it was opened:
there the order and the pledge are signed apart, and the page says when they differ and
what to press.

Under a producer, an offer or a request any member can **Say something about it**, and
on the **Notice board** in **Group** can **Write to everybody**. What is said stays
there with their name, and decides nothing.

### Bring people in

1. In the **Group** part, under **Members** (or, while you are alone, at the top of
   **Purchases**), press **Invite somebody**. If you have not said what you are called, write **Your name**
   above the button: the invitation says who sends it. It also says what the group is called, if it has a name. The phone offers its ways of sending the
   link; where it cannot, the link is copied, or shown for you to copy, and the
   page says which. One link serves everybody: you can send it to your group's chat,
   and each person sends back a request of their own.
2. Who opens the link writes their name and presses the button that asks you to
   let them in. That makes their identity, if they have none, and writes their
   request as a link, which they send back to you in the same way.
3. Open their link in the browser where you use the group. The page goes to the
   **Group** part and shows who asks: press **Add them**, or **Not now**. Opening
   the link adds nobody. If the page says that this browser is not in the group (some messaging
   apps open links in a window of their own), copy the link from the message and
   open it in your own browser.
4. Their page shows the group once they are added: within about twenty seconds if it
   is open, otherwise the next time they open it. If the invitation said your name, they read it
   on your line under **Members**, until you say what you are called or they write
   another name for you. The name they asked with is ready for them in **You**: with
   **Tell the group** everybody sees it.

Before adding somebody, ask them to read you the first characters of their
identifier, which their screen shows. A link says whatever its maker wrote: the
name in it proves nothing.

Only an admin adds. A member who opens a request is told so, and can send it on to
an admin. A link that a message cut short says that it is not whole, or opens only
the group when nothing else is left of it: ask for it again.

The group's address works as an invitation too, without names, and a request can
be passed by hand. Who asks opens **Send the request by hand** and presses **Copy
the request**; the admin opens **Add somebody by their request or identifier**,
under **Members**, pastes it, presses **Add**, looks at who it is and presses
**Add them**. Somebody who has only the group's identifier, for example from
somebody who uses the command line, writes it in the page under **Ask to join a
group** and presses **Ask to join**.

### Your own cash

Nobody records their own cash: an admin's is recorded by another admin. If you are
the only admin, make a member an admin first: in **Group**, open their line under
**Members**, press **Propose as admin**, then **Approve** under **Proposals**. Then
give them your cash.

The message after a press about money says how much and whose, so that it is not
taken for the answer to another press. A message that says something was done goes
away at the next press, or by itself after a while.

### Who reads the group

Only the members of a group can read it. Whoever is not one, or no longer is, is
given nothing by the server. What is written about money is locked, so whoever
runs the server cannot read it either: they see who the members and admins are,
the proposals about members and rules, and who signed when (see
[who reads what](design/program.md#who-reads-what)).

What is locked stays locked also against a large quantum computer, which would
break one of the two locks on the group's key and not the other. Signing is not
protected in that way (see [who reads what](design/program.md#who-reads-what)).

A new member reads first **You are in**: the group, and what to do next. They read
everything from the start. Until a member other than the two of you signs something,
**Money** has, folded, **So far only Anna has signed what you see**, and `group show`
says it to begin with: "What you see here comes from Anna alone, until somebody else
signs something." The whole history was handed to you by the one who let you in, and
nobody else has confirmed it yet. In a group of two it stays.

Who becomes an admin is told on top of the page what they can do now: **You are an
admin now**, until they press **Understood**.

### What you press

A row marked *admins* has buttons that only admins see.

| To | Part | Press |
| --- | --- | --- |
| make a member an admin (*admins*) | **Group** | their line under **Members**, then **Propose as admin**; then **Approve** under **Proposals**: the other admins, or you when you are the only one |
| record cash a member gave you (*admins*) | **Money** | choose the member under **Record cash**, write the amount, **They gave me cash** |
| give a member money back (*admins*) | **Money** | the same, then **I gave them cash back** |
| take over cash another admin holds (*admins*) | **Money** | choose that admin under **Record cash**, write the amount, **They handed me the group's cash** |
| propose a producer | **Producers** | its name under **Propose a producer**, then **Propose it** |
| vote on a producer | **Producers** | **Yes** or **No** |
| write down what a producer offers | **Producers** | the producer's line, then **Add an offer** |
| ask for something | **Purchases** | what you need under **Ask for something**, the producer, then **Ask the group** |
| start a purchase (*admins*) | **Purchases** | write its name under **Open a purchase**, choose the producer and, if there is one, the offer, then **Open**; or **Open the purchase** in a request |
| order, where there is an offer | **Purchases** | in the purchase, **Your order**, how much you want of each thing, then **Order and pledge** |
| take part in a purchase | **Purchases** | where there is no offer, in the purchase, **Your pledge**, an amount and **Pledge**; **Change my pledge (0 withdraws it)** while it waits |
| answer a pledge, as the buyer | **Purchases** | **Accept** or **Refuse** |
| take an accepted order out, as the buyer | **Purchases** | in the purchase, **All the orders**, the line of the order, then **Take the order out** |
| change an accepted pledge where there is no offer, as the buyer | **Purchases** | in the purchase, **Who pledged**, the line of the pledge, write a **New amount** and **Change this pledge** |
| put a purchase to the vote (*admins*) | **Purchases** | **Ask the admins to vote** |
| vote (*admins*) | **Purchases** | **Vote yes** or **Vote no** |
| ask the admins again after a no (*admins*) | **Purchases** | **Ask the admins to vote**, in the purchase |
| pay the supplier, as the buyer | **Purchases** | **Pay the supplier**, after a yes: the button says how much |
| give up a purchase | **Purchases** | in the purchase, **Stop this purchase**: the buyer then presses **Cancel the purchase**, once no pledge is waiting; after a no, any admin presses **Close it and return the pledges** |
| add to the common fund (*admins*) | **Money** | under **Common fund**, an amount and **Record a donation** |
| share part of the common fund among all members (*admins*) | **Money** | an amount in **Return to each member**, **Ask the admins to vote**, then **Vote yes**, then **Return it now** |
| propose removing a member or ending an admin role (*admins*) | **Group** | their line under **Members**, then **Propose to remove** or **Propose to end the admin role**; the others **Approve** under **Proposals** |
| see what moved your money | **Money** | **What moved your account**, latest first; for the common fund, press **What moved the common fund** under **Common fund** |
| see what was bought | **Purchases** | **Purchases that are over**: each one, and what each one paid |
| be waited for again after being silent (*admins*; members only while no admin counts) | **Group** | **I am here**, under **You are silent** |
| say what you are called | **You** | your name under **What you are called**, then **Tell the group** |
| say what the group is called (*admins*) | **Group** | its name under **This group**, then **Tell the group** |
| go to another of your groups | **You** | **Open** beside it, under **Your groups** |
| join or start one more group | **You** | **Another group**, under **You in this group** |
| leave the group | **You** | **Leave the group**, then **Yes, leave**: the page first says what happens to the money (see [Leaving or being removed](#leaving-or-being-removed)) |

Amounts are written like `12.50` or `12,50`, with the € sign before or after if you
like.

To take something back:

| To | Where | Press |
| --- | --- | --- |
| withdraw a producer you proposed | the vote, in **Producers** | **Withdraw the proposal** |
| change what you asked for in a request | the request, in **Purchases** | **Change what I want** |
| leave a request you joined | the request | **I do not want it any more** |
| take back a request you made | the request | **Take the request back** |
| withdraw a pledge still waiting, where there is no offer | the purchase | 0, then **Change my pledge (0 withdraws it)** |
| remove your order, and have its money back | the purchase | empty every quantity, then **Take my order away** |
| open orders again, as the buyer | **All the orders**, in the purchase | **Take orders again** |

The page says what changed without you, and `group show` says the first three of
these too:

- When pledges change after the admins started voting, the purchase shows the total
  they voted on beside the present one.
- When the buyer changes your pledge or refuses it, the purchase says who did, from
  what to what, until you do something in the group.
- When a vote passes because an admin had been silent too long to count, the
  purchase names them.
- A proposal you cannot approve says whose approval it waits for.

Others may act while you read. **Accept**, **Refuse**, a change to a pledge, a
vote, **Pay the supplier**, closing or cancelling a purchase and taking over cash
read the group again first. If what the button showed is not so any more, such as
the amount of a pledge or the total, nothing is signed: the page shows the group
as it is and says what changed, and who paid or closed it.

If you write more cash than an admin holds and press **They handed me the group's
cash**, the page says both figures and records it only after **Record it
anyway**.

Your secret is in that browser, for that address. Clearing the browser's data loses
it, and an admin of each group then has to add your new identifier. See [your identity
in more than one place](#your-identity-in-more-than-one-place) to avoid that, and to
use the page from other browsers.

A browser can also lose it by itself: Safari deletes what a page stored after seven
days of using Safari without opening it. Until you have saved a file or left a copy on
the server, the page says so under **Your identity**, in **You**.

## With the command line

The commands below follow three people, Anna, Bruno and Carla, from an empty
group to a paid purchase. You can run them all on one computer: `--home` gives
each person a folder for their keys. In real use each person runs their own
commands on their own computer, and leaves `--home` out.

You need the program, under the name `reactivegas` in each terminal you use: see
[Installation](installation.md#download).

Start a server in one terminal:

```console
$ reactivegas serve --port 8080 --data group.db
```

and run the rest in another, in an empty folder.

### Identities and the group

Anna sets up, creates the group and chooses its three rules: how many of the
admins have to say yes to a purchase, after how long without doing anything an
admin is silent, and how long a decision waits when it passes only because
somebody is silent. Times are in minutes, hours or days (`30m`, `12h`, `14d`),
and both must be more than five minutes.

```console
$ reactivegas --home anna join --server http://localhost:8080
$ group=$(reactivegas --home anna group create --majority more-than-1/2 --silence 14d --wait 3d | tail -n 1)
```

The last line that `group create` prints is the group's identifier. Who wants to
join asks with it, and gets a request to send to an admin: it is the last line the
command prints.

If `group create` is stopped before it prints the identifier, run it again: when
the group was made, it says so and shows the rules in force now, which the admins
may have changed since. The next `group create` then starts another group.

```console
$ bruno_asks=$(reactivegas --home bruno join --server http://localhost:8080 --group $group | tail -n 1)
$ carla_asks=$(reactivegas --home carla join --server http://localhost:8080 --group $group | tail -n 1)
```

Each person has an identifier in this group, and `whoami` prints it. Here they are
kept in variables of the shell:

```console
$ anna=$(reactivegas --home anna whoami)
$ bruno=$(reactivegas --home bruno whoami)
$ carla=$(reactivegas --home carla whoami)
```

Anna adds them: the command shows who asks, and she answers `yes` (it asks the same
when given an identifier; `--yes` answers beforehand). Then she gives
them names that only she sees:

```console
$ reactivegas --home anna group add $bruno_asks
$ reactivegas --home anna group add $carla_asks
$ reactivegas --home anna name $bruno bruno
$ reactivegas --home anna name $carla carla
```

Anna makes Bruno an admin. While she is the only admin, it is done at once:

```console
$ reactivegas --home anna group make-admin bruno
```

### What people are called

A member says once what they are called, for the whole group, and an admin says
what the group is called:

```console
$ reactivegas --home bruno name me Bruno
$ reactivegas --home anna name group "The choir"
```

Every list shows a member by the name you gave them with `name`; else by the one
they said; else by the first letters of their identifier. Two members who say the
same name, and one who says "me" or "you", are shown with those letters after
it, as in `Maria (FKgLcp)`. Where a command asks for a member, the name they said does too, when only one
member said it: if two did, the command lists both and you write one of the two
names it shows.

### Money in

An admin records the cash a member hands over. It goes on the member's account,
and the admin holds the cash:

```console
$ reactivegas --home anna money deposit bruno 50
$ reactivegas --home anna money deposit carla 100.50
```

Nobody records their own cash. Anna's is recorded by Bruno, who names the others
for himself first:

```console
$ reactivegas --home bruno name $anna anna
$ reactivegas --home bruno name $carla carla
$ reactivegas --home bruno money deposit anna 30
```

### Whom you buy from

A purchase is from one producer, and that producer has to be on the group's
list. All the members decide the list, admins or not, each with one vote: more
than half of the members who are active or have already voted; the vote ends
without change once half of them say no. Anna proposes the mill, which counts
as her yes, and Bruno's makes two of three:

```console
$ reactivegas --home anna producer propose mill "Flour from the mill by the river"
$ reactivegas --home bruno producer vote mill yes
$ reactivegas --home carla producer list
```

`producer change mill` asks to take it off the list, or to put it on again, and
the members vote in the same way. A purchase already open goes on, and
`group show` says that its producer is not on the list any more.

Any member can say what they think, of a producer, of an offer, of a request or
of anything else. What is said is signed and stays:

```console
$ reactivegas --home carla say "The flour was good" --producer mill
```

### A purchase

Anna opens it and is its buyer. Members pledge from their accounts, and Anna
accepts each pledge:

```console
$ reactivegas --home anna purchase open oil --from mill
$ reactivegas --home bruno purchase pledge oil 20
$ reactivegas --home carla purchase pledge oil 30
$ reactivegas --home anna purchase accept oil bruno
$ reactivegas --home anna purchase accept oil carla
```

Then the admins vote. With two admins, more than half is both:

```console
$ reactivegas --home anna purchase ask oil
$ reactivegas --home anna purchase vote oil yes
$ reactivegas --home bruno purchase vote oil yes
$ reactivegas --home anna purchase pay oil
```

The purchase is paid from the buyer's cash. Anna then takes over the cash Bruno
holds:

```console
$ reactivegas --home anna money collect bruno 30
```

### A purchase that is given up

The buyer can cancel, and every pledge goes back to its account. After a no
vote, any admin can. The pledge of somebody who is no longer a member goes to
the common fund.

```console
$ reactivegas --home anna purchase open wine --from mill
$ reactivegas --home carla purchase pledge wine 10
$ reactivegas --home anna purchase accept wine carla
$ reactivegas --home anna purchase cancel wine
```

### See where things stand

```console
$ reactivegas --home anna group show
```

It lists the members with their accounts and the cash each admin holds, the
common fund, the open purchases and proposals, the open votes about producers,
what is asked for, the offers, what was said to the group, and the group's
rules. After the
commands above, Bruno has 30.00 € on his account, Carla 70.50 €, Anna 30.00 €, and
Anna holds 130.50 € in cash, which is the sum of the three. Anna's own line says
`me`, because she is the one looking.

### What moved the money

```console
$ reactivegas --home bruno money history
$ reactivegas --home bruno purchase history
```

The first lists what moved Bruno's account, latest first: the day, the amount,
the account after it and what happened. Add a member's name for theirs, or
`--fund` for the common fund. The second lists the purchases that were paid or
cancelled, with what each one paid or got back. All of it is worked out from
the signed history every member already reads.

### The common fund

Money given to the group as a whole goes to the common fund. The admins can vote
to return the same amount of it to every member.

```console
$ reactivegas --home anna money donate 6
$ reactivegas --home anna share ask 2
$ reactivegas --home anna share vote 2 yes
$ reactivegas --home bruno share vote 2 yes
$ reactivegas --home anna share pay 2
```

Before the admins are asked, the page and `share ask` say when the share comes to
more than the common fund holds. They can still be asked, for a donation that is
on its way, but nothing is returned until the fund holds it.

To give a member money from their account back in cash:

```console
$ reactivegas --home anna money withdraw carla 10
```

### Proposals

Now that there are two admins, removing a member, making or unmaking an admin and
changing the rules are proposals that the other one approves. Adding a member and
leaving still need nobody else. Here Anna proposes Carla as an admin:

```console
$ reactivegas --home anna group make-admin carla
```

It prints the open proposals, each with a code of ten characters. Bruno approves with those,
written in place of `LETTERS`:

```console
$ reactivegas --home bruno group approve LETTERS
```

The rest of this page writes the commands as each person runs them on their own
computer, without `--home`. If you followed the three on one computer, add
`--home` to each, with the folder of whoever acts.

### Asking for a purchase

A member who needs something asks for it, and others say what they would take.
No money moves and nobody is bound:

```console
$ reactivegas request make bread --from mill "Flour for the winter"
$ reactivegas request join bread "Two kilos for me"
$ reactivegas request list
```

An admin who picks it up opens a purchase that answers it:

```console
$ reactivegas purchase open flour --from mill --for bread
```

Once it is paid the request is gone; if the purchase is cancelled, the request
is free again. Who made it can `request take-back` it, and who joined can
`request leave`, as long as no purchase answers it.

### Ordering from an offer

An offer is a producer's list of goods and prices. It is written in a file, for
example `spring.json`:

```json
{
  "note": "Spring prices",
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

Prices are in cents without tax, for the quantity in `per`; `tax` is in
hundredths of a percent, so 400 is 4%. A `measure` is `piece`, `gram` or
`millilitre`, and `box` is how much the producer packs together. The `terms`
can give `minBoxes`, `minAmount`, `transport` and `freeFrom`, sums in cents.

The file can be what an AI answered: what stands before the first `{` and after
the last `}` is left out, so words around it and lines of backticks do no harm.
An offer whose last day has gone by is taken, and said to be over.

Any member can check a file, which signs nothing, and give the group the offer.
It never changes afterwards: new prices are a new offer, with a new name.

```console
$ reactivegas offer check spring.json
$ reactivegas offer add spring --from mill spring.json
$ reactivegas offer show spring
```

An admin opens a purchase by it, and each member says how much of each good they
want, by its code:

```console
$ reactivegas purchase open spring-order --from mill --by spring
$ reactivegas purchase order spring-order flour=2kg eggs=6
$ reactivegas purchase orders spring-order
```

The program works out the sum and pledges it with the order: it is refused when your
account does not hold it. Ordering again replaces your order, with the difference, and
`--none` takes it away and gives its money back. Whoever opened the purchase accepts or
refuses each order with `purchase accept` and `purchase refuse`, accepts it again when it
changed, and takes an accepted one out with `purchase change spring-order 0 --member NAME`.
`purchase orders` lists what each member wants, then what to ask the producer for, which is
what was accepted and what costs nothing, and names who is left out. The buyer takes no
more changes with
`purchase stop-orders spring-order`, and takes them again with
`purchase take-orders spring-order`.

A purchase by an offer opened with a program before 2.0.0-alpha.7 goes on as it was
opened: there an order moves no money, the pledge does, and when an accepted pledge is not
what the order comes to, `purchase orders` and `group show` say so and what settles it.

## One person, many groups

In each group you have another identifier: two groups cannot tell, from what they
read, that you are the same person. The server keeps the list of your groups, sealed
with your secret, so that on another computer or browser they are all there.

To be recognised in a new group by the people of one you are in, say so when you ask
to join. In the page, if you came by a link, open **Be recognised by the people of
another group** and choose the group; if you write the group's identifier, choose
it under **A group of yours whose members should recognise you**. With the
commands, add `--introduce GROUP`. An admin of the new group who is also
in that one reads *This is Bruno, as you know them*. To them, your two identifiers
are then one person.

`reactivegas group list` shows your groups, `reactivegas group use` chooses the one
you work in, and `reactivegas group name` gives it a name only you see. Asking to
join another group does not change the one you work in.

## Moving a group to another server

A group does not depend on the server it is on. Any member can take the whole of it,
and the admins can move it.

### Take a copy of the whole group

In the page open **Group** and press **Download the whole group**, under **This
group**. With the commands:

```console
$ reactivegas group download choir.group
```

The file has every signed action of the group. The money in it is
locked, for the members alone to read. Whoever has it can see who the members are and
start the group again on a server; nobody can sign with it, and it has none of the
names you gave to others. It is what to keep in case the server is lost, together with
[your identity in a file](#your-identity-in-more-than-one-place).

Your browser keeps such a copy by itself, and renews it every time you read the
group. It keeps the page as well. If the server does not answer, open the same
address in that browser: under **The server does not answer** you see the group as
you last read it, and **Save the group to a file** gives you the same file as the
download. The same button is there when the server answers but has no trace of the
group. Nothing can be signed until a server answers. In **You**, under **The copy
of the group**, press **Remove it from this browser** if the computer is not yours: no
copy is kept there until you ask for one again.

A browser may throw away what a page keeps, for example when the disk is full or, in
Safari, when you have not opened the page for a week. So an admin does well to
download the group to a file now and then.

### Move it

The admins decide, as for every proposal. In the page an admin opens **Move the group
to another server**, a line under **This group** in **Group**, writes the new
address, presses **Move the group**, reads what will happen and presses **Propose
the move**; the admins approve it under **Proposals**.
An admin who is the only active one approves their own proposal. With the commands,
where the only active admin's proposal passes at once:

```console
$ reactivegas group move https://gas.example.org
```

The vote names the new server by its address and by the key it signs with, which the
page and the command ask it for. If it does not answer from where you are, whoever
runs it reads the key at `https://gas.example.org/server`: write it where the page
asks, or give it with `--key KEY`.

Before the admins vote to go back to a server the group once left, compare what
that server holds of each member with your copy: somebody who changed their key
there, and has signed elsewhere since, keeps the group out, by mistake or on
purpose.

From the moment it passes, the old server records nothing more for the group, and
tells its members where it went.

### Start it on the new server

Somebody gives the new server the group. In the page, open the new address, open
**The file of the group** under **Start a group from its file**, choose the file
and press **Start the group here**.
Give a file downloaded after the vote: the old server still gives it. A file from
before the vote leaves the group waiting until the admins sign, as in [If the
server stops helping you](#if-the-server-stops-helping-you).
With the commands, the first member who follows the group does it:

```console
$ reactivegas group follow
```

If the old server has gone since the vote, give the file you downloaded after it:
`reactivegas group follow --copy choir.group`.

A server that takes in new groups on request takes in a moved one in the same way.
Ask first: send whoever runs it the identifier of the group, and wait for their yes.
The page shows the address to write to when you press **Start the group here**.

### Go on there

Each member goes on with the identity they had, and everything is as it was:
balances, open purchases, votes and admins. With the commands `group follow` does it.

In the page, a browser keeps your identity for one address only. On the old page,
first save it to a file, in **You** under **Your identity**. Then follow the old
page's link to
the new address, and open the file there with **Bring here the identity I have elsewhere**: on the first page it is under **I already have an identity**. A copy of your identity left on the old server stays there: leave a new one
on the new server.

Until the group has been started there, the new address says that the group is not on
that server. A group of yours that did not move stays where it was: under **Your
groups** the new server lists it with the address it is on and a link to it.

### If the old server is gone

The admins can take it elsewhere by their own signatures, as in [If the server
stops helping you](#if-the-server-stops-helping-you). If they cannot, whoever runs
a server can start the group from a copy without them, on the computer where the
server keeps its file:

```console
$ reactivegas recover choir.group --data group.db --server https://gas.example.org
```

Members then go on with `reactivegas group follow --server https://gas.example.org`,
or open that address and their identity file. What was signed after the copy was
downloaded is not in it.

That server signs with a key the group has not accepted, and the page and the
command say so until the admins accept it. Ask whoever runs the server whether the
key shown is theirs. Then an admin presses **Propose to accept this key** in
**Group**, or gives `reactivegas group accept-server`, and the admins approve it as
any proposal.

## If the server stops helping you

Dora buys with her neighbours. Their group is on a server that a friend of theirs
runs. One Monday the server does not answer, and the friend does not either. The
admins, Anna, Bruno and Carla, can take the group to another server without
either of them.

```mermaid
stateDiagram-v2
    [*] --> Served: on the friend's server
    Served --> Silent: the server stops answering
    Silent --> Waiting: a member gives the file to a new server
    Waiting --> Waiting: half of the admins or fewer have signed
    Waiting --> Open: more than half of all the admins have signed
    Open --> [*]: everybody goes on there
```

**What Dora sees.** Her browser still shows the group as she last read it, under
**The server does not answer**. Nothing can be signed. An admin reads there what
to do next; Dora, who is no admin, reads whom to talk to.

**Anna takes the group to a new server.** On the old page she presses **Save the
group to a file**, or has the file from before. Any member can do this step. An
admin also saves their identity to a file, in **You** under **Your identity**:
the browser keeps it for the old address only, and they sign with it at the new
one. A server that takes groups on request has to say yes first: send whoever runs
it the identifier of the group.

At the new address Anna opens **The file of the group** under **Start a group from
its file**, chooses the file and presses **Start the group here**. The group does
not open yet: it waits.

**The admins sign.** Each admin opens the new address and their identity file.
There they read where the group comes from, when the copy was last signed, who the
admins are, who has signed and how many must still. An admin who knows that this is
where the group goes presses **Sign: the group goes on here**. More than half of
all the admins must sign, silent ones included: with two admins both, with three
two. So Carla, who is away, holds nobody up. Then the group opens, with balances,
purchases, votes and admins as in the copy.

With the commands, the member who has the file starts it, and each admin, in their
own folder, signs:

```console
$ reactivegas group start choir.group --server https://new.example.org
$ reactivegas group come --server https://new.example.org
```

Give the longest copy there is, before anybody signs. Until then a longer one can
still be given; after the first signature no other copy is taken. What was signed
on the old server after the copy is not in it: sign it again.

**Dora follows.** She opens the new address with the identity file she saved on
the old page. The file carries what her browser had seen there, and the page
compares. The group came by the admins' signatures and not by a vote, so before
going on she reads, once: from which server it came and when, who the admins are
there, and who of the admins she knew is not. She presses **I know, go on** or
**Not this one**. If something she had seen is not there, she reads that too.
Nothing of hers is replaced unless she goes on. A file saved by an earlier release
says only which server the group was on: there is nothing to compare, and she
reads the rest all the same.

The question is about the arrival. It is asked even if a vote has since moved the
group on, and not of somebody who was first let in after it. On the server the group has
left by a vote nothing is asked: there is nothing to go on with there.

A yes given while the group still waits is only about what is missing, from the
copy brought there. Once the group is open, she is asked about the arrival. If it
opened there by a vote instead, from another copy than the one she was shown, she
is asked again about what is missing. An admin who has signed there for the group
to come is not.

```console
$ reactivegas group follow --server https://new.example.org
```

The command asks the same before it goes on (`--yes` answers for you). It refuses
when actions you have seen are not there, unless you give `--anyway`, and it keeps
a whole copy of the group as `group download` writes it.

**What nothing can prevent.** Anybody who was an admin in some copy of the group
can take that copy to a server and sign there. The page you read at a new address
comes from whoever runs that server, so it can be made to say nothing. Give your
identity file only to an address you have from somebody you know, and when in
doubt ask an admin you know, outside the page. The commands are your own program.

**If the old server comes back**, it knows nothing of signatures given elsewhere,
and still takes actions. What is signed there is not in the group on the new
server: go on at the new one.

## What the server can do

The server puts what members sign in order. It decides nothing: it cannot sign for a
member, cannot change what was signed, and cannot read amounts or purchases. What it
can do is refuse an action, be late with it, or show an older group than the one it
has.

So the server signs what it says. With every answer it signs how many actions the
group has and which is the last, with the key the group accepted when it was founded
or moved. Your browser and the command line check that signature and keep the last
one.

- If the server later shows a group without an action it had signed, you have the
  proof: see [When actions are missing](#when-actions-are-missing).
- If it does not sign, or signs with another key, the page says so under **The server
  of this group**, and the commands say so too. You can go on, but you could not
  prove what it loses.
- If it refuses what you sign, it cannot be made to take it. The group has its way
  out: every member's browser [has a copy of the whole group](#take-a-copy-of-the-whole-group),
  and the admins can [move it](#move-it) or [go on
  elsewhere](#if-the-server-stops-helping-you).

Whoever runs the server can stop your group there, but cannot keep it. Where the
admins are one or two and one of them runs the server, the others cannot reach
more than half without them: whoever runs another server starts the group from the
copy, as in [If the old server is gone](#if-the-old-server-is-gone).

## When actions are missing

A server restored from a backup, or given an older file, no longer has what was
signed since. Your browser, and the command line in its folder, remember the
actions they have read of each group. When the server no longer has one of them,
they say so before anything is signed: from which day, and how many. Whoever runs
the server, or another member, may have them.

Only the server where you saw them is said to have lost them. Another one, for
example after you open a file saved at a new address, is said not to have
everything you had seen: the page asks before going on, and the command line goes on
there with `reactivegas group follow --server ADDRESS --anyway`.

Nothing is signed until you go on with what the server has now:

- in the page, **Go on without them**;
- with the command line, `reactivegas group go-on`.

What is missing is not part of the group: if it is still wanted, sign it again.

If the server had signed that the group had those actions, that signature is the
proof that it lost them or hides them. In the page press **Save the proof**; the
command line writes it by itself to a file in its folder and says where. Give it to
the other members: it has what the server signed then and what it shows now. It is
the same when the server signs that it recorded what you have just signed, and then
shows the group without it.

A server with another key signed nothing of what is missing: somebody may have
started the group there from an older copy, because the first server was lost. The
page and the command say so, and **Save what the other signed** keeps the word of the
first server, which proves that the actions were there.

Your browser may still [have the group with those actions](#take-a-copy-of-the-whole-group).
The page then says so: press **Save the group to a file** before you go on, and
give the file to whoever runs the server. After **Go on without them** the copy in
the browser follows the server.

- Reading a group for the first time, or from a new browser or computer, you
  cannot know that something is missing, and nothing is said.
- If you were added after the backup was made, you are no longer let in. The page
  and the command say so, and that you had read the group before.
- A group that its admins moved is not missing anything: open it at its new
  address.
- `reactivegas group follow` onto a server that holds less than you had seen says
  so, how many actions and from which day, and goes on there only with
  `--anyway`.

## When the answer is no

An action the rules do not allow is refused with its reason and what can be done,
and is not recorded. The page says it in its language, the program in English.
For example, a pledge larger than the account:

```text
Refused: The account does not hold enough. Use a smaller amount, or first have an admin other than yourself record more cash on it. A group's only admin first makes a second one, with reactivegas group make-admin NAME (balanceTooLow)
```

Money given back, or an accepted pledge raised, past what is on another member's
account says instead:

```text
Refused: That member's account does not hold enough. Use a smaller amount, or first record more of their cash on it, with reactivegas money deposit NAME AMOUNT (memberBalanceTooLow)
```

### Recorded and not counted

Now and then the page, in **Group**, and `group show` have a section called
**Recorded and not counted**. Each line says who signed an action, how long ago,
and what is wrong
with it: it does not open with the key of the group, whoever signed it saw other
accounts, or it breaks the rules of the money. For example:

```text
Recorded and not counted
  bruno, less than a minute ago: it breaks the rules of the money
```

Such an action changes nothing, for anybody, and the accounts you see are right
without it. A program that works as it should never signs one. Ask the person
named: they reload the page, or get the latest version of the program, and do the
action again if it was meant.

## How decisions are made

- One admin alone can **add** a member. A member can **leave** alone, but the last
  admin cannot leave while there are other members.
- **Removing** a member, **making** or **unmaking** an admin and **changing the
  rules** need the approval of at least half of the admins: two of three or of
  four, three of five. The others approve: the person who proposed can approve
  only when no other admin is active. A sole admin approves alone.
- With three or more admins, **the admin who would be removed or unmade has no say**
  on it: their approval does not count, and at least half of the other admins must
  approve. Of three admins that is one of the two others, of four or five it is
  two. As always, not the one who proposed it. With two admins, the other one
  must agree while they are active. Whoever has no say is offered no **Approve**
  and is never among those waited for: the page and `group show` tell them that
  the others decide.
- An open proposal is judged against the admins the group has at that moment.
- **Paying for a purchase** and **sharing out the common fund** need the part of
  the admins chosen with `--majority`.

## What is said while waiting

The page and `group show` say what a decision still lacks, and what became of one
that did not take effect.

- A vote on a purchase says how many more yes it needs, who can still vote, which
  silent admins are counted because they voted, and which are not counted. When
  those who have not voted are not enough, it says either that a silent admin can
  still come back and say yes, or, if it cannot pass unless a no is changed, who
  said no, that the buyer can cancel, and that a silent admin who said no can be
  removed: their no goes with them.
- A proposal that will take effect with time says when. It waits for nobody.
- A proposal about somebody who is not in the group any more says that approving
  it changes nothing.
- A proposal that stops, for example because whoever made it is no admin any
  more, or that changes nothing, is said to have done so until you next sign
  something.
- A change of the rules is said in the same way, and so is who the members chose
  as an admin.

## Changing the rules

An admin changes the rules on the page, in **Group** under **Rules**, on the line
**Change the rules**. The three questions asked when the group was started are there, showing the rules in force: press
another answer, then **Propose the change**, which appears only when something
differs. The admins approve it under **Proposals**, and until then the rules stay
as they are. Proposing is not approving: an only admin presses **Approve** too. If
the rules changed while the admin was choosing, the page says so, signs nothing, and
the questions start again from the rules in force. A period set from the command line that is no
whole number of days is shown as it is, and is kept unless a number of days is
typed. A group that has moved to another server changes its rules there.

From the command line, `group change-rules` proposes the same: `--majority` takes
`more-than-1/2` (more than half), `at-least-2/3` (at least two thirds) or
`at-least-1/1` (all of them), of the admins who are active or have already voted on
the purchase, and `--silence` and `--wait` take a time, such as
`14d`. The command line needs your identity first: see
[Your identity in more than one place](#your-identity-in-more-than-one-place).

## Leaving or being removed

Somebody who left or was removed reads nothing that is written afterwards. What
was written before, they could read, and may have kept.

Settle the money first. The page, before it asks you to confirm, and `group leave`
say how much goes to the common fund, which purchases are cancelled, and which
pledges stay in other people's purchases. Where pledges would stay behind,
`group leave` asks you to type yes first, unless you give `--yes`. If the figures change meanwhile, the
page shows them again and asks you to confirm again. Before anybody approves a
removal, the proposal says the same of whoever would be removed. Before anybody
approves the end of an admin's role, it says which cash is taken out of the
common fund and which purchases are cancelled.

From the command line, `group remove`, `group unmake-admin` and the `group
approve` that decides a removal or the end of a role say the same before they
sign. When something would be lost or stay behind, they ask you to type yes,
unless you give `--yes`.

- Whatever is left on a member's account when they leave or are removed goes to
  the common fund. Give it back with `money withdraw` before that.
- A pledge in somebody else's purchase stays in that purchase. If it comes back
  while its maker is not a member, because the purchase is cancelled or the pledge
  refused or lowered, it goes to the common fund, and the money history says whose
  it was. Somebody who has become a member again by then gets it on their account.
  So the accounts, the common fund and the open purchases always add up to the
  cash the admins hold.
- When somebody stops being an admin, the purchases they opened are cancelled,
  with every pledge returned, and the cash they still hold is taken out of the
  common fund. Another admin should take it over with `money collect` before
  that. If they paid from their own pocket instead, what the group owes them
  stays in the common fund: they should first take cash from another admin.
- Cash that a former admin hands back after that is recorded as a donation: an
  admin who receives it writes it under **Common fund**, **Record a donation**, or
  uses `money donate`.
- While the common fund is below zero, no new pledge can be made or accepted, no
  purchase can be paid, and no money can be given back to a member. A pledge
  already made can still be changed, upwards too. Cash can still be recorded,
  purchases cancelled, and donations made, which is how it comes back above zero.

## When somebody disappears

An admin who does nothing in the group for the time given with `--silence` is
silent. They stay an admin and keep the cash they hold, and are waited for again
as soon as they do anything in the group, if only this:

```console
$ reactivegas group present
```

In a vote on a purchase or on sharing the common fund, a silent admin who has not
voted is not counted: the number of answers needed is reckoned without them. A
vote they had already cast keeps counting, yes or no, and they stay in that
number. So silence never turns noes into a yes. While every admin is silent, the
vote stays open. A vote held by the no of somebody who does not come back can be
changed only by them: the buyer can cancel the purchase, or the admins can remove
that admin, or end their role, which takes the no away.

A decision about members, admins or rules that passes *only* because somebody is
silent waits for the time given with `--wait` and five minutes more, so that they
can come back and be counted. The wait starts with the first signature after the
silence, not with the silence itself: while nobody signs, no wait starts.
`group show` says until when; coming back later than that changes
nothing. Votes on purchases do not wait.

If every admin is silent, the members choose a new one, and the page tells each
member so, under **Your account** in **Money**. Any member proposes one
who is active, themselves included, and the others approve. In the page, open that
person's line under **Members** in **Group**, press **Propose as the new admin**,
and the others press **Approve** under **Proposals**. A member who has been silent
can only be proposed by themselves: for the others to propose them, they first
press **I am here**, under **You are silent**. With commands (`me` is
yourself):

```console
$ reactivegas group choose-admin carla
$ reactivegas group approve LETTERS
```

It needs the approval of at least half of the active members, and then waits in
the same way. The person who proposed approves only when no other member is
active. Anything an admin does in the group in the meantime cancels it.
`new-key` is not such an action, because it changes the identity and not the
group.

Choose a silence time well longer than the waiting time, because whoever is
proposed must still be counting when the wait ends. With 30 days of silence and 3
of waiting, the members have 26 days and 23 hours to approve an election. The page
says that time for the periods you choose. `group create` says it once the group
is made, and `group change-rules` once the new rules are in force, as they are at
once for an only admin. All of them warn when nothing is left of it.

## Your keys

Your secret is in one file, `identity.json`, readable by you alone. It is in
`~/.local/share/reactivegas`, or in the folder given with `--home`. Copy it to a
safe place: nobody can give it back to you. If a device is lost or stolen, use
the copy to replace your keys:

```console
$ reactivegas new-key
```

This replaces your key in every group. If it cannot in one of them, say because its
server does not answer, it says which: run it again when it can. The lost device
signs nothing from then on where the key was replaced. Copy the file again: the
earlier copy no longer works either. In the web page the same is in **You**, under
**Your identity**: open **If you lost a device** and press **Replace my key**. If
you have left a copy on the server, first write its name and its password there,
above the button: the copy gets the new key, and without them nothing is replaced.
If you are waiting for a group, the page replaces the key of the identity you asked
with too. A yes stays good, and the group starts with the new key.

Do it at once. Whoever has a copy of your identity (the folder, the browser's data,
or the file or the copy on the server with its password) can act as you, read what
you read, and replace the key before you do. So replace it from any device you still
have, as soon as you know.

If somebody did it before you, you are told that the key was replaced elsewhere, and
nothing you have signs any more. Ask an admin to remove the old member and to add you
again with a new identity: with commands in a new folder (`--home`), in the page in
another browser or another profile of this one. What is on an account goes to the
common fund when its member is removed, so the admin first records it as given back,
and then as received on the new account.

An admin's identity is harder to remove. With three admins or more, the others can.
With two, the other one can do it only after the stolen identity has been silent for
the time the group has set. A group's only admin cannot be removed while it keeps
acting.

### Your identity in more than one place

The same identity can be used from several computers and browsers. How is your
choice, and you can change it at any time. In the page everything is in **You**,
under **Your identity**, one line for each thing you can do; the commands do the
same, and open what the page wrote.

| Where | How, in the page | How, with commands | What it risks |
|---|---|---|---|
| only here | nothing to do | nothing to do | lost with this browser or computer |
| in a file | **With a file**, then **Save to a file** | `identity save FILE` | whoever has the file can try passwords on it |
| on the server | **With a name and a password**, then **Leave a copy on the server** | `identity upload NAME` | whoever gets the server's data can try passwords on it |

The file and the copy are locked with a password before they leave your computer. The
server cannot open the copy. But passwords can be tried on both for as long as
somebody likes, without you knowing. A short password is found. Several random words
are not, and the page can suggest six. Nobody can recover a password you forget.

Elsewhere, open it with **Bring here the identity I have elsewhere**, on the first
page under **I already have an identity**, or with the commands. If the identity you
had is not there, it may be in another browser: messaging and mail apps often open
pages in a browser of their own.

```console
$ reactivegas identity load anna.identity --server https://gas.example.org
$ reactivegas identity download anna --server https://gas.example.org
```

You go on as the same member of all your groups, with the names you gave to the
others: the groups you joined after you saved the file are on the server's list.

A file saved while you were still waiting to be added does not hold your request:
`join --server URL --group GROUP` writes it again, for the same identifier. When the
server has given your place to somebody else and you had said who you are in another
group, it cannot be written again, and no second identifier is made: send the request
from the computer or browser where you asked, or ask anew from a new folder
(`--home FOLDER`), in the page from another browser or profile.

The server keeps nothing of a waiting place it has given away. So the page, opened at
the group's address with such a file, says that the server has no trace of your
identity. Either your place went to somebody else: press **Send my request to an admin**.
Or the group is not on that server, because the admins have just moved it there: start
it from its file.

A computer or browser can end up holding two identifiers of yours for one group, as
when one request never left it and you asked again elsewhere. The one that is a member
is used. With none, the one the server knows is used, and the one that never reached it
is not sent, also after both have travelled in a file or a copy.

A key that was replaced elsewhere is said first: with no member among the identities
and one of them on an old key, you are told that, and no request is offered for
another. Replacing the key again says for which group it could not. With several
identities for the group it also says which one keeps the old key, and which other
one got the new one. If it was not you who replaced the old one, tell an admin.

If more than one is a member, the page and the commands say so. An admin can take one out with
`group remove`. What is on an account goes to the common fund when its member is
removed, so the admin first records it as given back, and then as received on the one
that stays. Money in a pledge is not on the account. Before that, wait until its
purchases are paid or cancelled, or have the buyer take the pledges back: **Refuse** a
waiting one, or change an accepted one to 0.

When you replace your keys, the copy on the server gets the new secret too: that is
why its name and password are asked for. If another device changes the copy in the
same moment and the new secret is not in it, you are told, and leave it again from the
device where you replaced the keys. A file never gets the new secret, and no longer
works: save it again. Your other browsers must open the copy, or the new file, once
more.

To stop using the copy, press **Delete the copy on the server** (`identity
delete-copy`): nobody can open it any more. The browsers and computers where you had
already opened it, or a file, keep signing as you. To go back to one device only,
delete the copy and your files, then replace your keys on the device you keep: the
others sign nothing any more.

The program does not believe the server: it rebuilds the group from everybody's
signed actions each time, and refuses to show one that does not hold together.

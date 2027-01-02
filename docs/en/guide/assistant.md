# The assistant

You do not have to know where things are in the page. Ask an assistant: how the group stands, what
you can do, what it would cost, why something is not possible. When you have understood enough to
decide, it writes your decision in the right form, and the page takes you there.

It is in **Assistant**, in the menu of the group.

## What happens when you have decided {#filled}

1. The page opens the form, already filled: your order with its quantities, the cash with the name
   and the amount, the new purchase with its days.
2. Read it, and change what you want.
3. Press the button of the form, the same one you would press by yourself. It has a ring around it.

If there is more than one thing, the next form opens by itself once you have signed. Above the page
you read what each one does, and how many are left. **Leave it out** goes on without signing.

Nothing happens in the group until you sign, and it can prepare only what you could do yourself. What
you have not signed yet waits on this device.

## What it can fill {#what}

Every form of the group:

- an order, a request, a message, your opinion of a producer, money for the common fund;
- your name and how you can be reached;
- a producer, a change of what is written of it, and an offer, from the price list you give it;
- for an admin: the cash, a new purchase and its days, its payment, the votes, the proposals on
  members, admins and rules, sharing out the common fund, the name of the group.

Some things it does not fill, because only you can do them: letting somebody in, leaving, moving the
group, your identity and its password, the alerts. For those it takes you to the right page.

## Two ways to talk with it {#ways}

### With the chat you already use {#copy}

It works with ChatGPT, Claude, Gemini or another, also with a free subscription.

1. Press **Copy the group for the assistant**.
2. Paste it in your chat and talk: "What can I still order this week? Pasta for two weeks, under
   20 €, and keep the flour I ordered".
3. When you have decided, copy its answer, paste it in the page and press **Fill the form for me**.

If the group is very long the page saves it in a file instead: attach it in your chat.

### Here in the page, with your own key {#key}

You talk with the assistant in the page and copy nothing. It takes a key of
[OpenRouter](https://openrouter.ai), a service that has the models of all the companies. You pay
OpenRouter for what you use, often less than a cent an answer.

1. Open **Talk with it here, with your own key**. Get a key from OpenRouter, and give it a
   spending limit when you make it. Write it in the page and press **Check the key**.
2. Choose a model. The page shows the ten that people use most now, each from another company, and
   more or less what an answer costs. For any other, copy its name or its address from
   [the list of OpenRouter](https://openrouter.ai/models) and paste it below.
3. Press **Begin** and ask. When it has filled a form, press **Take me to the form**.

You can change the model whenever you like, also in the middle of a talk, with **Which assistant
this is → Use another model**. The key stays on this device and goes only to OpenRouter: the
group's server never sees it, nor what you say. **Take the key off this device** removes it.

## What it reads {#reads}

It reads the purchases, the prices, the accounts, the requests, the proposals, the rules and what is
written of the producers. The members are numbers for it; messages and contacts are not there.
Whoever runs the assistant can read all this. If you want it to know who is who, choose the button
**with the names too**. You can also just name somebody as you call them here: the page finds them.

An assistant can be wrong. It is the form that counts: what you read there is what you sign.

## From the command line {#command-line}

An assistant that runs on your computer can use the command line instead: with
`reactivegas --draft` before an action it prints what would be signed, and signs nothing. For an
order it also prints a link, which opens this page with the order filled in.

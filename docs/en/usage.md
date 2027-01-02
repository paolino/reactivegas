# The command line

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

## Identities and the group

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

## What people are called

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

## Money in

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

## Whom you buy from

A purchase is from one producer the group knows. Any member writes one down, and
anybody says whether they would buy from it, and why. That forbids nothing: it is
there for the admins, who vote on each purchase:

```console
$ reactivegas --home anna producer propose mill "Flour from the mill by the river"
$ reactivegas --home bruno producer think mill yes "The flour keeps well"
$ reactivegas --home carla producer list
```

What is written of a producer changes by the admins' vote, its name too. Any
member proposes the change, with `--name`, `--about`, a line of its own with
`--line HEADING=TEXT`, or `--no-line HEADING` to leave one out:

```console
$ reactivegas --home bruno producer change mill --line "quality=very good"
$ reactivegas --home anna producer vote mill yes
```

An admin takes one off alone with `producer remove mill`, and its offers, the
requests for it and what was said about it go too; not while a purchase from it
is open. In a group still on older rules the members vote on a list instead, with
`producer propose`, `change` and `vote`, until its admins adopt the newer ones.

Any member can say what they think, of a producer, of an offer, of a request or
of anything else. What is said is signed and stays:

```console
$ reactivegas --home carla say "The flour was good" --producer mill
```

About a purchase, open or over, they ask and answer the same way, with
`--purchase`. Everybody reads it, and it changes no order. Each member can also
write how they are reached outside the group; `contact list` shows it to every
member, and `contact remove` takes it away, though the group's history keeps it:

```console
$ reactivegas --home anna contact set phone "+39 000 0000000"
$ reactivegas --home bruno contact list
```

## A purchase

Anna opens it and is its buyer. Members pledge from their accounts, and Anna
accepts each pledge:

```console
$ reactivegas --home anna purchase open oil --from mill --until 2027-01-31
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
$ reactivegas --home anna purchase pay oil bruno=18.50 carla=30
```

`purchase take-back oil` takes back a vote you asked for, while it is open: it then
decides nothing, and the admins can be asked again.

The figures say what each part came to: of the 20 € Bruno pledged, 1.50 € goes back to
their account at once. With `--as-pledged` in place of the figures everything was spent. The
purchase is paid from the buyer's cash. Anna then takes over the cash Bruno
holds:

```console
$ reactivegas --home anna money collect bruno 30
```

## A purchase that is given up

The buyer can cancel, and every pledge goes back to its account. After a no
vote, any admin can. The pledge of somebody who is no longer a member goes to
the common fund.

```console
$ reactivegas --home anna purchase open wine --from mill --until 2027-01-31
$ reactivegas --home carla purchase pledge wine 10
$ reactivegas --home anna purchase accept wine carla
$ reactivegas --home anna purchase cancel wine
```

## See where things stand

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

## What moved the money

```console
$ reactivegas --home bruno money history
$ reactivegas --home bruno purchase history
```

The first lists what moved Bruno's account, latest first: the day, the amount,
the account after it and what happened. Add a member's name for theirs, or
`--fund` for the common fund; with `--cash` an admin sees what moved the cash they
hold. The second lists the purchases that were paid or
cancelled, with what each one paid or got back. All of it is worked out from
the signed history every member already reads.

## The common fund

Money given to the group as a whole goes to the common fund. Each member gives from
their own account, never more than it holds, and no admin has to do anything.

The admins can vote to share it out among the members. All of it goes back, and to
each member in proportion to what they spent on purchases since it was last shared
out; the first time counts from the beginning of the group. If Anna spent 300 €,
Bruno 200 € and Carla 100 €, and the fund holds 60 €, they get 30 €, 20 € and
10 €. Dora, who has bought nothing yet, gets nothing.

```console
$ reactivegas --home carla money donate 6
$ reactivegas --home anna share show
$ reactivegas --home anna share ask
$ reactivegas --home anna share vote yes
$ reactivegas --home bruno share vote yes
$ reactivegas --home anna share pay
```

What was spent is what each part came to when a purchase was paid: not what is
pledged to an open one, nor what was deposited or donated. The amounts are fixed
when the admins are asked. What comes into the fund after that stays in it, and what
is spent after that counts for the next time. The part of somebody who has left
stays in the fund, and so do the few cents that cannot be divided.

A group on older rules returns the same amount to each member instead, with
`--each`: `share ask --each 2`. Its admins can adopt the newer rules.

To give a member money from their account back in cash:

```console
$ reactivegas --home anna money withdraw carla 10
```

## Proposals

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

## Asking for a purchase

A member who needs something asks for it, and others say what they would take.
No money moves and nobody is bound:

```console
$ reactivegas request make bread --from mill "Flour for the winter"
$ reactivegas request join bread "Two kilos for me"
$ reactivegas request list
```

An admin who picks it up opens a purchase that answers it:

```console
$ reactivegas purchase open flour --from mill --for bread --until 2027-01-31
```

Once it is paid the request is gone; if the purchase is cancelled, the request
is free again. Who made it can `request take-back` it, and who joined can
`request leave`, as long as no purchase answers it.

## Ordering from an offer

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
$ reactivegas purchase open spring-order --from mill --by spring --until 2027-01-31
$ reactivegas purchase order spring-order flour=2kg eggs=6
$ reactivegas purchase orders spring-order
```

The program works out the sum and pledges it with the order: it is refused when your
account does not hold it. Ordering again replaces your order, with the difference, and
`--none` takes it away and gives its money back. Whoever opened the purchase accepts or
refuses each order with `purchase accept` and `purchase refuse`, accepts it again when it
changed, and says at the end that a missing one came to nothing (`purchase pay spring-order
NAME=0`): its money goes back. Under the older money rules the buyer takes an accepted one
out with `purchase change spring-order 0 --member NAME`.
Their own order, or pledge, is accepted as they sign it.
`purchase orders` lists what each member wants, then what to ask the producer for, which is
what was accepted and what costs nothing, and names who is left out. The buyer takes no
more changes with
`purchase stop-orders spring-order`, and takes them again with
`purchase take-orders spring-order`.

`--until` says the last day to order, or to pledge where there is no offer: that day is
included, where you are. After it nobody orders any more, and what is there goes on.
`--arrives` says the day the goods arrive, when it is known. Both can be said again: the
last day only moves later.

```console
$ reactivegas purchase until spring-order 2027-02-07
$ reactivegas purchase arrives spring-order 2027-02-20
$ reactivegas purchase arrives spring-order --not-known
```

A purchase by an offer opened with a program before 2.0.0-alpha.7 goes on as it was
opened: there an order moves no money, the pledge does, and when an accepted pledge is not
what the order comes to, `purchase orders` and `group show` say so and what settles it.


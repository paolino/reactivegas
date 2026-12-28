import GroupContract.View
import Reactivegas.Types

/-!
# Producers, offers, requests and orders

What a group decides about whom it buys from, and what its members would like to
buy. None of it moves money. An order does, so it is not one of these events: it
is `Reactivegas.Buying.BuyingEvent.order`.

* A **producer** is on the group's list or not. All the members decide it, admins
  or not: more than half of those who count. A member who has gone silent without
  voting does not count.
* An **offer** is what one producer sells: goods, each with its price. Any member
  adds one. It never changes and its name is never used again.
* A **request** asks for a purchase. Other members join it; an admin picks it up.
* An **order** is how much of each good a member wants from one purchase. It can be
  given, changed or taken away until the purchase's last day.
* A **statement** is a member's words about any of these, or about a purchase, open
  or over. It has no effect.
* A member's **contacts** are the ways to reach them outside the group.

`Reactivegas.Buying` joins this to the money.
-/

namespace Reactivegas.Supply

open KelGroups (Key GroupView)

/-- Name of a producer, an offer or a request: what people call it. -/
abbrev Name := String

/-! ## The list of producers -/

/-- An open vote about a producer: to put it on the list when it is not there, to
take it off when it is. `yes` and `no` hold each voter once, in one of them. -/
structure Poll where
  proposer : Key
  yes : List Key
  no : List Key
deriving DecidableEq, BEq, Repr

structure Producer where
  name : Name
  about : String
  listed : Bool
  poll : Option Poll
deriving DecidableEq, BEq, Repr

/-! ## Offers

Quantities are whole numbers of the good's own measure: pieces, grams or
millilitres. A price is the cents, without tax, of `per` of them, so the price of a
box of twelve and that of a kilo are both exact. -/

inductive Measure where
  | piece
  | gram
  | millilitre
deriving DecidableEq, BEq, Repr

structure Good where
  code : String
  title : String
  measure : Measure
  /-- Cents without tax for `per`. -/
  price : Nat
  per : Nat
  /-- Hundredths of a percent: 400 is 4%. -/
  tax : Nat
  /-- How much the producer packs together, when it sells only whole boxes. -/
  box : Option Nat
deriving DecidableEq, BEq, Repr

/-- What the producer asks of a whole order. It is said to people and refuses
nothing. -/
structure Terms where
  minBoxes : Option Nat
  /-- Cents without tax. -/
  minAmount : Option Nat
  /-- Cents without tax. -/
  transport : Option Nat
  /-- From this sum without tax, transport is free. -/
  freeFrom : Option Nat
deriving DecidableEq, BEq, Repr

structure Offer where
  name : Name
  producer : Name
  author : Key
  /-- The days it holds, as written. -/
  validFrom : Option String
  validUntil : Option String
  note : String
  terms : Terms
  goods : List Good
deriving DecidableEq, BEq, Repr

/-- How much of one good. -/
structure Line where
  code : String
  quantity : Nat
deriving DecidableEq, BEq, Repr

/-- What a quantity of a good costs in cents with tax, to the nearest cent, a
half up. -/
def cost (good : Good) (quantity : Nat) : Nat :=
  let over := quantity * good.price * (10000 + good.tax)
  let under := good.per * 10000
  (2 * over + under) / (2 * under)

/-- What an order costs: the sum of its lines. A code the offer does not have
costs nothing. -/
def orderCost (offer : Offer) (lines : List Line) : Nat :=
  (lines.map fun line =>
    match offer.goods.find? (·.code == line.code) with
    | some good => cost good line.quantity
    | none => 0).sum

/-! ## Requests, purchases and statements -/

/-- What one member would take: words, and goods when there is an offer. -/
structure Wish where
  text : String
  lines : List Line
deriving DecidableEq, BEq, Repr

structure Request where
  name : Name
  asker : Key
  producer : Name
  offer : Option Name
  text : String
  wishes : List (Key × Wish)
  /-- The purchase that answers it. -/
  taken : Option CollId
deriving DecidableEq, BEq, Repr

/-- What an open purchase is of. -/
structure Buy where
  purchase : CollId
  buyer : Key
  producer : Name
  offer : Option Name
  request : Option Name
  orders : List (Key × List Line)
  /-- The buyer takes orders. -/
  taking : Bool
  /-- The instant from which nobody orders any more, in the seconds that actions are
  dated in. Purchases opened before there was one have none. -/
  closes : Option Nat
  /-- The day the goods arrive, as written; none while it is not known. -/
  arrives : Option String
deriving DecidableEq, BEq, Repr

inductive About where
  | group
  | producer (name : Name)
  | offer (name : Name)
  | request (name : Name)
  /-- The purchase opened with this name for the `time`-th time: once it is over
  its name can be used again, and what was said stays with the one it was about. -/
  | purchase (name : CollId) (time : Nat)
deriving DecidableEq, BEq, Repr

/-- One way to reach somebody outside the group: a telephone, a mail address, a name
elsewhere. Nothing checks that it is theirs. -/
structure Contact where
  kind : String
  value : String
deriving DecidableEq, BEq, Repr

structure Statement where
  author : Key
  about : About
  text : String
deriving DecidableEq, BEq, Repr

structure State where
  producers : List Producer
  offers : List Offer
  requests : List Request
  buys : List Buy
  statements : List Statement
  /-- Names of requests already used. -/
  usedRequests : List Name
  /-- What members said they are called, who said it first in each pair. -/
  called : List (Key × Name)
  /-- What the admins call the group. -/
  groupName : Option Name
  /-- The name of every purchase ever opened, once for each time. -/
  openings : List CollId
  /-- How the members say they can be reached. -/
  contacts : List (Key × List Contact)
deriving DecidableEq, BEq, Repr

def State.empty : State := ⟨[], [], [], [], [], [], [], none, [], []⟩

inductive Event where
  /-- Make a producer known and ask for it to be listed; the signer says yes. -/
  | proposeProducer (name : Name) (about : String)
  /-- Ask the members to change where a known producer stands; the signer says
  yes to the change. -/
  | proposeChange (name : Name)
  | voteProducer (name : Name) (ballot : KelGroups.Vote.Ballot)
  /-- The proposer takes the question back. -/
  | withdrawProposal (name : Name)
  | say (about : About) (text : String)
  | addOffer (name producer : Name) (validFrom validUntil : Option String)
      (note : String) (terms : Terms) (goods : List Good)
  | request (name producer : Name) (offer : Option Name) (text : String) (wish : Wish)
  /-- Join a request, or change what was said when joining. -/
  | join (name : Name) (wish : Wish)
  | leave (name : Name)
  | takeBack (name : Name)
  /-- The buyer stops taking orders, or takes them again. -/
  | stopOrders (purchase : CollId)
  | takeOrders (purchase : CollId)
  /-- The buyer says what day the goods arrive, or that it is not known. -/
  | arriveOn (purchase : CollId) (day : Option String)
  /-- What the signer wants to be called; it proves nothing about who they are. -/
  | callMe (name : Name)
  /-- What the group is called, said by an admin. -/
  | callGroup (name : Name)
  /-- How the signer can be reached, all of it, in place of what they said before; no
  contacts takes it away. -/
  | reachMe (contacts : List Contact)
deriving DecidableEq, Repr

/-! ## Reading -/

def State.producer? (s : State) (name : Name) : Option Producer :=
  s.producers.find? (·.name == name)

def State.offer? (s : State) (name : Name) : Option Offer :=
  s.offers.find? (·.name == name)

def State.request? (s : State) (name : Name) : Option Request :=
  s.requests.find? (·.name == name)

def State.buy? (s : State) (purchase : CollId) : Option Buy :=
  s.buys.find? (·.purchase == purchase)

/-- Is the producer on the group's list? -/
def State.isListed (s : State) (name : Name) : Bool :=
  match s.producer? name with
  | some p => p.listed
  | none => false

def goodWellFormed (good : Good) : Bool :=
  good.code != "" && decide (0 < good.per) && good.box != some 0

/-- Some goods, each code once, each good one that can be priced. -/
def goodsWellFormed (goods : List Good) : Bool :=
  !goods.isEmpty && goods.all goodWellFormed && decide (goods.map (·.code)).Nodup

/-- Each good at most once, some of it, and all of them in the offer. -/
def linesFit (s : State) (offer : Option Name) (lines : List Line) : Bool :=
  decide (lines.map (·.code)).Nodup && lines.all (fun line => decide (0 < line.quantity))
    && match offer.bind s.offer? with
      | some o => lines.all fun line => o.goods.any (·.code == line.code)
      | none => lines.isEmpty

/-! ## The members' vote -/

def Poll.voted (poll : Poll) (key : Key) : Bool :=
  poll.yes.contains key || poll.no.contains key

/-- Who counts: the members present, and those who voted before going silent. -/
def counted (view : GroupView) (poll : Poll) : List Key :=
  view.members.filter fun key => view.presentKeys.contains key || poll.voted key

/-- More than half of those who count. -/
def needed (view : GroupView) (poll : Poll) : Nat := (counted view poll).length / 2 + 1

/-- Put one ballot in place of any earlier one by the same member. -/
def Poll.cast (poll : Poll) (key : Key) (ballot : KelGroups.Vote.Ballot) : Poll :=
  let yes := poll.yes.filter (· != key)
  let no := poll.no.filter (· != key)
  match ballot with
  | .assent => { poll with yes := key :: yes, no }
  | .dissent => { poll with yes, no := key :: no }

/-- Is some member present? While none is, nothing is decided. -/
def someonePresent (view : GroupView) : Bool :=
  view.members.any (view.presentKeys.contains ·)

/-- Judge the open vote about a producer. More than half saying yes changes where it
stands. Half saying no leaves it: the others cannot be more than half. Both end the
vote, so that nobody waits for one who voted and then went silent. -/
def judge (view : GroupView) (p : Producer) : Producer :=
  match p.poll with
  | none => p
  | some poll =>
      if !someonePresent view then p
      else if needed view poll ≤ poll.yes.length then
        { p with listed := !p.listed, poll := none }
      else if (counted view poll).length ≤ 2 * poll.no.length then { p with poll := none }
      else p

/-- Change one producer. -/
def State.onProducer (s : State) (name : Name) (f : Producer → Producer) : State :=
  { s with producers := s.producers.map fun p => if p.name == name then f p else p }

def State.onRequest (s : State) (name : Name) (f : Request → Request) : State :=
  { s with requests := s.requests.map fun r => if r.name == name then f r else r }

def State.onBuy (s : State) (purchase : CollId) (f : Buy → Buy) : State :=
  { s with buys := s.buys.map fun b => if b.purchase == purchase then f b else b }

/-- What `key` has ordered of a purchase: nothing when they have no order. -/
def Buy.ordered (b : Buy) (key : Key) : List Line := (b.orders.lookup key).getD []

/-- `key`'s whole order, in place of the one before; no lines takes it away. -/
def Buy.withOrder (b : Buy) (key : Key) (lines : List Line) : Buy :=
  { b with orders := b.orders.filter (·.1 != key)
      ++ if lines.isEmpty then [] else [(key, lines)] }

/-- Is it not yet too late to order? Always so where no last day was said. -/
def Buy.inTime (b : Buy) (time : Nat) : Bool := b.closes.all fun closes => decide (time < closes)

def openPoll (signer : Key) : Poll := { proposer := signer, yes := [signer], no := [] }

/-! ## The step -/

def aboutExists (s : State) : About → Bool
  | .group => true
  | .producer name => (s.producer? name).isSome
  | .offer name => (s.offer? name).isSome
  | .request name => (s.request? name).isSome
  | .purchase name time => decide (0 < time) && decide (time ≤ s.openings.count name)

/-- Each contact says what it is and what it says. -/
def contactsWellFormed (contacts : List Contact) : Bool :=
  contacts.all fun contact => contact.kind != "" && contact.value != ""

/-- What one member's event does, or a refusal. Only a member signs any of them. -/
def step (view : GroupView) (s : State) (signer : Key) (event : Event) : Option State :=
  if !GroupView.isMember signer view then none else
  match event with
  | .proposeProducer name about =>
      if name == "" || (s.producer? name).isSome then none
      else some { s with producers := s.producers ++
        [judge view { name, about, listed := false, poll := some (openPoll signer) }] }
  | .proposeChange name =>
      match s.producer? name with
      | some { poll := none, .. } =>
          some (s.onProducer name fun p =>
            judge view { p with poll := some (openPoll signer) })
      | _ => none
  | .voteProducer name ballot =>
      match s.producer? name with
      | some { poll := some poll, .. } =>
          some (s.onProducer name fun p =>
            judge view { p with poll := some (poll.cast signer ballot) })
      | _ => none
  | .withdrawProposal name =>
      match s.producer? name with
      | some { poll := some poll, .. } =>
          if poll.proposer == signer then
            some (s.onProducer name fun p => { p with poll := none })
          else none
      | _ => none
  | .say about text =>
      if text == "" || !aboutExists s about then none
      else some { s with statements := s.statements ++ [⟨signer, about, text⟩] }
  | .addOffer name producer validFrom validUntil note terms goods =>
      if name == "" || (s.offer? name).isSome || (s.producer? producer).isNone
        || !goodsWellFormed goods then none
      else some { s with offers := s.offers ++
        [{ name, producer, author := signer, validFrom, validUntil, note, terms, goods }] }
  | .request name producer offer text wish =>
      if name == "" || s.usedRequests.contains name || (s.producer? producer).isNone
        || !(offer.all fun o => (s.offer? o).any (·.producer == producer))
        || !linesFit s offer wish.lines then none
      else some { s with
        usedRequests := name :: s.usedRequests
        requests := s.requests ++
          [{ name, asker := signer, producer, offer, text,
             wishes := [(signer, wish)], taken := none }] }
  | .join name wish =>
      match s.request? name with
      | some r =>
          if r.taken.isSome || !linesFit s r.offer wish.lines then none
          else some (s.onRequest name fun r =>
            { r with wishes := r.wishes.filter (·.1 != signer) ++ [(signer, wish)] })
      | none => none
  | .leave name =>
      match s.request? name with
      | some r =>
          if r.taken.isSome || r.asker == signer || !r.wishes.any (·.1 == signer) then none
          else some (s.onRequest name fun r =>
            { r with wishes := r.wishes.filter (·.1 != signer) })
      | none => none
  | .takeBack name =>
      match s.request? name with
      | some r =>
          if r.taken.isSome || r.asker != signer then none
          else some { s with requests := s.requests.filter (·.name != name) }
      | none => none
  | .stopOrders purchase =>
      match s.buy? purchase with
      | some b =>
          if b.buyer == signer && b.taking then
            some (s.onBuy purchase fun b => { b with taking := false })
          else none
      | none => none
  | .takeOrders purchase =>
      match s.buy? purchase with
      | some b =>
          if b.buyer == signer && !b.taking then
            some (s.onBuy purchase fun b => { b with taking := true })
          else none
      | none => none
  | .arriveOn purchase day =>
      match s.buy? purchase with
      | some b =>
          if b.buyer == signer && day != some "" && day != b.arrives then
            some (s.onBuy purchase fun b => { b with arrives := day })
          else none
      | none => none
  | .callMe name =>
      if name == "" then none
      else some { s with called := s.called.filter (·.1 != signer) ++ [(signer, name)] }
  | .callGroup name =>
      if name == "" || !GroupView.isAdmin signer view then none
      else some { s with groupName := some name }
  | .reachMe contacts =>
      if !contactsWellFormed contacts then none
      else some { s with contacts := s.contacts.filter (·.1 != signer)
        ++ if contacts.isEmpty then [] else [(signer, contacts)] }

/-! ## Purchases, as the money rules open and end them -/

/-- Can a purchase be opened from this producer, offer and request? The producer
is on the list now; the offer is that producer's; the request asks for that
producer and nobody has picked it up. -/
def canOpen (s : State) (producer : Name) (offer request : Option Name) : Bool :=
  s.isListed producer
    && offer.all (fun o => (s.offer? o).any (·.producer == producer))
    && request.all (fun r => (s.request? r).any
        fun q => q.producer == producer && q.taken.isNone)

/-- Record what a purchase just opened is of. -/
def opened (s : State) (buyer : Key) (purchase : CollId) (producer : Name)
    (offer request : Option Name) (closes : Option Nat) (arrives : Option String) : State :=
  let taken : State := match request with
    | some r => s.onRequest r fun q => { q with taken := some purchase }
    | none => s
  { taken with
    buys := s.buys ++
      [{ purchase, buyer, producer, offer, request, orders := [], taking := true, closes, arrives }]
    openings := purchase :: s.openings }

/-- Follow the purchases that are still open. One that ended by being paid takes
its request with it; one that ended in any other way leaves its request to be
picked up again. -/
def settle (stillOpen : CollId → Bool) (paid : Option CollId) (s : State) : State :=
  { s with
    buys := s.buys.filter fun b => stillOpen b.purchase
    requests := (s.requests.filter fun r =>
        !(r.taken.isSome && r.taken == paid)).map fun r =>
      match r.taken with
      | some c => if stillOpen c then r else { r with taken := none }
      | none => r }

/-! ## What happens to the members -/

/-- Somebody left or was removed: their ballots, wishes and contacts go, and so do
their requests nobody has picked up. Their orders stay with their pledges. -/
def without (key : Key) (s : State) : State :=
  { s with
    producers := s.producers.map fun p =>
      { p with poll := p.poll.map fun poll =>
          { poll with yes := poll.yes.filter (· != key), no := poll.no.filter (· != key) } }
    requests := (s.requests.filter fun r => r.taken.isSome || r.asker != key).map fun r =>
      { r with wishes := r.wishes.filter (·.1 != key) }
    contacts := s.contacts.filter (·.1 != key) }

/-- Judge every open vote again: who counts may have changed. -/
def sweep (view : GroupView) (s : State) : State :=
  { s with producers := s.producers.map (judge view) }

end Reactivegas.Supply

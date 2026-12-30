import Reactivegas.Supply
import GroupContract.Vote.State

/-!
# What the group knows of a producer, and what its members think of it

There is no list to be voted onto. A **producer** is on record because a member
wrote it down, and anybody can say what they think of it: that they would buy from
it, or would rather not, and why. An opinion forbids nothing and never closes. Each
member has one for each producer, the last they gave, and it says which edition of
the record it was about. The admins read the opinions when they decide a purchase.

The **record** is what the group says of the producer: a name, what it is, and as
many further lines as are useful, each under a heading. Any member proposes how it
should read; the admins vote, as many of them as the group's rule asks. A producer
is known by an **identifier** that never changes and is never used again, so the
name is a part of the record like the rest, and whatever points to the producer
still does after a change.

An admin takes off a producer that is dead, wrong or junk, and with it whatever was
written about it. While a purchase from it is open nobody can.

Producers known under the older rules are known here by the name they had, whether
they were on the list or not.
-/

namespace Reactivegas.Producers

open KelGroups (Key GroupView)
open Reactivegas.Supply (Name)

/-! ## State -/

/-- One line of a record: a heading, and what stands under it. -/
structure Entry where
  title : String
  text : String
deriving DecidableEq, BEq, Repr

/-- What the group says of a producer. -/
structure Record where
  name : Name
  about : String
  entries : List Entry
deriving DecidableEq, BEq, Repr

/-- What one member thinks. -/
structure Opinion where
  author : Key
  wouldBuy : Bool
  why : String
  /-- The edition of the record they were speaking of. -/
  edition : Nat
deriving DecidableEq, BEq, Repr

/-- How somebody proposes the record should read, and the admins' votes on it. -/
structure Change where
  proposer : Key
  record : Record
  yes : List Key
  no : List Key
deriving DecidableEq, BEq, Repr

structure Producer where
  /-- Never changes, and is never used again. -/
  id : Name
  record : Record
  /-- How many times the record has changed. -/
  edition : Nat := 0
  change : Option Change := none
  opinions : List Opinion := []
deriving DecidableEq, BEq, Repr

structure State where
  /-- The number of the last producer written down. -/
  last : Nat := 0
  producers : List Producer := []
deriving DecidableEq, BEq, Repr

inductive Event where
  /-- Write a producer down, under a number higher than any before. -/
  | introduce (number : Nat) (record : Record)
  /-- Say what the signer thinks of a producer, in place of what they said before;
  nothing takes it away. -/
  | think (id : Name) (opinion : Option (Bool × String))
  /-- Propose how a record should read. -/
  | propose (id : Name) (record : Record)
  /-- An admin's vote on the change proposed. -/
  | vote (id : Name) (ballot : KelGroups.Vote.Ballot)
  /-- The proposer takes the change back. -/
  | withdraw (id : Name)
  /-- An admin takes a producer off. -/
  | remove (id : Name)
deriving DecidableEq, Repr

/-! ## Reading -/

/-- The identifier a number stands for. -/
def idOf (number : Nat) : Name := toString number

/-- A producer of the older rules, as it is known here. -/
def fromList (p : Supply.Producer) : Producer :=
  { id := p.name, record := { name := p.name, about := p.about, entries := [] } }

/-- Is the producer known? -/
def isKnown (s : Supply.State) (id : Name) : Bool := (s.producer? id).isSome

/-- What is known of a producer. -/
def find (s : Supply.State) (w : State) (id : Name) : Option Producer :=
  (s.producer? id).map fun p => (w.producers.find? (·.id == id)).getD (fromList p)

/-- Put a producer in the place of the one with its identifier. -/
def State.put (w : State) (p : Producer) : State :=
  { w with producers := w.producers.filter (·.id != p.id) ++ [p] }

def Record.wellFormed (r : Record) : Bool :=
  r.name != "" && r.entries.all fun e => e.title != "" && e.text != ""

/-! ## The admins' vote on a change -/

def Change.voted (c : Change) (key : Key) : Bool := c.yes.contains key || c.no.contains key

/-- Who counts: the admins present, and those who voted before going silent. -/
def counted (view : GroupView) (c : Change) : List Key :=
  view.adminKeys.filter fun key =>
    GroupView.isMember key view && (view.presentKeys.contains key || c.voted key)

def saidYes (view : GroupView) (c : Change) : Nat :=
  ((counted view c).filter c.yes.contains).length

def saidNo (view : GroupView) (c : Change) : Nat :=
  ((counted view c).filter c.no.contains).length

/-- Put one ballot in place of any earlier one by the same admin. -/
def Change.cast (c : Change) (key : Key) (ballot : KelGroups.Vote.Ballot) : Change :=
  let yes := c.yes.filter (· != key)
  let no := c.no.filter (· != key)
  match ballot with
  | .assent => { c with yes := key :: yes, no }
  | .dissent => { c with yes, no := key :: no }

/-- Judge the change proposed. With as many yes as the group's rule asks the record
reads as proposed. Once so many said no that the yes cannot be enough any more, it
stays as it was. While no admin is present nothing is decided. -/
def judge (threshold : Nat → Nat) (view : GroupView) (p : Producer) : Producer :=
  match p.change with
  | none => p
  | some c =>
      if GroupView.admins view = [] then p
      else if threshold (counted view c).length ≤ saidYes view c then
        { p with record := c.record, edition := p.edition + 1, change := none }
      else if (counted view c).length < threshold (counted view c).length + saidNo view c then
        { p with change := none }
      else p

/-! ## Taking off -/

/-- What was said about the producer, its offers and the requests for it. -/
def concerns (s : Supply.State) (id : Name) : Supply.About → Bool
  | .producer name => name == id
  | .offer name => (s.offer? name).any (·.producer == id)
  | .request name => (s.request? name).any (·.producer == id)
  | _ => false

/-- Is some open purchase from this producer, or by an offer of it? -/
def inUse (s : Supply.State) (id : Name) : Bool :=
  s.buys.any fun b =>
    b.producer == id || b.offer.any fun o => (s.offer? o).any (·.producer == id)

/-- Everything there is of a producer goes. -/
def takenOff (s : Supply.State) (id : Name) : Supply.State :=
  { s with
    producers := s.producers.filter (·.name != id)
    offers := s.offers.filter (·.producer != id)
    requests := s.requests.filter (·.producer != id)
    statements := s.statements.filter fun x => !concerns s id x.about }

/-! ## The step -/

/-- The producers of the older rules, as these take them: known, and nobody votes on
whether they are. -/
def known (s : Supply.State) : Supply.State :=
  { s with producers := s.producers.map fun p => { p with listed := true, poll := none } }

/-- What one member's event does, or a refusal. Only a member signs any of them. -/
def step (threshold : Nat → Nat) (view : GroupView) (s : Supply.State) (w : State)
    (signer : Key) (event : Event) : Option (Supply.State × State) :=
  if !GroupView.isMember signer view then none else
  match event with
  | .introduce number record =>
      if !record.wellFormed || number ≤ w.last || isKnown s (idOf number) then none
      else some
        ({ s with producers := s.producers ++
            [{ name := idOf number, about := "", listed := true, poll := none }] },
          { (w.put { id := idOf number, record }) with last := number })
  | .think id opinion => do
      let p ← find s w id
      let others := p.opinions.filter (·.author != signer)
      match opinion with
      | some (wouldBuy, why) =>
          some (s, w.put { p with opinions :=
            others ++ [{ author := signer, wouldBuy, why, edition := p.edition }] })
      | none =>
          if p.opinions.any (·.author == signer) then
            some (s, w.put { p with opinions := others })
          else none
  | .propose id record => do
      let p ← find s w id
      if !record.wellFormed || p.change.isSome || record == p.record then none
      else some (s, w.put { p with change := some { proposer := signer, record, yes := [], no := [] } })
  | .vote id ballot => do
      let p ← find s w id
      let c ← p.change
      if GroupView.isAdmin signer view then
        some (s, w.put (judge threshold view { p with change := some (c.cast signer ballot) }))
      else none
  | .withdraw id => do
      let p ← find s w id
      let c ← p.change
      if c.proposer == signer then some (s, w.put { p with change := none }) else none
  | .remove id =>
      if GroupView.isAdmin signer view && isKnown s id && !inUse s id then
        some (takenOff s id, { w with producers := w.producers.filter (·.id != id) })
      else none

/-! ## What happens to the members -/

/-- The ballots of who is an admin, silent or not. -/
def Change.of (c : Change) (view : GroupView) : Change :=
  { c with
    yes := c.yes.filter view.adminKeys.contains
    no := c.no.filter view.adminKeys.contains }

/-- What stays of a producer: the opinions of who is a member, and a change proposed by
one, with the votes of who is an admin. -/
def Producer.of (p : Producer) (view : GroupView) : Producer :=
  { p with
    opinions := p.opinions.filter fun o => GroupView.isMember o.author view
    change := (p.change.filter fun c => GroupView.isMember c.proposer view).map (·.of view) }

/-- Who is no member any more has no opinion here and proposes nothing; who is no
admin any more has no vote. Then every change is judged again, because who counts may
have changed. -/
def after (threshold : Nat → Nat) (view : GroupView) (w : State) : State :=
  { w with producers := w.producers.map fun p => judge threshold view (p.of view) }

end Reactivegas.Producers

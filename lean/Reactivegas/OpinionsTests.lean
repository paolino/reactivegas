import Reactivegas.Opinions
import Reactivegas.Fixtures

/-!
# A dairy that gets better, and one that is a joke

Anna is 1, Bruno 2, Carla 3 and Dora 4; Anna and Bruno are the admins and both have
to agree. Under the older rules the members put "dairy" on their list, and Carla's
"oil" stayed off it. The admins adopt the newer rules. Carla writes down a baker, who
is known as 1. Everybody says what they think, the dairy changes its name, and the
joke somebody wrote is taken off.
-/

namespace Reactivegas.Opinions.Tests

open KelGroups
open KelGroups.Sovereign (Action Config Ident Payload concrete replay)
open Reactivegas.Buying

def baker : Producers.Record := ⟨"Forno", "bread", [⟨"Payment", "on delivery"⟩]⟩
def better : Producers.Record :=
  ⟨"New dairy", "cheese", [⟨"Quality", "much better since spring"⟩]⟩

/-- What these histories sign: a number stands for the event at its place. -/
def said : List BuyingEvent :=
  [ .supply (.proposeProducer "dairy" "cheese"), .supply (.voteProducer "dairy" .assent), -- 0, 1
    .supply (.proposeProducer "oil" "oil"),                                    -- 2
    .producer (.introduce 1 baker), .producer (.introduce 2 ⟨"Joke", "", []⟩),   -- 3, 4
    .producer (.think "dairy" (some (false, "too salty"))),                    -- 5
    .producer (.think "dairy" (some (true, "good now"))),                      -- 6
    .producer (.propose "dairy" better),                                       -- 7
    .producer (.vote "dairy" .assent), .producer (.vote "dairy" .dissent),     -- 8, 9
    .producer (.withdraw "dairy"), .producer (.remove "2"),                    -- 10, 11
    .producer (.remove "dairy"),                                               -- 12
    .openFrom 7 "oil" none none 900000 none,                                   -- 13
    .openFrom 8 "2" none none 900000 none,                                     -- 14
    .supply (.say (.producer "2") "ha ha"),                                    -- 15
    .supply (.request "r" "2" none "some" ⟨"", []⟩),                             -- 16
    .producer (.remove "oil"), .money (.failPurchase 7),                       -- 17, 18
    .producer (.introduce 1 baker), .producer (.introduce 3 baker),            -- 19, 20
    .supply (.voteProducer "oil" .assent),                                     -- 21
    .producer (.think "dairy" none),                                           -- 22
    .producer (.introduce 4 ⟨"", "nobody", []⟩),                                -- 23
    .producer (.vote "1" .assent), .producer (.think "9" (some (true, ""))) ]    -- 24, 25

def decode (data : Nat) : Option BuyingEvent := said[data]?

def name : Ident → Key := Fixtures.names ["anna", "bruno", "carla", "dora"]

def all : Versions Buying BuyingEvent StepError :=
  family name concrete Fixtures.skew fun v =>
    if v = 4 then some (fundBySpending probeAuth decode)
    else if v = 5 then some (opinionsNotVotes probeAuth decode) else none

abbrev Group := GroupState Buying

def action (gs : Group) (signer : Ident) (payload : Payload) (time : Nat) : Action :=
  match payload with
  | .genesis settings _ => Fixtures.genesis signer settings
  | .approve 0 => Fixtures.act signer (.approve
      (((replay all.idOf all.skew gs.chain).proposals.getLast?.map (·.id)).getD 0)) time
  | other => Fixtures.act signer other time

/-- What the group makes of a run, and whether each action counted. -/
def through (gs : Group) (time : Nat) : List (Ident × Payload) → Option (Group × List Bool)
  | [] => some (gs, [])
  | (signer, payload) :: rest => do
    let (next, out) ← all.admit Fixtures.hosted time gs (action gs signer payload time)
    let counted := match out with
      | .applied | .changed => true
      | _ => false
    let (last, outs) ← through next (time + 1) rest
    return (last, counted :: outs)

def settings (v : Nat) : Config := ⟨1000000, 100, .atLeast 2 3, v⟩
def say (n : Nat) : Payload := .app n

def founded : List (Ident × Payload) :=
  [ (1, .genesis (settings 4) Fixtures.server), (1, .add 2), (1, .add 3), (1, .add 4),
    (1, .propose (.grant 2)), (1, .approve 0),
    (1, say 0), (2, say 1), (3, say 1), (3, say 2) ]

def adopted : List (Ident × Payload) :=
  founded ++ [ (1, .propose (.configure (settings 5))), (2, .approve 0) ]

/-- What is known of a producer after a run. -/
def seen (run : List (Ident × Payload)) (id : Supply.Name) : Option Producers.Producer := do
  let (gs, _) ← through all.nothing 0 run
  Producers.find gs.appFold.supply gs.appFold.producers id
/-- Whether the last actions of a run counted. -/
def outcomes (run : List (Ident × Payload)) (last : Nat) : Option (List Bool) :=
  (through all.nothing 0 run).map fun x => x.2.drop (x.2.length - last)

/-! ## From the list to the records -/

#guard ((through all.nothing 0 adopted).map fun x => x.2.all id) == some true
-- On the list or not, both are known by the name they had.
#guard (seen adopted "dairy").map (·.record) == some ⟨"dairy", "cheese", []⟩
#guard (seen adopted "oil").map (·.record) == some ⟨"oil", "oil", []⟩
-- A purchase from the one that was never let onto the list opens now, and did not.
#guard outcomes (founded ++ [(1, say 13)]) 1 == some [false]
#guard outcomes (adopted ++ [(1, say 13)]) 1 == some [true]
-- Nobody votes on a list any more, and before nobody wrote a record.
#guard outcomes (adopted ++ [(1, say 21), (1, say 0)]) 2 == some [false, false]
#guard outcomes (founded ++ [(3, say 3), (3, say 5)]) 2 == some [false, false]

/-! ## Writing down and taking off -/

def written : List (Ident × Payload) := adopted ++ [(3, say 3), (4, say 4)]
#guard (seen written "1").map (·.record) == some baker
-- A number is used once, a producer has a name, and nobody speaks of one not known.
#guard outcomes (written ++ [(3, say 19), (3, say 23), (3, say 25)]) 3 == some [false, false, false]
-- The joke, with what was said of it and what was asked from it, goes: by an admin.
def joked : List (Ident × Payload) := written ++ [(4, say 15), (4, say 16)]
#guard outcomes (joked ++ [(3, say 11), (4, say 11)]) 2 == some [false, false]
def cleaned : List (Ident × Payload) := joked ++ [(2, say 11)]
#guard outcomes cleaned 3 == some [true, true, true]
#guard seen cleaned "2" == none
#guard (through all.nothing 0 joked).map (fun x =>
    (x.1.appFold.supply.statements.length, x.1.appFold.supply.requests.length)) == some (1, 1)
#guard (through all.nothing 0 cleaned).map (fun x =>
    (x.1.appFold.supply.statements.length, x.1.appFold.supply.requests.length)) == some (0, 0)
-- Its number does not come back, and the next is free; the others are where they were.
#guard outcomes (cleaned ++ [(4, say 4), (4, say 20)]) 2 == some [false, true]
#guard (seen cleaned "1").map (·.record) == some baker
-- Not while somebody is buying from it: once the purchase is over.
#guard outcomes (adopted ++ [(1, say 13), (2, say 17), (1, say 18), (2, say 17)]) 4
  == some [true, false, true, true]

/-! ## What members think -/

def thought : List (Ident × Payload) := adopted ++ [(3, say 5), (4, say 6)]
#guard (seen thought "dairy").map (·.opinions)
  == some [⟨"carla", false, "too salty", 0⟩, ⟨"dora", true, "good now", 0⟩]
-- The last one takes the place of the one before, and can be taken away.
#guard (seen (thought ++ [(3, say 6)]) "dairy").map (·.opinions)
  == some [⟨"dora", true, "good now", 0⟩, ⟨"carla", true, "good now", 0⟩]
#guard (seen (thought ++ [(3, say 22)]) "dairy").map (·.opinions)
  == some [⟨"dora", true, "good now", 0⟩]
#guard outcomes (thought ++ [(1, say 22)]) 1 == some [false]
-- Who leaves takes theirs along.
#guard (seen (thought ++ [(3, .leave)]) "dairy").map (·.opinions)
  == some [⟨"dora", true, "good now", 0⟩]

/-! ## The dairy gets better -/

-- Carla proposes; proposing is no vote, and members do not vote. Both admins say yes.
def proposed : List (Ident × Payload) := thought ++ [(3, say 7)]
#guard outcomes (proposed ++ [(4, say 8), (1, say 8)]) 3 == some [true, false, true]
#guard (seen (proposed ++ [(1, say 8)]) "dairy").map (·.record.name) == some "dairy"
def renamed : List (Ident × Payload) := proposed ++ [(1, say 8), (2, say 8)]
#guard (seen renamed "dairy").map (fun p => (p.record, p.edition, p.change)) == some (better, 1, none)
-- What was thought before was thought of the older edition, and stays readable.
#guard (seen (renamed ++ [(3, say 6)]) "dairy").map (·.opinions.map fun o => (o.author, o.edition))
  == some [("dora", 0), ("carla", 1)]
-- One no is enough when both have to agree: it stays as it was, and can be asked again.
#guard (seen (proposed ++ [(1, say 9)]) "dairy").map (fun p => (p.record.name, p.change))
  == some ("dairy", none)
#guard outcomes (proposed ++ [(1, say 9), (1, say 8), (3, say 7)]) 3 == some [true, false, true]
-- One change at a time; only who proposed it takes it back; it goes when they leave.
#guard outcomes (proposed ++ [(4, say 7), (4, say 10), (3, say 10), (4, say 7)]) 4
  == some [false, false, true, true]
#guard (seen (proposed ++ [(3, .leave)]) "dairy").map (·.change) == some none
-- With one yes and one admin left, the yes is enough.
#guard (seen (proposed ++ [(1, say 8), (2, .leave)]) "dairy").map (·.record.name) == some "New dairy"
-- Nothing is proposed for the baker, so there is nothing to vote on.
#guard outcomes (written ++ [(1, say 24)]) 1 == some [false]

theorem all_keep : ∀ v r, all.rules v = some r → Keeps r := by
  intro v r h
  simp only [all, family] at h
  split at h
  · cases h; exact fundBySpending_keeps probeAuth decode
  · split at h
    · cases h; exact opinionsNotVotes_keeps probeAuth decode
    · cases h

/-- **Whatever this group goes through, its books add up.** -/
theorem books_add_up {gs : Group} (h : all.Reached gs) : conservation gs.appFold.money :=
  books_add_up_through_versions rfl all_keep h

end Reactivegas.Opinions.Tests

import Reactivegas.Sharing
import Reactivegas.Fixtures

/-!
# Sixty euros between people who bought

Anna is 1 and buys, Bruno is 2, Carla 3, Dora 4. Anna and Bruno are the admins.
Money is in cents. Anna spends 300.00, Bruno 200.00 and Carla 100.00, all under the
rules in force until then; there are 60.00 in the common fund. The admins adopt the
newer rules, Dora joins, and the fund is shared out: 30.00, 20.00 and 10.00, and
nothing for Dora.
-/

namespace Reactivegas.Sharing.Tests

open KelGroups
open KelGroups.Sovereign (Action Config Ident Payload concrete replay)
open Reactivegas.Buying

/-- What these histories sign: a number stands for the event at its place. -/
def said : List BuyingEvent :=
  [ .money (.deposit "bruno" 40000), .money (.deposit "carla" 30000),       -- 0, 1
    .money (.deposit "anna" 50000), .money (.donate 6000),                   -- 2, 3
    .supply (.proposeProducer "dairy" "cheese"),                             -- 4
    .supply (.voteProducer "dairy" .assent),                                 -- 5
    .openFrom 7 "dairy" none none 900000 none,                               -- 6
    .money (.openBound "c" .collective (.permission 7)),                     -- 7
    .money (.cast "c" .assent), .money (.grantPermission 7),                 -- 8, 9
    .money (.pledge "anna" 7 30000), .money (.pledge "bruno" 7 20000),       -- 10, 11
    .money (.pledge "carla" 7 10000),                                        -- 12
    .money (.acceptPledge "bruno" 7), .money (.acceptPledge "carla" 7),      -- 13, 14
    .money (.closePurchase 7),                                               -- 15
    .askSharing "s", .money (.cast "s" .assent), .paySharing "s",              -- 16, 17, 18
    .askSharing "t", .money (.cast "t" .assent), .paySharing "t",              -- 19, 20, 21
    .money (.openBound "e" .collective (.backdonation 1000)),                -- 22
    .money (.donate 3000), .money (.withdraw "carla" 5000),                  -- 23, 24
    .openFrom 8 "dairy" none none 900000 none,                               -- 25
    .money (.openBound "d" .collective (.permission 8)),                     -- 26
    .money (.cast "d" .assent), .money (.grantPermission 8),                 -- 27, 28
    .money (.pledge "carla" 8 2000), .money (.acceptPledge "carla" 8),       -- 29, 30
    .settle 8 [("carla", 1500)],                                             -- 31
    .money (.cast "t" .dissent), .money (.renounce "t") ]                    -- 32, 33

def decode (data : Nat) : Option BuyingEvent := said[data]?

def name : Ident → Key := Fixtures.names ["anna", "bruno", "carla", "dora"]

def all : Versions Buying BuyingEvent StepError :=
  family name concrete Fixtures.skew fun v =>
    if v = 2 then some (counting (rulesToday probeAuth decode))
    else if v = 4 then some (fundBySpending probeAuth decode) else none

abbrev Group := GroupState Buying

def groupOf (gs : Group) : Sovereign.Group := replay all.idOf all.skew gs.chain

def action (gs : Group) (signer : Ident) (payload : Payload) (time : Nat) : Action :=
  match payload with
  | .genesis settings _ => Fixtures.genesis signer settings
  | .approve 0 => Fixtures.act signer (.approve
      (((groupOf gs).proposals.getLast?.map (·.id)).getD 0)) time
  | other => Fixtures.act signer other time

/-- What the group makes of a run, one action after the other, and whether each one
counted. -/
def through (gs : Group) (time : Nat) : List (Ident × Payload) → Option (Group × List Bool)
  | [] => some (gs, [])
  | (signer, payload) :: rest => do
    let (next, out) ← all.admit Fixtures.hosted time gs (action gs signer payload time)
    let counted := match out with
      | .applied | .changed => true
      | _ => false
    let (last, outs) ← through next (time + 1) rest
    return (last, counted :: outs)

/-- Two admins of two have to agree. -/
def settings (v : Nat) : Config := ⟨1000000, 100, .atLeast 2 3, v⟩
def say (n : Nat) : Payload := .app n

def founded : List (Ident × Payload) :=
  [ (1, .genesis (settings 2) Fixtures.server), (1, .add 2), (1, .add 3),
    (1, .propose (.grant 2)), (1, .approve 0),
    (1, say 0), (1, say 1), (2, say 2), (3, say 3), (3, say 4), (1, say 5) ]

/-- They buy together, and it is paid as it was pledged. -/
def bought : List (Ident × Payload) :=
  founded ++ [ (1, say 6), (1, say 7), (1, say 8), (2, say 8), (1, say 9),
    (1, say 10), (2, say 11), (3, say 12), (1, say 13), (1, say 14), (1, say 15) ]

def adopted : List (Ident × Payload) :=
  bought ++ [ (1, .propose (.configure (settings 4))), (2, .approve 0),
    (1, .add 4) ]

/-- The accounts of Anna, Bruno, Carla and Dora, and the common fund. -/
def seen (run : List (Ident × Payload)) : Option (Int × Int × Int × Int × Int) :=
  (through all.nothing 0 run).map fun x =>
    let conti := x.1.appFold.money.conti
    (bal conti "anna", bal conti "bruno", bal conti "carla", bal conti "dora", bal conti comuneId)
/-- What is counted for the same four, and how many times the fund was shared out. -/
def counted (run : List (Ident × Payload)) : Option (Nat × Nat × Nat × Nat × Nat) :=
  (through all.nothing 0 run).map fun x =>
    let s := x.1.appFold.spending
    (spentBy s.spent "anna", spentBy s.spent "bruno", spentBy s.spent "carla",
      spentBy s.spent "dora", s.round)
/-- Whether the last actions of a run counted. -/
def outcomes (run : List (Ident × Payload)) (last : Nat) : Option (List Bool) :=
  (through all.nothing 0 run).map fun x => x.2.drop (x.2.length - last)

#guard ((through all.nothing 0 adopted).map fun x => x.2.all id) == some true
#guard seen adopted == some (20000, 20000, 14000, 0, 6000)
-- It was counted while the older rules were in force.
#guard counted bought == some (30000, 20000, 10000, 0, 0)

/-! ## All of it, by what was spent -/

def shared : List (Ident × Payload) := adopted ++ [(1, say 16), (1, say 17), (2, say 17), (1, say 18)]

#guard outcomes shared 4 == some [true, true, true, true]
#guard seen shared == some (23000, 22000, 15000, 0, 0)
-- Counted anew from there.
#guard counted shared == some (0, 0, 0, 0, 1)
-- Nothing without the admins' yes: Anna alone is one of two.
#guard outcomes (adopted ++ [(1, say 16), (1, say 17), (1, say 18)]) 1 == some [false]
#guard outcomes (adopted ++ [(1, say 18)]) 1 == some [false]
-- Only an admin asks, and only an admin pays.
#guard outcomes (adopted ++ [(3, say 16)]) 1 == some [false]
#guard outcomes (adopted ++ [(1, say 16), (1, say 17), (2, say 17), (3, say 18)]) 1 == some [false]
-- Not twice, and with nobody having spent since, or nothing in the fund, not asked again.
#guard outcomes (shared ++ [(1, say 18), (1, say 19)]) 2 == some [false, false]
#guard outcomes (shared ++ [(3, say 23), (1, say 19)]) 2 == some [true, false]

/-! ## What happens between the question and the payment -/

-- What is given meanwhile stays for the next time.
#guard seen (adopted ++ [(1, say 16), (3, say 23), (1, say 17), (2, say 17), (1, say 18)])
  == some (23000, 22000, 12000, 0, 3000)
-- Carla leaves: her account goes to the fund, and her part stays there.
#guard seen (adopted ++ [(1, say 16), (3, .leave), (1, say 17), (2, say 17), (1, say 18)])
  == some (23000, 22000, 0, 0, 15000)
-- One question at a time: not again while they vote, and again once it is taken back.
#guard outcomes (adopted ++ [(1, say 16), (2, say 19)]) 2 == some [true, false]
#guard outcomes (adopted ++ [(1, say 19), (1, say 33), (1, say 16)]) 3 == some [true, true, true]
-- Asked again before the first is paid: the second, agreed too, pays nothing after it.
def both : List (Ident × Payload) :=
  adopted ++ [(1, say 16), (1, say 17), (2, say 17), (1, say 19), (1, say 20), (1, say 18)]
#guard outcomes (both ++ [(2, say 20), (3, say 23), (1, say 21)]) 3 == some [true, true, false]
#guard seen both == seen shared

/-! ## The last word -/

-- The yes to "s" is not paid, and Bruno's 30.00 more are given. The admins are asked
-- again, and say no: neither is paid. If they say yes, the second one is.
def again : List (Ident × Payload) :=
  adopted ++ [(1, say 16), (1, say 17), (2, say 17), (3, say 23), (1, say 19)]
#guard outcomes (again ++ [(1, say 32), (2, say 32), (1, say 18), (1, say 21)]) 4
  == some [true, true, false, false]
#guard outcomes (again ++ [(1, say 20), (2, say 20), (1, say 18), (1, say 21)]) 4
  == some [true, true, false, true]
-- While they are asked, and when the second question is taken back, the first yes holds.
#guard outcomes (again ++ [(1, say 18)]) 1 == some [true]
#guard outcomes (again ++ [(1, say 33), (1, say 18)]) 2 == some [true, true]

/-! ## Leaving and coming back -/

-- Carla leaves after the question and is let in again: her part stays in the fund with
-- what was on her account, and what she spends afterwards still counts.
def back : List (Ident × Payload) :=
  adopted ++ [(1, say 16), (3, .leave), (1, .add 3), (1, say 1),
    (1, say 25), (1, say 26), (1, say 27), (2, say 27), (1, say 28),
    (3, say 29), (1, say 30), (1, say 31)]
#guard counted back == some (30000, 20000, 1500, 0, 0)
#guard seen (back ++ [(1, say 17), (2, say 17), (1, say 18)])
  == some (23000, 22000, 28500, 0, 15000)
#guard counted (back ++ [(1, say 17), (2, say 17), (1, say 18)]) == some (0, 0, 1500, 0, 1)

/-! ## The next time -/

-- Carla buys 15.00 more, by the newer closing, and the next 30.00 are all hers.
def later : List (Ident × Payload) :=
  shared ++ [(3, say 23), (1, say 25), (1, say 26), (1, say 27), (2, say 27), (1, say 28),
    (3, say 29), (1, say 30), (1, say 31)]
#guard counted later == some (0, 0, 1500, 0, 1)
#guard seen later == some (23000, 22000, 10500, 0, 3000)
#guard seen (later ++ [(1, say 19), (1, say 20), (2, say 20), (1, say 21)])
  == some (23000, 22000, 13500, 0, 0)

/-! ## The rules before and after -/

-- The equal share is asked for under the older rules, and not under the newer.
#guard outcomes (bought ++ [(1, say 22)]) 1 == some [true]
#guard outcomes (adopted ++ [(1, say 22)]) 1 == some [false]
-- Under the older rules nobody asks to share out by what was spent.
#guard outcomes (bought ++ [(1, say 16)]) 1 == some [false]

/-! ## Cents -/

-- Ten euros between three who spent the same: a cent stays.
#guard parts ⟨0, 1000, [("anna", 5), ("bruno", 5), ("carla", 5)], 0⟩
  == [("anna", 333), ("bruno", 333), ("carla", 333)]
-- Less than a cent for each is not asked about.
#guard worthAsking ⟨0, 2, [("anna", 5), ("bruno", 5), ("carla", 5)], 0⟩ == false

theorem all_keep : ∀ v r, all.rules v = some r → Keeps r := by
  intro v r h
  simp only [all, family] at h
  split at h
  · cases h; exact counting_keeps (rulesToday_keeps probeAuth decode)
  · split at h
    · cases h; exact fundBySpending_keeps probeAuth decode
    · cases h

/-- **Whatever this group goes through, its books add up.** -/
theorem books_add_up {gs : Group} (h : all.Reached gs) : conservation gs.appFold.money :=
  books_add_up_through_versions rfl all_keep h

/-- **In whatever this group goes through, who spent nothing has no part.** -/
theorem nothing_for_nothing {gs : Group} (h : all.Reached gs) {u : Key}
    (none_ : spentBy gs.appFold.spending.spent u = 0) :
    ∀ x ∈ parts (toShare gs.appFold), x.1 ≠ u := by
  refine nothing_spent_no_part none_ (counted_once_through_versions rfl ?_ h)
  intro v r hr
  simp only [all, family] at hr
  split at hr
  · cases hr
    exact ⟨_, rfl, fun one h => by rw [fold_spending h]; exact one, fun _ _ _ _ _ => rfl⟩
  · split at hr
    · cases hr
      exact ⟨_, rfl, fun one h => oneRow_foldBySpending one h, fun _ _ _ _ _ => rfl⟩
    · cases hr

end Reactivegas.Sharing.Tests

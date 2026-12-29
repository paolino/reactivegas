import Reactivegas.Settling

/-!
# A piece of cheese

Anna is 1 and buys, Bruno is 2, Carla 3. Money is in cents. Bruno and Carla pledge
15.00 and 20.00 at most for their piece of cheese. The pieces come to 13.40 and
20.00, and Bruno has 1.60 back.
-/

namespace Reactivegas.Settling.Tests

open KelGroups (Key GroupView)
open Reactivegas.Buying

def view : GroupView := 
  ⟨["anna", "bruno", "carla"], ["anna", "bruno"], ["anna", "bruno"]⟩

/-- Both have 50.00 on their account; the cash is with Anna; the purchase is voted. -/
def start : Buying :=
  { Buying.empty with money := { State.empty with
      conti := [("bruno", 5000), ("carla", 5000)]
      casse := [("anna", 10000)]
      collections := [⟨7, "anna", true, [], []⟩] } }

def sign (w : Buying) (signer : Key) (e : BuyingEvent) : Option Buying :=
  match foldMost probeAuth 0 (.atLeast 1 2) signer view w e with
  | .ok w' => some w'
  | .error _ => none

def through (w : Buying) (l : List (Key × BuyingEvent)) : Option Buying :=
  l.foldlM (fun w x => sign w x.1 x.2) w

def pledged : List (Key × BuyingEvent) :=
  [ ("bruno", .money (.pledge "bruno" 7 1500)), ("carla", .money (.pledge "carla" 7 2000)),
    ("anna", .money (.acceptPledge "bruno" 7)), ("anna", .money (.acceptPledge "carla" 7)) ]

def close (spent : List (Key × Int)) : Key × BuyingEvent := ("anna", .settle 7 spent)

/-- Bruno's account, Carla's, Anna's cash, and how many purchases are open. -/
def seen (w : Option Buying) : Option (Int × Int × Int × Nat) :=
  w.map fun w => (bal w.money.conti "bruno", bal w.money.conti "carla",
    bal w.money.casse "anna", w.money.collections.length)

#guard seen (through start pledged) == some (3500, 3000, 10000, 1)
-- What was spent leaves the cash, and the rest is on Bruno's account again.
#guard seen (through start (pledged ++ [close [("bruno", 1340), ("carla", 2000)]]))
  == some (3660, 3000, 6660, 0)
-- Carla's piece never came: nothing is spent for her and she has everything back.
#guard seen (through start (pledged ++ [close [("bruno", 1500), ("carla", 0)]]))
  == some (3500, 5000, 8500, 0)
-- A cent above the pledge is refused, and so is a figure below zero.
#guard (through start (pledged ++ [close [("bruno", 1501), ("carla", 2000)]])).isNone
#guard (through start (pledged ++ [close [("bruno", -1), ("carla", 2000)]])).isNone
-- Everybody has a figure, once, and nobody else does.
#guard (through start (pledged ++ [close [("bruno", 1340)]])).isNone
#guard (through start (pledged ++ [close [("bruno", 1340), ("carla", 1), ("anna", 0)]])).isNone
#guard (through start (pledged ++ [close [("bruno", 1340), ("bruno", 1340)]])).isNone
-- Only the buyer closes, and never without figures.
#guard (through start (pledged ++ [("bruno", .settle 7 [("bruno", 0), ("carla", 0)])])).isNone
#guard (through start (pledged ++ [("anna", .money (.closePurchase 7))])).isNone

-- The buyer does not change what they accepted, up or down.
#guard (through start (pledged ++ [("anna", .money (.correctPledge "bruno" 7 1600))])).isNone
#guard (through start (pledged ++ [("anna", .money (.correctPledge "bruno" 7 1400))])).isNone
-- Bruno does. It waits for Anna again, and nothing is closed meanwhile.
def raised : List (Key × BuyingEvent) :=
  pledged ++ [("bruno", .money (.correctPledge "bruno" 7 1600))]
#guard seen (through start raised) == some (3400, 3000, 10000, 1)
#guard (through start (raised ++ [close [("bruno", 1600), ("carla", 2000)]])).isNone
#guard seen (through start (raised ++ [("anna", .money (.acceptPledge "bruno" 7)),
  close [("bruno", 1590), ("carla", 2000)]])) == some (3410, 3000, 6410, 0)
-- Never more than the account holds.
#guard (through start (pledged ++ [("bruno", .money (.correctPledge "bruno" 7 5001))])).isNone
-- The admins voted once: raising a pledge does not bring the vote back.
#guard ((through start raised).map fun w => w.money.collections.map (·.permitted))
  == some [true]

-- Under the rules in force until then the new closing is refused.
#guard (match fold probeAuth 0 (.atLeast 1 2) "anna" view start (.settle 7 []) with
  | .ok _ => false
  | .error _ => true)

end Reactivegas.Settling.Tests

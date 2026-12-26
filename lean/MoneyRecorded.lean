import MoneyTraces

/-!
# A history with actions the money rules refuse

The server cannot read what members write, so it records all of it. A writer's
program does not sign what the money rules refuse (`MoneyTraces.lean`); here it
is signed all the same, and the step is recorded: the group takes what it brings,
the signer coming back included, and the money does not move. Each step says
what a member is shown of it: `counted`, `notValid` for what is recorded and not
counted, `plain` for what has nothing for the money rules.

```sh
just lean-money-histories-export
```
-/

open Lean (Json toJson)

namespace MoneyRecorded

open MoneyTraces

def shownAs : KelGroups.Outcome StepError → String
  | .applied => "counted"
  | .changed => "plain"
  | .refused _ | .unreadable => "notValid"

/-- One move as the server takes it: recorded unless the group rules refuse. -/
def keep (w : World) (time : Nat) (move : Move) : Json × World :=
  let action := actionOf w time move
  let after :=
    KelGroups.admitAction integration (fun _ => true) time w.gs action
  let record := Json.mkObj
    [ ("signer", toJson move.signer), ("time", toJson time)
    , ("move", moveJson move)
    , ("state", (after.map (fun r => worldJson r.1)).getD Json.null)
    , ("shown", (after.map (fun r => toJson (shownAs r.2))).getD Json.null)
    , ("saw", toJson (situations w action (after.map Prod.fst) move)) ]
  match after with
  | some r => (record, { gs := r.1, time, next := w.next + 1 })
  | none => (record, { w with next := w.next + 1 })

/-- The founding, as `MoneyTraces.found` writes it, with what each step shows. -/
def moves : List (Nat × Move) :=
  (founding 400 (.moreThan 1 2)).map (fun m => (1, m))
    ++ [ (1, .money "bruno" (.deposit "anna" 20))
       , (1, .money "bruno" (.openPurchase 0))
         -- Anna pledges more than she has
       , (1, .money "anna" (.pledge "anna" 0 50))
       , (1, .money "anna" (.pledge "anna" 0 15))
       , (1, .money "bruno" (.acceptPledge "anna" 0))
         -- a member without the role
       , (1, .money "dora" (.withdraw "anna" 5))
         -- back after a silence, with more than is there
       , (1100, .money "carla" (.withdraw "anna" 500))
       , (1, .money "carla" (.withdraw "anna" 5)) ]

def steps : List Json :=
  (moves.foldl
    (fun (records, w) (seconds, m) =>
      let (record, after) := keep w (w.time + seconds) m
      (records ++ [record], after))
    (([] : List Json),
      ({ gs := KelGroups.emptyState integration, time := 0, next := 0 }
        : World))).1

/-- One history, on one line. -/
def histories : IO Unit :=
  let shows := Json.mkObj
    [("shows", toJson "what the money rules refuse is recorded and counts for nothing")]
  match steps with
  | first :: rest =>
      IO.println (Json.arr (first.mergeObj shows :: rest).toArray).compress
  | [] => pure ()

end MoneyRecorded

#eval MoneyRecorded.histories

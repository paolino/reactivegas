import Lean
import Reactivegas.Step

/-!
# Histories of the money rules, for the program to repeat

Prints random histories judged by `Reactivegas.appFold` and
`Reactivegas.baseHook`. The program in `coordinator/` reads them back and has to
agree at every step: accepted or refused, and with which accounts, cash boxes,
purchases, questions, decisions and authorizations.

Events and states are written as the program writes them. The generator prefers
events that can be accepted in the state reached, and sometimes takes anything.

```sh
cd lean && lake build Reactivegas && lake env lean MoneyTraces.lean
```

One rule changed after this model was written and is left out: here a negative
common fund refuses a departure or the end of an admin's role, while the
program lets both happen. The generator skips those steps. Silent admins are not
in this model either: everybody in these histories is present.
-/

open Lean (Json toJson)
open KelGroups (GroupView Member)
open KelGroups.Vote (Ballot QuestionKind Verdict ClosureCause legacyThreshold)

namespace MoneyTraces

/-! ## The program's words -/

def tagged (t : String) (fields : List (String × Json)) : Json :=
  Json.mkObj (("t", Json.str t) :: fields)

def purchaseName (c : CollId) : String := s!"p{c}"

def targetJson : EconomicTarget → Json
  | .permission c => tagged "purchase" [("purchase", toJson (purchaseName c))]
  | .backdonation w => tagged "share" [("amount", toJson w)]

def kindFields : QuestionKind → List (String × Json)
  | .collective => []
  | .permission d => [("designee", toJson d)]

def ballotName : Ballot → String
  | .assent => "yes"
  | .dissent => "no"

def eventJson : AppEvent → Json
  | .openPurchase c => tagged "openPurchase" [purchase c]
  | .grantPermission c => tagged "grantPermission" [purchase c]
  | .denyPermission c => tagged "denyPermission" [purchase c]
  | .deposit u v => tagged "deposit" [member u, amount v]
  | .withdraw u v => tagged "withdraw" [member u, amount v]
  | .transferCassa f v => tagged "transferCash" [("from", toJson f), amount v]
  | .donate v => tagged "donate" [amount v]
  | .backdonate w => tagged "shareOut" [amount w]
  | .pledge u c v => tagged "pledge" [member u, purchase c, amount v]
  | .acceptPledge u c => tagged "acceptPledge" [member u, purchase c]
  | .refusePledge u c => tagged "refusePledge" [member u, purchase c]
  | .correctPledge u c v => tagged "correctPledge" [member u, purchase c, amount v]
  | .closePurchase c => tagged "closePurchase" [purchase c]
  | .failPurchase c => tagged "failPurchase" [purchase c]
  | .openQuestion q kind => tagged "ask" (question q :: kindFields kind)
  | .cast q b => tagged "vote" [question q, ("ballot", toJson (ballotName b))]
  | .renounce q => tagged "renounce" [question q]
  -- The program only binds a target to a collective question
  | .openBound q _ target => tagged "askMoney" [question q, ("target", targetJson target)]
where
  member (u : String) := ("member", toJson u)
  purchase (c : CollId) := ("purchase", toJson (purchaseName c))
  amount (v : Int) := ("amount", toJson v)
  question (q : String) := ("question", toJson q)

def verdictName : Verdict → String
  | .positive => "yes"
  | .negative => "no"
  | .open => "open"

def causeName : ClosureCause → String
  | .tally => "votes"
  | .franchiseChange => "votersChanged"
  | .proposerDeparted => "proposerLeft"
  | .renounced => "renounced"

/-- Amounts by key; an account that holds nothing is left out. -/
def amounts (m : List (String × Int)) : Json :=
  Json.mkObj ((m.filter (fun e => e.2 != 0)).map (fun e => (e.1, toJson e.2)))

def stateJson (s : State) : Json :=
  Json.mkObj
    [ ("commonFund", toJson (comuneBal s))
    , ("stalled", toJson (decide (stalled s)))
    , ("accounts", amounts (s.conti.filter (fun e => e.1 != comuneId)))
    , ("cashBoxes", amounts s.casse)
    , ("purchases", Json.arr (s.collections.map fun c => Json.mkObj
        [ ("purchase", toJson (purchaseName c.id))
        , ("referente", toJson c.referente)
        , ("permitted", toJson c.permitted)
        , ("accepted", pledges c.accepted)
        , ("pending", pledges c.pending) ]).toArray)
    , ("questions", Json.arr (s.votes.openQuestions.map fun (q, x) => Json.mkObj
        ([ ("question", toJson q)
         , ("proposer", toJson x.proposer)
         , ("yes", toJson x.assents)
         , ("no", toJson x.dissents) ]
         ++ kindFields x.kind
         ++ ((List.lookup q s.bindings).map (fun t => ("target", targetJson t))).toList)).toArray)
    , ("decisions", Json.arr (s.votes.closed.map fun r => Json.mkObj
        [ ("question", toJson r.questionId)
        , ("result", toJson (verdictName r.verdict))
        , ("reason", toJson (causeName r.cause)) ]).toArray)
    , ("authorizations", Json.arr (s.live.map fun a => Json.mkObj
        [ ("question", toJson a.questionId)
        , ("target", targetJson a.target)
        , ("result", toJson (verdictName a.verdict)) ]).toArray) ]
where
  pledges (l : List Pledge) : Json :=
    Json.mkObj (l.map (fun p => (p.user, toJson p.amount)))

/-! ## Chance -/

abbrev Chance := StateM Nat

/-- A number below `n`, from the Park-Miller generator. -/
def below (n : Nat) : Chance Nat := do
  let x := (← get) * 48271 % 2147483647
  set x
  pure (x / 7 % n)

def pick {α : Type} (fallback : α) (l : List α) : Chance α := do
  pure (l.getD (← below (max 1 l.length)) fallback)

/-! ## Moves -/

/-- An event somebody signs, or a decision the group takes about its members. -/
inductive Move where
  | signed (signer : String) (event : AppEvent)
  | removed (key : String)
  | revoked (key : String)
  | granted (key : String)
  | added (key : String)

def everyone : List String := ["anna", "bruno", "carla", "dora", "elio"]

def adminRoles : List KelGroups.Role := [.adminRole .publicAdmin]

def person (key : String) (admin : Bool) : String × Member :=
  (key, { key, email := "", roles := if admin then adminRoles else [] })

/-- A question name nobody used, or one of a few names when the chance says so. -/
def freeName (s : State) : String :=
  s!"q{s.votes.openQuestions.length + s.votes.closed.length}"

/-- What the rules could accept here. -/
def likely (view : GroupView) (s : State) : List Move :=
  let admins := GroupView.admins view
  let members := view.members.map Prod.fst
  let first := admins.headD "anna"
  let fresh := (List.range 4).filter (fun c => s.collections.all (fun x => x.id != c))
  (admins.flatMap fun a =>
      (members.filter (· != a)).flatMap fun u =>
        [.signed a (.deposit u 50), .signed a (.withdraw u 10)])
  ++ admins.map (fun a => .signed a (.donate 20))
  ++ (admins.filter (· != first)).map (fun a => .signed first (.transferCassa a 10))
  ++ (admins.flatMap fun a => (fresh.take 1).map fun c => .signed a (.openPurchase c))
  ++ (s.collections.flatMap fun c =>
      members.flatMap (fun u => List.replicate 2 (.signed u (.pledge u c.id 15)))
      ++ c.pending.flatMap (fun p =>
          List.replicate 4 (.signed c.referente (.acceptPledge p.user c.id)) ++
          [ .signed c.referente (.refusePledge p.user c.id)
          , .signed p.user (.correctPledge p.user c.id 5) ])
      ++ c.accepted.map (fun p => .signed c.referente (.correctPledge p.user c.id 20))
      ++ List.replicate 3
          (.signed c.referente (.openBound (freeName s) .collective (.permission c.id)))
      ++ (if c.permitted && c.pending.isEmpty then List.replicate 25 (.signed c.referente (.closePurchase c.id)) else [])
      ++ [.signed c.referente (.failPurchase c.id)])
  ++ (s.votes.openQuestions.flatMap fun (q, x) =>
      (admins.flatMap fun a =>
        [ .signed a (.cast q .assent), .signed a (.cast q .assent), .signed a (.cast q .dissent) ])
      ++ [.signed x.proposer (.renounce q)])
  ++ [ .signed first (.openBound (freeName s) .collective (.backdonation 2))
     , .signed first (.openQuestion (freeName s) .collective)
     , .signed first (.openQuestion (freeName s) (.permission first)) ]
  ++ (s.live.flatMap fun a => List.replicate 12 (.signed first (match a.target, a.verdict with
      | .permission c, .positive => .grantPermission c
      | .permission c, _ => .denyPermission c
      | .backdonation w, _ => .backdonate w)))

def anything (s : State) : Chance Move := do
  let who ← pick "anna" everyone
  let u ← pick "anna" everyone
  let c ← below 4
  let v : Int := (← below 70) - 5
  let q ← pick "q0" (freeName s :: s.votes.openQuestions.map Prod.fst
    ++ s.votes.closed.map KelGroups.Vote.ClosureRecord.questionId)
  let ballot ← pick Ballot.assent [.assent, .dissent]
  let target ← pick (EconomicTarget.permission c) [.permission c, .backdonation (v / 10)]
  let kind ← pick QuestionKind.collective [.collective, .permission u]
  pure (.signed who (← pick (.donate v)
    [ .openPurchase c, .grantPermission c, .denyPermission c, .deposit u v, .withdraw u v
    , .transferCassa u v, .donate v, .backdonate (v / 10), .pledge u c v, .acceptPledge u c
    , .refusePledge u c, .correctPledge u c v, .closePurchase c, .failPurchase c
    , .openQuestion q kind, .cast q ballot, .renounce q, .openBound q .collective target ]))

def groupMove (view : GroupView) (s : State) : Chance (List Move) := do
  let admins := GroupView.admins view
  let u ← pick "anna" everyone
  if !GroupView.isMember u view then pure [.added u]
  else if !GroupView.isAdmin u view then
    if (← below 3) == 0 && !decide (stalled s) then pure [.removed u] else pure [.granted u]
  else if admins.length < 2 || decide (stalled s) then pure []
  else if (← below 2) == 0 then pure [.removed u] else pure [.revoked u]

/-! ## Histories -/

/-- The production threshold of the 2021 program: half, rounded up. The veto on
shares refuses nothing; what allows one is its vote. -/
def judge := Reactivegas.appFold legacyThreshold (fun _ _ => true)
def settle := Reactivegas.baseHook legacyThreshold

/-- One move: its record, and the group after it. -/
def play (view : GroupView) (s : State) : Move → List (String × Json) × GroupView × State
  | .signed who e => match judge who view view s e with
      | .ok s' => ([("signer", toJson who), ("event", eventJson e), ("state", stateJson s')], view, s')
      | .error _ => ([("signer", toJson who), ("event", eventJson e), ("state", Json.null)], view, s)
  | .removed k => change "removed" k (.memberRemoved k)
      { members := view.members.filter (fun e => e.1 != k) }
  | .revoked k => change "revoked" k (.rolesChanged k)
      { members := view.members.map (fun e => if e.1 = k then person k false else e) }
  | .granted k => change "granted" k (.rolesChanged k)
      { members := view.members.map (fun e => if e.1 = k then person k true else e) }
  | .added k => change "added" k (.memberAdmitted k)
      { members := view.members ++ [person k false] }
where
  change (name k : String) (c : KelGroups.BaseChange) (after : GroupView) :=
    match settle c view after s with
    | .ok s' => ([(name, toJson k), ("state", stateJson s')], after, s')
    | .error _ => ([(name, toJson k), ("state", Json.null)], view, s)

def history : Nat → GroupView → State → Chance (List Json)
  | 0, _, _ => pure []
  | n + 1, view, s => do
      let r ← below 25
      let moves ←
        if r == 0 then groupMove view s
        else if r < 5 then do pure [← anything s]
        else do pure [← pick (.signed "anna" (.donate 1)) (likely view s)]
      match moves with
      | [] => history n view s
      | m :: _ =>
          let (record, view', s') := play view s m
          pure (Json.mkObj record :: (← history n view' s'))

def founders : GroupView :=
  { members := [person "anna" true, person "bruno" true, person "carla" true, person "dora" false] }

/-- One history on each line. -/
def histories : IO Unit := do
  let mut seed := 20261224
  for _ in List.range 40 do
    let (steps, next) := (history 50 founders State.empty).run seed
    seed := next
    IO.println (Json.arr steps.toArray).compress

end MoneyTraces

#eval MoneyTraces.histories

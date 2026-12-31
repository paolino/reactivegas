import Lean
import Reactivegas.Step
import KelGroups.Sovereign.Example

/-!
# Histories of the group and its money, for the program to repeat

Prints random histories of the whole model: each step is one signed action given
to `KelGroups.admitAction` with the money rules of `Reactivegas.integration`, so
members go silent and come back, decisions wait and come due, and the money is
told every happening. The program in `coordinator/` reads them back, gives each
action to the group library and to its money rules, and has to agree at every
step: recorded or refused, and with which members, admins, admins present,
accounts, cash boxes, purchases, questions, decisions and authorizations.
Random histories come first; after them the directed ones, each named by the
case it is there for.

These histories are a writer's: what the money rules refuse is not sent, so it
is in no chain. `MoneyRecorded.lean` writes the other case, where it is sent
all the same.

The one difference from `Reactivegas.written` is the identifier of a proposal: the
sequence number the generator writes in the action, not a digest.

```sh
just lean-money-histories-export
```
-/

open Lean (Json toJson)
open KelGroups (GroupState Integration)
open KelGroups.Sovereign (Action Config Ident Mutation Payload ServerKey Site
  ThresholdRule)
open KelGroups.Vote (Ballot QuestionKind Verdict ClosureCause)

namespace MoneyTraces

/-! ## The program's words -/

def tagged (t : String) (fields : List (String × Json)) : Json :=
  Json.mkObj (("t", Json.str t) :: fields)

def purchaseName (c : CollId) : String := s!"p{c}"

def targetJson : EconomicTarget → Json
  | .permission c => tagged "purchase" [("purchase", toJson (purchaseName c))]
  | .backdonation w => tagged "share" [("amount", toJson w)]
  | .sharing s => tagged "sharing"
      [("round", toJson s.round), ("fund", toJson s.fund), ("spent", toJson s.spent),
        ("left", toJson s.left)]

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
  -- As the program writes it: without "from" it is what an admin took in cash,
  -- which earlier programs had
  | .donate v => tagged "donate" [amount v, ("from", toJson "account")]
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
        , ("pending", pledges c.pending)
        -- in every purchase of the model: a program marks it on those it opens
        , ("own", toJson "accepted") ]).toArray)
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

/-! ## The group -/

def everyone : List String := ["anna", "bruno", "carla", "dora", "elio"]

/-- Identity `n` is the `n`th of `everyone`, counting from one. -/
def names (x : Ident) : String := everyone.getD (x - 1) "nobody"

def idOfName (key : String) : Ident := everyone.idxOf key + 1

/-- The server's clock skew, the one the program allows. -/
def skew : Nat := 300

/-- The money rules as the program runs them: the veto on shares refuses
nothing. A proposal is identified by the sequence number of its action. -/
def integration : Integration State AppEvent StepError :=
  { Reactivegas.integration names (fun _ _ => true)
      KelGroups.Sovereign.concrete skew with
    idOf := fun a => a.p }

def groupOf (gs : GroupState State) : KelGroups.Sovereign.Group :=
  KelGroups.groupOf integration gs.chain

/-! ## The program's words for an action -/

def ruleJson : ThresholdRule → Json
  | .atLeast n d => tagged "atLeast" [("num", toJson n), ("den", toJson d)]
  | .moreThan n d => tagged "moreThan" [("num", toJson n), ("den", toJson d)]

/-- The version of the money rules is written only when it is not the first:
a configuration without it means the first. -/
def configJson (c : Config) : Json :=
  Json.mkObj ([("silence", toJson c.silence), ("wait", toJson c.wait),
    ("threshold", ruleJson c.threshold)]
    ++ (if c.rules == 1 then [] else [("rules", toJson c.rules)]))

/-- A key as servers write theirs, ending with its number. The program's tests
sign nothing with it. -/
def keyText (k : ServerKey) : String :=
  let number := toString k
  "D" ++ String.join (List.replicate (43 - number.length) "A") ++ number

def mutationJson : Mutation → Json
  | .remove x => tagged "remove" [("member", toJson (names x))]
  | .grant x => tagged "grant" [("member", toJson (names x))]
  | .revoke x => tagged "revoke" [("member", toJson (names x))]
  | .elect x => tagged "elect" [("member", toJson (names x))]
  | .configure c => tagged "configure" [("config", configJson c)]
  -- the model's address is a number, the program's a host name
  | .move a k => tagged "move" [("to", toJson s!"host{a}"), ("key", keyText k)]
  | .accept k => tagged "accept" [("key", keyText k)]

/-- What somebody signs. -/
inductive Move where
  | group (signer : String) (payload : Payload)
  | money (signer : String) (event : AppEvent)

def Move.signer : Move → String
  | .group who _ => who
  | .money who _ => who

def Move.payload : Move → Payload
  | .group _ p => p
  | .money _ e => .app (Reactivegas.encodeEvent e)


def moveJson : Move → Json
  | .money _ e => tagged "app" [("data", eventJson e)]
  | .group _ (.genesis c k) => tagged "genesis"
      [("config", configJson c), ("server", keyText k)]
  | .group _ (.add x) => tagged "add" [("member", toJson (names x))]
  | .group _ (.propose m) => tagged "propose" [("mutation", mutationJson m)]
  | .group _ (.approve i) => tagged "approve" [("proposal", toJson s!"m{i}")]
  | .group _ (.withdraw i) => tagged "withdraw" [("proposal", toJson s!"m{i}")]
  | .group _ .leave => tagged "leave" []
  | .group _ .present => tagged "present" []
  | .group _ (.app _) => Json.null
  -- no history of the money takes a group to another server
  | .group _ (.come _ _) => Json.null
  -- nor has an admin sign what a checkpoint of it holds
  | .group _ (.vouch _ _) => Json.null

def sorted (l : List String) : List String :=
  (l.toArray.qsort (· < ·)).toList

def worldJson (gs : GroupState State) : Json :=
  let g := groupOf gs
  (stateJson gs.appFold).mergeObj (Json.mkObj
    [ ("members", toJson (sorted (g.members.map names)))
    , ("admins", toJson (sorted (g.admins.map names)))
    , ("present", toJson (sorted (g.presentAdmins.map names))) ])

/-! ## One action -/

structure World where
  gs : GroupState State
  time : Nat
  /-- The sequence number of the next action. -/
  next : Nat

def actionOf (w : World) (time : Nat) (move : Move) : Action :=
  { signer := idOfName move.signer, gid := 0, p := w.next
    payload := move.payload, prev := none, time, sig := idOfName move.signer }

/-- What the step shows, of the situations the histories are there for. -/
def situations (w : World) (action : Action) (after : Option (GroupState State))
    (move : Move) : List String :=
  let brought := KelGroups.stepped integration w.gs.chain action
  let happened := (brought.passed ++ brought.caused).map (·.change)
  match after with
  | none =>
      match move with
      | .money _ (.deposit _ v) | .money _ (.withdraw _ v) =>
          if v ≤ 0 then ["amountRefused"] else []
      | _ => []
  | some next =>
    let came (p : KelGroups.Sovereign.Change → Bool) (tag : String) :=
      if happened.any p then [tag] else []
    let departed : KelGroups.Sovereign.Change → Bool
      | .removed _ | .revoked _ => true
      | _ => false
    let decided : KelGroups.Sovereign.Change → Bool
      | .removed _ | .revoked _ | .granted _ | .configured => true
      | _ => false
    came (fun c => match c with | .wentSilent _ => true | _ => false) "silenced"
    ++ came (fun c => match c with | .cameBack _ => true | _ => false) "returned"
    ++ (if brought.passed.any (fun h => decided h.change) then ["cameDue"]
        else [])
    ++ (if decide (comuneBal w.gs.appFold < 0) then
          came departed "departureUnderNegativeFund" else [])
    ++ (if w.next != 0
          && decide ((groupOf w.gs).config.threshold
              ≠ (groupOf next).config.threshold)
        then ["thresholdChanged"] else [])
    ++ (if (next.appFold.votes.closed.drop
            w.gs.appFold.votes.closed.length).any
            (fun r => r.cause == .proposerDeparted)
        then ["proposerLeft"] else [])
    -- nothing but the return itself decides
    ++ (match move with
        | .group _ .present =>
            if w.gs.appFold.votes.closed.length
                < next.appFold.votes.closed.length
              && happened.any
                (fun c => match c with | .cameBack _ => true | _ => false)
            then ["returnDecided"] else []
        | _ => [])

/-- One move: its record, and the world after it. -/
def play (w : World) (time : Nat) (move : Move) : Json × World :=
  let action := actionOf w time move
  let after :=
    ((KelGroups.admitAction integration (fun _ => true) time w.gs action).filter
      fun r => match r.2 with
        | .applied | .changed => true
        | .refused _ | .unreadable => false).map Prod.fst
  let record := Json.mkObj
    [ ("signer", toJson move.signer), ("time", toJson time)
    , ("move", moveJson move)
    , ("state", (after.map worldJson).getD Json.null)
    , ("saw", toJson (situations w action after move)) ]
  match after with
  | some gs => (record, { gs, time, next := w.next + 1 })
  | none => (record, { w with next := w.next + 1 })

/-! ## What to try -/

def freeName (s : State) : String :=
  s!"q{s.votes.openQuestions.length + s.votes.closed.length}"

/-- Money events the rules could accept here. -/
def likely (g : KelGroups.Sovereign.Group) (s : State) : List Move :=
  let admins := g.admins.map names
  let members := g.members.map names
  let first := (g.presentAdmins.map names).headD (admins.headD "anna")
  let fresh := (List.range 4).filter
    (fun c => s.collections.all (fun x => x.id != c))
  (admins.flatMap fun a =>
      (members.filter (· != a)).flatMap fun u =>
        [.money a (.deposit u 50), .money a (.withdraw u 10)])
  ++ members.map (fun u => .money u (.donate 5))
  -- a member without the role asks, a question id is asked about again, a
  -- permission is refused unvoted, a pledge is corrected to below zero
  ++ (members.filter (fun u => !admins.contains u)).map
      (fun u => .money u (.openQuestion (freeName s) .collective))
  ++ ((s.votes.closed.map KelGroups.Vote.ClosureRecord.questionId).take 3).map
      (fun q => .money first (.openQuestion q .collective))
  ++ s.collections.map (fun c => .money c.referente (.denyPermission c.id))
  ++ (s.collections.flatMap fun c =>
      (c.pending ++ c.accepted).map
        fun p => .money c.referente (.correctPledge p.user c.id (-1)))
  -- a purchase that exists is opened again
  ++ (s.collections.flatMap fun c =>
      (admins.take 1).map fun a => .money a (.openPurchase c.id))
  ++ (admins.filter (· != first)).map
      (fun a => .money first (.transferCassa a 10))
  ++ (admins.flatMap fun a =>
      (fresh.take 1).map fun c => .money a (.openPurchase c))
  ++ (s.collections.flatMap fun c =>
      (members.filter (fun u => decide (bal s.conti u ≥ 15))).flatMap (fun u =>
        List.replicate 8 (.money u (.pledge u c.id 15)))
      ++ members.map (fun u => .money u (.pledge u c.id 15))
      ++ c.pending.flatMap (fun p =>
          List.replicate 14 (.money c.referente (.acceptPledge p.user c.id))
          ++ List.replicate 8 (.money c.referente (.refusePledge p.user c.id))
          ++ List.replicate 3 (.money p.user (.correctPledge p.user c.id 5)))
      ++ c.accepted.flatMap (fun p => List.replicate 6
          (.money c.referente (.correctPledge p.user c.id 20)))
      ++ List.replicate 3 (.money c.referente
          (.openBound (freeName s) .collective (.permission c.id)))
      ++ (if c.permitted && c.pending.isEmpty then
            List.replicate 25 (.money c.referente (.closePurchase c.id))
          else [])
      ++ [.money c.referente (.failPurchase c.id)])
  -- a purchase with a permission is closed before anything else is done to it
  ++ ((s.collections.filter (fun c => c.permitted && c.pending.isEmpty)).flatMap
      fun c => List.replicate 60 (.money c.referente (.closePurchase c.id)))
  ++ (s.votes.openQuestions.flatMap fun (q, x) =>
      (admins.flatMap fun a =>
        List.replicate (if (List.lookup q s.bindings).isSome then 10 else 2)
          (.money a (.cast q .assent))
        ++ List.replicate (if (List.lookup q s.bindings).isSome then 7 else 1)
          (.money a (.cast q .dissent)))
      ++ [.money x.proposer (.renounce q)]
      ++ (admins.filter (· != x.proposer)).map
          (fun a => .money a (.renounce q)))
  ++ [ .money first (.openBound (freeName s) .collective (.backdonation 2))
     , .money first (.openQuestion (freeName s) .collective)
     , .money first (.openQuestion (freeName s) (.permission first)) ]
  ++ (s.live.flatMap fun a => List.replicate 30 (.money first
      (match a.target, a.verdict with
      | .permission c, .positive => .grantPermission c
      | .permission c, _ => .denyPermission c
      | .backdonation w, _ => .backdonate w
      -- never asked under these rules
      | .sharing _, _ => .backdonate 0)))

/-- Amounts of zero and below, by signers who could otherwise move them. -/
def emptyAmounts (g : KelGroups.Sovereign.Group) : List Move :=
  (g.presentAdmins.map names).flatMap fun a =>
    ((g.members.map names).filter (· != a)).flatMap fun u =>
      [ .money a (.deposit u 0), .money a (.withdraw u 0)
      , .money a (.withdraw u (-5)), .money a (.deposit u (-5))
      , .money a (.donate 0), .money a (.donate (-5)) ]

def anything (s : State) : Chance Move := do
  let who ← pick "anna" everyone
  let u ← pick "anna" everyone
  let c ← below 4
  let v : Int := Int.ofNat (← below 70) - 5
  let q ← pick "q0" (freeName s :: s.votes.openQuestions.map Prod.fst
    ++ s.votes.closed.map KelGroups.Vote.ClosureRecord.questionId)
  let ballot ← pick Ballot.assent [.assent, .dissent]
  let target ← pick (EconomicTarget.permission c)
    [.permission c, .backdonation (v / 10)]
  let kind ← pick QuestionKind.collective [.collective, .permission u]
  pure (.money who (← pick (.donate v)
    [ .openPurchase c, .grantPermission c, .denyPermission c, .deposit u v
    , .withdraw u v, .transferCassa u v, .donate v, .backdonate (v / 10)
    , .pledge u c v, .acceptPledge u c, .refusePledge u c
    , .correctPledge u c v, .closePurchase c, .failPurchase c
    , .openQuestion q kind, .cast q ballot, .renounce q
    , .openBound q .collective target ]))

/-- The version of the money rules the program has. -/
def moneyVersion : Nat := 2

def rules : List ThresholdRule := [.atLeast 1 2, .moreThan 1 2, .atLeast 1 1]

def configs : List Config :=
  rules.flatMap fun t =>
    [⟨1000, 400, t, moneyVersion⟩, ⟨1500, 600, t, moneyVersion⟩, ⟨1000, 550, t, moneyVersion⟩]

/-- Changes to who is in the group and how it decides. -/
def changes (g : KelGroups.Sovereign.Group) : List Move :=
  let admins := g.admins.map names
  let outsiders := everyone.filter (fun u => !g.members.contains (idOfName u))
  let config := configs.getD (g.last % 9) ⟨1000, 400, .atLeast 1 2, moneyVersion⟩
  (admins.flatMap fun a =>
      outsiders.map (fun u => .group a (.add (idOfName u)))
      ++ g.members.flatMap (fun x =>
          [ .group a (.propose (.remove x))
          , .group a (.propose (if g.admins.contains x then .revoke x
              else .grant x)) ])
      ++ List.replicate 2 (.group a (.propose (.configure config))))
  ++ (g.members.filter (fun x => !g.admins.contains x)).flatMap (fun x =>
        g.members.map (fun y => .group (names y) (.propose (.elect x)))
        -- a member without the role tries to add
        ++ outsiders.map (fun u => .group (names x) (.add (idOfName u))))

def approvals (g : KelGroups.Sovereign.Group) : List Move :=
  g.proposals.flatMap fun p =>
    let voters := if p.mutation.isElect then g.members else g.admins
    -- an approval already given is tried again, now and then
    (voters.flatMap fun x =>
        List.replicate (if p.approvals.contains x then 1 else 6) x).map
      fun x => .group (names x) (.approve p.id)

/-- Signs of life and departures. -/
def signs (g : KelGroups.Sovereign.Group) (s : State) : List Move :=
  let silent := g.members.filter (fun x => !g.here x)
  (silent.flatMap fun x => List.replicate 4 (.group (names x) .present))
  ++ g.members.map (fun x => .group (names x) .present)
  ++ g.members.map (fun x => .group (names x) .leave)
  ++ (s.votes.openQuestions.filter (fun e =>
        g.members.contains (idOfName e.2.proposer))).flatMap
      (fun e => List.replicate 4 (.group e.2.proposer .leave))

/-! ## Histories -/

/-- Seconds to the next action: mostly little, sometimes past the wait,
rarely past the silence period. -/
def gap : Chance Nat := do
  let r ← below 100
  if r < 84 then pure (1 + (← below 60))
  else if r < 95 then pure (350 + (← below 400))
  else pure (1000 + (← below 700))

/-- The next move, by somebody who is not away. -/
def move (away : List String) (w : World) : Chance Move := do
  let g := groupOf w.gs
  let s := w.gs.appFold
  let fallback : Move := .group "anna" .present
  let here (l : List Move) := l.filter (fun m => !away.contains m.signer)
  let r ← below 100
  if r < 48 then pick fallback (here (likely g s))
  else if r < 53 then pick fallback (here (emptyAmounts g))
  else if r < 58 then anything s
  else if r < 72 then pick fallback (here (changes g))
  else if r < 90 then
    if (here (approvals g)).isEmpty then pick fallback (here (changes g))
    else pick fallback (here (approvals g))
  else pick fallback (here (signs g s))

/-- Who stays away for a while: nobody, one member or two. -/
def absence : Chance (List String) := do
  let r ← below 10
  let first ← pick "anna" everyone
  let second ← pick "bruno" everyone
  pure (if r < 4 then [] else if r < 7 then [first] else [first, second])

def history : Nat → List String → World → Chance (List Json)
  | 0, _, _ => pure []
  | n + 1, away, w => do
      let away ← if (← below 14) == 0 then absence else pure away
      let time := w.time + (← gap)
      let (record, after) := play w time (← move away w)
      pure (record :: (← history n away after))

/-- The actions that found a group of four with three admins. -/
def founding (wait : Nat) (rule : ThresholdRule) : List Move :=
  [ .group "anna" (.genesis ⟨1000, wait, rule, moneyVersion⟩ 100)
  , .group "anna" (.add 2)
  , .group "anna" (.propose (.grant 2)), .group "anna" (.approve 2)
  , .group "anna" (.add 3)
  , .group "anna" (.propose (.grant 3)), .group "bruno" (.approve 5)
  , .group "anna" (.add 4) ]

def found (wait : Nat) (rule : ThresholdRule) : List Json × World :=
  (founding wait rule).foldl
    (fun (records, w) m =>
      let (record, after) := play w (w.time + 1) m
      (records ++ [record], after))
    ([], { gs := KelGroups.emptyState integration, time := 0, next := 0 })

/-- Under more than half: an admin votes and goes silent, one other vote is too
few for the two who are left, and the return decides. Each move with the seconds
since the one before. -/
def returning : List (Nat × Move) :=
  [ (1, .money "anna" (.openQuestion "asked" .collective))
  , (1, .money "anna" (.cast "asked" .assent))
  , (600, .group "bruno" .present)
  , (1, .group "carla" .present)
  , (500, .money "bruno" (.cast "asked" .assent))
  , (1, .group "anna" .present) ]

def script (moves : List (Nat × Move)) (start : List Json × World) :
    List Json × World :=
  moves.foldl
    (fun (records, w) (seconds, m) =>
      let (record, after) := play w (w.time + seconds) m
      (records ++ [record], after))
    start

/-! ## Directed histories

Each is founded like the others, under more than half unless it says otherwise,
and is named by what it shows. A proposal is named by the sequence number of the
action that opened it; the first move after the founding is number eight. -/

structure Directed where
  shows : String
  rule : ThresholdRule := .moreThan 1 2
  /-- Each move with the seconds since the one before. -/
  moves : List (Nat × Move)

/-- The group decides about a purchase with a pledge in it; a member without the
role uses the decision, then an admin does. -/
def usedByMember (shows : String) (ballot : Ballot) (use : AppEvent) :
    Directed :=
  { shows
    moves :=
      [ (1, .money "anna" (.deposit "dora" 20))
      , (1, .money "anna" (.openPurchase 0))
      , (1, .money "dora" (.pledge "dora" 0 15))
      , (1, .money "anna" (.acceptPledge "dora" 0))
      , (1, .money "anna" (.openBound "q" .collective (.permission 0)))
      , (1, .money "anna" (.cast "q" ballot))
      , (1, .money "bruno" (.cast "q" ballot))
      , (1, .money "dora" use)
      , (1, .money "anna" use) ] }

/-- Two admins ask about a thing and give the same answer, which decides. -/
def answered (qid : String) (target : EconomicTarget) (ballot : Ballot) :
    List (Nat × Move) :=
  [ (1, .money "anna" (.openBound qid .collective target))
  , (1, .money "anna" (.cast qid ballot))
  , (1, .money "bruno" (.cast qid ballot)) ]

/-- A purchase with an accepted pledge in it, and nothing asked yet. -/
def pledged : List (Nat × Move) :=
  [ (1, .money "anna" (.deposit "dora" 20))
  , (1, .money "anna" (.openPurchase 0))
  , (1, .money "dora" (.pledge "dora" 0 15))
  , (1, .money "anna" (.acceptPledge "dora" 0)) ]

/-- A yes about the purchase and a yes about a share of 2, neither used. -/
def approved : List (Nat × Move) :=
  [ (1, .money "anna" (.deposit "dora" 50))
  , (1, .money "dora" (.donate 50)) ]
    ++ pledged
    ++ answered "q" (.permission 0) .assent
    ++ answered "s" (.backdonation 2) .assent

/-- Two of the three admins give the same answer, which does not decide where all
of them are needed. The third signs after them and so is the last to go silent.
Then nobody signs until all are silent, and the first who voted comes back: the
two who voted are all who count, and their ballots decide. -/
def returnDecides (qid : String) (target : EconomicTarget) (ballot : Ballot) :
    List (Nat × Move) :=
  [ (1, .group "bruno" .present), (1, .group "carla" .present) ]
    ++ answered qid target ballot
    ++ [ (1, .group "carla" .present)
       , (1100, .group "anna" .present) ]

/-- The purchase is under way when the move is proposed. -/
def moveAgreed : List (Nat × Move) :=
  [ (1, .group "anna" (.propose (.move 7 200)))
  , (1, .group "bruno" (.approve 12))
  , (1, .group "carla" (.approve 12)) ]

/-- Moved already: the same move is refused. -/
def moveAgain : List (Nat × Move) :=
  [ (1, .group "anna" (.propose (.move 7 200))) ]

/-- The history of a group that moves, as it is exported. -/
def movingGroup : Directed :=
  { shows := "a group that moves keeps its money"
    moves :=
      pledged ++ moveAgreed ++ moveAgain
        ++ [ (1, .money "bruno" (.deposit "carla" 5)) ] }

/-- The world after the first `n` moves of a directed history, run as the export
runs it. -/
def worldAfter (d : Directed) (n : Nat) : World :=
  (script (d.moves.take n) (found 400 d.rule)).2

/-- Who proposes to move the group, and where: the address and the key of the
server there. -/
def proposesMove : Move → Option (String × Site)
  | .group who (.propose (.move address key)) => some (who, ⟨some address, key⟩)
  | _ => none

/-- What the history of a group that moves is there for; without it, it shows
nothing. The first proposal to move passes: the group ends at that address with
no proposal open. Once it is there, the same member proposes the same address
again and is refused. The money, with an accepted pledge in it, is then what it
was before the first proposal. -/
def moveShows (d : Directed) : Bool :=
  let asked := d.moves.zipIdx.filterMap fun ((_, move), i) =>
    (proposesMove move).map (·, i)
  let last := (worldAfter d d.moves.length).gs
  match asked with
  | [] => false
  | (first, i) :: later =>
      let before := (worldAfter d i).gs
      before.appFold.collections.any (fun c => !c.accepted.isEmpty)
        && (groupOf before).place != first.2
        && (groupOf last).place == first.2
        && (groupOf last).proposals.isEmpty
        && later.any fun (again, j) =>
          let asking := (worldAfter d j).gs
          let answer := (worldAfter d (j + 1)).gs
          again == first
            && (groupOf asking).place == first.2
            && decide (answer.chain = asking.chain)
            && decide (answer.appFold = before.appFold)

#guard moveShows movingGroup

def directed : List Directed :=
  [ { shows := "nobody pledges another's money or nothing, and only the purchase's admin accepts and pays"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 20))
        , (1, .money "bruno" (.openPurchase 0))
        , (1, .money "anna" (.pledge "dora" 0 15))
        , (1, .money "dora" (.pledge "dora" 0 0))
        , (1, .money "dora" (.pledge "dora" 0 15))
        , (1, .money "anna" (.acceptPledge "dora" 0))
        , (1, .money "bruno" (.acceptPledge "dora" 0))
        , (1, .money "bruno" (.acceptPledge "carla" 0))
        , (1, .money "bruno" (.closePurchase 0)) ] }
  , { shows := "only an admin withdraws, and not their own money"
    , moves :=
        [ (1, .money "bruno" (.deposit "anna" 30))
        , (1, .money "anna" (.withdraw "anna" 10))
        , (1, .money "dora" (.withdraw "anna" 10))
        , (1, .money "dora" (.deposit "anna" 10))
        , (1, .money "bruno" (.withdraw "anna" 10)) ] }
  , { shows := "a member left alone elects themself after the whole wait"
    , moves :=
        [ (1001, .group "dora" .present)
        , (1, .group "dora" (.propose (.elect 4)))
        , (1, .group "dora" (.approve 9))
        , (699, .group "dora" .present)
        , (1, .money "dora" (.deposit "anna" 20)) ] }
  , { shows := "an admin's signature cancels an election"
    , moves :=
        [ (1001, .group "dora" .present)
        , (1, .group "dora" (.propose (.elect 4)))
        , (1, .group "dora" (.approve 9))
        , (1, .group "anna" .leave)
        , (699, .money "dora" (.deposit "bruno" 20)) ] }
  , { shows := "only an admin adds a member"
    , moves :=
        [ (1, .group "dora" (.add 5))
        , (1, .group "anna" (.add 5)) ] }
  , { shows := "an admin approves a proposal once"
    , moves :=
        [ (1, .group "anna" (.propose (.remove 4)))
        , (1, .group "bruno" (.approve 8))
        , (1, .group "bruno" (.approve 8))
        , (1, .group "carla" (.approve 8)) ] }
  , { shows := "whoever proposed withdraws it, and it starts again with no approval"
    , moves :=
        [ (1, .group "anna" (.propose (.remove 4)))
        , (1, .group "bruno" (.approve 8))
        , (1, .group "bruno" (.withdraw 8))
        , (1, .group "anna" (.withdraw 8))
        , (1, .group "carla" (.approve 8))
        , (1, .group "anna" (.propose (.remove 4)))
        , (1, .group "carla" (.approve 11))
        , (1, .group "bruno" (.approve 11)) ] }
  , { shows := "an admin is silent only after the silence period has passed"
    , moves :=
        [ (996, .group "dora" .present)
        , (1, .group "dora" .present)
        , (1, .group "dora" .present)
        , (1, .group "dora" .present)
        , (1, .group "dora" .present)
        , (1, .group "dora" .present) ] }
  , { shows := "a silent admin who loses the role loses the yes they gave"
    , moves :=
        [ (1, .money "bruno" (.openPurchase 0))
        , (1, .money "bruno" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .assent))
        , (800, .group "bruno" .present)
        , (1, .group "carla" .present)
        , (201, .group "carla" (.propose (.revoke 1)))
        , (1, .group "bruno" (.approve 13))
        , (1, .money "bruno" (.cast "q" .assent))
        , (699, .group "bruno" .present)
        , (1, .money "bruno" (.grantPermission 0))
        , (1, .money "carla" (.cast "q" .assent))
        , (1, .money "bruno" (.grantPermission 0)) ] }
  , { shows := "a changed threshold judges the open questions again"
    , moves :=
        [ (1, .money "anna" (.openPurchase 0))
        , (1, .money "anna" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .assent))
        , (1, .group "anna" (.propose (.grant 4)))
        , (1, .group "bruno" (.approve 11))
        , (1, .group "carla" (.approve 11))
        , (1, .money "dora" (.cast "q" .assent))
        , (1, .group "anna" (.propose (.configure ⟨1000, 400, .atLeast 1 2, moneyVersion⟩)))
        , (1, .group "bruno" (.approve 15))
        , (1, .group "carla" (.approve 15))
        , (1, .money "anna" (.grantPermission 0)) ] }
  , { shows := "a silence lets one admin's no decide"
    , rule := .atLeast 1 2
    , moves :=
        [ (1, .money "anna" (.openPurchase 0))
        , (1, .money "anna" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .dissent))
        , (800, .group "bruno" .present)
        , (200, .group "dora" .present)
        , (1, .money "anna" (.denyPermission 0)) ] }
  , { shows := "a purchase is not paid while a pledge is pending"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 20))
        , (1, .money "anna" (.openPurchase 0))
        , (1, .money "dora" (.pledge "dora" 0 15))
        , (1, .money "anna" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .assent))
        , (1, .money "bruno" (.cast "q" .assent))
        , (1, .money "anna" (.grantPermission 0))
        , (1, .money "anna" (.closePurchase 0)) ] }
  , { shows := "zero and negative amounts are refused"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 0))
        , (1, .money "anna" (.deposit "dora" 20))
        , (1, .money "anna" (.withdraw "dora" 0))
        , (1, .money "anna" (.withdraw "dora" (-5)))
        , (1, .money "anna" (.withdraw "dora" 10)) ] }
  , { shows := "when one admin falls silent, another's no is enough"
    , rule := .atLeast 1 2
    , moves :=
        [ (1, .money "anna" (.openPurchase 0))
        , (1, .money "anna" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .dissent))
        , (800, .group "bruno" .present)
        , (1, .group "dora" .present)
        , (196, .group "dora" .present)
        , (1, .money "anna" (.denyPermission 0)) ] }
  , { shows := "after every admin was silent, the return of one who had voted decides"
    , rule := .atLeast 1 1
    , moves :=
        (.zip [1, 1] [.money "anna" (.openPurchase 0), .money "anna" (.openPurchase 1)])
          ++ returnDecides "q" (.permission 0) .assent
          ++ returnDecides "r" (.permission 1) .dissent
          ++ returnDecides "s" (.backdonation 1) .assent
          ++ returnDecides "t" (.backdonation 2) .dissent
          ++ returnDecides "u" (.backdonation 3) .assent }
  , { shows := "a changed wait times the next decision"
    , moves :=
        [ (1, .group "anna" (.propose (.configure ⟨1000, 500, .atLeast 1 2, moneyVersion⟩)))
        , (1, .group "bruno" (.approve 8))
        , (1, .group "carla" (.approve 8))
        , (800, .group "anna" .present)
        , (1, .group "bruno" .present)
        , (200, .group "anna" (.propose (.revoke 3)))
        , (1, .group "bruno" (.approve 13))
        , (700, .group "dora" .present)
        , (100, .group "bruno" .present) ] }
  , { shows := "members leave while the common fund is negative"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 100))
        , (1, .group "anna" .leave)
        , (1, .group "dora" .leave) ] }
  , { shows := "a silent admin who loses the role has their purchase cancelled and their cash settled"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 100))
        , (1, .money "anna" (.openPurchase 0))
        , (1, .money "dora" (.pledge "dora" 0 15))
        , (800, .group "bruno" .present)
        , (1, .group "carla" .present)
        , (201, .group "carla" (.propose (.revoke 1)))
        , (1, .group "bruno" (.approve 13))
        , (700, .group "bruno" .present) ] }
  , { shows := "a share of zero or below is not put to the vote"
    , moves :=
        [ (1, .money "anna" (.openBound "share" .collective (.backdonation 0)))
        , (1, .money "anna" (.openBound "share" .collective (.backdonation (-1))))
        , (1, .money "anna" (.openBound "share" .collective (.backdonation 4))) ] }
  , { shows := "a member gives to the common fund from their own account, no more than it holds"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 20))
        , (1, .money "dora" (.donate 15))
        , (1, .money "dora" (.donate 15))
        , (1, .money "anna" (.donate 1)) ] }
  , { shows := "what the buyer pledges in their own purchase waits for nobody, and they can take it out"
    , moves :=
        [ (1, .money "anna" (.deposit "bruno" 20))
        , (1, .money "bruno" (.openPurchase 0))
        , (1, .money "bruno" (.pledge "bruno" 0 12))
        , (1, .money "bruno" (.acceptPledge "bruno" 0))
        , (1, .money "carla" (.refusePledge "bruno" 0))
        , (1, .money "bruno" (.refusePledge "bruno" 0))
        , (1, .money "bruno" (.pledge "bruno" 0 9))
        , (1, .money "bruno" (.correctPledge "bruno" 0 8)) ]
          ++ answered "q" (.permission 0) .assent
          ++ [ (1, .money "bruno" (.grantPermission 0))
             , (1, .money "bruno" (.closePurchase 0)) ] }
  , { shows := "only the voted share is paid out, by an admin, once"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 50))
  , (1, .money "dora" (.donate 50))
        , (1, .money "anna" (.openBound "s" .collective (.backdonation 2)))
        , (1, .money "bruno" (.cast "s" .assent))
        , (1, .money "carla" (.cast "s" .assent))
        , (1, .money "anna" (.backdonate 3))
        , (1, .money "dora" (.backdonate 2))
        , (1, .money "anna" (.backdonate 2)) ] }
  , { shows := "a silent admin's no goes with their role"
    , moves :=
        [ (1, .money "bruno" (.openPurchase 0))
        , (1, .money "bruno" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .dissent))
        , (800, .group "bruno" .present)
        , (1, .group "carla" .present)
        , (201, .group "carla" (.propose (.revoke 1)))
        , (1, .group "bruno" (.approve 13))
        , (1, .money "bruno" (.cast "q" .dissent))
        , (699, .group "bruno" .present)
        , (1, .money "bruno" (.denyPermission 0))
        , (1, .money "carla" (.cast "q" .dissent))
        , (1, .money "bruno" (.denyPermission 0)) ] }
  , { shows := "after the vote, only the purchase's admin pays"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 20))
        , (1, .money "anna" (.openPurchase 0))
        , (1, .money "dora" (.pledge "dora" 0 15))
        , (1, .money "anna" (.acceptPledge "dora" 0))
        , (1, .money "anna" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .assent))
        , (1, .money "bruno" (.cast "q" .assent))
        , (1, .money "anna" (.grantPermission 0))
        , (1, .money "bruno" (.closePurchase 0))
        , (1, .money "anna" (.closePurchase 0)) ] }
  , { shows := "a pledge is not corrected past what the member holds"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 20))
        , (1, .money "anna" (.openPurchase 0))
        , (1, .money "dora" (.pledge "dora" 0 15))
        , (1, .money "dora" (.correctPledge "dora" 0 30))
        , (1, .money "dora" (.correctPledge "dora" 0 20))
        , (1, .money "anna" (.acceptPledge "dora" 0))
        , (1, .money "anna" (.correctPledge "dora" 0 30)) ] }
  , { shows := "a shorter silence keeps an admin who is exactly at its end"
    , moves :=
        [ (1, .group "anna" (.propose (.grant 4)))
        , (1, .group "bruno" (.approve 8))
        , (1, .group "carla" (.approve 8))
        , (1, .group "anna" (.propose (.configure ⟨500, 400, .moreThan 1 2, moneyVersion⟩)))
        , (1, .group "bruno" (.approve 11))
        , (498, .group "dora" (.approve 11)) ] }
  , { shows := "a silent admin who is removed loses the yes they gave"
    , moves :=
        [ (1, .money "bruno" (.openPurchase 0))
        , (1, .money "bruno" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .assent))
        , (800, .group "bruno" .present)
        , (1, .group "carla" .present)
        , (201, .group "carla" (.propose (.remove 1)))
        , (1, .group "bruno" (.approve 13))
        , (1, .money "bruno" (.cast "q" .assent))
        , (699, .group "bruno" .present)
        , (1, .money "bruno" (.grantPermission 0))
        , (1, .money "carla" (.cast "q" .assent))
        , (1, .money "bruno" (.grantPermission 0)) ] }
  , { shows := "a silent admin who is removed takes their no with them"
    , moves :=
        [ (1, .money "bruno" (.openPurchase 0))
        , (1, .money "bruno" (.openBound "q" .collective (.permission 0)))
        , (1, .money "anna" (.cast "q" .dissent))
        , (800, .group "bruno" .present)
        , (1, .group "carla" .present)
        , (201, .group "carla" (.propose (.remove 1)))
        , (1, .group "bruno" (.approve 13))
        , (1, .money "bruno" (.cast "q" .dissent))
        , (699, .group "bruno" .present)
        , (1, .money "bruno" (.denyPermission 0))
        , (1, .money "carla" (.cast "q" .dissent))
        , (1, .money "bruno" (.denyPermission 0)) ] }
  , usedByMember "only an admin uses a permission the group gave"
      .assent (.grantPermission 0)
  , usedByMember "only an admin uses a permission the group refused"
      .dissent (.denyPermission 0)
  , { shows := "a later yes replaces an unused no about a purchase"
    , moves :=
        pledged
          ++ answered "q" (.permission 0) .dissent
          ++ answered "r" (.permission 0) .assent
          ++ [ (1, .money "anna" (.denyPermission 0))
             , (1, .money "anna" (.grantPermission 0))
             , (1, .money "anna" (.closePurchase 0)) ] }
  , { shows := "a later no replaces an unused yes about a purchase"
    , moves :=
        pledged
          ++ answered "q" (.permission 0) .assent
          ++ answered "r" (.permission 0) .dissent
          ++ [ (1, .money "anna" (.grantPermission 0))
             , (1, .money "anna" (.closePurchase 0))
             , (1, .money "anna" (.denyPermission 0)) ] }
  , { shows := "a question still open leaves the last answer in place"
    , moves :=
        pledged
          ++ answered "q" (.permission 0) .assent
          ++ [ (1, .money "anna" (.openBound "r" .collective (.permission 0)))
             , (1, .money "anna" (.cast "r" .dissent))
             , (1, .money "anna" (.grantPermission 0)) ] }
  , { shows := "a question asked again and withdrawn leaves the earlier yes"
    , moves :=
        approved
          ++ [ (1, .money "bruno" (.openBound "r" .collective (.permission 0)))
             , (1, .money "bruno" (.renounce "r"))
             , (1, .money "bruno" (.openBound "t" .collective (.backdonation 2)))
             , (1, .money "bruno" (.renounce "t"))
             , (1, .money "anna" (.grantPermission 0))
             , (1, .money "anna" (.backdonate 2)) ] }
  , { shows := "an admin who asks again and leaves takes nothing back"
    , moves :=
        approved
          ++ [ (1, .money "bruno" (.openBound "r" .collective (.permission 0)))
             , (1, .money "bruno" (.openBound "t" .collective (.backdonation 2)))
             , (1, .group "bruno" .leave)
             , (1, .money "anna" (.grantPermission 0))
             , (1, .money "anna" (.backdonate 2)) ] }
  , { shows := "an admin who asks again and is removed takes nothing back"
    , moves :=
        approved
          ++ [ (1, .money "bruno" (.openBound "r" .collective (.permission 0)))
             , (1, .money "bruno" (.openBound "t" .collective (.backdonation 2)))
             , (1, .group "anna" (.propose (.remove 2)))
             , (1, .group "carla" (.approve 22))
             , (1, .money "anna" (.grantPermission 0))
             , (1, .money "anna" (.backdonate 2)) ] }
  , { shows := "a question withdrawn before any vote still lets the purchase be closed"
    , moves :=
        pledged
          ++ [ (1, .money "bruno" (.openBound "r" .collective (.permission 0)))
             , (1, .money "bruno" (.renounce "r"))
             , (1, .money "anna" (.grantPermission 0))
             , (1, .money "anna" (.denyPermission 0)) ] }
  , { shows := "after a no, the buyer can still pay a purchase already ready"
    , moves :=
        pledged
          ++ answered "q" (.permission 0) .assent
          ++ [ (1, .money "anna" (.grantPermission 0)) ]
          ++ answered "r" (.permission 0) .dissent
          ++ [ (1, .money "anna" (.closePurchase 0)) ] }
  , { shows := "after a no, an admin can still cancel a purchase already ready"
    , moves :=
        pledged
          ++ answered "q" (.permission 0) .assent
          ++ [ (1, .money "anna" (.grantPermission 0)) ]
          ++ answered "r" (.permission 0) .dissent
          ++ [ (1, .money "bruno" (.denyPermission 0))
             , (1, .money "anna" (.closePurchase 0)) ] }
  , { shows := "the last answer about a share counts, and each amount has its own"
    , moves :=
        [ (1, .money "anna" (.deposit "dora" 50))
  , (1, .money "dora" (.donate 50)) ]
          ++ answered "s" (.backdonation 2) .assent
          ++ answered "t" (.backdonation 2) .dissent
          ++ answered "u" (.backdonation 3) .assent
          ++ [ (1, .money "anna" (.backdonate 2)) ]
          ++ answered "v" (.backdonation 2) .dissent
          ++ answered "w" (.backdonation 2) .assent
          ++ answered "x" (.backdonation 3) .dissent
          ++ [ (1, .money "anna" (.backdonate 3))
             , (1, .money "anna" (.backdonate 2))
             , (1, .money "anna" (.backdonate 2)) ] }
  , movingGroup ]

/-- The history, its first step carrying what it shows. -/
def told (d : Directed) : List Json :=
  match (script d.moves (found 400 d.rule)).1 with
  | first :: rest => first.mergeObj (Json.mkObj [("shows", toJson d.shows)]) :: rest
  | [] => []

/-- One history on each line. -/
def histories : IO Unit := do
  let mut seed := 20261224
  for i in List.range 75 do
    let rule := rules.getD (i % 3) (.atLeast 1 2)
    let wait := [400, 600].getD (i % 2) 400
    let (records, w) :=
      if rule == .moreThan 1 2 then script returning (found wait rule)
      else found wait rule
    let (steps, next) := (history 60 [] w).run seed
    seed := next
    IO.println (Json.arr (records ++ steps).toArray).compress
  for d in directed do
    IO.println (Json.arr (told d).toArray).compress

end MoneyTraces

#eval MoneyTraces.histories

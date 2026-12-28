import Lean
import Reactivegas.CorpusCodec

/-!
# Integrated trace producer (production step)

Emits the `reactivegas-integrated.trace` version-2 seed envelopes the economics
simulator embeds. Every step is a signed action given to `Reactivegas.written` —
the production step, kept when the action counts — so each recorded aggregate is what that
step left: the roster and responsabili kelgroups computes from the chain, and
the application state after the consequences of a membership change, hook-driven
closures without any ballot included. A removal or a change of role is a
proposal and approvals; its consequences run in the step of the approval that
carries it. With three or more admins the admin concerned has no say. Every history starts from the empty chain.
Nothing is derived from supplied views and nothing is hand-written.

Reproduce from a clean checkout with:

```sh
cd lean && lake env lean TraceDriverV1.lean
```

Each step is seeded with its expected outcome; any other outcome aborts with
its index, so a broken seed never emits a usable-looking corpus. An action that
is not admitted leaves the aggregate as it was: the next step's input is this
step's input.
Trace A is the membership journey, trace B the closure-derived permissions
(#76), trace C the closures a departure causes and the refusals (#81). Trace D
is the membership refusals and a member's own leave, trace E the sole
founder's leave that empties the group, trace F what a negative common fund
holds back and what it does not.
-/

open Lean (ToJson toJson Json)
open KelGroups (GroupState Key BaseChange Outcome)
open KelGroups.Sovereign (Payload concrete)
open Reactivegas

namespace TraceDriverV1

/-- App events in the consumer's shape: the vote constructors ride the same
app route the Lean appFold uses. -/
def jsonAppEvent : AppEvent → Json
  | .openPurchase c => Json.mkObj [("openPurchase", Json.mkObj [("c", toJson c)])]
  | .grantPermission c => Json.mkObj [("grantPermission", Json.mkObj [("c", toJson c)])]
  | .denyPermission c => Json.mkObj [("denyPermission", Json.mkObj [("c", toJson c)])]
  | .deposit u v => Json.mkObj [("deposit", Json.mkObj [("user", toJson u), ("v", toJson v)])]
  | .withdraw u v => Json.mkObj [("withdraw", Json.mkObj [("user", toJson u), ("v", toJson v)])]
  | .transferCassa f v => Json.mkObj [("transferCassa", Json.mkObj [("from_", toJson f), ("v", toJson v)])]
  | .donate v => Json.mkObj [("donate", Json.mkObj [("v", toJson v)])]
  | .backdonate w => Json.mkObj [("backdonate", Json.mkObj [("w", toJson w)])]
  | .pledge u c v => Json.mkObj [("pledge", Json.mkObj [("user", toJson u), ("c", toJson c), ("v", toJson v)])]
  | .acceptPledge u c => Json.mkObj [("acceptPledge", Json.mkObj [("user", toJson u), ("c", toJson c)])]
  | .refusePledge u c => Json.mkObj [("refusePledge", Json.mkObj [("user", toJson u), ("c", toJson c)])]
  | .correctPledge u c v => Json.mkObj [("correctPledge", Json.mkObj [("user", toJson u), ("c", toJson c), ("v", toJson v)])]
  | .closePurchase c => Json.mkObj [("closePurchase", Json.mkObj [("c", toJson c)])]
  | .failPurchase c => Json.mkObj [("failPurchase", Json.mkObj [("c", toJson c)])]
  | .openQuestion qid kind =>
      Json.mkObj [("openQuestion", Json.mkObj [("questionId", toJson qid), ("kind", toJson kind)])]
  | .cast qid ballot =>
      Json.mkObj [("cast", Json.mkObj [("questionId", toJson qid), ("ballot", toJson ballot)])]
  | .renounce qid => Json.mkObj [("renounce", Json.mkObj [("questionId", toJson qid)])]
  | .openBound qid kind target =>
      Json.mkObj [("openBound", Json.mkObj
        [("questionId", toJson qid), ("kind", toJson kind), ("target", toJson target)])]

/-- A proposal about the group, in the consumer's terms. -/
inductive Proposal where
  | remove (key : Key)
  | grant (key : Key)
  | revoke (key : Key)

/-- What a signer does, in the consumer's terms: keys, not identities. -/
inductive Ev where
  | genesis
  | add (key : Key)
  | propose (proposal : Proposal)
  /-- Approve the newest open proposal. -/
  | approve
  | leave
  | app (event : AppEvent)

def jsonProposal : Proposal → Json
  | .remove k => Json.mkObj [("remove", Json.mkObj [("key", toJson k)])]
  | .grant k => Json.mkObj [("grant", Json.mkObj [("key", toJson k)])]
  | .revoke k => Json.mkObj [("revoke", Json.mkObj [("key", toJson k)])]

def jsonEvent : Ev → Json
  | .genesis => Json.str "genesis"
  | .approve => Json.str "approve"
  | .leave => Json.str "leave"
  | .add k => Json.mkObj [("add", Json.mkObj [("key", toJson k)])]
  | .propose p => Json.mkObj [("propose", jsonProposal p)]
  | .app ae => Json.mkObj [("app", jsonAppEvent ae)]

def keys : List Key := ["anna", "bruno", "carlo", "dora", "elena"]

def mutationOf : Proposal → KelGroups.Sovereign.Mutation
  | .remove k => .remove (identityOf keys k)
  | .grant k => .grant (identityOf keys k)
  | .revoke k => .revoke (identityOf keys k)

def payloadOf : Ev → Payload
  | .genesis => .genesis Fixtures.config Fixtures.server
  | .approve => Fixtures.approveNewest
  | .leave => .leave
  | .add k => .add (identityOf keys k)
  | .propose p => .propose (mutationOf p)
  | .app ae => Fixtures.app ae

/-- The page's backdonation veto (`TOY_AUTH` in economics-simulator-core.mjs):
it refuses nothing. It supplies no provenance either — the production root
applies a backdonate only by spending a positive closure bound to its exact
share `w` — so the corpus and the page agree on every backdonate. -/
def toyAuth : BackdonateAuth := fun _ _ => true

/-- The aggregate in the consumer's shape: the roster and the responsabili
computed from the chain, and the application state. -/
def aggJson (gs : GroupState State) : Json :=
  let view := KelGroups.groupView
    (integration (Fixtures.names keys) toyAuth concrete Fixtures.skew) gs
  Json.mkObj
    [ ("members", toJson view.members)
    , ("adminKeys", toJson view.adminKeys)
    , ("presentKeys", toJson view.presentKeys)
    , ("payload", toJson gs.appFold) ]

def changeJson : BaseChange → Json
  | .memberAdded k => Json.mkObj [("memberAdded", toJson k)]
  | .memberRemoved k => Json.mkObj [("memberRemoved", toJson k)]
  | .adminGranted k => Json.mkObj [("adminGranted", toJson k)]
  | .adminRevoked k => Json.mkObj [("adminRevoked", toJson k)]
  | .wentSilent k => Json.mkObj [("wentSilent", toJson k)]
  | .cameBack k => Json.mkObj [("cameBack", toJson k)]
  | .configured => Json.str "configured"

/-- The outcome a seed expects. -/
inductive Expect where
  | applied
  /-- The action is not admitted: the group rules or the money rules refuse
  it, and nothing is recorded. -/
  | notAdmitted
  deriving DecidableEq, Repr

/-- One seeded signed action with its expected outcome. -/
abbrev Seed := Key × Ev × Expect

def actionOf (gs : GroupState State) (signer : Key) (ev : Ev) :
    KelGroups.Sovereign.Action :=
  Fixtures.actionOf (Fixtures.names keys) gs (identityOf keys signer)
    (payloadOf ev)

def step (gs : GroupState State) (signer : Key) (ev : Ev) :
    Option (GroupState State × Outcome StepError) :=
  let action := actionOf gs signer ev
  Reactivegas.written (Fixtures.names keys) toyAuth concrete Fixtures.skew
    Fixtures.hosted action.time gs action

/-- What one action changes about the group, by key and in order. -/
def changesOf (gs : GroupState State) (signer : Key) (ev : Ev) :
    List BaseChange :=
  let s := KelGroups.stepped
    (integration (Fixtures.names keys) toyAuth concrete Fixtures.skew)
    gs.chain (actionOf gs signer ev)
  (s.passed ++ s.caused).map
    (fun happening => KelGroups.keyedChange (Fixtures.names keys) happening.change)

/-- Fold seeds through the production step, recording for each its input
aggregate and what the step left. -/
def runSeeds? (gs : GroupState State) (i : Nat) :
    List Seed → Except String (List Json)
  | [] => .ok []
  | (signer, ev, expected) :: rest =>
      let applied (next : GroupState State) (changes : List BaseChange) :=
        Json.mkObj [("tag", "applied"), ("aggregate", aggJson next),
          ("changes", Json.arr (changes.map changeJson).toArray)]
      let refused :=
        Json.mkObj [("tag", "refused"), ("error", Json.str "notAdmitted")]
      let taken : Option (Expect × GroupState State × Json) :=
        match step gs signer ev with
        | some (next, .applied) => some (.applied, next, applied next [])
        | some (next, .changed) =>
            some (.applied, next, applied next (changesOf gs signer ev))
        | some (_, .refused _) => none
        | some (_, .unreadable) => none
        | none => some (.notAdmitted, gs, refused)
      match taken with
      | none => .error s!"passo {i} ({signer}): registrato un evento rifiutato"
      | some (outcome, next, result) =>
        if outcome ≠ expected then
          .error s!"passo {i} ({signer}): atteso {repr expected}, ottenuto {repr outcome}"
        else
          match runSeeds? next (i + 1) rest with
          | .ok tail =>
              .ok (Json.mkObj
                [("input", aggJson gs), ("signer", Json.str signer),
                 ("event", jsonEvent ev), ("result", result)] :: tail)
          | .error e => .error e

def ok (signer : Key) (ev : Ev) : Seed := (signer, ev, .applied)
/-- An application event the money rules refuse. -/
def no (signer : Key) (ev : Ev) : Seed := (signer, ev, .notAdmitted)
/-- An action the group rules do not admit. -/
def out (signer : Key) (ev : Ev) : Seed := (signer, ev, .notAdmitted)

/-- A proposal and the approvals that carry it. -/
def carried (proposer : Key) (proposal : Proposal) (approvers : List Key) :
    List Seed :=
  ok proposer (.propose proposal) :: approvers.map (ok · .approve)

/-- `anna` founds the group, then adds and grants each key. -/
def founding (responsabili : List Key) : List Seed :=
  ok "anna" .genesis
    :: (responsabili.foldl
          (fun (made : List Key × List Seed) k =>
            let approvers :=
              if made.1.isEmpty then ["anna"]
              else made.1.take ((made.1.length + 2) / 2)
            (made.1 ++ [k],
              made.2 ++ ok "anna" (.add k) :: carried "anna" (.grant k) approvers))
          ([], [])).2

/-- Trace A: the membership journey through the production step — admission, a
grant, a deposit, a purchase with pledges in flight, a third responsabile so the
threshold is 2, an open question at 1/2, and the removal of the
referente, carried by one approval: wind-up of their open collections, refund of every pledge, absorption
of their account into the common fund, and the hook's vote sweep closing the open
question at the new threshold without any further ballot — all inside the
transition of that approval. -/
def traceA : List Seed :=
  founding ["bruno"] ++
  [ ok "anna" (.app (.deposit "bruno" 100))
  , ok "bruno" (.app (.openPurchase 10))
  , ok "bruno" (.app (.pledge "bruno" 10 30))
  , ok "bruno" (.app (.acceptPledge "bruno" 10))
  , ok "bruno" (.app (.openPurchase 11))
  , ok "bruno" (.app (.pledge "bruno" 11 20))
  , ok "anna" (.add "elena") ] ++
  carried "anna" (.grant "elena") ["bruno"] ++
  [ ok "anna" (.app (.openQuestion "q:sconto" .collective))
  , ok "anna" (.app (.cast "q:sconto" .assent)) ] ++
  carried "anna" (.remove "bruno") ["elena"]

/-- Trace B: the economic journey with #76's closure-derived permissions,
through the production step, with two responsabili (`legacyThreshold 2 = 1`,
so one ballot closes). Every economic effect a vote decides is backed by a
closure of a question bound to its target in this history: `anna` opens
`q:permesso:7` bound to collection 7 and `q:permesso:8` bound to collection 8
(`openBound`, the signer is the proposer, the target is fixed before any
ballot); the positive closure of the first mints the authorization
`grantPermission 7` spends, the negative closure of the second the one
`denyPermission 8` spends, refunding every pledge of 8. After a donation funds
the common fund, `anna` opens `q:quota:5` bound to the per-member share 5: its
positive closure pays 5 to each member through the one `backdonate 5` it
authorizes.

Refused, each leaving the aggregate unchanged: `bruno`'s bind of `anna`'s open
`q:permesso:7` (a non-proposer bind); `anna`'s second bind of it before any
ballot (the target is fixed once); `anna`'s bind of the closed
`q:permesso:7` again (a bind after its ballot, which cannot revive the id);
the second `grantPermission 7` (the closure is spent, though the permission
is still economically grantable); `backdonate 5` while `q:quota:5` is still
open, `backdonate 7` against the closure bound to 5, the second
`backdonate 5`, and `backdonate 3` after `q:quota:3` closed negative (each
affordable from the common fund); and `grantPermission 9` after the unbound
`q:permesso:9` closed positive (a label is not a binding). With a negative
closure bound to 9 and a positive one bound to 10 both live, `grantPermission
9` and `denyPermission 10` are refused — each closure authorizes its own
target under its own verdict only — and then `grantPermission 10` and
`denyPermission 9` spend them. Then `bruno` loses the admin role on `anna`'s
proposal; their open collection 10 is wound up. -/
def traceB : List Seed :=
  founding ["bruno"] ++
  [
  ok "anna" (.app (.deposit "bruno" 50)),
  ok "bruno" (.app (.deposit "anna" 25)),
  ok "bruno" (.app (.openPurchase 7)),
  ok "bruno" (.app (.pledge "bruno" 7 20)),
  ok "bruno" (.app (.acceptPledge "bruno" 7)),
  ok "bruno" (.app (.correctPledge "bruno" 7 35)),
  ok "bruno" (.app (.correctPledge "bruno" 7 5)),
  ok "anna" (.app (.openBound "q:permesso:7" .collective (.permission 7))),
  no "bruno" (.app (.openBound "q:permesso:7" .collective (.permission 7))),
  no "anna" (.app (.openBound "q:permesso:7" .collective (.permission 7))),
  ok "anna" (.app (.cast "q:permesso:7" .assent)),
  no "anna" (.app (.openBound "q:permesso:7" .collective (.permission 7))),
  ok "anna" (.app (.grantPermission 7)),
  no "anna" (.app (.grantPermission 7)),
  ok "bruno" (.app (.closePurchase 7)),
  ok "bruno" (.app (.openPurchase 8)),
  ok "bruno" (.app (.pledge "bruno" 8 10)),
  ok "bruno" (.app (.acceptPledge "bruno" 8)),
  ok "anna" (.app (.pledge "anna" 8 15)),
  ok "anna" (.app (.openBound "q:permesso:8" .collective (.permission 8))),
  ok "bruno" (.app (.cast "q:permesso:8" .dissent)),
  ok "anna" (.app (.denyPermission 8)),
  ok "bruno" (.app (.deposit "anna" 40)),
  ok "anna" (.app (.donate 40)),
  ok "anna" (.app (.openBound "q:quota:5" .collective (.backdonation 5))),
  no "anna" (.app (.backdonate 5)),
  ok "bruno" (.app (.cast "q:quota:5" .assent)),
  no "anna" (.app (.backdonate 7)),
  ok "anna" (.app (.backdonate 5)),
  no "anna" (.app (.backdonate 5)),
  ok "anna" (.app (.openBound "q:quota:3" .collective (.backdonation 3))),
  ok "bruno" (.app (.cast "q:quota:3" .dissent)),
  no "anna" (.app (.backdonate 3)),
  ok "bruno" (.app (.openPurchase 9)),
  ok "bruno" (.app (.pledge "bruno" 9 10)),
  ok "anna" (.app (.openQuestion "q:permesso:9" .collective)),
  ok "anna" (.app (.cast "q:permesso:9" .assent)),
  no "anna" (.app (.grantPermission 9)),
  ok "bruno" (.app (.openPurchase 10)),
  ok "anna" (.app (.openBound "q:negato:9" .collective (.permission 9))),
  ok "bruno" (.app (.cast "q:negato:9" .dissent)),
  ok "anna" (.app (.openBound "q:permesso:10" .collective (.permission 10))),
  ok "anna" (.app (.cast "q:permesso:10" .assent)),
  no "anna" (.app (.grantPermission 9)),
  no "anna" (.app (.denyPermission 10)),
  ok "anna" (.app (.grantPermission 10)),
  ok "anna" (.app (.denyPermission 9))
] ++
  carried "anna" (.revoke "bruno") ["bruno"]

/-- Trace C: the V-5 lifecycle and S-12 refusals (#81) through the production
step, on the departure fixture of `Reactivegas.Lifecycle` (five
responsabili, `legacyThreshold 5 = 3`, `legacyThreshold 4 = 2`). `qc` closes by
tally in the setup, so the closure log is non-empty before any V-5 closure.
`bruno` cannot bind his own `qy` once `carlo`'s ballot is on it (#76: the
target is fixed before any ballot). `carlo`'s ballot on `dora`'s permission
question addressed to `bruno` is refused (`notDesignee`), `anna`'s renounce of
`dora`'s `qd1` is refused (`notProposer`); all three leave the aggregate
unchanged. `carlo` renounces their own `qz`: it closes `.negative`/`.renounced`
and every other open question stays as it stood. Then `dora` is removed: in
the transition of the approval that carries it, `qd1` and `qd2` close
`.negative`/`.proposerDeparted`, and `anna`'s `qx`, whose stale tally (`anna`,
`dora`) crosses the four-responsabile threshold, closes
`.positive`/`.franchiseChange`; `bruno`'s `qy` stays open. Last, `dora` is no
longer a member, so kelgroups does not admit their ballot, nor their leave. -/
def traceC : List Seed :=
  founding ["bruno", "carlo", "dora", "elena"] ++
  [
  ok "elena" (.app (.openQuestion "qc" .collective)),
  ok "bruno" (.app (.cast "qc" .dissent)),
  ok "carlo" (.app (.cast "qc" .dissent)),
  ok "elena" (.app (.cast "qc" .dissent)),
  ok "dora" (.app (.openQuestion "qd1" .collective)),
  ok "dora" (.app (.cast "qd1" .assent)),
  ok "anna" (.app (.cast "qd1" .assent)),
  ok "dora" (.app (.openQuestion "qd2" (.permission "bruno"))),
  ok "anna" (.app (.openQuestion "qx" .collective)),
  ok "anna" (.app (.cast "qx" .assent)),
  ok "dora" (.app (.cast "qx" .assent)),
  ok "bruno" (.app (.openQuestion "qy" .collective)),
  ok "carlo" (.app (.cast "qy" .dissent)),
  no "bruno" (.app (.openBound "qy" .collective (.backdonation 1))),
  no "carlo" (.app (.cast "qd2" .assent)),
  no "anna" (.app (.renounce "qd1")),
  ok "carlo" (.app (.openQuestion "qz" .collective)),
  ok "carlo" (.app (.renounce "qz"))
] ++
  carried "anna" (.remove "dora") ["bruno", "carlo"] ++
  [ no "dora" (.app (.cast "qy" .assent)),
    no "dora" .leave ]

/-- Trace D: the membership rules that refuse. `anna` is the only admin of
three members, so kelgroups admits neither her leave nor her removal nor her
revocation. It refuses an addition, a removal or a grant signed by a member who
is not an admin, a second founding, the addition of a member, the removal of a
key that is not one, a grant to a key that is not a member or already an admin,
and the revocation of a member who is not an admin. `carlo` leaves on their own
signature; then, with two admins, a revocation signed by a member who is not one
is refused. Refusals that turn on signatures, chain links or hosting are not
here, and a non-member's action is in trace C. -/
def traceD : List Seed :=
  [ ok "anna" .genesis
  , ok "anna" (.add "bruno")
  , ok "anna" (.add "carlo")
  , out "anna" .leave
  , out "anna" (.propose (.remove "anna"))
  , out "anna" (.propose (.revoke "anna"))
  , out "bruno" (.add "dora")
  , out "anna" (.add "bruno")
  , out "anna" (.propose (.grant "dora"))
  , out "anna" (.propose (.grant "anna"))
  , out "bruno" (.propose (.remove "carlo"))
  , out "anna" (.propose (.revoke "bruno"))
  , out "bruno" (.propose (.grant "carlo"))
  , out "anna" (.propose (.remove "dora"))
  , out "dora" .genesis
  , ok "carlo" .leave ] ++
  carried "anna" (.grant "bruno") ["anna"] ++
  [ ok "anna" (.add "carlo")
  , out "carlo" (.propose (.revoke "bruno")) ]

/-- Trace E: the founder alone leaves, and the group is empty. -/
def traceE : List Seed :=
  [ ok "anna" .genesis
  , ok "anna" .leave ]

/-- Trace F: a negative common fund. `anna` holds 200 in the cash box and loses
admin, so the fund pays for it. Then the fund holds nobody: `carlo` loses admin
with cash in the box and an open collection holding `dora`'s pledge, `elena`
leaves and `bruno` removes `dora`. The four refusals that stay are refused, a
donation cures the fund, and the same four are accepted. -/
def traceF : List Seed :=
  founding ["bruno", "carlo"] ++
  [ ok "anna" (.add "dora")
  , ok "anna" (.add "elena")
  , ok "anna" (.app (.deposit "bruno" 100))
  , ok "anna" (.app (.deposit "carlo" 70))
  , ok "anna" (.app (.deposit "dora" 30))
  , ok "bruno" (.app (.openPurchase 1))
  , ok "carlo" (.app (.pledge "carlo" 1 10))
  , ok "bruno" (.app (.openPurchase 2))
  , ok "bruno" (.app (.pledge "bruno" 2 5))
  , ok "bruno" (.app (.acceptPledge "bruno" 2))
  , ok "bruno" (.app (.openBound "q:permesso:2" .collective (.permission 2)))
  , ok "bruno" (.app (.cast "q:permesso:2" .assent))
  , ok "anna" (.app (.cast "q:permesso:2" .assent))
  , ok "bruno" (.app (.grantPermission 2))
  , ok "carlo" (.app (.deposit "elena" 15))
  , ok "carlo" (.app (.openPurchase 3))
  , ok "dora" (.app (.pledge "dora" 3 12)) ] ++
  carried "bruno" (.revoke "anna") ["carlo"] ++
  [ no "bruno" (.app (.withdraw "carlo" 1))
  , no "bruno" (.app (.pledge "bruno" 1 5))
  , no "bruno" (.app (.acceptPledge "carlo" 1))
  , no "bruno" (.app (.closePurchase 2))
  ] ++
  carried "bruno" (.revoke "carlo") ["carlo"] ++
  [ ok "elena" .leave ] ++
  carried "bruno" (.remove "dora") ["bruno"] ++
  [ ok "bruno" (.app (.deposit "carlo" 500))
  , ok "carlo" (.app (.donate 500))
  , ok "bruno" (.app (.withdraw "carlo" 1))
  , ok "bruno" (.app (.pledge "bruno" 1 5))
  , ok "bruno" (.app (.acceptPledge "carlo" 1))
  , ok "bruno" (.app (.closePurchase 2)) ]

/-- The traces by name, in the order they are emitted. -/
def traces : List (String × List Seed) :=
  [ ("A", traceA), ("B", traceB), ("C", traceC), ("D", traceD), ("E", traceE),
    ("F", traceF) ]

#eval do
  let env (steps : List Json) :=
    Json.mkObj [("schema", "reactivegas-integrated.trace"), ("version", (2 : Nat)),
      ("initial", aggJson Fixtures.empty), ("steps", Json.arr steps.toArray)]
  match traces.mapM (m := Except String) (fun (entry : String × List Seed) =>
      match runSeeds? Fixtures.empty 0 entry.2 with
      | .ok steps => Except.ok (entry.1, env steps)
      | .error e => Except.error s!"trace{entry.1}: {e}") with
  | .ok envelopes => IO.println (Json.mkObj envelopes).compress
  | .error dbg => throw (IO.userError s!"SEED-TRACE-OUTCOME-MISMATCH: {dbg}")

end TraceDriverV1

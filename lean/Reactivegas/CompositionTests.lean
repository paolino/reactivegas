import Reactivegas.Fixtures
import Reactivegas.Composition
import Reactivegas.CompositionRefund

/-!
# Vote-derived economic effects through the production step

Every witness runs `Reactivegas.written` on a group reached from the empty chain.
A closure is obtained only by executing `openBound`/`openQuestion`/`cast`/
`renounce` or a membership change through that step; the expected authorization
is read back from the closure record the fold emitted. A removal or a change of
role is a proposal and approvals; the consequences run in the step of the
approval that carries it. An event the money rules refuse is not admitted.

Both consumers are exercised for every row: purchase permission, bound to a
collection id, and voted backdonation, bound to the per-member share `w`.
Each row is one `#guard`, so a failing build names the row.
-/

open Reactivegas
open KelGroups.Sovereign (Action Ident Payload concrete)

namespace CompositionTests

abbrev Root := KelGroups.GroupState State

/-- What a signer does in these scenarios: an application event, a proposal about
the group, an approval of the newest open proposal, or a sign of presence. -/
inductive Ev where
  | app (event : AppEvent)
  | propose (mutation : KelGroups.Sovereign.Mutation)
  | approve
  | present

abbrev Res := Option (Root × KelGroups.Outcome StepError)

/-- An accepting backdonation callback. It must not authorize anything. -/
def acceptAuth : BackdonateAuth := fun _ _ => true

/-- A refusing backdonation callback. -/
def refuseAuth : BackdonateAuth := fun _ _ => false

def alice : KelGroups.Key := "alice"
def bob : KelGroups.Key := "bob"
def dave : KelGroups.Key := "dave"
def carol : KelGroups.Key := "carol"

/-- Identities 1 to 4 are alice, bob, dave and carol. -/
def keys : List KelGroups.Key := [alice, bob, dave, carol]

def name : Ident → KelGroups.Key := Fixtures.names keys

/-- The identity named with a key. -/
def idOf (key : KelGroups.Key) : Ident := keys.idxOf key + 1

def payloadOf : Ev → Payload
  | .app event => Fixtures.app event
  | .propose mutation => .propose mutation
  | .approve => Fixtures.approveNewest
  | .present => .present

/-- The signed action, stamped to follow the chain it meets. -/
def actionFor (gs : Root) (signer : KelGroups.Key) (e : Ev) : Action :=
  Fixtures.actionOf name gs (idOf signer) (payloadOf e)

def rootAs (auth : BackdonateAuth) (gs : Root) (signer : KelGroups.Key)
    (e : Ev) : Res :=
  Reactivegas.written name auth concrete Fixtures.skew Fixtures.hosted
    (actionFor gs signer e).time gs (actionFor gs signer e)

/-- The proposal to remove a member. -/
def removal (key : KelGroups.Key) : Ev := .propose (.remove (idOf key))

/-- The proposal to demote an admin. -/
def demotion (key : KelGroups.Key) : Ev := .propose (.revoke (idOf key))

def app (signer : KelGroups.Key) (gs : Root) (e : AppEvent) : Res :=
  rootAs acceptAuth gs signer (.app e)

/-- The view of the group a state holds. -/
def viewNow (gs : Root) : KelGroups.GroupView :=
  KelGroups.groupView (Fixtures.integrationOf name) gs

/-- The step does not admit the event. -/
def refused (res : Res) : Bool := res.isNone

def accepted : Res → Bool
  | some (_, .applied) => true
  | some (_, .changed) => true
  | _ => false

/-- Run signed events through the step; `none` as soon as one is refused. -/
def run : Option Root → List (KelGroups.Key × Ev) → Option Root
  | none, _ => none
  | some gs, [] => some gs
  | some gs, (signer, e) :: rest =>
      match rootAs acceptAuth gs signer e with
      | some (next, .applied) => run (some next) rest
      | some (next, .changed) => run (some next) rest
      | _ => none

/-- A founded group: `first` signs the genesis, adds and grants the other
admins, then adds the plain members. -/
def found (admins members : List KelGroups.Key) : Option Root :=
  let actions := Fixtures.founding 1 (admins.map idOf) (members.map idOf)
  actions.foldl
    (fun gs signed => gs.bind fun gs =>
      match Fixtures.step name gs signed.1 signed.2 with
      | some (next, .changed) => some next
      | some (next, .applied) => some next
      | _ => none)
    (some Fixtures.empty)

/-- One responsabile (`alice`) and one plain member (`bob`). -/
def founded : Option Root := found [] [bob]

/-- Two responsabili. -/
def founded2 : Option Root := found [bob] []

/-- Three responsabili: two of them carry a proposal or a question. -/
def founded3 : Option Root := found [bob, dave] []

def A (e : AppEvent) : KelGroups.Key × Ev := (alice, .app e)

/-- What `bob` signs: money for the common fund leaves a member's account. -/
def B (e : AppEvent) : KelGroups.Key × Ev := (bob, .app e)

def soleClosed (gs : Root) : Option KelGroups.Vote.ClosureRecord :=
  match gs.appFold.votes.closed with
  | [record] => some record
  | _ => none

/-- The authorization the state holds for the sole closure: exactly one, read
off the record the fold emitted, carrying the bound target. -/
def holdsSole (gs : Root) (target : EconomicTarget) : Bool :=
  match soleClosed gs with
  | some r =>
      gs.appFold.live
        == [{ questionId := r.questionId, target, verdict := r.verdict }]
  | none => false

def collectionPresent (gs : Root) (c : CollId) : Bool :=
  (findCollection gs.appFold c).isSome

def permitted (gs : Root) (c : CollId) : Bool :=
  (findCollection gs.appFold c).map (·.permitted) == some true

/-! ## Producer controls (unbound questions still close) -/

def checkProducerNegative : Bool :=
  match run founded [A (.openQuestion "q" .collective), A (.cast "q" .dissent)] with
  | some gs => (soleClosed gs).map (·.verdict) == some .negative && gs.appFold.live.isEmpty
  | none => false

def checkProducerPositive : Bool :=
  match run founded [A (.openQuestion "q" .collective), A (.cast "q" .assent)] with
  | some gs => (soleClosed gs).map (·.verdict) == some .positive && gs.appFold.live.isEmpty
  | none => false

/-! ## B-1 positive permission -/

def checkB1_positivePermits : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      (soleClosed gs).map (·.verdict) == some .positive
        && holdsSole gs (.permission 1)
        && !permitted gs 1
        && match app alice gs (.grantPermission 1) with
          | some (r, .applied) => permitted r 1 && r.appFold.live.isEmpty
          | _ => false

/-! ## B-2 no backing closure -/

def checkB2_unbackedGrantRefused : Bool :=
  match run founded [A (.openPurchase 1)] with
  | some gs => refused (app alice gs (.grantPermission 1))
  | none => false

def checkB2_unbackedDenyRefused : Bool :=
  match run founded [A (.openPurchase 1)] with
  | some gs =>
      refused (app alice gs (.denyPermission 1))
        && (denyByClosure (viewNow gs) gs.appFold 1).isNone
  | none => false

/-- Backdonation consumer: refused even when the callback accepts. -/
def checkB2_unbackedBackdonateRefused : Bool :=
  match run founded [A (.deposit bob 10000), B (.donate 10000)] with
  | some gs => refused (app alice gs (.backdonate 5))
  | none => false

/-! ## B-3 a closure record that was bound to nothing authorizes nothing -/

/-- A state holding a positive and a negative closure record, both of questions
opened without a target, over a present collection. -/
def unboundClosures : Option Root :=
  run founded
    [A (.openPurchase 1), A (.deposit bob 10000), B (.donate 10000),
     A (.openQuestion "yes" .collective), A (.cast "yes" .assent),
     A (.openQuestion "no" .collective), A (.cast "no" .dissent)]

def checkB3_fabricatedGrantRefused : Bool :=
  match unboundClosures with
  | some gs =>
      (gs.appFold.votes.closed.map (·.verdict)) == [.positive, .negative]
        && refused (app alice gs (.grantPermission 1))
        && refused (app alice gs (.denyPermission 1))
  | none => false

def checkB3_fabricatedBackdonateRefused : Bool :=
  match unboundClosures with
  | some gs => gs.appFold.live.isEmpty && refused (app alice gs (.backdonate 5))
  | none => false

/-- A production history starts from no closure, binding or authorization. -/
def checkB3_bootRejectsFabricatedOrigin : Bool :=
  match founded with
  | some gs =>
      gs.appFold.votes.closed.isEmpty && gs.appFold.live.isEmpty
        && gs.appFold.bindings.isEmpty
  | none => false

/-! ## B-4 target -/

/-- A closure bound to collection 1 does not permit collection 2; the refusal
leaves the authorization for 1 intact. -/
def checkB4_wrongCollectionRefused : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openPurchase 2),
       A (.openBound "q" .collective (.permission 1)), A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      refused (app alice gs (.grantPermission 2))
        && match app alice gs (.grantPermission 1) with
          | some (r, .applied) => permitted r 1 && !permitted r 2
          | _ => false

/-- A collection id reused after its collection left is a new collection: an
unspent authorization for the old one does not carry over. -/
def checkB4_reusedCollectionIdRefused : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .assent), A (.failPurchase 1), A (.openPurchase 1)] with
  | none => false
  | some gs =>
      gs.appFold.live.isEmpty && refused (app alice gs (.grantPermission 1))
        && match run founded
            [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
             A (.failPurchase 1), A (.openPurchase 1), A (.cast "q" .assent)] with
          | some gs' =>
              (soleClosed gs').map (·.verdict) == some .positive
                && gs'.appFold.live.isEmpty
                && refused (app alice gs' (.grantPermission 1))
          | none => false

/-! ## B-5 polarity -/

def checkB5_negativeDoesNotGrant : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .dissent)] with
  | none => false
  | some gs =>
      (soleClosed gs).map (·.verdict) == some .negative
        && holdsSole gs (.permission 1)
        && refused (app alice gs (.grantPermission 1))

def checkB5_positiveDoesNotDeny : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      refused (app alice gs (.denyPermission 1)) && (denyByClosure (viewNow gs) gs.appFold 1).isNone

/-- The negative continuation refunds both accepted and pending escrow, both
populated by production events before the closure. -/
def checkB5_negativeRefundsAllEscrow : Bool :=
  match run founded2
      [ (alice, .app (.deposit bob 20)), (bob, .app (.deposit alice 30))
      , A (.openPurchase 1), A (.pledge alice 1 7)
      , (bob, .app (.pledge bob 1 11))
      , A (.openBound "q" .collective (.permission 1)), A (.cast "q" .dissent) ] with
  | none => false
  | some gs =>
      holdsSole gs (.permission 1)
        && match app alice gs (.denyPermission 1) with
          | some (r, .applied) =>
              !collectionPresent r 1
                && bal r.appFold.conti alice == 30
                && bal r.appFold.conti bob == 20
                && r.appFold.live.isEmpty
          | _ => false

/-! ## B-6 consumption -/

/-- A spent grant cannot authorize a second one, though the collection is still
there and a second grant is otherwise eligible; nor can it authorize a deny. -/
def checkB6_grantNotReusable : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      match app alice gs (.grantPermission 1) with
      | some (r, .applied) =>
          collectionPresent r 1
            && refused (app alice r (.grantPermission 1))
            && refused (app alice r (.denyPermission 1))
      | _ => false

/-- Reusing a spent question id cannot revive its authorization: a bound
reopen is refused, and a plain reopen is the vote machine's admitted no-op
and mints nothing. -/
def checkB6_questionIdReuseNoRevive : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .assent), A (.grantPermission 1)] with
  | none => false
  | some gs =>
      refused (app alice gs (.openBound "q" .collective (.permission 1)))
        && match run (some gs) [A (.openQuestion "q" .collective)] with
          | some gs' =>
              gs'.appFold.votes == gs.appFold.votes
                && gs'.appFold.live.isEmpty
                && refused (app alice gs' (.cast "q" .assent))
                && refused (app alice gs' (.grantPermission 1))
          | none => false

/-! ## B-7 open derives nothing -/

def checkB7_openDerivesNothing : Bool :=
  match run founded
      [A (.openPurchase 1), A (.deposit bob 10000), B (.donate 10000),
       A (.openBound "qp" .collective (.permission 1)),
       A (.openBound "qb" .collective (.backdonation 5))] with
  | none => false
  | some gs =>
      gs.appFold.votes.closed.isEmpty
        && gs.appFold.live.isEmpty
        && refused (app alice gs (.grantPermission 1))
        && refused (app alice gs (.denyPermission 1))
        && refused (app alice gs (.backdonate 5))

/-! ## B-8 voted backdonation bound to `w` -/

/-- A positive closure bound to `w = 5` pays `n * w` out of the comune and
`w` to every canonical member, and is spent by it. -/
def checkB8_positiveBackdonates : Bool :=
  match run founded
      [A (.deposit bob 100), B (.donate 100), A (.openBound "q" .collective (.backdonation 5)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      holdsSole gs (.backdonation 5)
        && match app alice gs (.backdonate 5) with
          | some (r, .applied) =>
              comuneBal r.appFold == 90
                && bal r.appFold.conti alice == 5
                && bal r.appFold.conti bob == 5
                && r.appFold.live.isEmpty
          | _ => false

/-- The callback's remaining scope: it can veto a closure-authorized
backdonation, leaving the authorization unspent, and it can authorize none. -/
def checkB8_callbackVetoOnly : Bool :=
  match run founded
      [A (.deposit bob 100), B (.donate 100), A (.openBound "q" .collective (.backdonation 5)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      refused (rootAs refuseAuth gs alice (.app (.backdonate 5)))
        && accepted (rootAs acceptAuth gs alice (.app (.backdonate 5)))
        && match run founded [A (.deposit bob 100), B (.donate 100)] with
          | some bare => refused (rootAs acceptAuth bare alice (.app (.backdonate 5)))
          | none => false

/-- B-8a: a closure binding `w = 5` refuses every other share. -/
def checkB8a_wrongShareRefused : Bool :=
  match run founded
      [A (.deposit bob 10000), B (.donate 10000), A (.openBound "q" .collective (.backdonation 5)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      refused (app alice gs (.backdonate 500))
        && refused (app alice gs (.backdonate 4))
        && accepted (app alice gs (.backdonate 5))

/-- No cross-consumer use: a permission closure for collection 5 is not a
backdonation of 5, and a backdonation closure for `w = 1` is not permission
for collection 1. -/
def checkB8_crossConsumerRefused : Bool :=
  (match run founded
      [A (.deposit bob 10000), B (.donate 10000), A (.openPurchase 5),
       A (.openBound "q" .collective (.permission 5)), A (.cast "q" .assent)] with
    | some gs => refused (app alice gs (.backdonate 5))
    | none => false)
  && (match run founded
      [A (.deposit bob 10000), B (.donate 10000), A (.openPurchase 1),
       A (.openBound "q" .collective (.backdonation 1)), A (.cast "q" .assent)] with
    | some gs => refused (app alice gs (.grantPermission 1))
    | none => false)

def checkB8b_negativeNoBackdonate : Bool :=
  match run founded
      [A (.deposit bob 10000), B (.donate 10000), A (.openBound "q" .collective (.backdonation 5)),
       A (.cast "q" .dissent)] with
  | none => false
  | some gs =>
      (soleClosed gs).map (·.verdict) == some .negative
        && holdsSole gs (.backdonation 5)
        && refused (app alice gs (.backdonate 5))

/-- B-8c: a spent backdonation closure cannot pay again, though the comune
could afford it. -/
def checkB8c_backdonateNotReusable : Bool :=
  match run founded
      [A (.deposit bob 10000), B (.donate 10000), A (.openBound "q" .collective (.backdonation 5)),
       A (.cast "q" .assent)] with
  | none => false
  | some gs =>
      match app alice gs (.backdonate 5) with
      | some (r, .applied) =>
          comuneBal r.appFold ≥ 10
            && refused (app alice r (.backdonate 5))
      | _ => false

/-! ## R76-09 the target is fixed by the proposer before any ballot -/

/-- A second bind of an open id is refused, and the first target stands. -/
def checkR9_rebindRefused : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openPurchase 2),
       A (.openBound "q" .collective (.permission 1))] with
  | none => false
  | some gs =>
      refused (app alice gs (.openBound "q" .collective (.permission 2)))
        && match run (some gs) [A (.cast "q" .assent)] with
          | some gs' => holdsSole gs' (.permission 1)
              && refused (app alice gs' (.grantPermission 2))
          | none => false

/-- Binding a question that is already open — after a ballot, or by anyone
other than its proposer — is refused. -/
def checkR9_lateOrForeignBindRefused : Bool :=
  match run founded3
      [A (.openPurchase 1), A (.openQuestion "q" .collective),
       (bob, .app (.cast "q" .assent))] with
  | none => false
  | some gs =>
      (KelGroups.Vote.lookupQuestion "q" gs.appFold.votes).isSome
        && refused (app alice gs (.openBound "q" .collective (.permission 1)))
        && refused (app dave gs (.openBound "q" .collective (.permission 1)))

/-- A permission target must name a present collection; a non-responsabile
cannot open a bound question. -/
def checkR9_unboundableRefused : Bool :=
  match run founded [A (.openPurchase 1)] with
  | none => false
  | some gs =>
      refused (app alice gs (.openBound "q" .collective (.permission 9)))
        && refused (app bob gs (.openBound "q" .collective (.permission 1)))
        && accepted (app alice gs (.openBound "q" .collective (.permission 1)))

/-! ## R76-07 the negative continuation is for a no the votes decided -/

/-- A purchase of `alice`'s whose question closed without the votes deciding it:
the cause the fold recorded, a purchase that stands as it was, and no admin who
can dissolve it with that closure. Whoever opened it still can. -/
def negativeDecidesNothing (gs : Root) (cause : KelGroups.Vote.ClosureCause)
    (other : KelGroups.Key) : Bool :=
  (gs.appFold.votes.closed.map (·.cause)) == [cause]
    && collectionPresent gs 1
    && refused (app alice gs (.denyPermission 1))
    && refused (app other gs (.denyPermission 1))
    && match app alice gs (.failPurchase 1) with
      | some (r, .applied) => !collectionPresent r 1
      | _ => false

/-- The cause the fold recorded, the negative authorization it minted, and
the continuation refunding through both the interface and the root. -/
def negativeContinues (gs : Root) (cause : KelGroups.Vote.ClosureCause) : Bool :=
  (gs.appFold.votes.closed.map (·.cause)) == [cause]
    && holdsSole gs (.permission 1)
    && (match denyByClosure (viewNow gs) gs.appFold 1 with
        | some s => (findCollection s 1).isNone && s.live.isEmpty
        | none => false)
    && match app alice gs (.denyPermission 1) with
      | some (r, .applied) => !collectionPresent r 1 && r.appFold.live.isEmpty
      | _ => false

def checkR7_tallyContinues : Bool :=
  match run founded
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       A (.cast "q" .dissent)] with
  | some gs => negativeContinues gs .tally
  | none => false

def checkR7_renouncedDecidesNothing : Bool :=
  match run founded3
      [A (.openPurchase 1), (bob, .app (.openBound "q" .collective (.permission 1))),
       (bob, .app (.renounce "q"))] with
  | some gs => negativeDecidesNothing gs .renounced bob
  | none => false

/-- The proposer of a bound question is removed: the removal closes it. -/
def checkR7_proposerDepartedDecidesNothing : Bool :=
  match run founded3
      [A (.openPurchase 1), (bob, .app (.openBound "q" .collective (.permission 1))),
       (alice, removal bob), (bob, .approve), (dave, .approve)] with
  | some gs => negativeDecidesNothing gs .proposerDeparted dave
  | none => false

/-- The dissenting admin is demoted: the smaller franchise closes the question
negatively. -/
def checkR7_franchiseChangeContinues : Bool :=
  match run founded3
      [A (.openPurchase 1), A (.openBound "q" .collective (.permission 1)),
       (bob, .app (.cast "q" .dissent)), (alice, demotion bob), (bob, .approve),
       (dave, .approve)] with
  | some gs => negativeContinues gs .franchiseChange
  | none => false

/-! ## B-9 classifier (must stay) -/

def checkB9_classifier : Bool :=
  (Composition.route (.grantPermission alice 1) == .appDecided)
    && (Composition.route (.denyPermission alice 1) == .appDecided)
    && (Composition.route (.backdonate alice 5) == .appDecided)
    && (Composition.voteDerived (.grantPermission alice 1) == true)
    && (Composition.voteDerived (.donate alice 1) == false)

#guard checkProducerNegative
#guard checkProducerPositive
#guard checkB1_positivePermits
#guard checkB2_unbackedGrantRefused
#guard checkB2_unbackedDenyRefused
#guard checkB2_unbackedBackdonateRefused
#guard checkB3_fabricatedGrantRefused
#guard checkB3_fabricatedBackdonateRefused
#guard checkB3_bootRejectsFabricatedOrigin
#guard checkB4_wrongCollectionRefused
#guard checkB4_reusedCollectionIdRefused
#guard checkB5_negativeDoesNotGrant
#guard checkB5_positiveDoesNotDeny
#guard checkB5_negativeRefundsAllEscrow
#guard checkB6_grantNotReusable
#guard checkB6_questionIdReuseNoRevive
#guard checkB7_openDerivesNothing
#guard checkB8_positiveBackdonates
#guard checkB8_callbackVetoOnly
#guard checkB8a_wrongShareRefused
#guard checkB8_crossConsumerRefused
#guard checkB8b_negativeNoBackdonate
#guard checkB8c_backdonateNotReusable
#guard checkR9_rebindRefused
#guard checkR9_lateOrForeignBindRefused
#guard checkR9_unboundableRefused
#guard checkR7_tallyContinues
#guard checkR7_renouncedDecidesNothing
#guard checkR7_proposerDepartedDecidesNothing
#guard checkR7_franchiseChangeContinues
#guard checkB9_classifier


/-! ## No balance is stranded by a negative closure

Every witness runs the production step. A forced closure is obtained only by
executing `renounce` or a removal through it; the expected balances are computed
from the pledges the fixture's own collection holds, by `pledgedBy`, never typed.
After a no the votes decided, any responsabile's `denyPermission` refunds. After
a forced closure nobody's does: the collection stands, and its referente cancels
it as any other. A departing referente's collections are refunded inside the
removal.

`Transition` is the step under test: the production step, or a mutant of it. One
oracle (`strandingFree`) takes the transition as its argument; production is
accepted and each mutant is rejected by that same function. -/

open Reactivegas.Composition

/-- A step under test: the production step, or a mutant of it. -/
abbrev Transition := Root → KelGroups.Key → Ev → Res

/-- The production step. -/
def productionStep : Transition := fun gs signer e => rootAs acceptAuth gs signer e

/-- Run signed events through a transition; `none` as soon as one is refused. -/
def runWith (T : Transition) : Option Root → List (KelGroups.Key × Ev) → Option Root
  | none, _ => none
  | some gs, [] => some gs
  | some gs, (signer, e) :: rest =>
      match T gs signer e with
      | some (next, .applied) => runWith T (some next) rest
      | some (next, .changed) => runWith T (some next) rest
      | _ => none

/-- Three responsabili (`alice`, `bob`, `dave`) and one plain member (`carol`). -/
def foundedL7 : Option Root := found [bob, dave] [carol]

def AS (signer : KelGroups.Key) (e : AppEvent) : KelGroups.Key × Ev := (signer, .app e)

/-- Funding: the comune stays solvent through a departing responsabile's cassa,
and three accounts can pledge. -/
def l7Funding : List (KelGroups.Key × Ev) :=
  [ AS alice (.deposit carol 10000), AS carol (.donate 10000),
    AS bob (.deposit alice 30), AS alice (.deposit carol 20),
    AS alice (.deposit dave 30) ]

/-- Collection 1 (referente `referente`) holds accepted pledges of `alice` and
`carol` and a pending one of `dave`; collection 2 (referente `alice`) holds an
accepted pledge of `dave` and a pending one of `carol`. -/
def l7Escrow (referente : KelGroups.Key) : List (KelGroups.Key × Ev) :=
  [ AS referente (.openPurchase 1), AS alice (.openPurchase 2),
    AS alice (.pledge alice 1 7) ]
    -- one's own purchase accepts one's own pledge by itself
    ++ (if referente == alice then [] else [AS referente (.acceptPledge alice 1)]) ++
  [ AS carol (.pledge carol 1 5), AS referente (.acceptPledge carol 1),
    AS dave (.pledge dave 1 11),
    AS dave (.pledge dave 2 4), AS alice (.acceptPledge dave 2),
    AS carol (.pledge carol 2 3) ]

/-- `bob` opens the question whose closure authorizes collection 1's permission. -/
def l7Bind : List (KelGroups.Key × Ev) :=
  [AS bob (.openBound "q" .collective (.permission 1))]

def l7Renounce : KelGroups.Key × Ev := AS bob (.renounce "q")

/-- The removal of `bob`, proposed and one approval short. -/
def l7DepartPending : List (KelGroups.Key × Ev) :=
  [(alice, removal bob), (bob, .approve)]

/-- The approval by `dave`: the one action that commits the departure. -/
def l7DepartStep : KelGroups.Key × Ev := (dave, .approve)

/-- Proposer `bob` is not collection 1's referente (`alice`); `bob` renounces. -/
def l7RenounceSteps : List (KelGroups.Key × Ev) :=
  l7Funding ++ l7Escrow alice ++ l7Bind ++ [l7Renounce]

/-- Proposer `bob` is collection 1's referente. -/
def l7RenounceReferenteSteps : List (KelGroups.Key × Ev) :=
  l7Funding ++ l7Escrow bob ++ l7Bind ++ [l7Renounce]

/-- Proposer `bob` is not collection 1's referente; `bob` departs. -/
def l7DepartSteps : List (KelGroups.Key × Ev) :=
  l7Funding ++ l7Escrow alice ++ l7Bind ++ l7DepartPending ++ [l7DepartStep]

/-- Proposer `bob` is collection 1's referente: set-up up to the open question,
then the departure. -/
def l7ReferenteSetup : List (KelGroups.Key × Ev) :=
  l7Funding ++ l7Escrow bob ++ l7Bind ++ l7DepartPending

def l7ReferenteDeparts : List (KelGroups.Key × Ev) := [l7DepartStep]

/-- **Refund through the negative authorization.** After the steps, the only
closure has `cause`; collection `c` holds at least two pledgers with an accepted
and a pending pledge, and a live negative authorization for `c`; a responsabile's
`denyPermission c` through the transition removes `c`, leaves the other
collection and every authorization and binding unrelated to `c`, hands each
pledger exactly what they pledged, and conserves money. -/
def refundHolds (T : Transition) (steps : List (KelGroups.Key × Ev))
    (cause : KelGroups.Vote.ClosureCause) (c other : CollId) (denier : KelGroups.Key) :
    Bool :=
  match runWith T foundedL7 steps with
  | none => false
  | some g =>
      let s := g.appFold
      match findCollection s c, findCollection s other with
      | some col, some oth =>
          let owners := (col.accepted ++ col.pending).map (·.user)
          (s.votes.closed.map (·.cause) == [cause])
            && !col.accepted.isEmpty && !col.pending.isEmpty
            && decide (2 ≤ owners.eraseDups.length)
            && s.live.any (fun a => a.target == .permission c && a.verdict == .negative)
            && (match T g denier (.app (.denyPermission c)) with
                | some (r, .applied) =>
                    let t := r.appFold
                    (findCollection t c).isNone
                      && findCollection t other == some oth
                      && owners.all (fun u => bal t.conti u == bal s.conti u + pledgedBy col u)
                      && !(t.live.any (fun a => a.target == .permission c))
                      && !(t.bindings.any (fun b => b.2 == .permission c))
                      && sumBal t.conti + escrowSum t.collections
                        == sumBal s.conti + escrowSum s.collections
                | _ => false)
      | _, _ => false

/-- Two admins refuse collection 1: the votes decide it. -/
def l7RefusedSteps : List (KelGroups.Key × Ev) :=
  l7Funding ++ l7Escrow alice ++ l7Bind
    ++ [AS bob (.cast "q" .dissent), AS alice (.cast "q" .dissent)]

/-- **A forced closure decides nothing, and strands nothing.** After the steps,
the only closure has `cause`; collection `c` holds at least two pledgers with an
accepted and a pending pledge; no responsabile's `denyPermission c` is admitted.
Its referente, who refuses the pending pledges and cancels it, removes `c`,
leaves the other collection, hands each pledger exactly what they pledged, and
conserves money. -/
def leftToReferente (T : Transition) (steps : List (KelGroups.Key × Ev))
    (cause : KelGroups.Vote.ClosureCause) (c other : CollId)
    (deniers : List KelGroups.Key) : Bool :=
  match runWith T foundedL7 steps with
  | none => false
  | some g =>
      let s := g.appFold
      match findCollection s c, findCollection s other with
      | some col, some oth =>
          let owners := (col.accepted ++ col.pending).map (·.user)
          (s.votes.closed.map (·.cause) == [cause])
            && !col.accepted.isEmpty && !col.pending.isEmpty
            && decide (2 ≤ owners.eraseDups.length)
            && deniers.contains col.referente
            && deniers.all (fun d => refused (T g d (.app (.denyPermission c))))
            && (match runWith T (some g)
                  (col.pending.map (fun p => AS col.referente (.refusePledge p.user c))
                    ++ [AS col.referente (.failPurchase c)]) with
                | some r =>
                    let t := r.appFold
                    (findCollection t c).isNone
                      && findCollection t other == some oth
                      && owners.all (fun u => bal t.conti u == bal s.conti u + pledgedBy col u)
                      && !(t.live.any (fun a => a.target == .permission c))
                      && !(t.bindings.any (fun b => b.2 == .permission c))
                      && sumBal t.conti + escrowSum t.collections
                        == sumBal s.conti + escrowSum s.collections
                | none => false)
      | _, _ => false

/-- **Refund inside the departure.** A departing proposer who is collection
`c`'s referente takes `c` with them: it is refunded within the departure, every
pledger receives exactly what they pledged, the other collection is untouched,
no authorization or binding names `c` afterwards, and `denyPermission c` is
refused. -/
def refundedInside (T : Transition) (setup closing : List (KelGroups.Key × Ev))
    (cause : KelGroups.Vote.ClosureCause) (c other : CollId) (denier : KelGroups.Key) :
    Bool :=
  match runWith T foundedL7 setup with
  | none => false
  | some g0 =>
      let s := g0.appFold
      match findCollection s c, findCollection s other, runWith T (some g0) closing with
      | some col, some oth, some g1 =>
          let owners := (col.accepted ++ col.pending).map (·.user)
          let t := g1.appFold
          (t.votes.closed.map (·.cause) == [cause])
            && !col.accepted.isEmpty && !col.pending.isEmpty
            && decide (2 ≤ owners.eraseDups.length)
            && (findCollection t c).isNone
            && findCollection t other == some oth
            && owners.all (fun u => bal t.conti u == bal s.conti u + pledgedBy col u)
            && !(t.live.any (fun a => a.target == .permission c))
            && !(t.bindings.any (fun b => b.2 == .permission c))
            && refused (T g1 denier (.app (.denyPermission c)))
      | _, _, _ => false

/-- The oracle of the L-7 mutants: the production root is accepted by it and
each mutant of it is rejected by this same function. -/
def strandingFree (T : Transition) : Bool :=
  refundHolds T l7RefusedSteps .tally 1 2 dave
    && leftToReferente T l7RenounceSteps .renounced 1 2 [alice, bob, dave]
    && leftToReferente T l7RenounceReferenteSteps .renounced 1 2 [alice, bob, dave]
    && leftToReferente T l7DepartSteps .proposerDeparted 1 2 [alice, dave]
    && refundedInside T l7ReferenteSetup l7ReferenteDeparts .proposerDeparted 1 2 alice

def checkL7a_refusalRefunds : Bool :=
  refundHolds productionStep l7RefusedSteps .tally 1 2 dave

def checkL7a_renounceDecidesNothing : Bool :=
  leftToReferente productionStep l7RenounceSteps .renounced 1 2 [alice, bob, dave]
    && leftToReferente productionStep l7RenounceReferenteSteps .renounced 1 2 [alice, bob, dave]

def checkL7b_departureDecidesNothing : Bool :=
  leftToReferente productionStep l7DepartSteps .proposerDeparted 1 2 [alice, dave]

def checkL7b_referenteRefundedInside : Bool :=
  refundedInside productionStep l7ReferenteSetup l7ReferenteDeparts .proposerDeparted 1 2 alice

def checkL7_productionStrandsNothing : Bool := strandingFree productionStep

#guard checkL7a_refusalRefunds
#guard checkL7a_renounceDecidesNothing
#guard checkL7b_departureDecidesNothing
#guard checkL7b_referenteRefundedInside
#guard checkL7_productionStrandsNothing

/-! ### The antecedent of the no-stranding theorem is reachable -/

/-- A production history: the empty chain, the founding, then the events. -/
def l7History (events : List (KelGroups.Key × Ev)) :
    Option (Σ' g : Root,
      ProductionHistory name acceptAuth concrete Fixtures.skew g) :=
  extendHistory Fixtures.empty KelGroups.History.empty
    (Fixtures.founding 1 [2, 3] [4]
      ++ events.map (fun signed => (idOf signed.1, payloadOf signed.2)))

/-- The step closes `qid` negatively on `c`, and `c` holds an accepted and a
pending pledge afterwards. -/
def l7Closes (g : Root) (signer : KelGroups.Key) (ev : Ev) (c : CollId)
    (qid : KelGroups.Vote.QuestionId) : Bool :=
  match rootAs acceptAuth g signer ev with
  | some (next, _) =>
      closesNegativeBound g.appFold next.appFold
          (eventOf (actionFor g signer ev)) c qid
        && holdsNegativeAuth next.appFold c qid
        && (findCollection next.appFold c).any
          (fun col => !col.accepted.isEmpty && !col.pending.isEmpty)
  | none => false

set_option maxRecDepth 100000 in
/-- A renounce closure with escrow present, reached from a production
history. -/
theorem l7_renounce_reachable :
    (l7History (l7Funding ++ l7Escrow alice ++ l7Bind)).map
      (fun p => l7Closes p.1 bob (.app (.renounce "q")) 1 "q") = some true := by
  decide

set_option maxRecDepth 100000 in
/-- A departure closure with escrow present, reached from a production history,
by the step that commits the departure. -/
theorem l7_departure_reachable :
    (l7History (l7Funding ++ l7Escrow alice ++ l7Bind ++ l7DepartPending)).map
      (fun p => l7Closes p.1 dave .approve 1 "q") = some true := by
  decide

theorem l7_antecedent_of_check {events : List (KelGroups.Key × Ev)}
    {signer : KelGroups.Key} {ev : Ev} {c : CollId} {qid : KelGroups.Vote.QuestionId}
    (h : (l7History events).map (fun p => l7Closes p.1 signer ev c qid) = some true) :
    ∃ next : Root, ProductionHistory name acceptAuth concrete Fixtures.skew next
      ∧ targetPresent next.appFold (.permission c) = true
      ∧ ∃ a ∈ next.appFold.live,
          a.questionId = qid ∧ a.target = .permission c ∧ a.verdict = .negative := by
  cases hh : l7History events with
  | none => simp [hh] at h
  | some p =>
    simp only [hh, Option.map_some, Option.some.injEq] at h
    unfold l7Closes at h
    split at h
    · next next out hres =>
      simp only [Bool.and_eq_true] at h
      obtain ⟨⟨hcloses, hauth⟩, _⟩ := h
      refine ⟨next, .admit p.2 Fixtures.hosted _ _ (written_is_apply hres), ?_,
        holdsNegativeAuth_iff.mp hauth⟩
      simp only [closesNegativeBound, Bool.and_eq_true] at hcloses
      exact hcloses.1.2
    · exact Bool.noConfusion h

/-- The no-stranding conclusion holds, non-vacuously, in a named production
history whose renounce closure leaves escrow in collection 1. -/
theorem l7_renounce_no_stranding :
    ∃ gsN : Root, ProductionHistory name acceptAuth concrete Fixtures.skew gsN
      ∧ targetPresent gsN.appFold (.permission 1) = true
      ∧ ∃ a ∈ gsN.appFold.live,
          a.questionId = "q" ∧ a.target = .permission 1 ∧ a.verdict = .negative := by
  obtain ⟨g, hist, hpres, a, ha, hq, ht, hv⟩ :=
    l7_antecedent_of_check l7_renounce_reachable
  obtain ⟨hh, hp, hl⟩ := noStranding_of_history hist ha hv ht hpres (steps := []) rfl
  exact ⟨g, hh, hp, a, hl, hq, ht, hv⟩

theorem l7_departure_no_stranding :
    ∃ gsN : Root, ProductionHistory name acceptAuth concrete Fixtures.skew gsN
      ∧ targetPresent gsN.appFold (.permission 1) = true
      ∧ ∃ a ∈ gsN.appFold.live,
          a.questionId = "q" ∧ a.target = .permission 1 ∧ a.verdict = .negative := by
  obtain ⟨g, hist, hpres, a, ha, hq, ht, hv⟩ :=
    l7_antecedent_of_check l7_departure_reachable
  obtain ⟨hh, hp, hl⟩ := noStranding_of_history hist ha hv ht hpres (steps := []) rfl
  exact ⟨g, hh, hp, a, hl, hq, ht, hv⟩

/-- The steps of a continuation from a state, each stamped to follow the chain the
production step leaves before it. -/
def held : Root → List (KelGroups.Key × Ev) → List ((Ident → Bool) × Nat × Action)
  | _, [] => []
  | g, (signer, e) :: rest =>
      (Fixtures.hosted, (actionFor g signer e).time, actionFor g signer e)
        :: held (match productionStep g signer e with
            | some (next, _) => next
            | none => g) rest

/-- The continuation guard can fail: unrelated steps keep the authorization; a
spend, and a step that removes the collection (after the steps that make it
removable succeed), end the continuation. -/
def checkL7c_continuationGuards : Bool :=
  match runWith productionStep foundedL7 l7RefusedSteps with
  | none => false
  | some g =>
      (runHolding name acceptAuth concrete Fixtures.skew 1 g
          (held g [AS alice (.deposit carol 5), AS carol (.donate 5), AS dave (.deposit carol 1)])).isSome
        && (runHolding name acceptAuth concrete Fixtures.skew 1 g
            (held g [AS dave (.denyPermission 1)])).isNone
        && (runWith productionStep (some g)
            [AS alice (.refusePledge dave 1), AS alice (.failPurchase 1)]).isSome
        && (runHolding name acceptAuth concrete Fixtures.skew 1 g
            (held g
              [AS alice (.refusePledge dave 1), AS alice (.failPurchase 1)])).isNone

#guard checkL7c_continuationGuards

/-! ### A later answer about the same thing replaces an unused earlier one -/

/-- Collection 1 with pledges, and no question about it yet. -/
def beforeAsking : List (KelGroups.Key × Ev) := l7Funding ++ l7Escrow alice

/-- Ask about `target` and have two admins refuse. -/
def answeredNo (qid : KelGroups.Vote.QuestionId) (target : EconomicTarget) :
    List (KelGroups.Key × Ev) :=
  [ AS bob (.openBound qid .collective target), AS bob (.cast qid .dissent),
    AS alice (.cast qid .dissent) ]

/-- Ask about `target` and have two admins agree. -/
def answeredYes (qid : KelGroups.Vote.QuestionId) (target : EconomicTarget) :
    List (KelGroups.Key × Ev) :=
  [ AS bob (.openBound qid .collective target), AS bob (.cast qid .assent),
    AS alice (.cast qid .assent) ]

/-- After `asked`, whether the event is applied. -/
def appliedAfter (asked : List (KelGroups.Key × Ev)) (e : AppEvent) : Bool :=
  (runWith productionStep foundedL7 (beforeAsking ++ asked)).isSome
    && (runWith productionStep foundedL7
      (beforeAsking ++ asked ++ [AS alice e])).isSome

/-- No, then yes: the purchase can be made ready and can no longer be
cancelled. Yes, then no: the reverse. A question still open changes nothing. -/
def checkLatestPermission : Bool :=
  let one : EconomicTarget := .permission 1
  appliedAfter (answeredNo "q" one) (.denyPermission 1)
    && appliedAfter (answeredNo "q" one ++ answeredYes "r" one) (.grantPermission 1)
    && !(appliedAfter (answeredNo "q" one ++ answeredYes "r" one) (.denyPermission 1))
    && appliedAfter (answeredYes "q" one) (.grantPermission 1)
    && appliedAfter (answeredYes "q" one ++ answeredNo "r" one) (.denyPermission 1)
    && !(appliedAfter (answeredYes "q" one ++ answeredNo "r" one) (.grantPermission 1))
    && appliedAfter (answeredYes "q" one ++ [AS bob (.openBound "r" .collective one)])
      (.grantPermission 1)

#guard checkLatestPermission

/-- The same for an equal share of one amount; another amount is another
thing. -/
def checkLatestShare : Bool :=
  let ten : EconomicTarget := .backdonation 10
  appliedAfter (answeredYes "q" ten) (.backdonate 10)
    && !(appliedAfter (answeredYes "q" ten ++ answeredNo "r" ten) (.backdonate 10))
    && appliedAfter (answeredNo "q" ten ++ answeredYes "r" ten) (.backdonate 10)
    && appliedAfter (answeredYes "q" ten ++ answeredNo "r" (.backdonation 20))
      (.backdonate 10)
    && !(appliedAfter (answeredYes "q" ten ++ answeredYes "r" ten
      ++ [AS alice (.backdonate 10)]) (.backdonate 10))

#guard checkLatestShare

/-- Ask about `target` and take the question back before anyone votes. -/
def withdrawn (qid : KelGroups.Vote.QuestionId) (target : EconomicTarget) :
    List (KelGroups.Key × Ev) :=
  [AS bob (.openBound qid .collective target), AS bob (.renounce qid)]

/-- Ask about `target` and remove the asker before anyone votes. -/
def askerRemoved (qid : KelGroups.Vote.QuestionId) (target : EconomicTarget) :
    List (KelGroups.Key × Ev) :=
  [AS bob (.openBound qid .collective target)] ++ l7DepartPending ++ [l7DepartStep]

/-- A question nobody voted on takes nothing back and decides nothing: withdrawn,
or its asker removed, the earlier answer stays usable, and with no earlier one
nobody dissolves the collection. -/
def checkUnvotedKeeps : Bool :=
  [withdrawn, askerRemoved].all fun unvoted =>
    let one : EconomicTarget := .permission 1
    let ten : EconomicTarget := .backdonation 10
    appliedAfter (answeredYes "q" one ++ unvoted "r" one) (.grantPermission 1)
      && !(appliedAfter (answeredYes "q" one ++ unvoted "r" one) (.denyPermission 1))
      && appliedAfter (answeredNo "q" one ++ unvoted "r" one) (.denyPermission 1)
      && !(appliedAfter (unvoted "r" one) (.denyPermission 1))
      && appliedAfter (answeredYes "q" ten ++ unvoted "r" ten) (.backdonate 10)
      && !(appliedAfter (unvoted "q" ten) (.backdonate 10))

#guard checkUnvotedKeeps

/-- Another question about the collection that is asked keeps the unused
refusal; one that closes ends the continuation. -/
def checkL7c_replacementEndsContinuation : Bool :=
  match runWith productionStep foundedL7 l7RenounceSteps with
  | none => false
  | some g =>
      (runHolding name acceptAuth concrete Fixtures.skew 1 g
          (held g [AS bob (.openBound "r" .collective (.permission 1))])).isSome
        && (runWith productionStep (some g) (answeredYes "r" (.permission 1))).isSome
        && (runHolding name acceptAuth concrete Fixtures.skew 1 g
            (held g (answeredYes "r" (.permission 1)))).isNone

#guard checkL7c_replacementEndsContinuation


/-! ### Mutants of the L-7 refund

Mutation-only definitions: no production definition uses them. Each is the
production root with one edit, run through the same oracle `strandingFree` that
accepts production, and each is rejected by it. -/

/-- Mutation-only (M-MINT): a closure by renounce or by the proposer's departure
mints no authorization, so a bound permission question closed that way leaves no
trace among the answers. -/
def mintsNothingForV5 : Transition := fun gs signer e =>
  (productionStep gs signer e).map fun (next, out) =>
    let s := next.appFold
    ({ next with appFold := { s with
      live := s.live.filter (fun a => !(s.votes.closed.any (fun rcd =>
        rcd.questionId == a.questionId
          && (rcd.cause == .renounced || rcd.cause == .proposerDeparted)))) } }, out)

/-- Mutation-only (M-FORCED): a closure by renounce or by the proposer's departure
is as good as a no of the votes, so whoever asked and took it back dissolves the
collection of another. -/
def forcedDissolves : Transition := fun gs signer e =>
  match productionStep gs signer e, e with
  | some (r, .applied), _ => some (r, .applied)
  | res, .app (.denyPermission c) =>
      match denyByClosure (viewNow gs) gs.appFold c with
      | some s => some ({ gs with appFold := s }, .applied)
      | none => res
  | res, _ => res

/-- Mutation-only (M-REFUND): `denyPermission` under the authorization dissolves
the collection but leaves its first pledge unrefunded. -/
def denyLeavesPledge : Transition := fun gs signer e =>
  match productionStep gs signer e, e with
  | some (r, .applied), .app (.denyPermission c) =>
      match findCollection gs.appFold c with
      | some col =>
          match col.accepted ++ col.pending with
          | p :: _ =>
              some ({ r with appFold := { r.appFold with
                conti := bump r.appFold.conti p.user (-p.amount) } }, .applied)
          | [] => some (r, .applied)
      | none => some (r, .applied)
  | res, _ => res

/-- The mutants execute: the mutated run reaches the very closure the production
run reaches, and differs from it only in the edited effect. -/
def checkL7_mutantsExecute : Bool :=
  match runWith productionStep foundedL7 l7RenounceSteps,
      runWith mintsNothingForV5 foundedL7 l7RenounceSteps,
      runWith productionStep foundedL7 l7DepartSteps,
      runWith mintsNothingForV5 foundedL7 l7DepartSteps,
      runWith productionStep foundedL7 l7RefusedSteps with
  | some pr, some mr, some pd, some md, some pv =>
      pr.appFold.votes == mr.appFold.votes && pd.appFold.votes == md.appFold.votes
        && pr.appFold.live.any (fun a => a.target == .permission 1)
        && pd.appFold.live.any (fun a => a.target == .permission 1)
        && mr.appFold.live.isEmpty && md.appFold.live.isEmpty
        && refused (productionStep pr dave (.app (.denyPermission 1)))
        && (match forcedDissolves pr dave (.app (.denyPermission 1)) with
          | some (taken, .applied) => (findCollection taken.appFold 1).isNone
          | _ => false)
        && (match findCollection pv.appFold 1,
            productionStep pv dave (.app (.denyPermission 1)),
            denyLeavesPledge pv dave (.app (.denyPermission 1)) with
          | some col, some (good, .applied), some (bad, .applied) =>
              match col.accepted ++ col.pending with
              | q :: _ =>
                  (findCollection bad.appFold 1).isNone
                    && bal bad.appFold.conti q.user + q.amount
                      == bal good.appFold.conti q.user
              | [] => false
          | _, _, _ => false)
  | _, _, _, _, _ => false

def checkL7_forcedMutantRejected : Bool :=
  !(strandingFree forcedDissolves)
    && refundHolds forcedDissolves l7RefusedSteps .tally 1 2 dave
    && !(leftToReferente forcedDissolves l7RenounceSteps .renounced 1 2 [alice, bob, dave])
    && !(leftToReferente forcedDissolves l7DepartSteps .proposerDeparted 1 2 [alice, dave])

def checkL7_refundMutantRejected : Bool :=
  !(strandingFree denyLeavesPledge)
    && !(refundHolds denyLeavesPledge l7RefusedSteps .tally 1 2 dave)

set_option maxRecDepth 100000 in
theorem l7_production_strands_nothing : strandingFree productionStep = true := by decide

set_option maxRecDepth 100000 in
theorem l7_mutants_execute : checkL7_mutantsExecute = true := by decide

set_option maxRecDepth 100000 in
theorem l7_forced_mutant_rejected : checkL7_forcedMutantRejected = true := by decide

set_option maxRecDepth 100000 in
theorem l7_refund_mutant_rejected : checkL7_refundMutantRejected = true := by decide

/-- The no-stranding predicate on a named history: collection `c` is present and
the payload holds the negative authorization carrying `qid` (`holdsNegativeAuth`,
the Bool form of the conclusion of `noStranding_of_history`). -/
def strandsNothing (T : Transition) (steps : List (KelGroups.Key × Ev)) (c : CollId)
    (qid : KelGroups.Vote.QuestionId) : Bool :=
  match runWith T foundedL7 steps with
  | some g => targetPresent g.appFold (.permission c) && holdsNegativeAuth g.appFold c qid
  | none => false

/-- M-MINT falsifies the predicate on both named histories; production satisfies it. -/
def checkL7c_predicateOnMintMutant : Bool :=
  strandsNothing productionStep l7RenounceSteps 1 "q"
    && strandsNothing productionStep l7DepartSteps 1 "q"
    && !(strandsNothing mintsNothingForV5 l7RenounceSteps 1 "q")
    && !(strandsNothing mintsNothingForV5 l7DepartSteps 1 "q")

set_option maxRecDepth 100000 in
theorem l7c_predicate_on_mint_mutant : checkL7c_predicateOnMintMutant = true := by decide

/-! ## Pledge sovereignty (issue #69)

A member pledges for themselves; while the pledge is pending its owner raises,
lowers or withdraws it (a zero correction removes the row); once the referente
has accepted it only the referente corrects it. Every witness runs the root
transition under test `T`: production, or a mutant of it. Each row is one Bool
oracle taking `T`; production is accepted by it and the mutants named in the
rows are rejected by the same function. Every set-up step is itself run through
`T`, every refusal is an event that is not admitted while its signer can
still act, and every expected balance is read off the pre-state the fold produced.
-/

/-- `alice` is the only responsabile and the referente of collection 1; `bob`
and `carol` are plain members. -/
def p69Boot : Option Root := found [] [bob, carol]

/-- Funding through legitimate deposits: `bob` and `carol` hold credit. -/
def p69Fund : List (KelGroups.Key × Ev) :=
  [ AS alice (.deposit bob 10000), AS bob (.donate 10000),
    AS alice (.deposit bob 50), AS alice (.deposit carol 50) ]

/-- Collection 1 is open. -/
def p69Open : List (KelGroups.Key × Ev) := p69Fund ++ [AS alice (.openPurchase 1)]

/-- Two members hold pending pledges of their own in collection 1. -/
def p69Pending2 : List (KelGroups.Key × Ev) :=
  p69Open ++ [AS bob (.pledge bob 1 20), AS carol (.pledge carol 1 7)]

/-- Collection 1 is permitted, through the vote, and two members hold pending
pledges in it. -/
def p69PermittedPending2 : List (KelGroups.Key × Ev) :=
  p69Open
    ++ [ AS alice (.openBound "q" .collective (.permission 1)), AS alice (.cast "q" .assent)
       , AS alice (.grantPermission 1) ]
    ++ [AS bob (.pledge bob 1 20), AS carol (.pledge carol 1 7)]

def p69Col (g : Root) (c : CollId) : Option Collection := findCollection g.appFold c

def p69Pending (g : Root) (c : CollId) (u : KelGroups.Key) : Option Int :=
  (p69Col g c).bind fun col => (col.pending.find? (·.user == u)).map (·.amount)

def p69Accepted (g : Root) (c : CollId) (u : KelGroups.Key) : Option Int :=
  (p69Col g c).bind fun col => (col.accepted.find? (·.user == u)).map (·.amount)

def p69Conti (g : Root) (u : KelGroups.Key) : Int := bal g.appFold.conti u

/-- Credit plus escrow: a pledge moves money between the two and mints none. -/
def p69Money (g : Root) : Int :=
  sumBal g.appFold.conti + escrowSum g.appFold.collections

/-- One signed application event through `T`; `none` on a refusal. -/
def p69Step (T : Transition) (g : Root) (signer : KelGroups.Key) (e : AppEvent) :
    Option Root :=
  match T g signer (.app e) with
  | some (next, .applied) => some next
  | _ => none

/-- The step does not admit the event, though the same signer can still act. -/
def p69Refused (T : Transition) (g : Root) (signer : KelGroups.Key) (e : AppEvent) : Bool :=
  refused (T g signer (.app e)) && (productionStep g signer .present).isSome

/-- The pre-state of a row: its history run through `T`. -/
def p69At (T : Transition) (steps : List (KelGroups.Key × Ev)) : Option Root :=
  runWith T p69Boot steps

/-- J-CREATE: a plain member pledges for themselves; the pledge is pending, the
credit becomes escrow, and nobody else's row or balance moves. -/
def jCreate (T : Transition) : Bool :=
  match p69At T p69Open with
  | none => false
  | some pre =>
      match p69Step T pre bob (.pledge bob 1 20) with
      | none => false
      | some post =>
          p69Pending pre 1 bob == none && 20 ≤ p69Conti pre bob
            && p69Pending post 1 bob == some 20 && p69Accepted post 1 bob == none
            && p69Conti post bob == p69Conti pre bob - 20
            && p69Conti post carol == p69Conti pre carol
            && p69Money post == p69Money pre

/-- A correction of a pending pledge by its owner, from two pending pledges:
accepted, the owner's row is `expect`, the difference settles in their credit,
no accepted row appears, the other member's row is untouched. -/
def p69OwnCorrection (T : Transition) (v' : Int) (expect : Option Int) : Bool :=
  match p69At T p69Pending2 with
  | none => false
  | some pre =>
      match p69Pending pre 1 bob with
      | none => false
      | some v =>
          match p69Step T pre bob (.correctPledge bob 1 v') with
          | none => false
          | some post =>
              p69Accepted pre 1 bob == none
                && p69Pending post 1 bob == expect && p69Accepted post 1 bob == none
                && (p69Col post 1).map (·.accepted) == (p69Col pre 1).map (·.accepted)
                && p69Conti post bob == p69Conti pre bob + (v - v')
                && p69Pending post 1 carol == p69Pending pre 1 carol
                && p69Money post == p69Money pre

/-- J-RAISE. -/
def jRaise (T : Transition) : Bool := p69OwnCorrection T 35 (some 35)

/-- J-LOWER. -/
def jLower (T : Transition) : Bool := p69OwnCorrection T 5 (some 5)

/-- J-WITHDRAW: the owner has no row left in the collection, pending or accepted,
and the whole pledge is back in their credit. -/
def jWithdraw (T : Transition) : Bool :=
  p69OwnCorrection T 0 none
    && match p69At T p69Pending2 with
      | none => false
      | some pre =>
          match p69Step T pre bob (.correctPledge bob 1 0) with
          | none => false
          | some post =>
              match p69Col post 1 with
              | some col =>
                  !(col.pending.any (·.user == bob)) && !(col.accepted.any (·.user == bob))
                    && p69Conti post bob == p69Conti pre bob + (p69Pending pre 1 bob).getD 0
              | none => false

/-- J-UNBLOCK, both legs: from a permitted collection, the referente's close is
refused while a pending pledge stands; once the last one is withdrawn it
succeeds; with another pending pledge left it is still refused. -/
def jUnblock (T : Transition) : Bool :=
  match p69At T p69PermittedPending2 with
  | none => false
  | some pre =>
      (p69Col pre 1).map (·.permitted) == some true
        && p69Refused T pre alice (.closePurchase 1)
        && match p69Step T pre carol (.correctPledge carol 1 0) with
          | none => false
          | some g1 =>
              -- bob's pledge is the last one pending
              p69Pending g1 1 bob == some 20 && p69Pending g1 1 carol == none
                && p69Refused T g1 alice (.closePurchase 1)
                && match p69Step T g1 bob (.correctPledge bob 1 0) with
                  | none => false
                  | some g2 =>
                      (p69Col g2 1).map (·.pending.isEmpty) == some true
                        && match p69Step T g2 alice (.closePurchase 1) with
                          | some g3 => (p69Col g3 1).isNone
                          | none => false

/-- J-SWITCH: once the referente has accepted the pledge its owner can no longer
touch it, by raising, lowering or withdrawing; the referente's correction has
the base effect, a zero correction keeping an accepted row. -/
def jSwitch (T : Transition) : Bool :=
  match p69At T p69Pending2 with
  | none => false
  | some pre =>
      match p69Step T pre alice (.acceptPledge bob 1) with
      | none => false
      | some g1 =>
          match p69Accepted g1 1 bob with
          | none => false
          | some v =>
              p69Pending g1 1 bob == none
                && p69Refused T g1 bob (.correctPledge bob 1 (v + 1))
                && p69Refused T g1 bob (.correctPledge bob 1 (v - 1))
                && p69Refused T g1 bob (.correctPledge bob 1 0)
                && (match p69Step T g1 alice (.correctPledge bob 1 (v + 3)) with
                    | some post =>
                        p69Accepted post 1 bob == some (v + 3) && p69Pending post 1 bob == none
                          && p69Conti post bob == p69Conti g1 bob + (v - (v + 3))
                          && p69Money post == p69Money g1
                    | none => false)
                && (match p69Step T g1 alice (.correctPledge bob 1 0) with
                    | some post =>
                        p69Accepted post 1 bob == some 0
                          && p69Conti post bob == p69Conti g1 bob + v
                    | none => false)

/-- R-IMPERSONATE, three legs, each beside the control that the same event signed
by the owner is accepted from the same state. -/
def rImpersonate (T : Transition) : Bool :=
  match p69At T p69Open, p69At T p69Pending2 with
  | some opened, some pre =>
      -- a responsabile pledges for another member
      p69Refused T opened alice (.pledge bob 1 20)
        && (p69Step T opened bob (.pledge bob 1 20)).isSome
        -- another member corrects
        && p69Refused T pre carol (.correctPledge bob 1 5)
        && p69Refused T pre carol (.correctPledge bob 1 0)
        -- the referente corrects a pending pledge
        && p69Refused T pre alice (.correctPledge bob 1 5)
        && p69Refused T pre alice (.correctPledge bob 1 0)
        && (p69Step T pre bob (.correctPledge bob 1 5)).isSome
        && (p69Step T pre bob (.correctPledge bob 1 0)).isSome
  | _, _ => false

/-- R-UNAFFORD: the owner raises a pending pledge by their whole credit and is
accepted, by one more and is refused; likewise a first pledge. -/
def rUnafford (T : Transition) : Bool :=
  match p69At T p69Open, p69At T p69Pending2 with
  | some opened, some pre =>
      match p69Pending pre 1 bob with
      | none => false
      | some v =>
          let c := p69Conti pre bob
          decide (0 < c)
            && p69Refused T pre bob (.correctPledge bob 1 (v + c + 1))
            && (match p69Step T pre bob (.correctPledge bob 1 (v + c)) with
                | some post => p69Conti post bob == 0
                | none => false)
            && p69Refused T opened bob (.pledge bob 1 (p69Conti opened bob + 1))
            && (p69Step T opened bob (.pledge bob 1 (p69Conti opened bob))).isSome
  | _, _ => false

/-- R-NEGATIVE: a first pledge of zero or less, and a pending correction below
zero, are refused; the neighbouring positive pledge and the zero correction are
accepted from the same states. -/
def rNegative (T : Transition) : Bool :=
  match p69At T p69Open, p69At T p69Pending2 with
  | some opened, some pre =>
      p69Refused T opened bob (.pledge bob 1 0)
        && p69Refused T opened bob (.pledge bob 1 (-5))
        && (p69Step T opened bob (.pledge bob 1 1)).isSome
        && p69Refused T pre bob (.correctPledge bob 1 (-1))
        && (p69Step T pre bob (.correctPledge bob 1 0)).isSome
  | _, _ => false

/-- Every row. -/
def p69Sovereign (T : Transition) : Bool :=
  jCreate T && jRaise T && jLower T && jWithdraw T && jUnblock T && jSwitch T
    && rImpersonate T && rUnafford T && rNegative T

#guard jCreate productionStep
#guard jRaise productionStep
#guard jLower productionStep
#guard jWithdraw productionStep
#guard jUnblock productionStep
#guard jSwitch productionStep
#guard rImpersonate productionStep
#guard rUnafford productionStep
#guard rNegative productionStep

/-! ### Mutants of the pledge guards

Mutation-only definitions: no production definition uses them. Each is the
production root with one guard of the ruled change undone, run through the same
oracle that accepts production, and each is rejected by it. -/

def p69IsResponsabile (g : Root) (k : KelGroups.Key) : Bool :=
  isResponsabile (KelGroups.groupView (Fixtures.integrationOf name) g) k

/-- Edit one collection of an applied result. -/
def p69Edit (c : CollId) (f : Collection → Collection) : Res → Res
  | some (r, .applied) => some ({ r with appFold :=
      { r.appFold with collections :=
          r.appFold.collections.map (fun col => if col.id == c then f col else col) } },
      .applied)
  | res => res

/-- Add `d` to a member's credit in a state. -/
def p69Credit (g : Root) (u : KelGroups.Key) (d : Int) : Root :=
  { g with appFold := { g.appFold with conti := bump g.appFold.conti u d } }

/-- The pending-regime correction of `u`: no accepted row, a pending one. -/
def p69PendingRegime (g : Root) (c : CollId) (u : KelGroups.Key) : Option Int :=
  if (p69Accepted g c u).isSome then none else p69Pending g c u

/-- Mutation-only (M-RESP): `pledge` keeps the responsabile guard: a responsabile
pledges in anyone's name, and a plain member cannot pledge. -/
def mResp : Transition := fun g signer e =>
  match e with
  | .app (.pledge u _ _) =>
      if p69IsResponsabile g signer then productionStep g u e else none
  | _ => productionStep g signer e

/-- Mutation-only (M-PEND-OFF): a correction still reads only the accepted row. -/
def mPendOff : Transition := fun g signer e =>
  match e with
  | .app (.correctPledge u c _) =>
      if (p69Accepted g c u).isSome then productionStep g signer e else none
  | _ => productionStep g signer e

/-- Mutation-only (M-ZERO-ROW): withdrawing a pending pledge keeps a zero row. -/
def mZeroRow : Transition := fun g signer e =>
  match e with
  | .app (.correctPledge u c v') =>
      if v' == 0 && (p69PendingRegime g c u).isSome then
        p69Edit c (fun col => { col with pending := ⟨u, 0⟩ :: col.pending })
          (productionStep g signer e)
      else productionStep g signer e
  | _ => productionStep g signer e

/-- Mutation-only (M-PROMOTE): withdrawing a pending pledge writes an accepted row. -/
def mPromote : Transition := fun g signer e =>
  match e with
  | .app (.correctPledge u c v') =>
      if v' == 0 && (p69PendingRegime g c u).isSome then
        p69Edit c (fun col => { col with accepted := ⟨u, 0⟩ :: col.accepted })
          (productionStep g signer e)
      else productionStep g signer e
  | _ => productionStep g signer e

/-- Mutation-only (M-ACC-SELF): the accepted regime admits the pledge's owner,
who corrects as the referente would. -/
def mAccSelf : Transition := fun g signer e =>
  match e, productionStep g signer e with
  | .app (.correctPledge u c _), none =>
      if signer == u && (p69Accepted g c u).isSome then
        (p69Col g c).bind fun col => productionStep g col.referente e
      else none
  | _, res => res

/-- Mutation-only (M-PEND-ANY): the pending regime ignores the signer. -/
def mPendAny : Transition := fun g signer e =>
  match e, productionStep g signer e with
  | .app (.correctPledge u c _), none =>
      if (p69PendingRegime g c u).isSome then productionStep g u e
      else none
  | _, res => res

/-- Mutation-only (M-SOLV): the solvency guard is dropped from the pending
regime: the owner's credit may go negative. -/
def mSolv : Transition := fun g signer e =>
  match e, productionStep g signer e with
  | .app (.correctPledge u c v'), none =>
      match p69PendingRegime g c u with
      | some _ =>
          if signer == u && decide (0 ≤ v') then
            match productionStep g signer (.app (.correctPledge u c 0)) with
            | some (r, .applied) =>
                p69Edit c (fun col => { col with pending := ⟨u, v'⟩ :: col.pending })
                  (some (p69Credit r u (-v'), .applied))
            | res' => res'
          else none
      | none => none
  | _, res => res

/-- Mutation-only (M-NEG): `0 ≤ v'` is dropped from the pending regime: the
owner's pending row becomes negative. -/
def mNeg : Transition := fun g signer e =>
  match e, productionStep g signer e with
  | .app (.correctPledge u c v'), none =>
      if signer == u && decide (v' < 0) && (p69PendingRegime g c u).isSome then
        match productionStep g signer (.app (.correctPledge u c 0)) with
        | some (r, .applied) =>
            p69Edit c (fun col => { col with pending := ⟨u, v'⟩ :: col.pending })
              (some (p69Credit r u (-v'), .applied))
        | res' => res'
      else none
  | _, res => res

/-- Each mutant executes: from the state of its row it admits what production
refuses, or edits what production writes. -/
def checkP69_mutantsExecute : Bool :=
  match p69At productionStep p69Open, p69At productionStep p69Pending2 with
  | some opened, some pre =>
      match p69Step productionStep pre alice (.acceptPledge bob 1) with
      | none => false
      | some acc =>
          -- M-RESP
          p69Refused productionStep opened alice (.pledge bob 1 20)
            && (match p69Step mResp opened alice (.pledge bob 1 20) with
                | some post => p69Pending post 1 bob == some 20
                | none => false)
            && (p69Step mResp opened bob (.pledge bob 1 20)).isNone
            -- M-PEND-OFF
            && (p69Step productionStep pre bob (.correctPledge bob 1 5)).isSome
            && (p69Step mPendOff pre bob (.correctPledge bob 1 5)).isNone
            -- M-ZERO-ROW
            && (match p69Step mZeroRow pre bob (.correctPledge bob 1 0) with
                | some post => p69Pending post 1 bob == some 0
                | none => false)
            -- M-PROMOTE
            && (match p69Step mPromote pre bob (.correctPledge bob 1 0) with
                | some post => p69Accepted post 1 bob == some 0 && p69Pending post 1 bob == none
                | none => false)
            -- M-ACC-SELF
            && p69Refused productionStep acc bob (.correctPledge bob 1 1)
            && (match p69Step mAccSelf acc bob (.correctPledge bob 1 1) with
                | some post => p69Accepted post 1 bob == some 1
                | none => false)
            -- M-PEND-ANY
            && p69Refused productionStep pre carol (.correctPledge bob 1 5)
            && (match p69Step mPendAny pre carol (.correctPledge bob 1 5) with
                | some post => p69Pending post 1 bob == some 5
                | none => false)
            -- M-SOLV
            && p69Refused productionStep pre bob (.correctPledge bob 1 (20 + p69Conti pre bob + 1))
            && (match p69Step mSolv pre bob (.correctPledge bob 1 (20 + p69Conti pre bob + 1)) with
                | some post => p69Conti post bob == -1
                | none => false)
            -- M-NEG
            && p69Refused productionStep pre bob (.correctPledge bob 1 (-3))
            && (match p69Step mNeg pre bob (.correctPledge bob 1 (-3)) with
                | some post => p69Pending post 1 bob == some (-3)
                    && p69Conti post bob == p69Conti pre bob + (20 - (-3))
                | none => false)
            -- a mutant leaves an unrelated refusal a refusal
            && p69Refused mResp opened carol (.pledge bob 1 20)
  | _, _ => false

/-- Each mutant is rejected by the oracle of the row that names it, and by the
conjunction of every row. -/
def checkP69_mutantsRejected : Bool :=
  !(jCreate mResp) && !(rImpersonate mResp)
    && !(jRaise mPendOff) && !(jLower mPendOff)
    && !(jWithdraw mZeroRow) && !(jUnblock mZeroRow)
    && !(jWithdraw mPromote)
    && !(jSwitch mAccSelf)
    && !(rImpersonate mPendAny)
    && !(rUnafford mSolv)
    && !(rNegative mNeg)
    && !(p69Sovereign mResp) && !(p69Sovereign mPendOff) && !(p69Sovereign mZeroRow)
    && !(p69Sovereign mPromote) && !(p69Sovereign mAccSelf) && !(p69Sovereign mPendAny)
    && !(p69Sovereign mSolv) && !(p69Sovereign mNeg)

/-- The mutants are caught: each executes, and each is rejected. -/
def checkP69_mutantsCaught : Bool := checkP69_mutantsExecute && checkP69_mutantsRejected

#guard p69Sovereign productionStep
#guard checkP69_mutantsCaught

end CompositionTests

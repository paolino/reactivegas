import Reactivegas.Step
import Reactivegas.Producers

/-!
# The whole application: the money, and what is bought

The money rules of `Reactivegas.Step` and the rules of `Reactivegas.Supply`, side by
side. They meet in one place: a purchase is opened from a producer the members have
on their list, and what is known of it goes when the purchase ends.

A purchase opened by an offer is *bound*: there a member's order and their pledge
are one thing. The order is signed once and moves what it comes to from their
account to the purchase, and money given back takes the order with it. A purchase
without an offer takes no orders, and its pledges are the money rules' alone.

Whoever opens a purchase says its last day: from then on nobody orders or pledges,
nor changes or takes away what they had. They can move that day later, never sooner.
What the buyer does with what was ordered goes on: accepting, giving back, paying.

The reading of an event is a parameter: the wire form belongs to the program.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)

/-- What each member spent since the common fund was last shared out, how many
times it was, and who left the group since then, the last one first. It follows from the
actions before, and the rules that share out the fund by it are the only ones that read it (`Reactivegas.Sharing`). -/
structure Spending where
  round : Nat := 0
  spent : List (Key × Nat) := []
  left : List Key := []
deriving DecidableEq, Repr

structure Buying where
  money : State
  supply : Supply.State
  spending : Spending := {}
  /-- What is known of the producers under the rules of `Reactivegas.Opinions`, the
  only ones that read it. -/
  producers : Producers.State := {}
deriving DecidableEq, Repr

def Buying.empty : Buying := { money := State.empty, supply := Supply.State.empty }

inductive BuyingEvent where
  /-- Any event of the money rules but the opening of a purchase. -/
  | money (event : AppEvent)
  | supply (event : Supply.Event)
  /-- The signer's whole order from a bound purchase, in place of the one before,
  with its money; no lines takes it away. -/
  | order (purchase : CollId) (lines : List Supply.Line)
  /-- Open a purchase from a producer, by an offer or not, in answer to a request
  or not, saying until when one can order and, when it is known, the day the goods
  arrive. -/
  | openFrom (purchase : CollId) (producer : Supply.Name)
      (offer request : Option Supply.Name) (closes : Nat) (arrives : Option String)
  /-- The buyer moves the last day of a purchase later, also once it has passed; or
  says one where there was none. -/
  | closeOn (purchase : CollId) (closes : Nat)
  /-- The buyer closes a purchase and says what each member's part came to. Known to
  the rules where a pledge is the most a member pays (`Reactivegas.Settling`); the
  rules of this module refuse it. -/
  | settle (purchase : CollId) (spent : List (Key × Int))
  /-- An admin asks the admins whether to share out the common fund, whole, by what
  each member spent. Known, like the next one, to the rules of `Reactivegas.Sharing`
  alone; the rules of this module refuse both. -/
  | askSharing (question : KelGroups.Vote.QuestionId)
  /-- An admin pays what that question was about, once the admins said yes. -/
  | paySharing (question : KelGroups.Vote.QuestionId)
  /-- What members write and think of a producer, and what the admins vote about its
  record. Known to the rules of `Reactivegas.Opinions` alone; the rules of this module
  refuse it. -/
  | producer (event : Producers.Event)
deriving DecidableEq, Repr

def opensPurchase : AppEvent → Bool
  | .openPurchase _ => true
  | _ => false

/-- The purchase an event pays, when it is accepted. -/
def pays : AppEvent → Option CollId
  | .closePurchase c => some c
  | _ => none

def isOpen (s : State) (c : CollId) : Bool := s.collections.any (·.id == c)

/-- Install new money, and let go of what is known of the purchases that ended. -/
def install (w : Buying) (money : State) (paid : Option CollId) : Buying :=
  { w with money, supply := Supply.settle (isOpen money) paid w.supply }

/-! ## An order and its pledge -/

/-- Is the purchase one opened by an offer? -/
def isBound (s : Supply.State) (c : CollId) : Bool := (s.buy? c).any (·.offer.isSome)

/-- What `u` has pledged on a collection, accepted or waiting. -/
def pledgedBy (u : Key) (col : Collection) : Int :=
  sumPledges ((col.accepted ++ col.pending).filter (·.user == u))

/-- The collection with `v` of `u`'s money on it, in place of whatever of theirs
was there: waiting for the buyer, or accepted at once when it is the buyer's own.
An order that costs nothing has no row. -/
def repledged (col : Collection) (u : Key) (v : Int) : Collection :=
  let bare := { col with
    accepted := col.accepted.filter (·.user != u)
    pending := col.pending.filter (·.user != u) }
  if 0 < v then placePledge bare u v else bare

/-- May `u` have these lines as their order from what is known of a purchase, when
they have `had` pledged on it and the lines come to `v`? -/
def mayOrder (time : Nat) (view : GroupView) (w : Buying) (u : Key) (b : Supply.Buy)
    (lines : List Supply.Line) (had v : Int) : Bool :=
  GroupView.isMember u view && b.inTime time && b.taking && Supply.linesFit w.supply b.offer lines
    && !(lines.isEmpty && !b.orders.any (·.1 == u))
    && decide (b.orders.lookup u ≠ some lines)
    && !(decide (stalled w.money) && decide (had < v))
    && decide (0 ≤ bal w.money.conti u + had - v)

/-- One signed order: the order is put in place of the one before, and the
difference between what it comes to and what was pledged moves between the
signer's account and the purchase. What is pledged waits for the buyer, unless it
is the buyer who orders. -/
def order (time : Nat) (view : GroupView) (w : Buying) (u : Key) (c : CollId)
    (lines : List Supply.Line) : Option Buying := do
  let b ← w.supply.buy? c
  let offer ← b.offer.bind w.supply.offer?
  let (col, rest) ← pullCollection c w.money.collections
  let v : Int := Supply.orderCost offer lines
  demand (mayOrder time view w u b lines (pledgedBy u col) v)
  pure
    { w with
      money := { w.money with
        conti := bump w.money.conti u (pledgedBy u col - v)
        collections := repledged col u v :: rest }
      supply := w.supply.onBuy c fun b => b.withOrder u lines }

/-- Has `u` an accepted pledge on the collection? -/
def hasAccepted (s : State) (c : CollId) (u : Key) : Bool :=
  s.collections.any fun col => col.id == c && col.accepted.any (·.user == u)

/-- The money events a bound purchase refuses: pledging, and correcting a pledge,
but for giving an accepted one back. -/
def byHand (w : Buying) : AppEvent → Bool
  | .pledge _ c _ => isBound w.supply c
  | .correctPledge u c v => isBound w.supply c && !(v == 0 && hasAccepted w.money c u)
  | _ => false

/-! ## The last day -/

/-- Has the last day of this purchase passed? -/
def tooLate (time : Nat) (s : Supply.State) (c : CollId) : Bool :=
  (s.buy? c).any fun b => !b.inTime time

/-- The money events the last day ends: a member's pledge, and a change to one's own,
the buyer's too. What others have there is the buyer's to correct. -/
def late (time : Nat) (signer : Key) (w : Buying) : AppEvent → Bool
  | .pledge _ c _ => tooLate time w.supply c
  | .correctPledge u c _ => tooLate time w.supply c && signer == u
  | .refusePledge u c => tooLate time w.supply c && signer == u
  | _ => false

/-- May the signer have this as the last day of a purchase? It is still to come, and
later than the one there was. -/
def canCloseOn (time : Nat) (view : GroupView) (s : Supply.State) (signer : Key)
    (c : CollId) (closes : Nat) : Bool :=
  GroupView.isMember signer view && decide (time < closes)
    && (s.buy? c).any fun b => b.buyer == signer && b.closes.all fun was => decide (was < closes)

/-- Whose order goes with the money an event gives back. -/
def givenBack : AppEvent → Option (Key × CollId)
  | .refusePledge u c => some (u, c)
  | .correctPledge u c v => if v = 0 then some (u, c) else none
  | _ => none

def dropOrder (s : Supply.State) : Option (Key × CollId) → Supply.State
  | some (u, c) => s.onBuy c fun b => b.withOrder u []
  | none => s

def fold (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold Buying BuyingEvent StepError :=
  fun time threshold signer view w event =>
    match event with
    | .money e =>
        if opensPurchase e || byHand w e || late time signer w e then .error StepError.rejected
        else match appFold auth threshold signer view w.money e with
          | .ok money => .ok
              (install { w with supply := dropOrder w.supply (givenBack e) } money (pays e))
          | .error err => .error err
    | .supply e =>
        match Supply.step view w.supply signer e with
        | some supply => .ok { w with supply }
        | none => .error StepError.rejected
    | .order c lines =>
        match order time view w signer c lines with
        | some w' => .ok w'
        | none => .error StepError.rejected
    | .openFrom c producer offer request closes arrives =>
        if Supply.canOpen w.supply producer offer request && decide (time < closes)
            && arrives != some "" then
          match appFold auth threshold signer view w.money (.openPurchase c) with
          | .ok money => .ok
              { w with money, supply :=
                  Supply.opened w.supply signer c producer offer request (some closes) arrives }
          | .error err => .error err
        else .error StepError.rejected
    | .closeOn c closes =>
        if canCloseOn time view w.supply signer c closes then .ok
          { w with supply := w.supply.onBuy c fun b => { b with closes := some closes } }
        else .error StepError.rejected
    | .settle _ _ | .askSharing _ | .paySharing _ | .producer _ => .error StepError.rejected

def departed : KelGroups.BaseChange → Option Key
  | .memberRemoved key => some key
  | _ => none

/-- What one happening does: to the money as before, and to the rest. The members'
votes about producers are judged again, because who counts may have changed. -/
def hook : KelGroups.BaseHook Buying :=
  fun change pre post threshold w =>
    let money := baseHook change pre post threshold w.money
    let left := match departed change with
      | some key => Supply.without key w.supply
      | none => w.supply
    { w with money, supply := Supply.sweep post (Supply.settle (isOpen money) none left) }

def integration (name : KelGroups.Sovereign.Ident → Key) (auth : BackdonateAuth)
    (C : KelGroups.Sovereign.Assumptions) (skew : Nat)
    (decode : Nat → Option BuyingEvent) :
    KelGroups.Integration Buying BuyingEvent StepError where
  name := name
  idOf := KelGroups.Sovereign.idOf C
  skew := skew
  decode := decode
  initial := Buying.empty
  appFold := fold auth
  baseHook := hook

/-! ## What moves the money -/

/-- An accepted event moves the money exactly as the money rules say; one about
producers, offers, requests, days or whether orders are taken does not touch it; and an
order moves only what the signer has pledged on that purchase, against their own
account. -/
theorem fold_money {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule}
    {signer : Key} {view : GroupView} {w w' : Buying} {event : BuyingEvent}
    (h : fold auth time threshold signer view w event = .ok w') :
    match event with
    | .money e => appFold auth threshold signer view w.money e = .ok w'.money
    | .openFrom c _ _ _ _ _ =>
        appFold auth threshold signer view w.money (.openPurchase c) = .ok w'.money
    | .supply _ | .closeOn _ _ => w'.money = w.money
    | .settle _ _ | .askSharing _ | .paySharing _ | .producer _ => False
    | .order c lines => ∃ b offer col rest,
        w.supply.buy? c = some b ∧ b.offer.bind w.supply.offer? = some offer
          ∧ pullCollection c w.money.collections = some (col, rest)
          ∧ w'.money = { w.money with
              conti := bump w.money.conti signer
                (pledgedBy signer col - Supply.orderCost offer lines)
              collections := repledged col signer (Supply.orderCost offer lines) :: rest } := by
  cases event with
  | settle _ _ | askSharing _ | paySharing _ | producer _ => cases h
  | money e =>
    simp only [fold] at h
    split at h
    · cases h
    · split at h
      · next hm => cases h; exact hm
      · cases h
  | supply e =>
    simp only [fold] at h
    split at h
    · cases h; rfl
    · cases h
  | order c lines =>
    simp only [fold] at h
    split at h
    · next x hx =>
      cases h
      simp only [order, Option.bind_eq_bind, Option.bind_eq_some_iff] at hx
      obtain ⟨b, hb, offer, ho, ⟨col, rest⟩, hc, _, _, hx⟩ := hx
      cases hx
      exact ⟨b, offer, col, rest, hb, Option.bind_eq_some_iff.mpr ho, hc, rfl⟩
    · cases h
  | openFrom c producer offer request closes arrives =>
    simp only [fold] at h
    split at h
    · split at h
      · next hm => cases h; exact hm
      · cases h
    · cases h
  | closeOn c closes =>
    simp only [fold] at h
    split at h
    · cases h; rfl
    · cases h

theorem hook_money (change : KelGroups.BaseChange) (pre post : GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (w : Buying) :
    (hook change pre post threshold w).money = baseHook change pre post threshold w.money :=
  rfl

/-! ## A purchase is from a producer on the list -/

/-- A purchase opens only from a producer the members have on their list at that
moment, and with a last day that is still to come. -/
theorem opened_from_the_list {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying} {c : CollId} {producer : Supply.Name}
    {offer request : Option Supply.Name} {closes : Nat} {arrives : Option String}
    (h : fold auth time threshold signer view w
      (.openFrom c producer offer request closes arrives) = .ok w') :
    w.supply.isListed producer = true ∧ time < closes
      ∧ ∃ b ∈ w'.supply.buys, b.purchase = c ∧ b.producer = producer ∧ b.buyer = signer
          ∧ b.offer = offer ∧ b.request = request ∧ b.closes = some closes
          ∧ b.arrives = arrives := by
  simp only [fold] at h
  split at h
  · next hc =>
    split at h
    · cases h
      simp only [Supply.canOpen, Bool.and_eq_true, decide_eq_true_eq] at hc
      refine ⟨hc.1.1.1.1, hc.1.2, ?_⟩
      · refine ⟨{ purchase := c, buyer := signer, producer, offer, request, orders := [], taking := true, closes := some closes, arrives }, ?_, rfl, rfl, rfl, rfl, rfl, rfl, rfl⟩
        simp only [Supply.opened]
        exact List.mem_append_right _ (List.mem_singleton.mpr rfl)
    · cases h
  · cases h

/-- There is no other way to open one. -/
theorem no_purchase_without_producer (auth : BackdonateAuth) (time : Nat)
    (threshold : KelGroups.Sovereign.ThresholdRule) (signer : Key) (view : GroupView)
    (w : Buying) (c : CollId) :
    fold auth time threshold signer view w (.money (.openPurchase c))
      = .error StepError.rejected := rfl

/-- What is known of a purchase goes when the purchase ends, however it ends. -/
theorem known_only_while_open (w : Buying) (money : State) (paid : Option CollId) :
    ∀ b ∈ (install w money paid).supply.buys, isOpen money b.purchase = true := by
  intro b hb
  exact (List.mem_filter.mp hb).2

end Reactivegas.Buying

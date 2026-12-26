import Reactivegas.Step
import Reactivegas.Supply

/-!
# The whole application: the money, and what is bought

The money rules of `Reactivegas.Step` and the rules of `Reactivegas.Supply`, side by
side. They meet in one place: a purchase is opened from a producer the members have
on their list, and what is known of it goes when the purchase ends.

The reading of an event is a parameter: the wire form belongs to the program.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)

structure Buying where
  money : State
  supply : Supply.State
deriving DecidableEq, Repr

def Buying.empty : Buying := ⟨State.empty, Supply.State.empty⟩

inductive BuyingEvent where
  /-- Any event of the money rules but the opening of a purchase. -/
  | money (event : AppEvent)
  | supply (event : Supply.Event)
  /-- Open a purchase from a producer, by an offer or not, in answer to a request
  or not. -/
  | openFrom (purchase : CollId) (producer : Supply.Name)
      (offer request : Option Supply.Name)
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
  { money, supply := Supply.settle (isOpen money) paid w.supply }

def fold (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold Buying BuyingEvent StepError :=
  fun threshold signer view w event =>
    match event with
    | .money e =>
        if opensPurchase e then .error StepError.rejected
        else match appFold auth threshold signer view w.money e with
          | .ok money => .ok (install w money (pays e))
          | .error err => .error err
    | .supply e =>
        match Supply.step view w.supply signer e with
        | some supply => .ok { w with supply }
        | none => .error StepError.rejected
    | .openFrom c producer offer request =>
        if Supply.canOpen w.supply producer offer request then
          match appFold auth threshold signer view w.money (.openPurchase c) with
          | .ok money => .ok
              { money, supply := Supply.opened w.supply signer c producer offer request }
          | .error err => .error err
        else .error StepError.rejected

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
    { money, supply := Supply.sweep post (Supply.settle (isOpen money) none left) }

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

/-! ## The money is the money rules' alone -/

/-- What an event asks of the money rules. -/
def moneyEvent : BuyingEvent → Option AppEvent
  | .money e => some e
  | .supply _ => none
  | .openFrom c _ _ _ => some (.openPurchase c)

/-- An accepted event moves the money exactly as the money rules say, and one about
producers, offers, requests or orders does not touch it. -/
theorem fold_money {auth : BackdonateAuth} {threshold : KelGroups.Sovereign.ThresholdRule}
    {signer : Key} {view : GroupView} {w w' : Buying} {event : BuyingEvent}
    (h : fold auth threshold signer view w event = .ok w') :
    match moneyEvent event with
    | some e => appFold auth threshold signer view w.money e = .ok w'.money
    | none => w'.money = w.money := by
  cases event with
  | money e =>
    simp only [fold, moneyEvent] at h ⊢
    split at h
    · cases h
    · split at h
      · next hm => cases h; exact hm
      · cases h
  | supply e =>
    simp only [fold, moneyEvent] at h ⊢
    split at h
    · cases h; rfl
    · cases h
  | openFrom c producer offer request =>
    simp only [fold, moneyEvent] at h ⊢
    split at h
    · split at h
      · next hm => cases h; exact hm
      · cases h
    · cases h

theorem hook_money (change : KelGroups.BaseChange) (pre post : GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (w : Buying) :
    (hook change pre post threshold w).money = baseHook change pre post threshold w.money :=
  rfl

/-! ## A purchase is from a producer on the list -/

/-- A purchase opens only from a producer the members have on their list at that
moment. -/
theorem opened_from_the_list {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying} {c : CollId} {producer : Supply.Name}
    {offer request : Option Supply.Name}
    (h : fold auth threshold signer view w (.openFrom c producer offer request) = .ok w') :
    w.supply.isListed producer = true
      ∧ ∃ b ∈ w'.supply.buys, b.purchase = c ∧ b.producer = producer ∧ b.buyer = signer
          ∧ b.offer = offer ∧ b.request = request := by
  simp only [fold] at h
  split at h
  · next hc =>
    split at h
    · cases h
      refine ⟨?_, ?_⟩
      · simp only [Supply.canOpen, Bool.and_eq_true] at hc
        exact hc.1.1
      · refine ⟨{ purchase := c, buyer := signer, producer, offer, request, orders := [], taking := true }, ?_, rfl, rfl, rfl, rfl, rfl⟩
        simp only [Supply.opened]
        exact List.mem_append_right _ (List.mem_singleton.mpr rfl)
    · cases h
  · cases h

/-- There is no other way to open one. -/
theorem no_purchase_without_producer (auth : BackdonateAuth)
    (threshold : KelGroups.Sovereign.ThresholdRule) (signer : Key) (view : GroupView)
    (w : Buying) (c : CollId) :
    fold auth threshold signer view w (.money (.openPurchase c))
      = .error StepError.rejected := rfl

/-- What is known of a purchase goes when the purchase ends, however it ends. -/
theorem known_only_while_open (w : Buying) (money : State) (paid : Option CollId) :
    ∀ b ∈ (install w money paid).supply.buys, isOpen money b.purchase = true := by
  intro b hb
  exact (List.mem_filter.mp hb).2

end Reactivegas.Buying

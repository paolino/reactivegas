import GroupContract.Versions
import Reactivegas.OrderLaws

/-!
# New rules of the money, adopted by the admins' vote

The rules of the money and of the purchases are a family, one set for each
version. A group's settings hold the version in force and its admins vote to
change it. What is promised of the money is therefore promised of the family: a
version enters it only with the two steps of `Keeps`, and then the promise holds
in every history, through any number of changes of version.

The versions share one form of the state, so a change of version has nothing to
carry over: `adopting_moves_no_money` says that the change leaves every account,
every cash box and every open purchase as they are.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView GroupState RulesOfVersion Versions)

/-- One version of the money rules. -/
abbrev MoneyRules := RulesOfVersion Buying BuyingEvent StepError

/-- What is promised of a group's money whatever its version: the books add up and
no account but the common fund's goes below zero, and on every open purchase each
member's money is what they ordered. -/
structure Promised (w : Buying) : Prop where
  sound : MoneySound w.money
  matched : Matched w

/-- What a version owes to enter the family: what its members sign and what
happens to them both keep the promise, and being told that the settings changed
moves nothing. -/
structure Keeps (r : MoneyRules) : Prop where
  signed : ∀ {time threshold signer view w w' event}, Promised w →
    r.appFold time threshold signer view w event = .ok w' → Promised w'
  happened : ∀ {w} (change : KelGroups.BaseChange) (pre post : GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule), Promised w →
    Promised (r.baseHook change pre post threshold w)
  adopted : ∀ (w : Buying) (pre post : GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule),
    let after := (r.baseHook .configured pre post threshold w).money
    after.conti = w.money.conti ∧ after.casse = w.money.casse
      ∧ after.collections = w.money.collections

/-! ## The rules in force today -/

/-- The rules this model states, as one version. -/
def rulesToday (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    MoneyRules where
  decode := decode
  appFold := fold auth
  baseHook := hook

/-- Reactivegas with a family of rules. -/
def family (name : KelGroups.Sovereign.Ident → Key) (C : KelGroups.Sovereign.Assumptions)
    (skew : Nat) (rules : Nat → Option MoneyRules) : Versions Buying BuyingEvent StepError where
  name := name
  idOf := KelGroups.Sovereign.idOf C
  skew := skew
  initial := Buying.empty
  rules := rules

/-- With today's rules alone the family is the integration this model had. -/
theorem today_is_the_integration (name : KelGroups.Sovereign.Ident → Key)
    (auth : BackdonateAuth) (C : KelGroups.Sovereign.Assumptions) (skew : Nat)
    (decode : Nat → Option BuyingEvent) (rules : Nat → Option MoneyRules) :
    (family name C skew rules).under (rulesToday auth decode)
      = integration name auth C skew decode := rfl

theorem promised_empty : Promised Buying.empty := ⟨moneySound_empty, matched_empty⟩

theorem promised_fold {auth : BackdonateAuth} {time : Nat}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying} {event : BuyingEvent} (p : Promised w)
    (h : fold auth time threshold signer view w event = .ok w') : Promised w' := by
  refine ⟨?_, matched_fold p.matched h⟩
  have moved := fold_money h
  cases event with
  | settle _ _ | askSharing _ | paySharing _ | producer _ => exact moved.elim
  | money e => exact moneySound_appFold p.sound moved
  | supply e => exact moved ▸ p.sound
  | order c lines => exact moneySound_order p.sound (order_of_fold h)
  | openFrom c producer offer request closes arrives => exact moneySound_appFold p.sound moved
  | closeOn c closes => exact moved ▸ p.sound

/-- Being told that the settings changed moves no money and ends no purchase. -/
theorem baseHook_configured (pre post : GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (s : State) :
    (baseHook .configured pre post threshold s).conti = s.conti
      ∧ (baseHook .configured pre post threshold s).casse = s.casse
      ∧ (baseHook .configured pre post threshold s).collections = s.collections :=
  ⟨rfl, rfl, rfl⟩

/-- **Today's rules owe nothing.** -/
theorem rulesToday_keeps (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    Keeps (rulesToday auth decode) where
  signed p h := promised_fold p h
  happened change pre post threshold p :=
    ⟨moneySound_baseHook change pre post threshold p.sound,
      matched_hook p.matched change pre post threshold⟩
  adopted w pre post threshold := baseHook_configured pre post threshold w.money

/-! ## Through every version -/

section

variable {V : Versions Buying BuyingEvent StepError}

theorem promised_told {r : MoneyRules} (hr : Keeps r)
    (happenings : List KelGroups.Sovereign.Happening) :
    ∀ w, Promised w → Promised (KelGroups.told (V.under r) happenings w) := by
  induction happenings with
  | nil => exact fun _ p => p
  | cons h rest ih => exact fun w p => ih _ (hr.happened _ _ _ _ p)

theorem promised_interpret {r : MoneyRules} (hr : Keeps r) (gs : GroupState Buying)
    (action : KelGroups.Sovereign.Action) (p : Promised gs.appFold) :
    Promised (KelGroups.interpret (V.under r) gs action).1.appFold := by
  unfold KelGroups.interpret
  simp only
  split
  · split
    · exact promised_told hr _ _ (promised_told hr _ _ p)
    · split
      · next heq => exact promised_told hr _ _ (hr.signed (promised_told hr _ _ p) heq)
      · exact promised_told hr _ _ (promised_told hr _ _ p)
  · exact promised_told hr _ _ (promised_told hr _ _ p)

/-- **What is promised holds through every change of version**: when each version
of the family keeps it, every history does, whatever versions its admins chose
and whenever they chose them. -/
theorem promise_holds_through_versions (hstart : V.initial = Buying.empty)
    (hkeeps : ∀ v r, V.rules v = some r → Keeps r) {gs : GroupState Buying}
    (h : V.Reached gs) : Promised gs.appFold := by
  refine Versions.kept_through_every_version (P := fun gs => Promised gs.appFold)
    ?_ ?_ h
  · show Promised V.initial
    rw [hstart]; exact promised_empty
  · intro v r hr hosted now gs next action out p hstep
    obtain ⟨_, hresult⟩ := KelGroups.admitAction_eq_some.mp hstep
    have hnext := congrArg Prod.fst hresult
    dsimp only at hnext
    rw [hnext]
    exact promised_interpret (hkeeps v r hr) gs action p

/-- **The books add up in every version**: cash boxes less accounts and pledges is
zero. -/
theorem books_add_up_through_versions (hstart : V.initial = Buying.empty)
    (hkeeps : ∀ v r, V.rules v = some r → Keeps r) {gs : GroupState Buying}
    (h : V.Reached gs) : conservation gs.appFold.money :=
  (promise_holds_through_versions hstart hkeeps h).sound.conserved

/-- **The older histories stand when a version is added**: same actions, same
accounts. -/
theorem adding_a_version_changes_no_account (name : KelGroups.Sovereign.Ident → Key)
    (C : KelGroups.Sovereign.Assumptions) (skew : Nat)
    (rules rules' : Nat → Option MoneyRules)
    (hadds : ∀ v r, rules v = some r → rules' v = some r) {gs : GroupState Buying}
    (h : (family name C skew rules).Reached gs) : (family name C skew rules').Reached gs :=
  Versions.past_does_not_move (V := family name C skew rules)
    (W := family name C skew rules') ⟨rfl, rfl, rfl, rfl, hadds⟩ h

end

end Reactivegas.Buying

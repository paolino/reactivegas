import Reactivegas.Adoption
import Reactivegas.Fixtures
import GroupContract.NeverBack

/-!
# A group that adopts newer rules

Histories executed in the model, with a trial version beside the one in force:
the trial is today's rules, but nobody can give money to the common fund. It
exists only here; no group can be on it.

Anna is 1, Bruno 2, Carla 3. The first two are the admins unless said otherwise.
-/

namespace Reactivegas.Adoption.Tests

open KelGroups
open KelGroups.Sovereign (Action Config Ident Payload concrete replay)
open Reactivegas.Buying

def today : Nat := 2
def trial : Nat := 3

/-- What the histories here sign: events of the money alone. -/
def decode (data : Nat) : Option BuyingEvent := (decodeEvent data).map .money

def rules₂ : MoneyRules := rulesToday probeAuth decode

def rules₃ : MoneyRules where
  decode := decode
  appFold := fun time threshold signer view w event =>
    match event with
    | .money (.donate _) => .error StepError.rejected
    | _ => fold probeAuth time threshold signer view w event
  baseHook := hook

def name : Ident → Key := Fixtures.names ["anna", "bruno", "carla"]

/-- The program everybody has before the trial, and the one that has it too. -/
def older : Versions Buying BuyingEvent StepError :=
  family name concrete Fixtures.skew fun v => if v = today then some rules₂ else none
def newer : Versions Buying BuyingEvent StepError :=
  family name concrete Fixtures.skew fun v =>
    if v = today then some rules₂ else if v = trial then some rules₃ else none

abbrev Group := GroupState Buying

def groupOf (gs : Group) : Sovereign.Group := replay newer.idOf newer.skew gs.chain

/-- `signer` signs `payload` at `time`; approving 0 approves the newest open
proposal. -/
def action (gs : Group) (signer : Ident) (payload : Payload) (time : Nat) : Action :=
  match payload with
  | .genesis settings _ => Fixtures.genesis signer settings
  | .approve 0 => Fixtures.act signer (.approve
      (((groupOf gs).proposals.getLast?.map (·.id)).getD 0)) time
  | other => Fixtures.act signer other time

/-- What a program makes of a run of actions; none as soon as one is refused by
the server, or the program has not the rules. With each, whether it counted. -/
def through (V : Versions Buying BuyingEvent StepError) (gs : Group) :
    List (Ident × Payload × Nat) → Option (Group × List Bool)
  | [] => some (gs, [])
  | (signer, payload, time) :: rest => do
    let (next, out) ← V.admit Fixtures.hosted time gs (action gs signer payload time)
    let counted := match out with
      | .applied | .changed => true
      | _ => false
    let (last, outs) ← through V next rest
    return (last, counted :: outs)

def settings (v : Nat) : Config := ⟨1000000, 100, .atLeast 1 2, v⟩
def pay (e : AppEvent) : Payload := .app (encodeEvent e)

/-- Two admins and a member, and ten on Carla's account. -/
def start (v : Nat) : List (Ident × Payload × Nat) :=
  [ (1, .genesis (settings v) Fixtures.server, 0), (1, .add 2, 1), (1, .add 3, 2),
    (1, .propose (.grant 2), 3), (1, .approve 0, 4), (1, pay (.deposit "carla" 10), 5) ]

def adopt (v : Nat) : Payload := .propose (.configure (settings v))

def accounts (r : Option (Group × List Bool)) : Option (Int × Int × Int) :=
  r.map fun x => (bal x.1.appFold.money.conti "carla", bal x.1.appFold.money.conti comuneId,
    bal x.1.appFold.money.casse "anna")
def outcomes (r : Option (Group × List Bool)) (last : Nat) : Option (List Bool) :=
  r.map fun x => x.2.drop (x.2.length - last)
def versionOf (r : Option (Group × List Bool)) : Option Nat :=
  r.map fun x => (groupOf x.1).config.rules

/-- What a program shows of a run that a server with the trial took: none when it
meets rules that it has not. -/
def shown (V : Versions Buying BuyingEvent StepError)
    (run : List (Ident × Payload × Nat)) : Option (Int × Int × Int) := do
  let r ← V.rules today
  let (gs, _) ← through newer newer.nothing run
  let state ← V.shows r gs.chain
  return (bal state.money.conti "carla", bal state.money.conti comuneId,
    bal state.money.casse "anna")

/-! ## Adopted at once, by the votes -/

/-- Carla gives two, the admins adopt the trial, Carla gives one more. -/
def adopted : List (Ident × Payload × Nat) :=
  start today ++ [(3, pay (.donate 2), 6), (1, adopt trial, 7), (2, .approve 0, 8)]

-- Before the change giving counts, after it it is in the history and counts for
-- nothing. What was given before stays given.
#guard outcomes (through newer newer.nothing (adopted ++ [(3, pay (.donate 1), 10)])) 4
  == some [true, true, true, false]
#guard accounts (through newer newer.nothing (start today ++ [(3, pay (.donate 2), 6)]))
  == some (8, 2, 10)
#guard accounts (through newer newer.nothing adopted) == some (8, 2, 10)
#guard versionOf (through newer newer.nothing adopted) == some trial

-- The older program reads the same accounts up to the change and nothing after.
#guard shown older adopted == some (8, 2, 10)
#guard shown older (adopted ++ [(3, pay (.donate 1), 10)]) == none
#guard shown older (adopted ++ [(3, .present, 10)]) == none

-- It never goes back.
#guard (through newer newer.nothing (adopted ++ [(1, adopt today, 10)])).isNone
-- Nor to a version that nobody has: it is not taken as a question, and the group goes on.
#guard (through newer newer.nothing (adopted ++ [(1, adopt 4, 10)])).isNone
#guard (through older older.nothing (start today ++ [(1, adopt trial, 10)])).isNone
-- Where a newer server took the question, an older program does not say yes to it.
#guard (through newer newer.nothing (start today ++ [(1, adopt trial, 10), (2, .approve 0, 11)])).isSome
#guard ((through newer newer.nothing (start today ++ [(1, adopt trial, 10)])).bind fun x =>
  older.admit Fixtures.hosted 11 x.1 (action x.1 2 (.approve 0) 11)).isNone
-- But it says no more than that: a no, and anything else, is taken beside the question.
#guard ((through newer newer.nothing (start today ++ [(1, adopt trial, 10)])).bind fun x =>
  older.admit Fixtures.hosted 11 x.1 (action x.1 2 .present 11)).isSome

/-! ## Adopted by the waiting time

The admins are Anna, Bruno and Carla. Anna proposes, Bruno agrees, and Carla has
been silent: it comes into force when the wait is over, whoever signs next and
whatever they sign. -/

def slow (v : Nat) : Config := ⟨50, 100, .atLeast 1 2, v⟩

def waiting : List (Ident × Payload × Nat) :=
  [ (1, .genesis (slow today) Fixtures.server, 0), (1, .add 2, 1), (1, .add 3, 2),
    (1, .propose (.grant 2), 3), (1, .approve 0, 4), (1, .propose (.grant 3), 5),
    (2, .approve 0, 6), (1, pay (.deposit "carla" 10), 7),
    (1, .present, 40), (2, .present, 41),
    -- Carla is silent by now
    (1, .propose (.configure (slow trial)), 80), (2, .approve 0, 81),
    (1, .present, 120), (2, .present, 121), (1, .present, 160), (2, .present, 161) ]

def due : Option (List (Option Nat)) :=
  (through newer newer.nothing waiting).map fun x =>
    (groupOf x.1).proposals.map (·.due)
#guard due == some [some 186]
#guard versionOf (through newer newer.nothing waiting) == some today

-- Signed at the last instant before, giving counts; at the instant it does not.
#guard outcomes (through newer newer.nothing (waiting ++ [(2, pay (.deposit "anna" 5), 170),
  (1, pay (.donate 1), 185)])) 2 == some [true, true]
#guard outcomes (through newer newer.nothing (waiting ++ [(2, pay (.deposit "anna" 5), 170),
  (1, pay (.donate 1), 186)])) 2 == some [true, false]
#guard (shown older (waiting ++ [(1, .present, 185)])).isSome
#guard (shown newer (waiting ++ [(1, .present, 186)])).isSome
#guard shown older (waiting ++ [(1, .present, 186)]) == none

/-! ## A wait that ends while the group moves

Anna and Bruno are the admins, and Bruno has been silent. Anna proposes the trial and
it waits. Before the wait ends their server is lost, and both say that the group
comes to another. Arriving drops what waited, so the trial never comes into force,
and nobody is judged by it on the way. -/

def moving : List (Ident × Payload × Nat) :=
  [ (1, .genesis (slow today) Fixtures.server, 0), (1, .add 2, 1), (1, .add 3, 2),
    (1, .propose (.grant 2), 3), (1, .approve 0, 4), (1, pay (.deposit "carla" 10), 5),
    (1, .present, 50), (1, .present, 90), (1, .propose (.configure (slow trial)), 100),
    (1, .approve 0, 101) ]

def arrived : List (Ident × Payload × Nat) :=
  moving ++ [(1, .come 9 7, 300), (2, .come 9 7, 301), (3, pay (.donate 1), 302)]

#guard ((through newer newer.nothing moving).map fun x =>
  (groupOf x.1).proposals.map (·.due)) == some [some 206]
-- Without the move, whoever signs next finds the trial in force.
#guard versionOf (through newer newer.nothing (moving ++ [(1, .present, 300)])) == some trial
#guard versionOf (through newer newer.nothing arrived) == some today
#guard outcomes (through newer newer.nothing arrived) 1 == some [true]
-- The older program follows the group to its new server.
#guard shown older arrived == accounts (through newer newer.nothing arrived)
#guard (shown older arrived).isSome

/-! ## Adopted because somebody left -/

/-- Three admins that all count. Anna proposes and Bruno agrees, one where two are
needed; when Carla leaves, one of two is enough. -/
def leaving : List (Ident × Payload × Nat) :=
  [ (1, .genesis (settings today) Fixtures.server, 0), (1, .add 2, 1), (1, .add 3, 2),
    (1, .propose (.grant 2), 3), (1, .approve 0, 4), (1, .propose (.grant 3), 5),
    (2, .approve 0, 6), (2, pay (.deposit "anna" 10), 7), (1, adopt trial, 8),
    (2, .approve 0, 9), (1, pay (.donate 1), 10) ]
#guard versionOf (through newer newer.nothing leaving) == some today
#guard outcomes (through newer newer.nothing (leaving ++ [(3, .leave, 11),
  (1, pay (.donate 1), 12)])) 3 == some [true, true, false]
#guard versionOf (through newer newer.nothing (leaving ++ [(3, .leave, 11)])) == some trial

/-! ## What the theorems say of these -/

theorem rules₃_keeps : Keeps rules₃ where
  signed p h := by
    simp only [rules₃] at h
    split at h
    · cases h
    · exact promised_fold p h
  happened change pre post threshold p := (rulesToday_keeps probeAuth decode).happened
    change pre post threshold p
  adopted w pre post threshold := (rulesToday_keeps probeAuth decode).adopted
    w pre post threshold

theorem newer_keeps : ∀ v r, newer.rules v = some r → Keeps r := by
  intro v r h
  simp only [newer, family] at h
  split at h
  · cases h; exact rulesToday_keeps probeAuth decode
  · split at h
    · cases h; exact rules₃_keeps
    · cases h

/-- **Whatever a group of this family goes through, its books add up.** -/
theorem trial_books_add_up {gs : Group} (h : newer.Reached gs) :
    conservation gs.appFold.money :=
  books_add_up_through_versions rfl newer_keeps h

theorem newer_has_older : newer.Extends older where
  name := rfl
  idOf := rfl
  skew := rfl
  initial := rfl
  rules := by
    intro v r h
    simp only [older, newer, family] at h ⊢
    split at h
    · next hv => simp [hv]; exact Option.some.inj h
    · cases h

/-- **Every history of today's program is one of the newer**, same accounts. -/
theorem today_stands {gs : Group} (h : older.Reached gs) : newer.Reached gs :=
  Versions.past_does_not_move newer_has_older h

end Reactivegas.Adoption.Tests

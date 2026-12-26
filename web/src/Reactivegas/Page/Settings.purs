-- | The three rules of a group, asked as three questions: when a group is
-- | started, and again for the admins to change them. Nothing is chosen in
-- | advance; what is chosen in a change is what is in force until somebody
-- | presses something else.
module Reactivegas.Page.Settings
  ( askElectionTime
  , asksTime
  , begin
  , forgetChange
  , forgetStart
  , rulesCard
  , startFields
  , startSettings
  , startTime
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Decode.Class (decodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Model (Settings, View)
import Reactivegas.Page.Html (Html, card, cls, folded, note, slot, strongKeyed)
import Reactivegas.Page.State (Action(..), Periods, State)
import Reactivegas.Rules (ask)
import Reactivegas.Still as Still
import Reactivegas.Tell as Tell

-- | The answers being given: under what names they are kept, and the rules in
-- | force where there are some to start from.
type Form = { prefix :: String, current :: Maybe Settings }

type Threshold = { t :: String, num :: Int, den :: Int }

start :: Form
start = { prefix: "start ", current: Nothing }

-- | The form that changes the rules of the group in view: each group has its
-- | own, so that what was pressed for one is not offered to another.
change :: State -> Form
change st =
  { prefix: changing group
  , current: (Object.lookup (changing group <> from) st.inputs >>= hush <<< jsonParser >>= hush <<< decodeJson) <|> standing st
  }
  where
  group = fromMaybe "" st.group

standing :: State -> Maybe Settings
standing st = _.view.rules.config <$> st.loaded

-- | The rules a change started from are kept from its first answer on, under
-- | this name: what others change meanwhile is not taken into it.
from :: String
from = "from"

begin :: forall o m. String -> H.HalogenM State Action () o m Unit
begin key = do
  st <- H.get
  let kept = changing (fromMaybe "" st.group) <> from
  when (String.stripPrefix (String.Pattern (changing (fromMaybe "" st.group))) key /= Nothing && not (Object.member kept st.inputs)) $
    for_ (standing st) \now -> H.modify_ _ { inputs = Object.insert kept (stringify (encodeJson now)) st.inputs }

changing :: String -> String
changing group = "rules " <> group <> " "

picked :: State -> Form -> String -> Maybe String
picked st form key = Object.lookup (form.prefix <> key) st.inputs

-- ----------------------------------------------------------
-- Who must agree
-- ----------------------------------------------------------

thresholds :: Array (Tuple String Threshold)
thresholds =
  [ Tuple "moreThanHalf" { t: "moreThan", num: 1, den: 2 }
  , Tuple "twoThirds" { t: "atLeast", num: 2, den: 3 }
  , Tuple "everyone" { t: "atLeast", num: 1, den: 1 }
  ]

threshold :: State -> Form -> Maybe Threshold
threshold st form = case picked st form "majority" >>= \name -> Array.find (eq name <<< fst) thresholds of
  Just (Tuple _ chosen) -> Just chosen
  Nothing -> _.threshold <$> form.current
  where
  fst (Tuple a _) = a

-- ----------------------------------------------------------
-- The two periods, offered in days
-- ----------------------------------------------------------

silenceDays :: Array Int
silenceDays = [ 7, 14, 30 ]

waitDays :: Array Int
waitDays = [ 1, 3, 7 ]

day :: Number
day = 86400.0

-- | A number of days as typed: a whole one, above none.
typed :: String -> Maybe Number
typed text = do
  n <- Int.fromString (String.trim text)
  if n > 0 then Just (Int.toNumber n * day) else Nothing

-- | A period as whole days, when it is some.
wholeDays :: Number -> Maybe Int
wholeDays time = do
  n <- Int.fromNumber (time / day)
  if n > 0 then Just n else Nothing

type Period =
  { key :: String
  , offers :: Array Int
  , inForce :: Settings -> Number
  }

silence :: Period
silence = { key: "silence", offers: silenceDays, inForce: _.silence }

waiting :: Period
waiting = { key: "wait", offers: waitDays, inForce: _.wait }

-- | Whether the answer to a period is one of the days it offers, or another.
other :: State -> Form -> Period -> Boolean
other st form period = case picked st form period.key of
  Just answer -> answer == "other"
  Nothing -> maybe false (not <<< offered <<< period.inForce) form.current
  where
  offered time = maybe false (flip Array.elem period.offers) (wholeDays time)

-- | The answer to a period, in seconds. A period in force that no button gives,
-- | and may be no number of days, is kept as it is until days are typed.
seconds :: State -> Form -> Period -> Maybe Number
seconds st form period = maybe inForce typed chosen
  where
  inForce = period.inForce <$> form.current
  -- the days typed beside the last button, or those of the button pressed
  chosen
    | other st form period = picked st form (period.key <> " days")
    | otherwise = picked st form period.key

periods :: State -> Form -> Maybe Periods
periods st form = { silence: _, wait: _ } <$> seconds st form silence <*> seconds st form waiting

answers :: State -> Form -> Maybe Settings
answers st form = do
  both <- periods st form
  chosen <- threshold st form
  pure { silence: both.silence, wait: both.wait, threshold: chosen, rules: form.current >>= _.rules }

-- ----------------------------------------------------------
-- What the buttons sign
-- ----------------------------------------------------------

-- | The version of the money rules a new group is made with: the program's
-- | `moneyVersion`.
moneyVersion :: Int
moneyVersion = 2

-- | The rules of a new group, once all three are answered.
startSettings :: State -> Maybe Json
startSettings st = written <<< (_ { rules = Just moneyVersion }) <$> answers st start

-- | The rules as they are signed: the version of the money rules is left out
-- | when it is the first, and kept when it is not.
written :: Settings -> Json
written c = case c.rules of
  Nothing -> encodeJson { silence: c.silence, wait: c.wait, threshold: c.threshold }
  Just version -> encodeJson { silence: c.silence, wait: c.wait, threshold: c.threshold, rules: version }

forget :: forall o m. String -> H.HalogenM State Action () o m Unit
forget prefix = H.modify_ \s -> s
  { inputs = Object.filterKeys (\key -> CodeUnits.take (CodeUnits.length prefix) key /= prefix) s.inputs }

forgetStart :: forall o m. H.HalogenM State Action () o m Unit
forgetStart = forget start.prefix

forgetChange :: forall o m. H.HalogenM State Action () o m Unit
forgetChange = H.gets _.group >>= \group -> for_ group (forget <<< changing)

-- ----------------------------------------------------------
-- The time left to approve an election
-- ----------------------------------------------------------

-- | Whether what is kept under this name changes how long the periods are.
asksTime :: String -> Boolean
asksTime key = Array.any (\end -> String.contains (String.Pattern end) key)
  [ " silence", " wait" ]

-- | How long the periods answered leave to approve an election, as the rules
-- | work it out
askElectionTime :: forall o m. MonadAff m => String -> H.HalogenM State Action () o m Unit
askElectionTime key = do
  st <- H.get
  let form = if CodeUnits.take (CodeUnits.length start.prefix) key == start.prefix then start else change st
  for_ (periods st form) \asked -> do
    answer <- liftAff $ ask
      ( "ask" := "electionTime" ~> "silence" := asked.silence ~> "wait" := asked.wait
          ~> jsonEmptyObject
      )
    case answer of
      Right json | Right time <- decodeJson json ->
        H.modify_ _ { electionTime = Just { asked, seconds: time } }
      _ -> pure unit

-- | The time these periods leave, when they are not the ones in force.
timeLeft :: State -> Form -> Maybe Number
timeLeft st form = case periods st form, st.electionTime of
  Just chosen, Just { asked, seconds: time } | asked == chosen, Just chosen /= inForce -> Just time
  _, _ -> Nothing
  where
  inForce = (\c -> { silence: c.silence, wait: c.wait }) <$> form.current

-- | Shown below the button: the rules work it out, so it comes a moment after the
-- | last answer, and above the button it moved it away from under a press.
electionTime :: forall m. State -> Form -> Html m
electionTime st form = slot case timeLeft st form of
  Just time | time > 0.0 -> [ note (st.words.settings.electionTime (String.joinWith st.words.and (Tell.spans st.words time))) ]
  _ -> []

-- | Shown above the button, although it comes late too: below it, on a phone,
-- | nobody would see it before pressing.
electionNever :: forall m. State -> Form -> Html m
electionNever st form = slot case timeLeft st form of
  Just time | time <= 0.0 -> [ note st.words.settings.electionNever ]
  _ -> []

-- ----------------------------------------------------------
-- The questions
-- ----------------------------------------------------------

choice :: forall m. Boolean -> String -> String -> String -> Html m
choice pressed key value label = HH.button
  [ HP.type_ HP.ButtonButton
  , HP.attr (HH.AttrName "aria-pressed") (show pressed)
  , HE.onClick \_ -> Type key value
  ]
  [ HH.text label ]

-- | A question, the line that opens what it means, and its answers.
question :: forall m. String -> String -> String -> Array (Html m) -> Array (Html m) -> Html m
question asked line help buttons more = HH.div [ cls "question" ]
  [ HH.p_ [ HH.text asked ]
  , folded line [ note help ]
  , HH.div
      [ cls "choices"
      , HP.attr (HH.AttrName "role") "group"
      , HP.attr (HH.AttrName "aria-label") asked
      ]
      buttons
  , slot more
  ]

majority :: forall m. State -> Form -> Html m
majority st form = question w.needs w.needsShort w.needsHelp (map offer thresholds <> unlisted) []
  where
  w = st.words.settings
  key = form.prefix <> "majority"
  chosen = threshold st form
  offer (Tuple name t) = choice (chosen == Just t) key name (label st.words name)
  label words = case _ of
    "moreThanHalf" -> words.settings.moreThanHalf
    "twoThirds" -> words.settings.twoThirds
    _ -> words.settings.everyone
  -- a part in force that no button gives has a button of its own
  unlisted = case form.current of
    Just { threshold: t }
      | not (Array.any (\(Tuple _ offered) -> offered == t) thresholds) ->
          [ choice (chosen == Just t) key "current"
              (w.threshold (t.t == "moreThan") (show t.num <> "/" <> show t.den))
          ]
    _ -> []

periodQuestion :: forall m. State -> Form -> Period -> { ask :: String, line :: String, help :: String } -> Html m
periodQuestion st form which text = question text.ask text.line text.help
  (map offer which.offers <> [ choice isOther key "other" w.other ])
  (if isOther then field else [])
  where
  words = st.words
  w = words.settings
  key = form.prefix <> which.key
  isOther = other st form which
  chosen = seconds st form which
  offer n = choice (not isOther && chosen == Just (Int.toNumber n * day)) key (show n) (words.day n)
  inForce = which.inForce <$> form.current
  field =
    [ HH.label_
        [ HH.span_ [ HH.text w.days ]
        , HH.input
            [ HP.name which.key
            , HP.attr (HH.AttrName "inputmode") "numeric"
            , HP.value (fromMaybe (maybe "" show (inForce >>= wholeDays)) (picked st form (which.key <> " days")))
            , HE.onValueInput (Type (key <> " days"))
            ]
        ]
    ] <> case inForce of
      Just time | wholeDays time == Nothing -> [ note (w.now (Tell.whole words time)) ]
      _ -> []

questions :: forall m. State -> Form -> Array (Html m)
questions st form =
  [ majority st form
  , periodQuestion st form silence { ask: w.silence, line: w.silenceShort, help: w.silenceHelp }
  , periodQuestion st form waiting { ask: w.wait, line: w.waitShort, help: w.waitHelp }
  , electionNever st form
  ]
  where
  w = st.words.settings

-- | The questions for a group about to be started.
startFields :: forall m. State -> Array (Html m)
startFields st = questions st start <> [ note st.words.settings.advice ]

-- | What stands below the button that starts it.
startTime :: forall m. State -> Html m
startTime st = electionTime st start

-- | The rules in force and, for who may change them, the same three questions.
-- | A change is offered only when an answer differs from what is in force.
rulesCard :: forall m. State -> View -> Boolean -> Html m
rulesCard st v may = card w.rules.title $
  -- always in its place, so that what is open below stays open when it comes
  [ slot if v.rulesChanged then [ note w.rules.changed ] else [] ]
    <> map (\t -> HH.p_ [ HH.text t ]) (Tell.settingsText w v.rules.config)
    <> if may then [ folded w.rules.change form ] else []
  where
  w = st.words
  here = change st
  proposed = answers st here
  -- others changed the rules while somebody chooses here
  moved = here.current /= Just v.rules.config
  form = [ note w.rules.voted ] <> questions st here <>
    [ slot if moved then [ note w.changed.rules ] else []
    , slot case proposed of
        Just c | proposed /= here.current || moved ->
          [ strongKeyed [ "silence", "wait" ] st (ProposeRules (Still.rules (fromMaybe v.rules.config here.current)) (proposal c)) w.rules.propose ]
        _ -> []
    -- below the button, as when a group is started
    , electionTime st here
    ]
  proposal c = encodeJson
    ( "t" := "propose"
        ~> "mutation" := encodeJson ("t" := "configure" ~> "config" := written c ~> jsonEmptyObject)
        ~> jsonEmptyObject
    )

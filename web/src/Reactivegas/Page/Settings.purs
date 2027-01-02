-- | The three rules of a group, asked as three questions: when a group is
-- | started, and again for the admins to change them. Nothing is chosen in
-- | advance; what is chosen in a change is what is in force until somebody
-- | presses something else.
module Reactivegas.Page.Settings
  ( answering
  , askElectionTime
  , readRules
  , asksTime
  , begin
  , begun
  , choice
  , chosenAs
  , forgetChange

  , groupName
  , nextQuestion
  , rulesCard
  , startOffer
  , startSettings
  , startStep
  , step
  , wizard
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Decode.Class (decodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Properties as HP
import Reactivegas.Model (Settings, View, bySpending, called, isAdmin, mostPaid, newestRules)
import Reactivegas.Page.Html (Html, explain, button, card, cls, folded, note, row, slot, strong, strongKeyed)
import Reactivegas.Page.State (Action(..), Periods, State, complain, inRequest, keepWritten, ofNewGroup, startSteps)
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

-- | The answers of the form that changes the rules of this group, when they are these.
chosenAs :: String -> Settings -> Array (Tuple String String)
chosenAs group config = Array.concat
  [ maybe [] (\(Tuple name _) -> [ Tuple (prefix <> "majority") name ]) (Array.find (\(Tuple _ t) -> t == config.threshold) thresholds)
  , period silence
  , period waiting
  ]
  where
  prefix = changing group
  period p = case wholeDays (p.inForce config) of
    Just n | Array.elem n p.offers -> [ Tuple (prefix <> p.key) (show n) ]
    Just n -> [ Tuple (prefix <> p.key) "other", Tuple (prefix <> p.key <> " days") (show n) ]
    Nothing -> []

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


-- | The rules of a new group, once all three are answered.
startSettings :: State -> Maybe Json
startSettings st = written <<< (_ { rules = Just newestRules }) <$> answers st start

-- | The rules as they are signed: the version of the money rules is left out
-- | when it is the first, and kept when it is not.
written :: Settings -> Json
written c = case c.rules of
  Nothing -> encodeJson { silence: c.silence, wait: c.wait, threshold: c.threshold }
  Just version -> encodeJson { silence: c.silence, wait: c.wait, threshold: c.threshold, rules: version }

forget :: forall o m. String -> H.HalogenM State Action () o m Unit
forget prefix = H.modify_ \s -> s
  { inputs = Object.filterKeys (\key -> CodeUnits.take (CodeUnits.length prefix) key /= prefix) s.inputs }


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
  for_ (periods st form) \asked -> electionFor asked >>= traverse_ \time ->
    H.modify_ _ { electionTime = Just { asked, seconds: time } }

-- | The same for the rules in force, once for each: days that leave no election
-- | are to be known before it is needed.
readRules :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
readRules = do
  st <- H.get
  for_ st.loaded \l -> do
    let
      { silence: silent, wait } = l.view.rules.config
      asked = { silence: silent, wait }
    when (map _.asked st.rulesTime /= Just asked) $ electionFor asked >>= traverse_ \time ->
      H.modify_ _ { rulesTime = Just { asked, seconds: time } }

electionFor :: forall o m. MonadAff m => Periods -> H.HalogenM State Action () o m (Maybe Number)
electionFor asked = do
  answer <- liftAff $ ask
    ( "ask" := "electionTime" ~> "silence" := asked.silence ~> "wait" := asked.wait
        ~> jsonEmptyObject
    )
  pure (hush answer >>= (hush <<< decodeJson))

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
electionTime st form = slot case timeToElect st form of
  Just time -> [ note (st.words.settings.electionTime (String.joinWith st.words.and (Tell.spans st.words time))) ]
  Nothing -> []

-- | The time the periods leave for an election, when they leave some.
timeToElect :: State -> Form -> Maybe Number
timeToElect st form = case timeLeft st form of
  Just time | time > 0.0 -> Just time
  _ -> Nothing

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
-- | `above` stands between the question and its answers, `below` after them.
question :: forall m. String -> Array (Html m) -> Array (Html m) -> Array (Html m) -> Array (Html m) -> Html m
question asked above buttons more below = HH.div [ cls "question" ]
  [ HH.p_ [ HH.text asked ]
  , slot above
  , HH.div
      [ cls "choices"
      , HP.attr (HH.AttrName "role") "group"
      , HP.attr (HH.AttrName "aria-label") asked
      ]
      buttons
  , slot more
  , slot below
  ]

-- | What a question means: in the form that changes the rules, a line that
-- | opens; where one question has the screen, why it is asked and an example,
-- | and after the answers what to take if not sure and how it is counted.
data Told = Briefly | Fully { why :: String, example :: String, unsure :: String }

told :: forall m. State -> Told -> String -> String -> { above :: Array (Html m), below :: Array (Html m) }
told st how line help = case how of
  Briefly -> { above: [ folded line [ note help ] ], below: [] }
  Fully t ->
    { above: [ explain t.why, explain t.example ]
    , below: [ explain t.unsure, folded st.words.settings.counted [ note line, note help ] ]
    }

majority :: forall m. State -> Form -> Told -> Html m
majority st form how = question w.needs text.above (map offer thresholds <> unlisted) [] text.below
  where
  w = st.words.settings
  text = told st how w.needsShort w.needsHelp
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

periodQuestion :: forall m. State -> Form -> Period -> { ask :: String, line :: String, help :: String } -> Told -> Html m
periodQuestion st form which text how = question text.ask said.above
  (map offer which.offers <> [ choice isOther key "other" w.other ])
  (if isOther then field else [])
  said.below
  where
  said = told st how text.line text.help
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
  [ majority st form Briefly
  , periodQuestion st form silence { ask: w.silence, line: w.silenceShort, help: w.silenceHelp } Briefly
  , periodQuestion st form waiting { ask: w.wait, line: w.waitShort, help: w.waitHelp } Briefly
  , electionNever st form
  ]
  where
  w = st.words.settings

-- ----------------------------------------------------------
-- Starting a group: one question to a screen
-- ----------------------------------------------------------

-- | Which screen of those a group is started with; kept with the answers, and
-- | forgotten with them.
stepKey :: String
stepKey = start.prefix <> "step"


step :: State -> String
step st = fromMaybe "" (Object.lookup stepKey st.inputs)

begun :: State -> Boolean
begun st = Array.elem (step st) startSteps

-- | Whether the questions about a new group are being answered, or some are.
answering :: State -> Boolean
answering st = begun st || Array.any (_ /= "") (Object.values (Object.filterKeys question st.inputs))
  where
  question key = ofNewGroup key && not (inRequest key) && key /= stepKey

-- | The name the group is about to have: what is written for it here, or else
-- | what was written in the request for it.
groupName :: State -> String
groupName st = fromMaybe (fromMaybe "" (Object.lookup "ask-name" st.inputs)) (Object.lookup "new-group" st.inputs)

startStep :: forall o m. MonadAff m => String -> H.HalogenM State Action () o m Unit
startStep to = do
  H.modify_ \s -> s { inputs = Object.insert stepKey to s.inputs, trouble = Nothing }
  keepWritten
  -- the answers may be from before the page was closed
  askElectionTime stepKey

-- | On to the next screen, once this one is answered.
nextQuestion :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
nextQuestion = do
  st <- H.get
  let
    now = step st
    answered = case now of
      "needs" -> isJust (threshold st start)
      "silence" -> isJust (seconds st start silence)
      "wait" -> isJust (seconds st start waiting)
      _ -> true
    -- Other is pressed, and no number of days written
    noDays = now == "silence" && other st start silence || now == "wait" && other st start waiting
  if answered then
    for_ (Array.elemIndex now startSteps >>= \i -> Array.index startSteps (i + 1)) startStep
  else complain (if noDays then _.problem.writeDays else _.problem.chooseFirst)

-- | Before the first question: what is left to do, and after a yes that it came.
startOffer :: forall m. State -> Boolean -> Array (Html m)
startOffer st asked =
  (if asked then [ HH.p_ [ HH.text w.start.yes ] ] else [])
    <> [ explain w.start.left, explain w.entrance.firstAdmin, row [ strong st (StartStep "name") w.start.begin ] ]
  where
  w = st.words

-- | The screen of the question in turn, with a way back; after the last, what
-- | was chosen, and the button that starts the group.
wizard :: forall m. State -> Html m
wizard st = card st.words.entrance.startTitle
  -- each screen is drawn anew: a line opened on one is shut on the next
  [ HK.div_ [ Tuple (step st) (HH.div_ (screen st)) ] ]

-- | What the screen in turn holds.
screen :: forall m. State -> Array (Html m)
screen st = case step st of
  "name" ->
    [ HH.label_
        [ HH.span_ [ HH.text w.start.nameAsk ]
        , HH.input [ HP.name "new-group", HP.value (groupName st), HE.onValueInput (Type "new-group") ]
        ]
    , explain w.start.nameWhy
    , explain w.start.nameExample
    , ways "" [ strongKeyed [ "new-group" ] st NextQuestion w.start.next ]
    ]
  "needs" ->
    [ majority st start (Fully { why: w.settings.needsWhy, example: w.settings.needsExample, unsure: w.settings.needsUnsure })
    , ways "name" [ strong st NextQuestion w.start.next ]
    ]
  "silence" ->
    [ periodQuestion st start silence { ask: w.settings.silence, line: w.settings.silenceShort, help: w.settings.silenceHelp }
        (Fully { why: w.settings.silenceWhy, example: w.settings.silenceExample, unsure: w.settings.silenceUnsure })
    , ways "needs" [ strongKeyed [ "silence" ] st NextQuestion w.start.next ]
    ]
  "wait" ->
    [ periodQuestion st start waiting { ask: w.settings.wait, line: w.settings.waitShort, help: w.settings.waitHelp }
        (Fully { why: w.settings.waitWhy, example: w.settings.waitExample, unsure: w.settings.waitUnsure })
    -- periods that leave no time for an election are said where they are chosen
    , electionNever st start
    , ways "silence" [ strongKeyed [ "wait" ] st NextQuestion w.start.next ]
    ]
  _ ->
    [ HH.p_ [ HH.strong_ [ HH.text w.start.chosen ] ]
    , HH.p_ [ HH.text (if name == "" then w.start.noName else w.start.named name) ]
    ]
      <> maybe [] (map (\t -> HH.p_ [ HH.text t ]) <<< Tell.settingsText w) (answers st start)
      <>
        [ electionNever st start
        , explain w.start.later
        , ways "wait" [ strong st CreateGroup w.entrance.create ]
        -- what happens if nobody signs any more is there for who asks
        , slot case timeToElect st start of
            Just _ -> [ folded w.settings.allStop [ electionTime st start ] ]
            Nothing -> []
        ]
  where
  w = st.words
  name = String.trim (groupName st)
  -- back to the screen before, or out, beside what goes on
  ways before on = row ([ button st (StartStep before) w.start.back ] <> on)

-- | The rules in force and, for who may change them, the same three questions.
-- | A change is offered only when an answer differs from what is in force. They are
-- | drawn for who reads them: nobody, where nothing can be signed.
rulesCard :: forall m. State -> View -> String -> Html m
rulesCard st v me = card w.rules.title $
  -- always in its place, so that what is open below stays open when it comes
  [ slot if v.rulesChanged then [ note w.rules.changed ] else [] ]
    <> map (\t -> HH.p_ [ HH.text t ]) (Tell.settingsText w v.rules.config)
    <> [ slot if maybe false (\t -> t.seconds <= 0.0 && t.asked == { silence: v.rules.config.silence, wait: v.rules.config.wait }) st.rulesTime then [ note w.settings.electionNever ] else [] ]
    <> [ note w.settings.peopleNeed ]
    <> [ slot if not (Array.null waiting) then [ note (if me /= "" && Array.all (\p -> p.proposer == me) waiting then w.rules.pendingYours else w.rules.pending) ] <> map awaits waiting <> [ row [ button st (Open [ "proposals" ]) w.proposals.title ] ] else [] ]
    <> (if may then [ folded w.rules.change form ] else if me == "" || Array.null v.presentAdmins then [] else [ note (w.rules.adminsChange (String.joinWith ", " (map (called st.names) v.presentAdmins))) ])
    <> (if isNewest v.rules.config then [] else [ folded w.rules.newer newer ])
  where
  may = isAdmin v me
  waiting = Array.filter (\p -> isJust (p.change.mutation >>= _.config)) v.proposals
  -- who proposed cannot approve it: whose yes it takes is said here, not only there
  awaits p
    | me == "" || isJust p.due || Array.null p.awaited = HH.text ""
    | otherwise = note (w.proposals.waitsFor p.needs (String.joinWith ", " (map (Tell.them w (called st.names) me) p.awaited)))

  -- the money rules this page knows and the group is not on yet
  newer = map explain ((if mostPaid v.rules.config then [] else w.rules.newerPledges) <> (if bySpending v.rules.config then [] else [ w.rules.newerSharing ]) <> [ w.rules.newerProducers, w.rules.newerKept ])
    <> [ note w.rules.newerAdmins ]
    <>
    if proposedAlready then [ note w.rules.newerProposed ]
    else if may then
      [ row
          [ strong st (ProposeRules (Still.rules v.rules.config) (proposal (v.rules.config { rules = Just newestRules })))
              w.rules.newerPropose
          ]
      ]
    else []
  proposedAlready = Array.any (\p -> maybe false (maybe false isNewest <<< _.config) p.change.mutation) v.proposals
  isNewest config = maybe false (_ >= newestRules) config.rules
  w = st.words
  here = change st
  proposed = answers st here
  -- others changed the rules while somebody chooses here
  moved = here.current /= Just v.rules.config
  form = [ explain w.rules.voted ] <> questions st here <>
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

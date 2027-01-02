-- | The assistant of a member: the group is copied for it, and what it answers is
-- | read back here as things to sign, one at a time and in plain words.
module Reactivegas.Page.Assistant
  ( askOwn
  , assistantCards
  , changeStep
  , checkOwn
  , forgetOwn
  , forgetTalk
  , keepOwn
  , leaveStep
  , leaveSteps
  , signStep
  , readAnswer
  , takeIn
  , tellAssistant
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (for)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Reactivegas.Assistant (Reader, Said, Step, numbers, orderOf, priced, proposed, renumbered, sentence, told, unpriced)
import Reactivegas.Assistant.Asking as Asking
import Reactivegas.Browser as Browser
import Reactivegas.Model (seenBy)
import Reactivegas.Page.Html (Card, Html, button, card, cls, explain, field, folded, longField, note, pick, row, secret, slot, strong, typed)
import Reactivegas.Page.Orders (fill)
import Reactivegas.Page.Part (Part(..), purchaseThing)
import Reactivegas.Page.State (Action(..), Handler, State, complain, copy, goTo, inView, keep, keepSteps, ownKey, signShown, stillIn)
import Reactivegas.Rules (ask)
import Reactivegas.Supply (bare)
import Reactivegas.Talk (decoded)

-- | What waits to be signed; then the talk with one's own assistant, if there is
-- | one, or the two ways to ask an assistant for it.
assistantCards :: forall m. Card -> Array (Html m)
assistantCards c = case Array.uncons st.steps, st.own of
  Just { head, tail }, own -> [ stepCard c head tail ] <> maybe [] (\o -> [ talkCard c o ]) own
  Nothing, Just own -> [ talkCard c own, folded w.own.byCopying (copying c) ]
  Nothing, Nothing -> [ card w.title (copying c), folded w.own.title (bringOwn c) ]
  where
  st = c.st
  w = c.words.assistant

stepCard :: forall m. Card -> Step -> Array Step -> Html m
stepCard c step after = card (w.toSign (Array.length st.steps)) $
  ( case sentence { view: c.view, me: c.me, names: st.names, words: c.words } step of
      Right said ->
        [ HH.p_ [ HH.strong_ [ HH.text said.does ] ]
        , slot (if Array.null said.more then [] else [ HH.ul_ (map (\l -> HH.li_ [ HH.text l ]) said.more) ])
        , row $
            [ strong st (SignStep step said) w.sign ]
              <> (if isJust (orderOf step.payload) then [ button st (ChangeStep step) w.change ] else [])
              <> [ button st (LeaveStep step) w.leaveOut ]
        ]
      Left why ->
        [ HH.p_ [ HH.strong_ [ HH.text w.cannot ] ]
        , HH.p [ cls "trouble" ] [ HH.text (why c.words) ]
        , row [ button st (LeaveStep step) w.leaveOut ]
        ]
  )
    <> [ note (w.first (Array.length after)) ]
    <> (if Array.null after then [] else [ row [ button st LeaveSteps w.leaveAll ] ])
  where
  st = c.st
  w = c.words.assistant

-- | The group is copied into a chat, and its answer pasted back.
copying :: forall m. Card -> Array (Html m)
copying c =
  [ note w.how
  , note w.sees
  , row case st.assistantHow of
      Just _ -> [ strong st (TellAssistant false) w.copy, button st (TellAssistant true) w.copyWithNames ]
      Nothing -> [ HH.a [ cls "button", HP.href "assistant.txt", HP.target "_blank" ] [ HH.text w.copy ] ]
  , longField st answerKey w.answer
  , row [ button st (if String.trim (typed st answerKey) == "" then Unwritten _.assistant.nothingPasted else ReadAnswer) w.read ]
  , explain w.onlyYou
  ]
  where
  st = c.st
  w = c.words.assistant

-- | The talk with one's own assistant about this group. It is kept nowhere.
talkCard :: forall m. Card -> Asking.Own -> Html m
talkCard c own = card w.title
  [ HH.div_ (map turn st.chat)
  , longField st lineKey (if Array.null st.chat then w.own.ask else w.own.more)
  , row
      [ strong st (if String.trim (typed st lineKey) == "" then Unwritten _.assistant.own.nothingAsked else AskOwn) w.own.send
      , slot (if Array.null st.chat then [] else [ button st ForgetTalk w.own.anew ])
      ]
  , note (if own.names then w.own.seesNames else w.own.sees)
  , folded w.own.which $
      [ note (w.own.using own.model.name) ] <>
        if Array.null st.ownModels then [ row [ button st CheckOwn w.own.another, button st ForgetOwn w.own.forget ] ]
        else choosing c
  ]
  where
  st = c.st
  w = c.words.assistant
  names = numbers { view: c.view, me: c.me, names: st.names, words: c.words }
  turn l = HH.div [ cls (if l.mine then "turn own" else "turn") ]
    [ HH.b_ [ HH.text (if l.mine then w.own.you else w.own.it) ], HH.p_ [ HH.text (if l.mine then l.text else heard (Asking.spoken names l.text)) ] ]
  heard s = if s.says == "" then w.own.prepared else s.says

-- | How one brings an assistant: a key, and then the model.
bringOwn :: forall m. Card -> Array (Html m)
bringOwn c =
  [ note w.how
  , HH.p_ [ HH.a [ HP.href "https://openrouter.ai/settings/keys", HP.target "_blank", HP.rel "noopener noreferrer" ] [ HH.text w.getKey ] ]
  , secret st "own key" "off" w.key
  , note w.kept
  ] <>
    if Array.null st.ownModels then [ row [ button st (if String.trim (typed st "own key") == "" then Unwritten _.assistant.own.noKey else CheckOwn) w.check ] ]
    else choosing c
  where
  st = c.st
  w = c.words.assistant.own

-- | The model: one of the most used, or any other by its name.
choosing :: forall m. Card -> Array (Html m)
choosing c =
  [ pick st "own model" w.model w.choose (map (\m -> { value: m.id, label: m.name <> ": " <> costing m }) st.ownModels)
  , note w.popular
  , field st "own other model" w.other
  , HH.p_ [ HH.a [ HP.href "https://openrouter.ai/models", HP.target "_blank", HP.rel "noopener noreferrer" ] [ HH.text w.allModels ] ]
  , row [ strong st (KeepOwn false) w.begin, button st (KeepOwn true) w.beginWithNames ]
  ]
  where
  st = c.st
  w = c.words.assistant.own
  costing m = let much = Asking.costs m in if much.free then w.free else maybe w.nearlyFree w.costs much.cents

answerKey :: String
answerKey = "assistant answer"

lineKey :: String
lineKey = "own line"

-- | The key just written, or the one there is.
keyOf :: State -> String
keyOf st = case String.trim (typed st "own key") of
  "" -> maybe "" _.key st.own
  key -> key

checkOwn :: forall o m. MonadAff m => Handler o m
checkOwn = H.gets keyOf >>= (liftAff <<< Asking.models) >>= case _ of
  Left why -> refused why
  Right some -> H.modify_ _ { ownModels = some }

-- | Talk with this model from now on, also in the middle of a talk. One written by
-- | hand goes before one chosen in the list.
keepOwn :: forall o m. MonadAff m => Boolean -> Handler o m
keepOwn names = do
  st <- H.get
  let key = keyOf st
  chosen <- case String.trim (typed st "own other model"), Array.find (\m -> m.id == typed st "own model") st.ownModels of
    "", Just m -> pure (Right m)
    "", Nothing -> pure (Left Nothing)
    other, _ -> liftAff (Asking.model key other) <#> lmap Just
  case chosen of
    Left Nothing -> complain _.assistant.own.noModel
    Left (Just why) -> refused why
    Right model -> do
      let own = { key, model, names }
      keep ownKey (encodeJson own)
      H.modify_ \s -> s
        { own = Just own
        , ownModels = []
        , inputs = Object.filterKeys (\k -> not (Array.elem k [ "own key", "own model", "own other model" ])) s.inputs
        , trouble = Nothing
        , noted = Just { refused: false, what: _.assistant.own.begun }
        }

forgetOwn :: forall o m. MonadAff m => Handler o m
forgetOwn = do
  liftEffect (Browser.remove ownKey)
  H.modify_ _ { own = Nothing, chat = [], noted = Just { refused: false, what: _.assistant.own.forgotten } }

forgetTalk :: forall o m. MonadAff m => Handler o m
forgetTalk = H.modify_ _ { chat = [], trouble = Nothing, noted = Nothing }

-- | Say one more line to one's own assistant, with the group as it is now; what it
-- | prepared goes among the things to sign.
askOwn :: forall o m. MonadAff m => Handler o m
askOwn = reading \r -> do
  st <- H.get
  let
    line = { mine: true, text: String.trim (typed st lineKey) }
    how own = fromMaybe "" st.assistantHow <> "\n" <> inPage <> "\n\n" <> stringify (told own.names r)
  for_ st.own \own -> for_ st.group \group -> do
    H.modify_ \s -> s { chat = Array.snoc s.chat line, inputs = Object.delete lineKey s.inputs }
    liftAff (Asking.answer own (how own) (Array.snoc st.chat line)) >>= \said -> stillIn group case said of
      Left why -> do
        H.modify_ \s -> s { chat = st.chat, inputs = Object.insert lineKey line.text s.inputs }
        refused why
      Right text -> do
        H.modify_ \s -> s { chat = Array.snoc s.chat { mine: false, text } }
        for_ (Asking.spoken (numbers r) text).prepared (putIn (pure unit))

-- | The instructions are written for who copies and pastes.
inPage :: String
inPage = "Here they talk with you inside their page, which reads your answer by itself: never tell them to copy or to paste. What is signed already is in the group below, which is always as it is now."

refused :: forall o m. MonadAff m => Asking.Refusal -> Handler o m
refused why = complain \w -> w.assistant.own.refused why.why <> if why.said == "" then "" else " " <> w.assistant.own.itSaid why.said
-- | Who the page speaks to, in the group in view.
reading :: forall o m. MonadAff m => (Reader -> Handler o m) -> Handler o m
reading go = do
  st <- H.get
  inView >>= traverse_ \entry -> for_ st.loaded \l ->
    go { view: l.view, me: entry.identity, names: seenBy entry.identity st.names, words: st.words }

-- | The instructions, and the group below them.
tellAssistant :: forall o m. MonadAff m => Boolean -> Handler o m
tellAssistant withNames = reading \r -> do
  how <- H.gets _.assistantHow
  let text = fromMaybe "" how <> "\n" <> stringify (told withNames r)
  if String.length text <= most then copy _.assistant.copied text
  else do
    liftEffect (Browser.saveFile "reactivegas-assistant.txt" text)
    H.modify_ _ { trouble = Nothing, noted = Just { refused: false, what: _.assistant.savedForIt } }
  where
  -- a chat cuts or refuses what is much longer
  most = 60000

readAnswer :: forall o m. MonadAff m => Handler o m
readAnswer = H.gets (flip typed answerKey) >>= takeIn

-- | Put what an assistant wrote among the things to sign, in the place of what
-- | was there. The rules read it as they would if it came signed.
takeIn :: forall o m. MonadAff m => String -> Handler o m
takeIn = putIn (goTo Purchases [ "assistant" ])

-- | The same, and then this.
putIn :: forall o m. MonadAff m => Handler o m -> String -> Handler o m
putIn next text = reading \r -> case proposed r text of
  Left why -> complain why
  Right payloads -> liftAff (ask (encodeJson { ask: "drafted", text: stringify (encodeJson { steps: map bare payloads }) })) >>= case _ of
    Left _ -> complain _.assistant.unreadable
    Right _ -> do
      H.modify_ \s -> s { steps = map { payload: _, cost: Nothing } payloads, inputs = Object.delete answerKey s.inputs }
      price
      next
      H.modify_ _ { trouble = Nothing, noted = Just { refused: false, what: \w -> w.assistant.ready (Array.length payloads) } }

-- | Have the rules say what the orders come to, and keep all of it on this device.
price :: forall o m. MonadAff m => Handler o m
price = do
  st <- H.get
  for_ st.loaded \l -> do
    steps <- for (map (\s -> s { payload = renumbered l.view s.payload }) st.steps) \step -> case unpriced l.view step of
      Nothing -> pure step
      Just of' -> liftAff (ask (encodeJson { ask: "cost", goods: map (bare <<< encodeJson) of'.goods, lines: of'.lines })) <#> \r -> case r >>= decoded of
        Right cost -> priced cost step
        Left _ -> step
    H.modify_ _ { steps = steps }
    keepSteps l.group

-- | Sign the first of them, if in the group as it is now it would still do what
-- | was read.
signStep :: forall o m. MonadAff m => Step -> Said -> Handler o m
signStep step said = reading \r -> do
  left <- H.gets (Array.length <<< _.steps)
  let
    still v = case sentence r { view = v } step of
      Right now | now == said -> Nothing
      _ -> Just _.assistant.changedMeanwhile
  signShown still (\w -> (if left == 1 then w.assistant.signedLast else w.assistant.signed) said.does) step.payload
  after <- H.get
  when (isNothing after.trouble) (without step *> price)

-- | An order can be put in the boxes of its purchase, to be changed by hand.
changeStep :: forall o m. MonadAff m => Step -> Handler o m
changeStep step = for_ (orderOf step.payload) \order -> do
  without step
  goTo Purchases (purchaseThing order.purchase "order")
  fill order.purchase order.lines

leaveStep :: forall o m. MonadAff m => Step -> Handler o m
leaveStep step = without step *> H.modify_ _ { noted = Just { refused: false, what: _.assistant.leftOut } }

leaveSteps :: forall o m. MonadAff m => Handler o m
leaveSteps = do
  H.modify_ _ { steps = [], noted = Just { refused: false, what: _.assistant.leftOut } }
  H.gets _.loaded >>= traverse_ (keepSteps <<< _.group)

-- | What is done with leaves the list, if it is still the first there.
without :: forall o m. MonadAff m => Step -> Handler o m
without step = do
  H.modify_ \s -> s { steps = if map text (Array.head s.steps) == Just (text step) then Array.drop 1 s.steps else s.steps }
  H.gets _.loaded >>= traverse_ (keepSteps <<< _.group)
  where
  text = stringify <<< _.payload

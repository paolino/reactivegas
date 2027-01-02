-- | The assistant of a member: the group is copied for it, and what it answers is
-- | read back here as things to sign, one at a time and in plain words.
module Reactivegas.Page.Assistant
  ( assistantCards
  , changeStep
  , leaveStep
  , leaveSteps
  , signStep
  , readAnswer
  , takeIn
  , tellAssistant
  ) where

import Prelude

import Data.Argonaut.Core (stringify, stringifyWithIndent)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String as String
import Data.Traversable (for)
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Reactivegas.Assistant (Reader, Said, Step, orderOf, priced, proposed, sentence, told, unpriced)
import Reactivegas.Model (seenBy)
import Reactivegas.Page.Html (Card, Html, button, card, cls, explain, longField, note, row, slot, strong, typed)
import Reactivegas.Page.Orders (fill)
import Reactivegas.Page.Part (Part(..), purchaseThing)
import Reactivegas.Page.State (Action(..), Handler, complain, copy, goTo, inView, keepSteps, signShown)
import Reactivegas.Rules (ask)
import Reactivegas.Supply (bare)
import Reactivegas.Talk (decoded)

-- | What waits to be signed, alone as long as there is some; then the way to ask
-- | the assistant for it.
assistantCards :: forall m. Card -> Array (Html m)
assistantCards c = case Array.uncons st.steps of
  Just { head, tail } ->
    [ card (w.toSign (Array.length st.steps)) $
        ( case sentence { view: c.view, me: c.me, names: st.names, words: c.words } head of
            Right said ->
              [ HH.p_ [ HH.strong_ [ HH.text said.does ] ]
              , slot (if Array.null said.more then [] else [ HH.ul_ (map (\l -> HH.li_ [ HH.text l ]) said.more) ])
              , row $
                  [ strong st (SignStep head said) w.sign ]
                    <> (if isJust (orderOf head.payload) then [ button st (ChangeStep head) w.change ] else [])
                    <> [ button st (LeaveStep head) w.leaveOut ]
              ]
            Left why ->
              [ HH.p_ [ HH.strong_ [ HH.text w.cannot ] ]
              , HH.p [ cls "trouble" ] [ HH.text (why c.words) ]
              , row [ button st (LeaveStep head) w.leaveOut ]
              ]
        )
          <> [ note (w.first (Array.length tail)) ]
          <> (if Array.null tail then [] else [ row [ button st LeaveSteps w.leaveAll ] ])
    ]
  Nothing ->
    [ card w.title
        [ note w.how
        , note w.sees
        , row case st.assistantHow of
            Just _ -> [ strong st (TellAssistant false) w.copy, button st (TellAssistant true) w.copyWithNames ]
            Nothing -> [ HH.a [ cls "button", HP.href "assistant.txt", HP.target "_blank" ] [ HH.text w.copy ] ]
        , longField st answerKey w.answer
        , row [ button st (if String.trim (typed st answerKey) == "" then Unwritten _.assistant.nothingPasted else ReadAnswer) w.read ]
        , explain w.onlyYou
        ]
    ]
  where
  st = c.st
  w = c.words.assistant

answerKey :: String
answerKey = "assistant answer"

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
  copy _.assistant.copied (fromMaybe "" how <> "\n" <> stringifyWithIndent 1 (told withNames r))

readAnswer :: forall o m. MonadAff m => Handler o m
readAnswer = H.gets (flip typed answerKey) >>= takeIn

-- | Put what an assistant wrote among the things to sign, in the place of what
-- | was there. The rules read it as they would if it came signed.
takeIn :: forall o m. MonadAff m => String -> Handler o m
takeIn text = reading \r -> case proposed r text of
  Left why -> complain why
  Right payloads -> liftAff (ask (encodeJson { ask: "drafted", text: stringify (encodeJson { steps: map bare payloads }) })) >>= case _ of
    Left _ -> complain _.assistant.unreadable
    Right _ -> do
      H.modify_ \s -> s { steps = map { payload: _, cost: Nothing } payloads, inputs = Object.delete answerKey s.inputs }
      price
      goTo Purchases [ "assistant" ]
      H.modify_ _ { trouble = Nothing, noted = Just { refused: false, what: \w -> w.assistant.ready (Array.length payloads) } }

-- | Have the rules say what the orders come to, and keep all of it on this device.
price :: forall o m. MonadAff m => Handler o m
price = do
  st <- H.get
  for_ st.loaded \l -> do
    steps <- for st.steps \step -> case unpriced l.view step of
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

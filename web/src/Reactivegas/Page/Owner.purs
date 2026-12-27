-- | Whoever runs the server says here who can create a group on it. They take
-- | over once, with the PIN they started the server with; from then on each
-- | thing they say is signed with a key that this browser and their password
-- | make together, and that is kept nowhere.
module Reactivegas.Page.Owner
  ( arrive
  , does
  , page
  ) where

import Prelude

import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String as String
import Effect.Aff (Aff)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Reactivegas.Browser as Browser
import Reactivegas.Home as Home
import Reactivegas.Page.Html (Html, card, cls, danger, field, folded, keyed, note, password, row, slot, strongKeyed)
import Reactivegas.Page.State (Action(..), Handler, Owner, OwnerAct(..), State, complain, failed, input, reload, say, working)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))
import Reactivegas.Words (Words)

-- | The owner's page is opened, by its own address or by the link of an email.
arrive :: forall o m. MonadAff m => String -> Handler o m
arrive asks = do
  _ <- reload
  liftAff (map (_ >>= parsed) (request (Browser.get "/owner"))) >>= case _ of
    Left t -> failed t
    Right (there :: { named :: Boolean, open :: Boolean }) -> do
      here <- liftEffect (Browser.load keptAs)
      H.modify_ _
        { owner = Just
            { asks: if asks == "" then Nothing else Just asks
            , named: there.named
            , open: there.open
            , here: isJust here
            , allowed: Nothing
            }
        }

-- | Under what name this browser keeps the public half of the owner's key. It
-- | says which identity makes it, and whether a password is the right one.
keptAs :: String
keptAs = "owner-key"

type Answer = { changed :: Boolean, founders :: Array { identifier :: String, group :: Maybe String } }

does :: forall o m. MonadAff m => OwnerAct -> Handler o m
does = case _ of
  TakeOver -> working do
    pin <- String.trim <$> input "owner-pin"
    one <- input "owner-new"
    two <- input "owner-again"
    if pin == "" then complain _.owner.writePin
    else if one == "" then complain _.problem.writePassword
    else if one /= two then complain _.problem.differentPasswords
    else do
      home <- reload
      when (Array.null home.secrets) do
        secret <- liftEffect randomHex
        liftEffect (Home.addSecrets [ secret ] *> Browser.persist)
        void reload
      tell "takeOver" (Just pin) one \_ -> do
        H.modify_ \s -> s { owner = map _ { named = true, open = false, here = true } s.owner }
        say _.owner.tookOver
  Allow who -> allow who
  AllowWritten -> String.trim <$> input "owner-allow" >>= \who ->
    if who == "" then complain _.owner.writeIdentifier else allow who
  Disallow who -> asked "disallow" (Just who) \r ->
    say if r.changed then _.owner.disallowed else _.owner.usedAlready
  ShowAllowed -> asked "list" Nothing (const (pure unit))
  NotNow -> do
    liftEffect (Browser.setAddressPart "owner")
    H.modify_ \s -> s { owner = map _ { asks = Nothing } s.owner }
  where
  allow who = asked "allow" (Just who) \r -> do
    liftEffect (Browser.setAddressPart "owner")
    H.modify_ \s -> s { owner = map _ { asks = Nothing } s.owner, inputs = Object.delete "owner-allow" s.inputs }
    say if r.changed then _.owner.allowed else _.owner.allowedAlready

-- | Say this with the password in view, which goes once it was used: each
-- | thing said asks for it again.
asked :: forall o m. MonadAff m => String -> Maybe String -> (Answer -> Handler o m) -> Handler o m
asked act about done = working do
  secret <- input "owner-password"
  if secret == "" then complain _.owner.writePassword else tell act about secret done

tell :: forall o m. MonadAff m => String -> Maybe String -> String -> (Answer -> Handler o m) -> Handler o m
tell act about secret done = do
  secrets <- H.gets _.home.secrets
  kept <- liftEffect (Browser.load keptAs)
  let key = if act == "takeOver" then Nothing else kept
  liftAff (signed secrets key >>>= \said -> send said.key said.sent) >>= case _ of
    Left t | t.error == "wrongPassword" -> complain _.owner.wrongPassword
    Left t -> failed t
    Right { key: mine, answer } -> do
      liftEffect (Browser.save keptAs mine)
      H.modify_ \s -> s
        { owner = map _ { allowed = Just answer.founders, here = true } s.owner
        , inputs = Array.foldr Object.delete s.inputs [ "owner-pin", "owner-new", "owner-again", "owner-password" ]
        }
      done answer
  where
  signed :: Array String -> Maybe String -> Aff (Either Trouble { key :: String, sent :: Json })
  signed secrets key = do
    time <- liftEffect Browser.nowExactly
    server <- liftEffect Browser.host
    ask
      ( "ask" := "ownerSays"
          ~> "secrets" := secrets
          ~> "password" := Browser.plain secret
          ~> "server" := server
          ~> "key" := key
          ~> "act" := act
          ~> "identifier" := about
          ~> "time" := time
          ~> jsonEmptyObject
      ) >>>= \sent -> pure ((\(k :: { key :: String }) -> { key: k.key, sent }) <$> decoded sent)
  send :: String -> Json -> Aff (Either Trouble { key :: String, answer :: Answer })
  send key sent =
    map (_ >>= parsed) (request (Browser.post "/owner" (stringify sent)))
      >>>= \answer -> pure (Right { key, answer })

page :: forall m. State -> Owner -> Html m
page st o = slot
  [ slot case o.asks of
      Just who | o.named -> [ asksCard st who ]
      _ -> []
  , slot
      if not o.named && not o.open then [ card w.title [ note w.noOwner, HH.p_ [ HH.code_ [ HH.text "reactivegas serve … --owner-pin PIN" ] ] ] ]
      else if not o.named then [ card w.takeOverTitle (takeOver st w.takeOverExplain) ]
      else if isJust o.asks then []
      else [ allowedCard st o ]
  , slot (if o.named && o.open then [ card w.again [ folded w.againTitle (takeOver st w.againExplain) ] ] else [])
  , HH.p [ cls "note" ] [ HH.a [ HP.href "/" ] [ HH.text w.toGroups ] ]
  ]
  where
  w = st.words.owner

takeOver :: forall m. State -> String -> Array (Html m)
takeOver st explain =
  [ note explain
  , password st "owner-pin" w.owner.pin
  , note w.owner.choose
  , password st "owner-new" w.identity.password
  , password st "owner-again" w.identity.again
  , row [ strongKeyed [ "owner-pin", "owner-new", "owner-again" ] st (OwnerDoes TakeOver) w.owner.takeOver ]
  , note w.owner.ifLost
  ]
  where
  w = st.words

-- | What the link of an email opens: who asks, and the two answers.
asksCard :: forall m. State -> String -> Html m
asksCard st who = card w.asksTitle
  [ note w.asksExplain
  , HH.p_ [ HH.code_ [ HH.text who ] ]
  , password st "owner-password" w.password
  , row
      [ strongKeyed [ "owner-password" ] st (OwnerDoes (Allow who)) w.allow
      , keyed [] st (OwnerDoes NotNow) w.notNow
      ]
  ]
  where
  w = st.words.owner

allowedCard :: forall m. State -> Owner -> Html m
allowedCard st o = card w.title $
  [ note w.explain
  , password st "owner-password" w.password
  , row [ strongKeyed [ "owner-password" ] st (OwnerDoes ShowAllowed) w.show ]
  , slot (maybe [] (listed w) o.allowed)
  , folded w.byHand
      [ field st "owner-allow" w.identifier
      , row [ keyed [ "owner-allow" ] st (OwnerDoes AllowWritten) w.allow ]
      ]
  ]
  where
  w = st.words.owner
  listed :: _ -> Array { identifier :: String, group :: Maybe String } -> Array (Html m)
  listed _ [] = [ note w.nobody ]
  listed _ some = map each some
  each f = row
    [ HH.code_ [ HH.text f.identifier ]
    , HH.span [ cls "note" ] [ HH.text (if isJust f.group then w.created else w.waiting) ]
    , if isJust f.group then HH.text "" else danger st (OwnerDoes (Disallow f.identifier)) w.disallow
    ]

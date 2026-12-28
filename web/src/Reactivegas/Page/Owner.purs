-- | Whoever runs the server says here who can create a group on it. They take
-- | over once, with the PIN they started the server with; from then on each
-- | thing they say is signed with a key that this browser and their password
-- | make together, and that is kept nowhere.
module Reactivegas.Page.Owner
  ( arrive
  , does
  , page
  , startOwn
  ) where

import Prelude

import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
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
import Reactivegas.Page.Html (Html, explain, card, cls, danger, field, folded, keyed, note, onShow, password, row, slot, strongKeyed)
import Reactivegas.Page.Settings as Settings
import Reactivegas.Page.State (Action(..), Handler, Owner, OwnerAct(..), State, canStart, complain, failed, input, keptAs, lookForFounding, ofOwner, reload, say, working)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))

-- | The owner's page is opened, by its own address or by the link of an email.
arrive :: forall o m. MonadAff m => String -> Handler o m
arrive asks = do
  _ <- reload
  liftAff ofOwner >>= case _ of
    Left t -> failed t
    Right server -> do
      here <- liftEffect (Browser.load keptAs)
      H.modify_ _
        { owner = Just
            { asks: if asks == "" then Nothing else Just asks
            , server
            , here: isJust server.key && here == server.key
            , allowed: Nothing
            }
        }



type Answer = { changed :: Boolean, founders :: Array { identifier :: String, group :: Maybe String } }

does :: forall o m. MonadAff m => OwnerAct -> Handler o m
does = case _ of
  TakeOver -> working do
    pin <- String.trim <$> input "owner-pin"
    one <- input "owner-new"
    two <- input "owner-again"
    shown <- H.gets (flip onShow "owner-new")
    if pin == "" then complain _.owner.writePin
    else if one == "" then complain _.problem.writePassword
    -- one that was read while it was written is not asked for twice
    else if not shown && one /= two then complain _.problem.differentPasswords
    else do
      home <- reload
      when (Array.null home.secrets) do
        secret <- liftEffect randomHex
        liftEffect (Home.addSecrets [ secret ] *> Browser.persist)
        void reload
      tell "takeOver" (Just pin) one (const (say _.owner.tookOver))
  Allow who -> allow who
  AllowWritten -> String.trim <$> input "owner-allow" >>= \who ->
    if who == "" then complain _.owner.writeIdentifier else allow who
  StartOwn who -> asked "allow" (Just who) \_ -> do
    lookForFounding
    st <- H.get
    if canStart st then Settings.startStep "name"
    -- the yes is recorded: why it could not be seen is said already
    else when (isNothing st.trouble) (complain _.letter.notYet)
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
-- |
-- | A take over whose answer was lost may have been done: the server is asked.
asked :: forall o m. MonadAff m => String -> Maybe String -> (Answer -> Handler o m) -> Handler o m
asked act about done = working do
  secret <- input "owner-password"
  if secret == "" then complain _.owner.writePassword else tell act about secret done

tell :: forall o m. MonadAff m => String -> Maybe String -> String -> (Answer -> Handler o m) -> Handler o m
tell act about secret done = do
  secrets <- H.gets _.home.secrets
  now <- liftAff ofOwner
  for_ now \server -> H.modify_ \s -> s { owner = map _ { server = server } s.owner }
  let key = if act == "takeOver" then Nothing else either (const Nothing) _.key now
  liftAff (signed secrets key) >>= case _ of
    -- it is known to be the password only where that key was made
    Left t | t.error == "wrongPassword" -> do
      kept <- liftEffect (Browser.load keptAs)
      complain if isJust key && kept == key then _.owner.wrongPassword else _.refusals.notTheOwner
    Left t -> failed t
    Right said -> do
      -- known here before it is said: its answer may be lost
      before <- liftEffect (Browser.load keptAs)
      when (act == "takeOver" && (isNothing before || before /= either (const Nothing) _.key now)) $
        liftEffect (Browser.save keptAs said.key)
      liftAff (send said.sent) >>= case _ of
        Right answer -> did said.key (Just answer.founders) *> done answer
        Left t
          | act /= "takeOver" -> failed t
          | otherwise -> do
              there <- liftAff ofOwner
              case there of
                -- a PIN still taken was not used
                Right server | server.key == Just said.key && not server.open -> did said.key Nothing *> done { changed: true, founders: [] }
                _ -> failed t
  where
  did :: String -> Maybe (Array { identifier :: String, group :: Maybe String }) -> Handler o m
  did mine founders = do
    liftEffect (Browser.save keptAs mine)
    H.modify_ \s -> s
      { owner = map
          ( \o -> o
              { allowed = founders
              , here = true
              , server = if act == "takeOver" then o.server { key = Just mine, open = false } else o.server
              }
          )
          s.owner
      , inputs = Array.foldr Object.delete s.inputs (Array.concatMap (\key -> [ key, "shown " <> key ]) [ "owner-pin", "owner-new", "owner-again", "owner-password" ])
      }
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
  send :: Json -> Aff (Either Trouble Answer)
  send sent = map (_ >>= parsed) (request (Browser.post "/owner" (stringify sent)))

-- | A new group for who runs the server: nobody has to say yes to them.
startOwn :: forall m. State -> String -> Html m
startOwn st who = card w.entrance.startTitle
  [ note w.owner.ownGroup
  , password st "owner-password" w.owner.password
  , row [ strongKeyed [ "owner-password" ] st (OwnerDoes (StartOwn who)) w.start.begin ]
  ]
  where
  w = st.words

page :: forall m. State -> Owner -> Html m
page st o = slot
  [ slot
      if not server.onRequest then [ card w.title [ note w.anybody, startWith "--ask-at EMAIL --owner-pin PIN" ] ]
      else if not named then unowned
      else if Array.null st.home.secrets then [ card w.title [ note w.elsewhere, note w.bring ] ]
      else case o.asks of
        Just who -> [ asksCard st o who ]
        Nothing -> [ allowedCard st o ]
  , slot
      if not (server.onRequest && named) then []
      else if server.open then [ card w.again [ folded w.againTitle (takeOver st w.againExplain) ] ]
      else if server.worn then [ card w.again [ note w.worn ] ]
      else []
  , HH.p [ cls "note" ] [ HH.a [ HP.href "/" ] [ HH.text w.toGroups ] ]
  ]
  where
  w = st.words.owner
  server = o.server
  named = isJust server.key
  startWith settings = HH.p_ [ HH.code_ [ HH.text ("reactivegas serve … " <> settings) ] ]
  unowned
    | server.open = [ card w.takeOverTitle (takeOver st w.takeOverExplain) ]
    | server.worn = [ card w.title [ note w.worn ] ]
    | otherwise = [ card w.title ([ note w.noOwner, startWith "--owner-pin PIN" ] <> maybe [] fromTerminal o.asks) ]
  -- who has no page to allow them from
  fromTerminal who = [ note w.terminal, HH.p_ [ HH.code_ [ HH.text ("reactivegas founder allow " <> who <> " --data …") ] ] ]

takeOver :: forall m. State -> String -> Array (Html m)
takeOver st why =
  [ note why
  , password st "owner-pin" w.owner.pin
  , note w.owner.choose
  , password st "owner-new" w.identity.password
  , if onShow st "owner-new" then HH.text "" else password st "owner-again" w.identity.again
  , row [ strongKeyed [ "owner-pin", "owner-new", "owner-again" ] st (OwnerDoes TakeOver) w.owner.takeOver ]
  , note w.owner.ifLost
  ]
  where
  w = st.words

-- | What the link of an email opens: who asks, and the two answers.
asksCard :: forall m. State -> Owner -> String -> Html m
asksCard st o who = card w.asksTitle
  [ note w.asksExplain
  , HH.p_ [ HH.code_ [ HH.text who ] ]
  , slot (if o.here then [] else [ note w.elsewhere ])
  , password st "owner-password" w.password
  , row
      [ strongKeyed [ "owner-password" ] st (OwnerDoes (Allow who)) w.allow
      , keyed [] st (OwnerDoes NotNow) w.notNow
      ]
  ]
  where
  w = st.words.owner

allowedCard :: forall m. State -> Owner -> Html m
allowedCard st o = card w.title
  [ explain w.explain
  , slot (if o.here then [] else [ note w.elsewhere ])
  , password st "owner-password" w.password
  , row [ strongKeyed (if byHand then [] else [ "owner-password" ]) st (OwnerDoes ShowAllowed) w.show ]
  , slot (maybe [] listed o.allowed)
  , folded w.byHand
      [ field st "owner-allow" w.identifier
      -- with somebody written here, the key of the keyboard is for them
      , row [ keyed (if byHand then [ "owner-allow", "owner-password" ] else [ "owner-allow" ]) st (OwnerDoes AllowWritten) w.allow ]
      ]
  ]
  where
  w = st.words.owner
  byHand = String.trim (fromMaybe "" (Object.lookup "owner-allow" st.inputs)) /= ""
  listed = case _ of
    [] -> [ note w.nobody ]
    some -> map each some
  each f = row
    [ HH.code_ [ HH.text f.identifier ]
    , HH.span [ cls "note" ] [ HH.text (if isJust f.group then w.created else w.waiting) ]
    , if isJust f.group then HH.text "" else danger st (OwnerDoes (Disallow f.identifier)) w.disallow
    ]

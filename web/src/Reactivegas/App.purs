-- | The page of one group.
module Reactivegas.App (app) where

import Prelude

import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either, hush)
import Data.Foldable (foldM, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (traverse, traverse_)
import Data.Tuple (Tuple(..), snd)
import Effect.Aff (Aff, attempt)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Foreign.Object (Object)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Properties as HP
import Reactivegas.Browser as Browser
import Reactivegas.Carry (Kept, Opener)
import Reactivegas.Carry as Carry
import Reactivegas.Languages (languages, speaking)
import Reactivegas.May (Missing(..), Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Departure, Identity, Names, Purchase, Target, View, at, called, closing, decided, departure, isAdmin, questionsOn, readAmount, share, showAmount)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Talk (decoded, history, parsed, request, (>>>=))
import Reactivegas.Tell as Tell
import Reactivegas.Words (Words, refused)

type Loaded = { group :: String, head :: String, view :: View }

type State =
  { me :: Maybe Identity
  , names :: Names
  , group :: Maybe String
  , loaded :: Maybe Loaded
  -- The language of the page, and what it last has to say, in any language
  , words :: Words
  , trouble :: Maybe (Words -> String)
  -- Asked to leave: the page has said what happens and waits for the answer
  , leaving :: Boolean
  , said :: Maybe (Words -> String)
  , founding :: Maybe Founding
  -- | Nothing until the server says
  , copied :: Maybe Boolean
  , busy :: Boolean
  -- The email could not be copied: it is shown, to be selected
  , uncopied :: Boolean
  , inputs :: Object String
  , chosen :: Maybe String
  }

-- | How a group is created on this server: by anybody, or by those who asked
-- | at an address and were allowed.
type Founding = { contact :: Maybe String, allowed :: Boolean }

data Action
  = Start
  | Type String String
  | Join
  | LookAgain
  | OpenGroup
  | CloseGroup
  | Refresh
  | NameMember String
  | CreateGroup
  | Speak String
  | Leaving Boolean
  | LeaveNow Departure
  | FileChosen
  | Sign (Words -> String) Json
  | SignAmount (Words -> String) (Number -> Json) String
  | AskVote String Target
  | Pay Purchase
  | NewKey
  | SuggestPassword
  | SaveFile
  | LeaveCopy
  | DeleteCopy
  | OpenCopy
  | OpenFile
  | Copy (Words -> String) String

app :: forall q i o m. MonadAff m => H.Component q i o m
app = H.mkComponent
  { initialState: const
      { me: Nothing
      , names: Object.empty
      , group: Nothing
      , loaded: Nothing
      , words: speaking "en"
      , trouble: Nothing
      , leaving: false
      , said: Nothing
      , founding: Nothing
      , copied: Nothing
      , busy: false
      , uncopied: false
      , inputs: Object.empty
      , chosen: Nothing
      }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Start }
  }

-- ----------------------------------------------------------
-- Talking to the server and to the rules
-- ----------------------------------------------------------

founding :: String -> Aff (Either Trouble Founding)
founding identity =
  map (_ >>= parsed) (request (Browser.get "/new-groups")) >>>= \(how :: { contact :: Maybe String }) ->
    map (_ >>= parsed) (request (Browser.get ("/new-groups/" <> identity))) >>>= \(may :: { allowed :: Boolean }) ->
      pure (Right { contact: how.contact, allowed: may.allowed })

-- | Send a new identity or a new key. The history must hold it afterwards.
announce :: String -> { event :: Json, signed :: String } -> Aff (Either Trouble Unit)
announce identity { event, signed } = do
  sent <- request (Browser.post "/kel" (stringify event))
  held <- history identity >>>= \events ->
    ask ("ask" := "holds" ~> "identity" := identity ~> "history" := events ~> "signed" := signed ~> jsonEmptyObject)
  pure case sent, held >>= decoded of
    _, Right ({ recorded: true } :: { recorded :: Boolean }) -> Right unit
    Left t, _ -> Left t
    _, Left t -> Left t
    _, _ -> Left notThere

notThere :: Trouble
notThere =
  { error: "notRecorded"
  , detail: "This is not in the signed history, whatever the server says. Look again before you repeat it."
  }

-- | Read a group and let the rules rebuild it from its signed histories.
see :: String -> Aff (Either Trouble Loaded)
see group = map _.loaded <$> look group ""

-- | The same, and whether a signed event, by its digest, is part of it.
look :: String -> String -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
look group signed =
  map (_ >>= parsed) (request (Browser.get ("/groups/" <> group)))
    >>>= \(index :: { head :: String, kels :: Array { prefix :: String } }) -> do
      histories <- traverse (\k -> map (Tuple k.prefix) <$> history k.prefix) index.kels
      now <- liftEffect Browser.now
      case traverse identity histories of
        Left t -> pure (Left t)
        Right all -> do
          r <- ask
            ( "ask" := "see"
                ~> "group" := group
                ~> "head" := index.head
                ~> "histories" := Object.fromFoldable all
                ~> "now" := now
                ~> "signed" := signed
                ~> jsonEmptyObject
            )
          pure do
            json <- r
            view <- decoded json
            { recorded } <- decoded json :: Either Trouble { recorded :: Boolean }
            pure { loaded: { group, head: index.head, view }, recorded }

-- | Why nothing was recorded, and the group that says so, if one does.
type Stopped = { why :: Words -> String, at :: Maybe Loaded }

-- | Sign a payload on top of a group (or of nothing, to create one) and
-- | send it. It is done when the histories, read again, hold it: the server's
-- | answer alone is never reported. If somebody signed in between, try again
-- | on the new group; a new attempt takes the place of the earlier ones in
-- | one's history, so one press of a button is recorded once at most.
-- | @against@ says why it must not be signed on a group, and is asked of every
-- | group it is about to be signed on, the ones read for another attempt too.
-- | A refusal of @against@ comes with the group it was asked of, to be shown
-- | with it: no other reading has to answer for that.
send :: Identity -> Maybe Loaded -> (Loaded -> Maybe (Words -> String)) -> Json -> Aff (Either Stopped Loaded)
send me loaded against payload = go 5 [] loaded
  where
  go :: Int -> Array String -> Maybe Loaded -> Aff (Either Stopped Loaded)
  go n tried place = case place >>= against of
    Just why -> pure (Left { why, at: place })
    Nothing -> map (either (\t -> Left { why: told t, at: Nothing }) identity) $ history me.identity >>>= \events -> do
      now <- liftEffect Browser.now
      ask
        ( "ask" := "sign"
            ~> "history" := events
            ~> "secrets" := me.secrets
            ~> "time" := max now (maybe 0.0 _.view.time place)
            ~> "place" := maybe jsonNull (\l -> encodeJson { group: l.group, head: l.head }) place
            ~> "payload" := payload
            ~> "tried" := tried
            ~> jsonEmptyObject
        )
        >>>= (pure <<< decoded)
        >>>= \(made :: { event :: Maybe Json, signed :: String }) -> do
          sent <- case made.event of
            Just event -> request (Browser.post "/actions" (stringify event))
            Nothing -> pure (Right "")
          -- A group is named by the event that creates it
          after <- look (maybe made.signed _.group place) made.signed
          case after, sent of
            Right { recorded: true, loaded: there }, _ -> pure (Right (Right there))
            Right { loaded: there }, Left t
              | n > 1 && isJust place && Array.elem t.error [ "prevNotHead", "notTipSuccessor" ] ->
                  Right <$> go (n - 1) (Array.cons made.signed tried) (Just there)
            _, Left t | t.error /= "noAnswer" -> pure (Left t)
            Right _, _ -> pure (Left notThere)
            Left _, _ -> pure $ Left
              { error: "notKnown"
              , detail: "It is not known whether this was recorded. Read the group again before you repeat it."
              }

  told :: Trouble -> Words -> String
  told t w = refused w t

-- ----------------------------------------------------------
-- What the buttons do
-- ----------------------------------------------------------

type Handler o m = H.HalogenM State Action () o m Unit

handleAction :: forall o m. MonadAff m => Action -> Handler o m
handleAction action = act action *> matchCaption

-- | The file named beside the file choice is the one the browser holds: the
-- | input is replaced, or keeps its file, as the page changes around it.
matchCaption :: forall o m. MonadAff m => Handler o m
matchCaption = do
  name <- liftEffect (Browser.chosenName "open-file")
  H.modify_ _ { chosen = if name == "" then Nothing else Just name }

act :: forall o m. MonadAff m => Action -> Handler o m
act = case _ of
  Start -> do
    chosen <- liftEffect (Browser.load "language")
    browsers <- liftEffect Browser.language
    speak (speaking (fromMaybe browsers chosen))
    me <- stored "identity"
    names <- stored "names"
    kept <- liftEffect (Browser.load "group")
    linked <- liftEffect Browser.addressGroup
    let group = if linked == "" then kept else Just linked
    H.modify_ _ { me = me, names = fromMaybe Object.empty names, group = group }
    refresh
    lookForFounding
    lookForCopy
  Leaving asked -> H.modify_ _ { leaving = asked }
  -- Confirmed is what was read: on a group where leaving would do something
  -- else, it is asked again
  LeaveNow shown -> do
    me <- H.gets _.me
    for_ me \mine -> signUnless
      (\l -> if departure l.view mine.identity == shown then Nothing else Just _.group.leaveChanged)
      _.done.left
      (encodeJson { t: "leave" })
  FileChosen -> pure unit
  Speak code -> do
    liftEffect (Browser.save "language" code)
    speak (speaking code)
  Type key value -> H.modify_ \s -> s { inputs = Object.insert key value s.inputs }
  Join -> working do
    -- The keys of an attempt that did not reach the server are used again
    begun <- stored "joining"
    random <- maybe (liftEffect (traverse (const randomHex) [ unit, unit ])) pure begun
    keep "joining" (encodeJson random)
    r <- liftAff $ ask ("ask" := "join" ~> "random" := random ~> jsonEmptyObject)
    case r >>= decoded of
      Left t -> failed t
      Right (made :: { identity :: String, secrets :: Array String, event :: Json, signed :: String }) -> do
        let me = { identity: made.identity, secrets: made.secrets }
        sent <- liftAff $ announce me.identity { event: made.event, signed: made.signed }
        case sent of
          Left t -> failed t
          Right _ -> do
            keep "identity" (encodeJson me)
            liftEffect (Browser.save "joining" "")
            H.modify_ _ { me = Just me }
            rename me.identity "me"
            refresh
            lookForFounding
            lookForCopy
  -- A lost device holds the key in use and the one after it: the first
  -- rotation puts in use the one it has, only the second one a new one.
  NewKey -> withMe \me -> do
    copied <- liftAff (map _.copy <$> Carry.copyState me.identity)
    case copied of
      Left t -> failed t
      Right false -> replaceKey me Nothing
      Right true -> do
        name <- input "identity-name"
        password <- input "identity-password"
        there <- liftAff $ Carry.opener name password >>>= \by -> map (by <$ _) (Carry.thereIs by)
        case there of
          Right by -> replaceKey me (Just by)
          Left { error: "noCopy" } -> complain _.problem.copyNeedsKey
          Left t -> failed t
  SuggestPassword -> do
    words <- liftAff (attempt Browser.sixWords)
    case words of
      Left e -> failed { error: "noAnswer", detail: message e }
      Right w -> H.modify_ \s -> s { inputs = Object.insert "suggested" w (Object.insert "identity-again" w (Object.insert "identity-password" w s.inputs)) }
  SaveFile -> withMe \me -> withPassword \password -> do
    names <- H.gets _.names
    r <- liftAff (Carry.lock password { identity: me.identity, secrets: me.secrets, names })
    case r of
      Left t -> failed t
      Right text -> do
        liftEffect (Browser.saveFile ("reactivegas-" <> String.take 10 me.identity <> ".json") text)
        forget
        say _.done.savedToFile
  LeaveCopy -> withMe \me -> withPassword \password -> do
    name <- input "identity-name"
    if String.trim name == "" then complain _.problem.copyName
    else do
      names <- H.gets _.names
      r <- liftAff $ Carry.opener name password >>>= \by ->
        Carry.leaveCopy by { identity: me.identity, secrets: me.secrets, names }
      case r of
        Left t -> failed t
        Right kept -> do
          void (addKeys kept.secrets me)
          H.modify_ _ { copied = Just true }
          forget
          say _.done.copyLeft
  DeleteCopy -> withMe \me -> do
    r <- liftAff (Carry.deleteCopy me)
    case r of
      Left t -> failed t
      Right _ -> H.modify_ _ { copied = Just false } *> say _.done.copyDeleted
  OpenCopy -> working do
    name <- input "open-name"
    password <- input "open-password"
    r <- liftAff (Carry.opener name password >>>= Carry.openCopy)
    either failed settle r
  OpenFile -> working do
    password <- input "open-password"
    text <- liftAff (attempt (Browser.chosenFile "open-file"))
    case text of
      Left e -> failed { error: "notAFile", detail: message e }
      Right "" -> complain _.problem.chooseFile
      Right t -> liftAff (Carry.unlock password t) >>= either failed settle
  LookAgain -> working lookForFounding
  OpenGroup -> do
    id <- String.trim <$> input "group"
    when (id /= "") (chooseGroup id *> refresh)
  CloseGroup -> do
    liftEffect (Browser.save "group" "" *> Browser.setAddressGroup "")
    H.modify_ _ { group = Nothing, loaded = Nothing, leaving = false }
    lookForFounding
  Refresh -> refresh *> lookForCopy
  NameMember i -> do
    name <- String.trim <$> input ("name-" <> i)
    when (name /= "") (rename i name)
  CreateGroup -> withMe \me -> do
    config <- settings
    case config of
      Nothing -> complain _.problem.threeRules
      Just c -> do
        r <- liftAff $ send me Nothing (const Nothing) (encodeJson { t: "genesis", config: c })
        case r of
          Left stopped -> complain stopped.why
          Right there -> chooseGroup there.group *> H.modify_ _ { loaded = Just there }
  Sign done payload -> sign done payload
  SignAmount done make key -> do
    text <- input key
    case readAmount text of
      Nothing -> complain _.problem.amount
      Just v -> do
        H.modify_ \s -> s { inputs = Object.delete key s.inputs }
        sign done (make v)
  AskVote stem target -> do
    st <- H.get
    for_ st.loaded \l -> do
      let
        used = map _.question l.view.money.questions <> map _.question l.view.money.decisions
        free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
      sign _.done.canVote
        (money (encodeJson { t: "askMoney", question: free 1, target: targetJson target }))
  Pay p -> withMe \me -> do
    -- Two actions: what both need is looked up on the group before the first
    -- is sent, and again on every group either of them is about to be signed on
    st <- H.get
    for_ st.group \g -> liftAff (see g) >>= case _ of
      Left t -> failed t
      Right l -> do
        H.modify_ _ { loaded = Just l }
        case payable me _.problem.nothingSent l of
          Just why -> complain why
          Nothing -> do
            unless (Array.any (\x -> x.purchase == p.purchase && x.permitted) l.view.money.purchases) $
              signUnless (payable me _.problem.nothingSent) (const "")
                (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
            after <- H.get
            when (isNothing after.trouble) $
              signUnless (payable me _.problem.notPaid) _.done.paid
                (money (encodeJson { t: "closePurchase", purchase: p.purchase }))
    where
    payable me said l =
      map (\why w -> said w (why w)) case Array.find (\x -> x.purchase == p.purchase) l.view.money.purchases of
        Nothing -> Just _.problem.purchaseClosed
        Just now -> case May.pay l.view me.identity now of
          Offered -> Nothing
          Lacking m -> Just \w -> lacking w m
          NotYours -> Just _.problem.cannotPay
  Copy what text -> do
    done <- liftAff (Browser.copy text)
    if done then H.modify_ _ { trouble = Nothing, uncopied = false, said = Just what }
    else do
      complain _.problem.cannotCopy
      H.modify_ _ { uncopied = true }

stored :: forall a o m. DecodeJson a => MonadAff m => String -> H.HalogenM State Action () o m (Maybe a)
stored key = do
  text <- liftEffect (Browser.load key)
  pure (text >>= (hush <<< parsed))

keep :: forall o m. MonadAff m => String -> Json -> Handler o m
keep key = liftEffect <<< Browser.save key <<< stringify

rename :: forall o m. MonadAff m => String -> String -> Handler o m
rename i name = do
  H.modify_ \s -> s { names = Object.insert i name s.names }
  names <- H.gets _.names
  keep "names" (encodeJson names)

input :: forall o m. String -> H.HalogenM State Action () o m String
input key = fromMaybe "" <<< Object.lookup key <$> H.gets _.inputs

speak :: forall o m. MonadAff m => Words -> Handler o m
speak words = do
  liftEffect (Browser.setLanguage words.code)
  H.modify_ _ { words = words }

failed :: forall o m. Trouble -> Handler o m
failed t = complain \w -> refused w t

complain :: forall o m. (Words -> String) -> Handler o m
complain why = H.modify_ _ { trouble = Just why, said = Nothing, busy = false }

say :: forall o m. (Words -> String) -> Handler o m
say what = H.modify_ _ { said = Just what }

working :: forall o m. Handler o m -> Handler o m
working go = do
  H.modify_ _ { busy = true, trouble = Nothing, said = Nothing }
  go
  H.modify_ _ { busy = false }

withMe :: forall o m. MonadAff m => (Identity -> Handler o m) -> Handler o m
withMe go = H.gets _.me >>= \me -> for_ me \mine -> working (addKeys [] mine >>= go)

-- | Add keys to those kept in this browser, and use all of them: another tab
-- | may have added some.
addKeys :: forall o m. MonadAff m => Array String -> Identity -> H.HalogenM State Action () o m Identity
addKeys new me = do
  kept <- liftEffect (traverse_ (Browser.addKey me.identity) new *> Browser.keysOf me.identity)
  let me' = me { secrets = Array.nub (me.secrets <> kept) }
  H.modify_ _ { me = Just me' }
  pure me'

-- | A lost device holds the key in use and the one after it: the first
-- | rotation puts in use the one it has, only the second one a new one.
-- | Both are kept, here and in the copy, before they are announced: no
-- | interruption can lose them.
replaceKey :: forall o m. MonadAff m => Identity -> Maybe Opener -> Handler o m
replaceKey me by = do
  new <- liftEffect (traverse (const randomHex) [ unit, unit ])
  names <- H.gets _.names
  me' <- addKeys new me
  r <- liftAff $ maybe (pure (Right unit)) (\b -> map void (Carry.leaveCopy b { identity: me'.identity, secrets: me'.secrets, names })) by
    >>>= \_ -> foldM (\before next -> pure before >>>= \_ -> rotate me' next) (Right unit) new
  case r of
    Left t -> failed t
    Right _ -> do
      forget
      say _.done.keyReplaced
      -- Another browser may have put another copy in its place meanwhile
      -- or the first one
      whole <- liftAff case by of
        Just b -> Carry.hasBoth b new
        Nothing -> Carry.copyState me.identity <#> case _ of
          Right there -> not there.copy
          Left _ -> false
      lookForCopy
      unless whole $ complain _.problem.copyWithoutKey

-- | Put in use the next key and commit to the one given.
rotate :: Identity -> String -> Aff (Either Trouble Unit)
rotate me next =
  history me.identity
    >>>= \events ->
      ask
        ( "ask" := "newKey"
            ~> "history" := events
            ~> "secrets" := me.secrets
            ~> "random" := [ next ]
            ~> jsonEmptyObject
        )
    >>>= (pure <<< decoded)
    >>>= \(made :: { event :: Json, signed :: String }) -> announce me.identity made

-- | The password, if it was typed twice.
withPassword :: forall o m. (String -> Handler o m) -> Handler o m
withPassword go = do
  one <- input "identity-password"
  two <- input "identity-again"
  if one == "" then complain _.problem.writePassword
  else if one /= two then complain _.problem.differentPasswords
  else go one

-- | Passwords do not stay in the page.
forget :: forall o m. Handler o m
forget = H.modify_ \s -> s
  { inputs = Array.foldr Object.delete s.inputs [ "suggested", "identity-password", "identity-again", "open-password" ] }

-- | Use here an identity that was opened, beside what this browser has of it.
settle :: forall o m. MonadAff m => { kept :: Kept, replaces :: Boolean } -> Handler o m
settle { kept, replaces } = do
  st <- H.get
  case st.me of
    Just me | me.identity /= kept.identity -> complain _.problem.somebodyElse
    _ -> do
      let
        names = Object.union st.names kept.names
      let me = { identity: kept.identity, secrets: kept.secrets }
      when (isNothing st.me) (keep "identity" (encodeJson me))
      _ <- addKeys kept.secrets me
      keep "names" (encodeJson names)
      H.modify_ _ { names = names }
      forget
      refresh
      lookForFounding
      lookForCopy
      say if replaces then _.done.identityHere else _.done.identityOld

-- | Whether there is a copy on the server.
lookForCopy :: forall o m. MonadAff m => Handler o m
lookForCopy = H.gets _.me >>= traverse_ \me ->
  liftAff (Carry.copyState me.identity) >>= \r -> H.modify_ _ { copied = map _.copy (hush r) }

chooseGroup :: forall o m. MonadAff m => String -> Handler o m
chooseGroup id = do
  liftEffect (Browser.save "group" id *> Browser.setAddressGroup id)
  H.modify_ _ { group = Just id, loaded = Nothing }

refresh :: forall o m. MonadAff m => Handler o m
refresh = do
  st <- H.get
  for_ st.group \g -> do
    H.modify_ _ { busy = true }
    r <- liftAff (see g)
    H.modify_ _ { busy = false }
    case r of
      Left t -> failed t
      Right l -> H.modify_ _ { loaded = Just l }

-- | Whether this person can create a group here. Asked only when it is shown.
lookForFounding :: forall o m. MonadAff m => Handler o m
lookForFounding = do
  st <- H.get
  when (isNothing st.loaded) $ for_ st.me \me ->
    liftAff (founding me.identity) >>= either failed (\f -> H.modify_ _ { founding = Just f })

sign :: forall o m. MonadAff m => (Words -> String) -> Json -> Handler o m
sign = signUnless (const Nothing)

signUnless :: forall o m. MonadAff m => (Loaded -> Maybe (Words -> String)) -> (Words -> String) -> Json -> Handler o m
signUnless against done payload = withMe \me -> do
  st <- H.get
  r <- liftAff (send me st.loaded against payload)
  case r of
    -- the reason and the figures it was found on appear together
    Left { why, at: Just there } -> do
      H.modify_ _ { loaded = Just there }
      complain why
    -- nothing to confirm is left until the group has been read again
    Left { why, at: Nothing } -> do
      H.modify_ _ { leaving = false }
      reload
      complain why
    Right there -> H.modify_ _ { loaded = Just there, leaving = false } *> say done
  where
  reload = do
    st <- H.get
    for_ st.group \g -> do
      r <- liftAff (see g)
      for_ (hush r) \l -> H.modify_ _ { loaded = Just l }

-- | The three rules from the form.
settings :: forall o m. H.HalogenM State Action () o m (Maybe Json)
settings = do
  part <- input "majority"
  silence <- input "silence"
  wait <- input "wait"
  pure do
    s <- days silence
    w <- days wait
    threshold <- case part of
      "moreThanHalf" -> Just { t: "moreThan", num: 1, den: 2 }
      "twoThirds" -> Just { t: "atLeast", num: 2, den: 3 }
      "everyone" -> Just { t: "atLeast", num: 1, den: 1 }
      _ -> Nothing
    pure (encodeJson { silence: s, wait: w, threshold })
  where
  days text = do
    n <- Int.fromString (String.trim text)
    if n > 0 then Just (n * 86400) else Nothing

money :: Json -> Json
money event = encodeJson { t: "app", data: event }

targetJson :: Target -> Json
targetJson target = case target of
  { t: "purchase", purchase: Just p } -> encodeJson { t: "purchase", purchase: p }
  _ -> encodeJson { t: "share", amount: fromMaybe 0.0 target.amount }

-- ----------------------------------------------------------
-- What is shown
-- ----------------------------------------------------------

type Html m = H.ComponentHTML Action () m

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

render :: forall m. State -> Html m
render st = HH.main_ $
  [ HH.header_
      [ HH.h1_ [ HH.text "Reactivegas" ]
      , if st.busy then HH.span [ cls "busy" ] [ HH.text w.working ] else HH.text ""
      , HH.select [ HP.name "language", HP.attr (HH.AttrName "aria-label") w.language, HE.onValueChange Speak ]
          (map (\l -> HH.option [ HP.value l.code, HP.selected (l.code == w.code) ] [ HH.text l.own ]) languages)
      ]
  , HH.div_
      ( maybe [] (\t -> [ HH.p [ cls "trouble", HP.attr (HH.AttrName "role") "alert" ] [ HH.text (t w) ] ]) st.trouble
          <> maybe [] (\t -> if t w == "" then [] else [ HH.p [ cls "said", HP.attr (HH.AttrName "role") "status" ] [ HH.text (t w) ] ]) st.said
      )
  ]
    <> case st.me, st.loaded of
      Nothing, _ -> [ welcome st, card w.join.already (bring st) ] <> maybe [] (\l -> groupPage st "" l) st.loaded
      Just me, Just l -> groupPage st me.identity l <> [ yourIdentity st ]
      Just me, Nothing -> entrance st me <> [ yourIdentity st ]
  where
  w = st.words

field :: forall m. State -> String -> String -> Html m
field st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.input
      [ HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HE.onValueInput (Type key)
      ]
  ]

password :: forall m. State -> String -> String -> Html m
password st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.input
      [ HP.type_ HP.InputPassword
      , HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HE.onValueInput (Type key)
      ]
  ]

longField :: forall m. State -> String -> String -> Html m
longField st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.textarea
      [ HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HP.rows 3
      , HE.onValueInput (Type key)
      ]
  ]

button :: forall m. State -> Action -> String -> Html m
button st action label =
  HH.button [ HE.onClick (const action), HP.disabled st.busy ] [ HH.text label ]

card :: forall m. String -> Array (Html m) -> Html m
card title rows = HH.section_ ([ HH.h2_ [ HH.text title ] ] <> rows)

note :: forall m. String -> Html m
note text = HH.p [ cls "note" ] [ HH.text text ]

row :: forall m. Array (Html m) -> Html m
row = HH.div [ cls "row" ]

welcome :: forall m. State -> Html m
welcome st = card w.join.title
  [ note w.join.explain
  , row [ button st Join w.join.button ]
  ]
  where
  w = st.words

-- | Where one's identity is, and the ways to have it elsewhere. Each is the
-- | person's choice: the page says what it risks.
yourIdentity :: forall m. State -> Html m
yourIdentity st = card w.identity.title
  [ note w.identity.whereIt
  , HH.p_
      [ HH.text case st.copied of
          Just true -> w.identity.copyThere
          Just false -> w.identity.copyNotThere
          Nothing -> w.identity.copyUnknown
      ]
  , note w.identity.lockedHow
  , password st "identity-password" w.identity.password
  , password st "identity-again" w.identity.again
  , case Object.lookup "suggested" st.inputs of
      Just six | Just six == Object.lookup "identity-password" st.inputs ->
        HH.div_ [ note w.identity.writeDown, HH.code_ [ HH.text six ] ]
      _ -> HH.text ""
  , row [ button st SuggestPassword w.identity.suggest, button st SaveFile w.identity.saveFile ]
  , field st "identity-name" w.identity.copyName
  , row $
      [ button st LeaveCopy (if there then w.identity.updateCopy else w.identity.leaveCopy) ]
        <> if there then [ button st DeleteCopy w.identity.deleteCopy ] else []
  , folded w.identity.lost
  [ note (w.identity.replaceHow <> if there then w.identity.replaceCopy else "")
      , row [ button st NewKey w.identity.replace ]
      ]
  , folded w.identity.replaced (bring st)
  ]
  where
  w = st.words
  there = st.copied == Just true

-- | What is needed rarely: only its title shows until it is opened.
folded :: forall m. String -> Array (Html m) -> Html m
folded title = HH.details_ <<< Array.cons (HH.summary_ [ HH.text title ])

-- | Opening a file or the copy on the server.
bring :: forall m. State -> Array (Html m)
bring st =
  [ note w.identity.bring
  , password st "open-password" w.identity.itsPassword
  , field st "open-name" w.identity.nameOfCopy
  , row [ button st OpenCopy w.identity.openCopy ]
  -- the browser's own file control speaks the browser's language: it is kept
  -- for the keyboard and the file chooser, out of sight
  , HH.div [ cls "row" ]
      [ HH.label [ cls "button" ]
          [ HH.text w.identity.chooseFile
          , HH.input [ HP.type_ HP.InputFile, HP.name "open-file", cls "unseen", HP.attr (HH.AttrName "aria-label") w.identity.file, HE.onChange \_ -> FileChosen ]
          ]
      , HH.span [ cls "note" ] [ HH.text (fromMaybe w.identity.noFile st.chosen) ]
      ]
  , row [ button st OpenFile w.identity.openFile ]
  ]
  where
  w = st.words

entrance :: forall m. State -> Identity -> Array (Html m)
entrance st me =
  [ card w.entrance.you
      [ note w.entrance.give
      , HH.code_ [ HH.text me.identity ]
      , row [ button st (Copy _.done.identifierCopied me.identity) w.entrance.copy ]
      ]
  , card w.entrance.openTitle
      [ field st "group" w.entrance.groupIdentifier, row [ button st OpenGroup w.entrance.open ] ]
  ] <> case st.founding of
    Just { contact: Just address, allowed: false } -> [ letter st me address ]
    Just _ ->
      [ card w.entrance.startTitle
          ( [ note w.entrance.firstAdmin ]
              <> settingsFields st
              <> [ row [ button st CreateGroup w.entrance.create ] ]
          )
      ]
    Nothing -> []
  where
  w = st.words

-- | The email that asks for a new group. It goes from the person's own mail
-- | program: the server never sees it.
letter :: forall m. State -> Identity -> String -> Html m
letter st me address = card w.letter.title $
  [ note w.letter.explain
  , field st "ask-name" w.letter.name
  , longField st "ask-who" w.letter.who
  , longField st "ask-history" w.letter.history
  , longField st "ask-place" w.letter.place
  , longField st "ask-why" w.letter.why
  ]
    <>
      if Array.any (eq "" <<< snd) told then
        [ note w.letter.fillIn ]
      else
        [ row
            [ HH.a [ cls "button", HP.href (Browser.mailto address subject body) ] [ HH.text w.letter.write ]
            , button st (Copy _.done.emailCopied body) w.letter.copy
            ]
        , note (w.letter.otherwise address)
        , if st.uncopied then HH.textarea [ HP.name "email-text", HP.value body, HP.readOnly true, HP.rows 10 ]
          else HH.text ""
        ]
    <>
      [ row [ button st LookAgain w.letter.lookAgain ]
      , HH.p [ cls "note" ]
          [ HH.text w.letter.also
          , HH.a [ HP.href w.letter.ownServerAt ] [ HH.text w.letter.ownServer ]
          , HH.text "."
          ]
      ]
  where
  w = st.words
  typed key = String.trim (fromMaybe "" (Object.lookup key st.inputs))
  told =
    [ Tuple w.letter.theGroup (typed "ask-name")
    , Tuple w.letter.whoWeAre (typed "ask-who")
    , Tuple w.letter.itsHistory (typed "ask-history")
    , Tuple w.letter.whereItIs (typed "ask-place")
    , Tuple w.letter.whySwitch (typed "ask-why")
    ]
  subject = w.letter.subject (typed "ask-name")
  body = String.joinWith "\n\n"
    ( map (\(Tuple what text) -> what <> ":\n" <> text) told
        <> [ w.letter.firstAdmin <> ":\n" <> me.identity ]
    )

settingsFields :: forall m. State -> Array (Html m)
settingsFields st =
  [ HH.label_
      [ HH.span_ [ HH.text w.settings.needs ]
      , HH.select [ HP.name "majority", HE.onValueChange (Type "majority") ]
          ( Array.cons
              (HH.option [ HP.value "" ] [ HH.text w.choose ])
              ( map
                  ( \(Tuple v t) ->
                      HH.option [ HP.value v, HP.selected (Object.lookup "majority" st.inputs == Just v) ]
                        [ HH.text t ]
                  )
                  [ Tuple "moreThanHalf" w.settings.moreThanHalf
                  , Tuple "twoThirds" w.settings.twoThirds
                  , Tuple "everyone" w.settings.everyone
                  ]
              )
          )
      ]
  , field st "silence" w.settings.silence
  , field st "wait" w.settings.wait
  ]
  where
  w = st.words

groupPage :: forall m. State -> String -> Loaded -> Array (Html m)
groupPage st reader l =
  [ HK.div_ $
      [ Tuple "me" (if member then mine else outside) ]
        <> (if v.money.stalled then [ Tuple "stalled" stalled ] else [])
        <> map (\p -> Tuple ("purchase " <> p.purchase) (purchaseCard p)) v.money.purchases
        <> (if admin then [ Tuple "open" newPurchase ] else [])
        <> [ Tuple "members" membersCard ]
        <> (if admin then [ Tuple "cash" cashCard ] else [])
        <> [ Tuple "fund" fundCard, Tuple "proposals" decisionsCard, Tuple "rules" rulesCard, Tuple "group" groupCard ]
  ]
  where
  v = l.view
  w = st.words
  name = called st.names
  member = Array.elem reader v.members
  -- Who is no member signs nothing here: every card below is drawn for nobody
  me = if member then reader else ""
  admin = isAdmin v me
  amountButton key label done make =
    row [ field st key w.purchase.amount, button st (SignAmount done make key) label ]

  going = departure v me

  stalled = HH.p [ cls "trouble" ]
    [ HH.text w.account.stalled ]

  outside = card w.account.outside
    [ note w.account.give, HH.code_ [ HH.text reader ] ]

  mine = card w.account.title
    [ HH.p [ cls "big" ] [ HH.text (w.amount (at me v.money.accounts)) ]
    , if admin then note (w.account.youHold (w.amount (at me v.money.cashBoxes))) else HH.text ""
    , if Array.elem me v.silent then row
        [ note w.account.silent
        , button st (Sign _.done.present (encodeJson { t: "present" })) w.account.present
        ]
      else HH.text ""
    ]

  purchaseCard p =
    let
      target = closing p.purchase
      isOwner = May.owner v me p
      pledging = May.pledge v me p
      accepting = May.accept v me p
      paying = May.pay v me p
      closingIt = May.close v me p
      cancelling = if closingIt == Offered then NotYours else May.cancel v me p
      total = Array.foldl (+) 0.0 (Object.values p.accepted)
      outcome = decided v target
      questions = questionsOn v target
      event t = money (encodeJson { t, purchase: p.purchase })
      about t u = money (encodeJson { t, member: u, purchase: p.purchase })
      corrected u v = money (encodeJson { t: "correctPledge", member: u, purchase: p.purchase, amount: v })
    in
      card p.purchase $
        [ note
            ( w.purchase.openedBy (name p.referente) (w.amount total) <> " "
                <> if p.permitted || outcome == Just "yes" then w.purchase.votedYes
                  else if not (Array.null questions) then w.purchase.voting
                  else if outcome == Just "no" then w.purchase.votedNo
                  else w.purchase.collecting
            )
        ]
          <> map
            ( \(Tuple u a) ->
                if isOwner then
                  row
                    [ HH.span_ [ HH.text (name u <> ": " <> w.amount a) ]
                    , field st ("accepted-" <> p.purchase <> "-" <> u) w.purchase.newAmount
                    , button st (SignAmount _.done.pledgeChanged (\v -> corrected u v) ("accepted-" <> p.purchase <> "-" <> u)) w.purchase.changeThis
                    ]
                else HH.p_ [ HH.text (name u <> ": " <> w.amount a) ]
            )
            (pairs p.accepted)
          <> map
            ( \(Tuple u a) -> row $
                [ HH.span_ [ HH.text (w.purchase.waiting (name u) (w.amount a)) ] ]
                  <> offered accepting [ button st (Sign _.done.pledgeAccepted (about "acceptPledge" u)) w.purchase.accept ]
                  <>
                    if isOwner then [ button st (Sign _.done.pledgeRefused (about "refusePledge" u)) w.purchase.refuse ]
                    else []
            )
            (pairs p.pending)
          <> offered pledging [ amountButton ("pledge-" <> p.purchase) w.purchase.pledge _.done.pledged \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a }) ]
          <> (if Object.member me p.pending then [ amountButton ("change-" <> p.purchase) w.purchase.changeMine _.done.pledgeChanged \a -> money (encodeJson { t: "correctPledge", member: me, purchase: p.purchase, amount: a }) ] else [])
          <> (if Object.member me p.accepted && not isOwner then [ note (w.purchase.onlyBuyer (name p.referente)) ] else [])
          <> Array.concatMap (\q -> voting q.question q.yes q.no) questions
          <> offered (May.askVote v me p) [ row [ button st (AskVote ("purchase-" <> p.purchase) target) w.purchase.ask ] ]
          <> offered paying [ row [ button st (Pay p) w.purchase.pay ] ]
          <> offered closingIt [ row [ button st (Sign _.done.cancelled (event "denyPermission")) w.purchase.close ] ]
          <> offered cancelling [ row [ button st (Sign _.done.cancelled (event "failPurchase")) w.purchase.cancel ] ]
          <> instead w [ pledging, accepting, paying, cancelling ]

  voting question yes no =
    [ note (w.vote.tally (voters yes) (voters no)) ]
      <>
        if admin then
          [ row
              [ button st (Sign _.done.votedYes (ballot "yes")) w.vote.yes
              , button st (Sign _.done.votedNo (ballot "no")) w.vote.no
              ]
          ]
        else []
    where
    ballot b = money (encodeJson { t: "vote", question, ballot: b })

  voters = case _ of
    [] -> w.nobody
    some -> String.joinWith ", " (map name some)

  newPurchase = card w.purchase.openTitle
    [ field st "purchase" w.purchase.name
    , row
        [ button st
            (Sign _.done.opened (money (encodeJson { t: "openPurchase", purchase: String.trim (typed "purchase") })))
            w.purchase.open
        ]
    ]

  typed key = fromMaybe "" (Object.lookup key st.inputs)

  membersCard = card w.members.title $
    [ HK.div_ (map (\i -> Tuple i (memberRow i)) v.members) ]
      <>
        if admin then
          [ row
              [ field st "add" w.members.newMember
              , button st (Sign _.done.added (encodeJson { t: "add", member: String.trim (typed "add") })) w.members.add
              ]
          ]
        else []

  memberRow i = HH.details_
          [ HH.summary_
              [ HH.span [ cls "who" ] [ HH.text (name i) ]
              , HH.span_ [ HH.text (w.amount (at i v.money.accounts)) ]
              , HH.span [ cls "note" ]
                  [ HH.text
                      ( String.joinWith ", " $ Array.filter (_ /= "")
                          [ if isAdmin v i then w.members.admin else ""
                          , if at i v.money.cashBoxes /= 0.0 then w.members.holds (w.amount (at i v.money.cashBoxes)) else ""
                          , if Array.elem i v.silent then w.members.silent else ""
                          ]
                      )
                  ]
              ]
          , HH.code_ [ HH.text i ]
          , row [ field st ("name-" <> i) w.members.name, button st (NameMember i) w.members.save ]
          , if admin && i /= me then HH.div_
              [ row
                  [ button st (propose "remove" i) w.members.remove
                  , if isAdmin v i then button st (propose "revoke" i) w.members.revoke
                    else button st (propose "grant" i) w.members.grant
                  ]
              ]
            else HH.text ""
          , if May.elect v me i then
              row [ button st (propose "elect" i) w.members.elect ]
            else HH.text ""
          ]

  propose kind i =
    Sign _.done.proposed (encodeJson { t: "propose", mutation: { t: kind, member: i } })

  cashCard = card w.cash.title $
    [ HH.label_
        [ HH.span_ [ HH.text w.cash.member ]
        , HH.select [ HP.name "cash-member", HE.onValueChange (Type "cash-member") ]
            ( Array.cons (HH.option [ HP.value "" ] [ HH.text w.choose ])
                (map (\i -> HH.option [ HP.value i, HP.selected (typed "cash-member" == i) ] [ HH.text (name i) ]) (Array.filter (_ /= me) v.members))
            )
        ]
    , field st "cash" w.purchase.amount
    , row
        [ if May.deposit v me == Offered then
            button st (SignAmount _.done.deposited (cash "deposit") "cash") w.cash.deposit
          else HH.text ""
        , if May.giveBack v me == Offered then
            button st (SignAmount _.done.withdrawn (cash "withdraw") "cash") w.cash.withdraw
          else HH.text ""
        , if isAdmin v (typed "cash-member") then
            button st
              ( SignAmount _.done.collected
                  (\a -> money (encodeJson { t: "transferCash", from: typed "cash-member", amount: a }))
                  "cash"
              )
              w.cash.collect
          else HH.text ""
        ]
    ]
      <> instead w [ May.deposit v me, May.giveBack v me ]

  cash t a = money (encodeJson { t, member: typed "cash-member", amount: a })

  fundCard = card w.fund.title $
    [ HH.p [ cls "big" ] [ HH.text (w.amount v.money.commonFund) ] ]
      <>
        ( if admin then
          [ amountButton "donate" w.fund.donate _.done.donated \a -> money (encodeJson { t: "donate", amount: a })
          , row [ field st "share" w.fund.each, shareButton ]
          ]
        else []
        )
      <> Array.concatMap
        ( \q -> case q.target of
            Just { t: "share", amount: Just a } ->
              [ HH.p_ [ HH.text (w.fund.voteOn (w.amount a)) ] ] <> voting q.question q.yes q.no
            _ -> []
        )
        v.money.questions
      <> Array.concatMap
        ( \a -> case a.target of
            { t: "share", amount: Just x } | a.result == "yes" && admin ->
              [ row $
                  [ HH.span_ [ HH.text (w.fund.saidYes (w.amount x)) ] ]
                    <> offered (May.returnShare v me x) [ button st (Sign _.done.shared (money (encodeJson { t: "shareOut", amount: x }))) w.fund.returnIt ]
              ]
                <> instead w [ May.returnShare v me x ]
            _ -> []
        )
        v.money.authorizations

  shareButton = case readAmount (typed "share") of
    Just a -> button st (AskVote ("share-" <> showAmount a) (share a)) w.purchase.ask
    Nothing -> HH.button [ HP.disabled true ] [ HH.text w.purchase.ask ]

  decisionsCard = card w.proposals.title $
    if Array.null v.proposals then [ note w.proposals.none ]
    else map
      ( \p ->
          let
            may = May.approve v me p
          in
            HH.div [ cls "proposal" ]
              [ HH.p_ [ HH.text (Tell.change w st.names p.change) ]
              , note
                  ( w.proposals.by (name p.proposer) (voters p.approvals)
                      <> maybe "" (\d -> " " <> w.proposals.takesEffect (Tell.duration w (max 0.0 (d - v.time)))) p.due
                  )
              , if may then row [ button st (Sign _.done.approved (encodeJson { t: "approve", proposal: p.proposal })) w.proposals.approve ]
                else HH.text ""
              ]
      )
      v.proposals

  rulesCard = card w.rules.title $ map (\t -> HH.p_ [ HH.text t ]) (Tell.settingsText w v.rules.config)

  groupCard = card w.group.title $
    [ note w.group.share
    , HH.code_ [ HH.text l.group ]
    , row
        [ button st (Copy _.done.groupCopied l.group) w.group.copyIdentifier
        , button st Refresh w.group.readAgain
        , button st CloseGroup w.group.another
        ]
    ]
      <> offered (May.leave v me)
        ( if st.leaving then
          [ note (w.group.leaving (w.amount going.account)) ]
            <> (if going.cash > 0.0 then [ note (w.group.leavingCash (w.amount going.cash)) ] else [])
            <> (if going.cash < 0.0 then [ note (w.group.leavingOwed (w.amount (negate going.cash))) ] else [])
            <> (if Array.null going.purchases then [] else [ note (w.group.leavingPurchases (String.joinWith ", " going.purchases)) ])
            <>
              [ row
                  [ button st (LeaveNow going) w.group.leaveNow
                  , button st (Leaving false) w.group.stay
                  ]
              ]
          else [ row [ button st (Leaving true) w.group.leave ] ]
        )
      <> instead w [ May.leave v me ]

-- | What is shown only where the rules would accept it.
offered :: forall a. Offer -> Array a -> Array a
offered offer what = if offer == Offered then what else []

-- | In the place of the buttons that are missing, what they wait for.
instead :: forall m. Words -> Array Offer -> Array (Html m)
instead w = map (note <<< lacking w) <<< May.missing

lacking :: Words -> Missing -> String
lacking w = case _ of
  PledgesWaiting -> w.missing.pledgesWaiting
  FundNegative -> w.missing.fundNegative
  FundShort total -> w.missing.fundShort (w.amount total)
  LastAdmin -> w.missing.lastAdmin
  EmptyAccount -> w.missing.emptyAccount
  NobodyElse -> w.missing.nobodyElse
  NothingHeld -> w.missing.nothingHeld

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable

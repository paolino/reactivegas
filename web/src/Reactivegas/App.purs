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
import Reactivegas.May (Missing(..), Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Identity, Names, Purchase, Target, View, at, called, closing, decided, describe, duration, isAdmin, questionsOn, readAmount, settingsText, share, showAmount)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Talk (decoded, history, parsed, request, (>>>=))

type Loaded = { group :: String, head :: String, view :: View }

type State =
  { me :: Maybe Identity
  , names :: Names
  , group :: Maybe String
  , loaded :: Maybe Loaded
  , trouble :: Maybe Trouble
  , said :: Maybe String
  , founding :: Maybe Founding
  -- | Nothing until the server says
  , copied :: Maybe Boolean
  , busy :: Boolean
  -- The email could not be copied: it is shown, to be selected
  , uncopied :: Boolean
  , inputs :: Object String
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
  | Sign String Json
  | SignAmount String (Number -> Json) String
  | AskVote String Target
  | Pay Purchase
  | NewKey
  | SuggestPassword
  | SaveFile
  | LeaveCopy
  | DeleteCopy
  | OpenCopy
  | OpenFile
  | Copy String String

app :: forall q i o m. MonadAff m => H.Component q i o m
app = H.mkComponent
  { initialState: const
      { me: Nothing
      , names: Object.empty
      , group: Nothing
      , loaded: Nothing
      , trouble: Nothing
      , said: Nothing
      , founding: Nothing
      , copied: Nothing
      , busy: false
      , uncopied: false
      , inputs: Object.empty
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

-- | Sign a payload on top of a group (or of nothing, to create one) and
-- | send it. It is done when the histories, read again, hold it: the server's
-- | answer alone is never reported. If somebody signed in between, try again
-- | on the new group; a new attempt takes the place of the earlier ones in
-- | one's history, so one press of a button is recorded once at most.
-- | @against@ says why it must not be signed on a group, and is asked of every
-- | group it is about to be signed on, the ones read for another attempt too.
send :: Identity -> Maybe Loaded -> (Loaded -> Maybe Trouble) -> Json -> Aff (Either Trouble Loaded)
send me loaded against payload = go 5 [] loaded
  where
  go :: Int -> Array String -> Maybe Loaded -> Aff (Either Trouble Loaded)
  go n tried place = case place >>= against of
    Just t -> pure (Left t)
    Nothing -> history me.identity >>>= \events -> do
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
            Right { recorded: true, loaded: there }, _ -> pure (Right there)
            Right { loaded: there }, Left t
              | n > 1 && isJust place && Array.elem t.error [ "prevNotHead", "notTipSuccessor" ] ->
                  go (n - 1) (Array.cons made.signed tried) (Just there)
            _, Left t | t.error /= "noAnswer" -> pure (Left t)
            Right _, _ -> pure (Left notThere)
            Left _, _ -> pure $ Left
              { error: "notKnown"
              , detail: "It is not known whether this was recorded. Read the group again before you repeat it."
              }

-- ----------------------------------------------------------
-- What the buttons do
-- ----------------------------------------------------------

type Handler o m = H.HalogenM State Action () o m Unit

handleAction :: forall o m. MonadAff m => Action -> Handler o m
handleAction = case _ of
  Start -> do
    me <- stored "identity"
    names <- stored "names"
    kept <- liftEffect (Browser.load "group")
    linked <- liftEffect Browser.addressGroup
    let group = if linked == "" then kept else Just linked
    H.modify_ _ { me = me, names = fromMaybe Object.empty names, group = group }
    refresh
    lookForFounding
    lookForCopy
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
          Left { error: "noCopy" } -> failed
            { error: "copyNotOpen"
            , detail: "Your copy on the server must get the new key too. Write its name and its password under Your identity and press again, or delete the copy first. Your key was not replaced."
            }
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
        say "Your identity was saved to a file. Open it in another browser with the password."
  LeaveCopy -> withMe \me -> withPassword \password -> do
    name <- input "identity-name"
    if String.trim name == "" then failed { error: "notFilled", detail: "Write a name for the copy: you open it with that name and the password." }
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
          say "A locked copy is on the server. Open it in another browser with that name and password."
  DeleteCopy -> withMe \me -> do
    r <- liftAff (Carry.deleteCopy me)
    case r of
      Left t -> failed t
      Right _ -> H.modify_ _ { copied = Just false } *> say "The copy on the server was deleted. Your identity is still in this browser."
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
      Right "" -> failed { error: "notFilled", detail: "Choose the file first." }
      Right t -> liftAff (Carry.unlock password t) >>= either failed settle
  LookAgain -> working lookForFounding
  OpenGroup -> do
    id <- String.trim <$> input "group"
    when (id /= "") (chooseGroup id *> refresh)
  CloseGroup -> do
    liftEffect (Browser.save "group" "" *> Browser.setAddressGroup "")
    H.modify_ _ { group = Nothing, loaded = Nothing }
    lookForFounding
  Refresh -> refresh *> lookForCopy
  NameMember i -> do
    name <- String.trim <$> input ("name-" <> i)
    when (name /= "") (rename i name)
  CreateGroup -> withMe \me -> do
    config <- settings
    case config of
      Nothing -> failed { error: "notFilled", detail: "Fill in the three rules with whole numbers." }
      Just c -> do
        r <- liftAff $ send me Nothing (const Nothing) (encodeJson { t: "genesis", config: c })
        case r of
          Left t -> failed t
          Right there -> chooseGroup there.group *> H.modify_ _ { loaded = Just there }
  Sign done payload -> sign done payload
  SignAmount done make key -> do
    text <- input key
    case readAmount text of
      Nothing -> failed { error: "notAnAmount", detail: "Write an amount like 12.50." }
      Just v -> do
        H.modify_ \s -> s { inputs = Object.delete key s.inputs }
        sign done (make v)
  AskVote stem target -> do
    st <- H.get
    for_ st.loaded \l -> do
      let
        used = map _.question l.view.money.questions <> map _.question l.view.money.decisions
        free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
      sign "The admins can vote now."
        (money (encodeJson { t: "askMoney", question: free 1, target: targetJson target }))
  Pay p -> withMe \me -> do
    -- Two actions: what both need is looked up on the group before the first
    -- is sent, and again on every group either of them is about to be signed on
    st <- H.get
    for_ st.group \g -> liftAff (see g) >>= case _ of
      Left t -> failed t
      Right l -> do
        H.modify_ _ { loaded = Just l }
        case payable me "notSent" "Nothing was sent. " l of
          Just t -> failed t
          Nothing -> do
            unless (Array.any (\x -> x.purchase == p.purchase && x.permitted) l.view.money.purchases) $
              signUnless (payable me "notSent" "Nothing was sent. ") ""
                (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
            after <- H.get
            when (isNothing after.trouble) $
              signUnless (payable me "notPaid" "The supplier was not paid. ") "Paid from your cash."
                (money (encodeJson { t: "closePurchase", purchase: p.purchase }))
    where
    payable me error what l =
      map (\why -> { error, detail: what <> why }) case Array.find (\x -> x.purchase == p.purchase) l.view.money.purchases of
        Nothing -> Just "This purchase is closed."
        Just now -> case May.pay l.view me.identity now of
          Offered -> Nothing
          Lacking m -> Just (lacking m)
          NotYours -> Just "This purchase cannot be paid now."
  Copy what text -> do
    done <- liftAff (Browser.copy text)
    if done then H.modify_ _ { trouble = Nothing, uncopied = false, said = Just (what <> " copied.") }
    else do
      failed { error: "notCopied", detail: "This browser cannot copy here: select the text and copy it yourself." }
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

failed :: forall o m. Trouble -> Handler o m
failed t = H.modify_ _ { trouble = Just t, said = Nothing, busy = false }

say :: forall o m. String -> Handler o m
say text = H.modify_ _ { said = if text == "" then Nothing else Just text }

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
      say "Your key was replaced. The old one signs nothing any more, on any device."
      -- Another browser may have put another copy in its place meanwhile
      -- or the first one
      whole <- liftAff case by of
        Just b -> Carry.hasBoth b new
        Nothing -> Carry.copyState me.identity <#> case _ of
          Right there -> not there.copy
          Left _ -> false
      lookForCopy
      unless whole $ failed
        { error: "copyWithoutKey"
        , detail: "Your key was replaced, but a copy on the server may not have the new key: another device changed it meanwhile, or the server did not answer. If you keep one there, leave it again."
        }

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
  if one == "" then failed { error: "notFilled", detail: "Write a password, or let the page suggest one." }
  else if one /= two then failed { error: "notFilled", detail: "The two passwords are different." }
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
    Just me | me.identity /= kept.identity -> failed
      { error: "anotherIdentity", detail: "This is the identity of somebody else. Use another browser, or another profile of this one." }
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
      say $ "Your identity is in this browser." <>
        if replaces then ""
        else " It signs, but it was saved while your key was being replaced, and cannot replace it. If you have a newer file or copy, open that too."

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

sign :: forall o m. MonadAff m => String -> Json -> Handler o m
sign = signUnless (const Nothing)

signUnless :: forall o m. MonadAff m => (Loaded -> Maybe Trouble) -> String -> Json -> Handler o m
signUnless against done payload = withMe \me -> do
  st <- H.get
  r <- liftAff (send me st.loaded against payload)
  case r of
    Left t -> failed t *> reload
    Right there -> H.modify_ _ { loaded = Just there } *> say done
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
      , if st.busy then HH.span [ cls "busy" ] [ HH.text "working…" ] else HH.text ""
      ]
  , HH.div_ (maybe [] (\t -> [ HH.p [ cls "trouble", HP.attr (HH.AttrName "role") "alert" ] [ HH.text t.detail ] ]) st.trouble <> maybe [] (\s -> [ HH.p [ cls "said", HP.attr (HH.AttrName "role") "status" ] [ HH.text s ] ]) st.said)
  ]
    <> case st.me, st.loaded of
      Nothing, _ -> [ welcome st, card "I already have an identity" (bring st) ] <> maybe [] (\l -> groupPage st "" l) st.loaded
      Just me, Just l -> groupPage st me.identity l <> [ yourIdentity st ]
      Just me, Nothing -> entrance st me <> [ yourIdentity st ]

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
welcome st = card "Take part"
  [ note "Create your identity on this server. Its keys stay in this browser: whoever holds them signs as you. Afterwards you can use it in other browsers too."
  , row [ button st Join "Create my identity" ]
  ]

-- | Where one's identity is, and the ways to have it elsewhere. Each is the
-- | person's choice: the page says what it risks.
yourIdentity :: forall m. State -> Html m
yourIdentity st = card "Your identity"
  [ note "It is in this browser, for this address. Clearing the browser's data loses it, and an admin must then add your new one. To avoid that, and to use it in other browsers, save it to a file, leave a copy on the server, do both, or do neither."
  , HH.p_
      [ HH.text case st.copied of
          Just true -> "There is a copy on the server."
          Just false -> "There is no copy on the server."
          Nothing -> "The server did not say whether there is a copy."
      ]
  , note "The file and the copy are locked with a password, here in your browser. Whoever gets the file, or the data of the server, can try passwords on it for as long as they like and you would not know: a short password is found, several random words are not. Nobody can recover a forgotten password."
  , password st "identity-password" "Password"
  , password st "identity-again" "The same password again"
  , case Object.lookup "suggested" st.inputs of
      Just w | Just w == Object.lookup "identity-password" st.inputs ->
        HH.div_ [ note "Write these six words down, in this order. They are your password:", HH.code_ [ HH.text w ] ]
      _ -> HH.text ""
  , row [ button st SuggestPassword "Suggest a password", button st SaveFile "Save to a file" ]
  , field st "identity-name" "A name for the copy on the server"
  , row $
      [ button st LeaveCopy (if there then "Update the copy on the server" else "Leave a copy on the server") ]
        <> if there then [ button st DeleteCopy "Delete the copy on the server" ] else []
  , folded "If you lost a device"
  [ note
      ( "Replace your key: the lost one signs nothing any more. A file saved before stops working: save a new one."
          <> if there then " The copy on the server gets the new key: write its name and password above first." else ""
      )
      , row [ button st NewKey "Replace my key" ]
      ]
  , folded "If you replaced your key in another browser" (bring st)
  ]
  where
  there = st.copied == Just true

-- | What is needed rarely: only its title shows until it is opened.
folded :: forall m. String -> Array (Html m) -> Html m
folded title = HH.details_ <<< Array.cons (HH.summary_ [ HH.text title ])

-- | Opening a file or the copy on the server.
bring :: forall m. State -> Array (Html m)
bring st =
  [ note "Open the copy you left on the server, or a file you saved."
  , password st "open-password" "Its password"
  , field st "open-name" "The name of the copy"
  , row [ button st OpenCopy "Open the copy" ]
  , HH.label_ [ HH.span_ [ HH.text "The file" ], HH.input [ HP.type_ HP.InputFile, HP.name "open-file" ] ]
  , row [ button st OpenFile "Open the file" ]
  ]

entrance :: forall m. State -> Identity -> Array (Html m)
entrance st me =
  [ card "You"
      [ note "Give this identifier to an admin, who can add you to a group."
      , HH.code_ [ HH.text me.identity ]
      , row [ button st (Copy "Identifier" me.identity) "Copy" ]
      ]
  , card "Open a group you were added to"
      [ field st "group" "Group identifier", row [ button st OpenGroup "Open" ] ]
  ] <> case st.founding of
    Just { contact: Just address, allowed: false } -> [ letter st me address ]
    Just _ ->
      [ card "Start a new group"
          ( [ note "You will be its first admin. The admins can change these rules later by a vote." ]
              <> settingsFields st
              <> [ row [ button st CreateGroup "Create the group" ] ]
          )
      ]
    Nothing -> []

-- | The email that asks for a new group. It goes from the person's own mail
-- | program: the server never sees it.
letter :: forall m. State -> Identity -> String -> Html m
letter st me address = card "Ask for a new group" $
  [ note "Whoever runs this server wants to know you before giving you a group. Introduce yourselves by email and talk about it. After a yes, you create the group here."
  , field st "ask-name" "Name of the group"
  , longField st "ask-who" "Who you are"
  , longField st "ask-history" "The history of the group"
  , longField st "ask-place" "Where the group is"
  , longField st "ask-why" "Why you want to switch to this system"
  ]
    <>
      if Array.any (eq "" <<< snd) told then
        [ note "Fill in everything to write the email." ]
      else
        [ row
            [ HH.a [ cls "button", HP.href (Browser.mailto address subject body) ] [ HH.text "Write the email" ]
            , button st (Copy "Email" body) "Copy the text"
            ]
        , note ("If your mail program does not open, copy the text and send it to " <> address <> ".")
        , if st.uncopied then HH.textarea [ HP.name "email-text", HP.value body, HP.readOnly true, HP.rows 10 ]
          else HH.text ""
        ]
    <>
      [ row [ button st LookAgain "They said yes: look again" ]
      , HH.p [ cls "note" ]
          [ HH.text "You can also "
          , HH.a [ HP.href "https://paolino.github.io/reactivegas/installation/" ] [ HH.text "run Reactivegas on your own server" ]
          , HH.text "."
          ]
      ]
  where
  typed key = String.trim (fromMaybe "" (Object.lookup key st.inputs))
  told =
    [ Tuple "The group" (typed "ask-name")
    , Tuple "Who we are" (typed "ask-who")
    , Tuple "Its history" (typed "ask-history")
    , Tuple "Where it is" (typed "ask-place")
    , Tuple "Why we want to switch" (typed "ask-why")
    ]
  subject = "A new Reactivegas group: " <> typed "ask-name"
  body = String.joinWith "\n\n"
    ( map (\(Tuple what text) -> what <> ":\n" <> text) told
        <> [ "The first admin:\n" <> me.identity ]
    )

settingsFields :: forall m. State -> Array (Html m)
settingsFields st =
  [ HH.label_
      [ HH.span_ [ HH.text "A purchase needs a yes from" ]
      , HH.select [ HP.name "majority", HE.onValueChange (Type "majority") ]
          ( Array.cons
              (HH.option [ HP.value "" ] [ HH.text "choose…" ])
              ( map
                  ( \(Tuple v t) ->
                      HH.option [ HP.value v, HP.selected (Object.lookup "majority" st.inputs == Just v) ]
                        [ HH.text t ]
                  )
                  [ Tuple "moreThanHalf" "more than half of the active admins"
                  , Tuple "twoThirds" "at least two thirds of the active admins"
                  , Tuple "everyone" "every active admin"
                  ]
              )
          )
      ]
  , field st "silence" "Days without signing before an admin stops counting"
  , field st "wait" "Days a decision waits when it passes only because someone is silent"
  ]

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
  name = called st.names
  member = Array.elem reader v.members
  -- Who is no member signs nothing here: every card below is drawn for nobody
  me = if member then reader else ""
  admin = isAdmin v me
  amountButton key label done make =
    row [ field st key "Amount", button st (SignAmount done make key) label ]

  stalled = HH.p [ cls "trouble" ]
    [ HH.text "The common fund is negative: no money goes out until a donation." ]

  outside = card "You are not a member of this group yet"
    [ note "Give this identifier to an admin:", HH.code_ [ HH.text reader ] ]

  mine = card "Your account"
    [ HH.p [ cls "big" ] [ HH.text (showAmount (at me v.money.accounts)) ]
    , if admin then note ("You hold " <> showAmount (at me v.money.cashBoxes) <> " of the group's cash.") else HH.text ""
    , if Array.elem me v.silent then row
        [ note "You have been silent: you do not count in votes until you sign."
        , button st (Sign "You are counted again." (encodeJson { t: "present" })) "I am here"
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
            ( "Opened by " <> name p.referente <> ". " <> showAmount total <> " pledged and accepted. "
                <> if p.permitted || outcome == Just "yes" then "The vote said yes."
                  else if not (Array.null questions) then "The admins are voting."
                  else if outcome == Just "no" then "The vote said no."
                  else "Collecting pledges."
            )
        ]
          <> map
            ( \(Tuple u a) ->
                if isOwner then
                  row
                    [ HH.span_ [ HH.text (name u <> ": " <> showAmount a) ]
                    , field st ("accepted-" <> p.purchase <> "-" <> u) "New amount"
                    , button st (SignAmount "Pledge changed." (\v -> corrected u v) ("accepted-" <> p.purchase <> "-" <> u)) "Change this pledge"
                    ]
                else HH.p_ [ HH.text (name u <> ": " <> showAmount a) ]
            )
            (pairs p.accepted)
          <> map
            ( \(Tuple u a) -> row $
                [ HH.span_ [ HH.text (name u <> ": " <> showAmount a <> ", waiting to be accepted") ] ]
                  <> offered accepting [ button st (Sign "Pledge accepted." (about "acceptPledge" u)) "Accept" ]
                  <>
                    if isOwner then [ button st (Sign "Pledge refused and returned." (about "refusePledge" u)) "Refuse" ]
                    else []
            )
            (pairs p.pending)
          <> offered pledging [ amountButton ("pledge-" <> p.purchase) "Pledge" "Pledged." \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a }) ]
          <> (if Object.member me p.pending then [ amountButton ("change-" <> p.purchase) "Change my pledge (0 withdraws it)" "Pledge changed." \a -> money (encodeJson { t: "correctPledge", member: me, purchase: p.purchase, amount: a }) ] else [])
          <> Array.concatMap (\q -> voting q.question q.yes q.no) questions
          <> offered (May.askVote v me p) [ row [ button st (AskVote ("purchase-" <> p.purchase) target) "Ask the admins to vote" ] ]
          <> offered paying [ row [ button st (Pay p) "Pay the supplier" ] ]
          <> offered closingIt [ row [ button st (Sign "Cancelled, every pledge returned." (event "denyPermission")) "Close it and return the pledges" ] ]
          <> offered cancelling [ row [ button st (Sign "Cancelled, every pledge returned." (event "failPurchase")) "Cancel the purchase" ] ]
          <> instead [ pledging, accepting, paying, cancelling ]

  voting question yes no =
    [ note ("Yes: " <> voters yes <> ". No: " <> voters no <> ".") ]
      <>
        if admin then
          [ row
              [ button st (Sign "You voted yes." (ballot "yes")) "Vote yes"
              , button st (Sign "You voted no." (ballot "no")) "Vote no"
              ]
          ]
        else []
    where
    ballot b = money (encodeJson { t: "vote", question, ballot: b })

  voters = case _ of
    [] -> "nobody"
    some -> String.joinWith ", " (map name some)

  newPurchase = card "Open a purchase"
    [ field st "purchase" "Name"
    , row
        [ button st
            (Sign "Open for pledges." (money (encodeJson { t: "openPurchase", purchase: String.trim (typed "purchase") })))
            "Open"
        ]
    ]

  typed key = fromMaybe "" (Object.lookup key st.inputs)

  membersCard = card "Members" $
    [ HK.div_ (map (\i -> Tuple i (memberRow i)) v.members) ]
      <>
        if admin then
          [ row
              [ field st "add" "Identifier of a new member"
              , button st (Sign "Added." (encodeJson { t: "add", member: String.trim (typed "add") })) "Add"
              ]
          ]
        else []

  memberRow i = HH.details_
          [ HH.summary_
              [ HH.span [ cls "who" ] [ HH.text (name i) ]
              , HH.span_ [ HH.text (showAmount (at i v.money.accounts)) ]
              , HH.span [ cls "note" ]
                  [ HH.text
                      ( String.joinWith ", " $ Array.filter (_ /= "")
                          [ if isAdmin v i then "admin" else ""
                          , if at i v.money.cashBoxes /= 0.0 then "holds " <> showAmount (at i v.money.cashBoxes) else ""
                          , if Array.elem i v.silent then "silent" else ""
                          ]
                      )
                  ]
              ]
          , HH.code_ [ HH.text i ]
          , row [ field st ("name-" <> i) "Name only you see", button st (NameMember i) "Save" ]
          , if admin && i /= me then HH.div_
              [ row
                  [ button st (propose "remove" i) "Propose to remove"
                  , if isAdmin v i then button st (propose "revoke" i) "Propose to end the admin role"
                    else button st (propose "grant" i) "Propose as admin"
                  ]
              ]
            else HH.text ""
          , if May.elect v me i then
              row [ button st (propose "elect" i) "Propose as the new admin" ]
            else HH.text ""
          ]

  propose kind i =
    Sign "Proposed. It needs the approval of the others." (encodeJson { t: "propose", mutation: { t: kind, member: i } })

  cashCard = card "Record cash" $
    [ HH.label_
        [ HH.span_ [ HH.text "Member" ]
        , HH.select [ HP.name "cash-member", HE.onValueChange (Type "cash-member") ]
            ( Array.cons (HH.option [ HP.value "" ] [ HH.text "choose…" ])
                (map (\i -> HH.option [ HP.value i, HP.selected (typed "cash-member" == i) ] [ HH.text (name i) ]) (Array.filter (_ /= me) v.members))
            )
        ]
    , field st "cash" "Amount"
    , row
        [ if May.deposit v me == Offered then
            button st (SignAmount "Deposit recorded." (cash "deposit") "cash") "They gave me cash"
          else HH.text ""
        , if May.giveBack v me == Offered then
            button st (SignAmount "Withdrawal recorded." (cash "withdraw") "cash") "I gave them cash back"
          else HH.text ""
        , if isAdmin v (typed "cash-member") then
            button st
              ( SignAmount "Cash collected."
                  (\a -> money (encodeJson { t: "transferCash", from: typed "cash-member", amount: a }))
                  "cash"
              )
              "They handed me the group's cash"
          else HH.text ""
        ]
    ]
      <> instead [ May.deposit v me, May.giveBack v me ]

  cash t a = money (encodeJson { t, member: typed "cash-member", amount: a })

  fundCard = card "Common fund" $
    [ HH.p [ cls "big" ] [ HH.text (showAmount v.money.commonFund) ] ]
      <>
        ( if admin then
          [ amountButton "donate" "Record a donation" "Added to the common fund." \a -> money (encodeJson { t: "donate", amount: a })
          , row [ field st "share" "Return to each member", shareButton ]
          ]
        else []
        )
      <> Array.concatMap
        ( \q -> case q.target of
            Just { t: "share", amount: Just a } ->
              [ HH.p_ [ HH.text ("Vote: return " <> showAmount a <> " to each member") ] ] <> voting q.question q.yes q.no
            _ -> []
        )
        v.money.questions
      <> Array.concatMap
        ( \a -> case a.target of
            { t: "share", amount: Just x } | a.result == "yes" && admin ->
              [ row $
                  [ HH.span_ [ HH.text ("The vote said yes to " <> showAmount x <> " each.") ] ]
                    <> offered (May.returnShare v me x) [ button st (Sign "Returned to every member." (money (encodeJson { t: "shareOut", amount: x }))) "Return it now" ]
              ]
                <> instead [ May.returnShare v me x ]
            _ -> []
        )
        v.money.authorizations

  shareButton = case readAmount (typed "share") of
    Just a -> button st (AskVote ("share-" <> showAmount a) (share a)) "Ask the admins to vote"
    Nothing -> HH.button [ HP.disabled true ] [ HH.text "Ask the admins to vote" ]

  decisionsCard = card "Proposals" $
    if Array.null v.proposals then [ note "None open." ]
    else map
      ( \p ->
          let
            may = May.approve v me p
          in
            HH.div [ cls "proposal" ]
              [ HH.p_ [ HH.text (describe st.names p.change) ]
              , note
                  ( "Proposed by " <> name p.proposer <> ". Approved by " <> voters p.approvals <> "."
                      <> maybe "" (\d -> " Takes effect in " <> duration (max 0.0 (d - v.time)) <> " unless someone silent signs.") p.due
                  )
              , if may then row [ button st (Sign "Approved." (encodeJson { t: "approve", proposal: p.proposal })) "Approve" ]
                else HH.text ""
              ]
      )
      v.proposals

  rulesCard = card "Rules" $ map (\t -> HH.p_ [ HH.text t ]) (settingsText v.rules.config)

  groupCard = card "This group" $
    [ note "Share this page's address with the members."
    , HH.code_ [ HH.text l.group ]
    , row
        [ button st (Copy "Group identifier" l.group) "Copy the identifier"
        , button st Refresh "Read again"
        , button st CloseGroup "Another group"
        ]
    ]
      <> offered (May.leave v me) [ row [ button st (Sign "You left the group." (encodeJson { t: "leave" })) "Leave the group" ] ]
      <> instead [ May.leave v me ]

-- | What is shown only where the rules would accept it.
offered :: forall a. Offer -> Array a -> Array a
offered offer what = if offer == Offered then what else []

-- | In the place of the buttons that are missing, what they wait for.
instead :: forall m. Array Offer -> Array (Html m)
instead = map (note <<< lacking) <<< May.missing

lacking :: Missing -> String
lacking = case _ of
  PledgesWaiting -> "Accept or refuse the waiting pledges first."
  FundNegative -> "This waits for a donation: the common fund is negative."
  FundShort total -> "The common fund holds less than " <> showAmount total <> ", which this takes for every member."
  LastAdmin -> "You are the only admin: make another member an admin before you leave."
  EmptyAccount -> "Your account is empty: give an admin some cash before you pledge."
  NobodyElse -> "There is nobody else to take cash from or give it to: add a member first."
  NothingHeld -> "No other member has money on their account, so there is no cash to give back."

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable

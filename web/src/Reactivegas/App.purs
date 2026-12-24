-- | The page: one's groups on this server, and the one in view.
module Reactivegas.App (app) where

import Prelude

import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify)
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), snd)
import Effect.Aff (attempt)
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
import Reactivegas.Groups as Groups
import Reactivegas.Home (Entry, Home)
import Reactivegas.Home as Home
import Reactivegas.Model (Names, Purchase, Target, at, called, closing, decided, describe, duration, groupCalled, groupKey, isAdmin, questionOn, readAmount, settingsText, share, showAmount)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (Loaded)
import Reactivegas.Server as Server
import Reactivegas.Talk (decoded, parsed, request, (>>>=))

type State =
  { server :: String
  , home :: Home
  , names :: Names
  , group :: Maybe String
  , loaded :: Maybe Loaded
  -- | The server says this person does not read the group in view
  , outside :: Boolean
  , standings :: Object String
  , adding :: Maybe Adding
  , trouble :: Maybe Trouble
  , said :: Maybe String
  , founding :: Maybe Founding
  -- | Nothing until the server says
  , copied :: Maybe Boolean
  , busy :: Boolean
  , inputs :: Object String
  }

-- | How a group is created on this server: by anybody, or by those who asked
-- | at an address and were allowed; and the identity that would found it.
type Founding = { contact :: Maybe String, allowed :: Boolean, founder :: Entry }

-- | Somebody who asks to be added, and what their introduction shows.
type Adding = { identity :: String, shown :: String, name :: Maybe String }

data Action
  = Start
  | Type String String
  | CreateIdentity
  | AskToJoin
  | LookAgain
  | OpenGroup String
  | CloseGroup
  | Refresh
  | NameMember String
  | CreateGroup
  | AskAdd
  | ConfirmAdd
  | NotAdd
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
      { server: ""
      , home: { secrets: [], entries: [] }
      , names: Object.empty
      , group: Nothing
      , loaded: Nothing
      , outside: false
      , standings: Object.empty
      , adding: Nothing
      , trouble: Nothing
      , said: Nothing
      , founding: Nothing
      , copied: Nothing
      , busy: false
      , inputs: Object.empty
      }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Start }
  }

-- ----------------------------------------------------------
-- What the buttons do
-- ----------------------------------------------------------

type Handler o m = H.HalogenM State Action () o m Unit

handleAction :: forall o m. MonadAff m => Action -> Handler o m
handleAction = case _ of
  Start -> do
    server <- liftEffect Browser.origin
    names <- stored "names"
    kept <- liftEffect (Browser.load "group")
    linked <- liftEffect Browser.addressGroup
    let group = if linked == "" then kept else Just linked
    H.modify_ _ { server = server, names = fromMaybe Object.empty names, group = group }
    _ <- reload
    working do
      synced
      refresh
      look
  Type key value -> H.modify_ \s -> s { inputs = Object.insert key value s.inputs }
  CreateIdentity -> working do
    secret <- liftEffect randomHex
    liftEffect (Home.addSecrets [ secret ])
    _ <- reload
    synced
    look
  AskToJoin -> working askToJoin
  -- A lost device holds the key in use of each identity and the one after it:
  -- the first rotation puts in use the one it has, only the second a new one.
  NewKey -> working newKey
  SuggestPassword -> do
    words <- liftAff (attempt Browser.sixWords)
    case words of
      Left e -> failed { error: "noAnswer", detail: message e }
      Right w -> H.modify_ \s -> s { inputs = Object.insert "suggested" w (Object.insert "identity-again" w (Object.insert "identity-password" w s.inputs)) }
  SaveFile -> working $ withPassword \secret -> do
    synced
    home <- reload
    names <- H.gets _.names
    liftAff (Carry.lock secret (Carry.kept home names)) >>= case _ of
      Left t -> failed t
      Right text -> do
        let name = maybe "identity" (String.take 10 <<< _.identity) (Array.head home.entries)
        liftEffect (Browser.saveFile ("reactivegas-" <> name <> ".json") text)
        forget
        say "Your identity was saved to a file. Open it in another browser with the password."
  LeaveCopy -> working $ withPassword \secret -> do
    name <- input "identity-name"
    if String.trim name == "" then failed { error: "notFilled", detail: "Write a name for the copy: you open it with that name and the password." }
    else do
      synced
      home <- reload
      server <- H.gets _.server
      names <- H.gets _.names
      let mine = Home.here server home
      liftAff (Carry.holder mine) >>= case _ of
        Left t -> failed t
        Right holder -> case maybe (Array.head mine) Just holder of
          Nothing -> failed { error: "nothingToKeep", detail: "There is nothing to keep yet: create a group, or ask to join one, first." }
          Just entry -> liftAff (Carry.opener name secret >>>= \by -> Carry.leaveCopy entry by (Carry.kept home names)) >>= case _ of
            Left t -> failed t
            Right what -> do
              take what
              H.modify_ _ { copied = Just true }
              forget
              say "A locked copy is on the server. Open it in another browser with that name and password."
  DeleteCopy -> working do
    home <- reload
    server <- H.gets _.server
    r <- liftAff $ Carry.holder (Home.here server home) >>>= maybe (pure (Right unit)) (Carry.deleteCopy home.secrets)
    case r of
      Left t -> failed t
      Right _ -> H.modify_ _ { copied = Just false } *> say "The copy on the server was deleted. Your identity is still in this browser."
  OpenCopy -> working do
    name <- input "open-name"
    secret <- input "open-password"
    r <- liftAff (Carry.opener name secret >>>= Carry.openCopy)
    either failed settle r
  OpenFile -> working do
    secret <- input "open-password"
    text <- liftAff (attempt (Browser.chosenFile "open-file"))
    case text of
      Left e -> failed { error: "notAFile", detail: message e }
      Right "" -> failed { error: "notFilled", detail: "Choose the file first." }
      Right t -> liftAff (Carry.unlock secret t) >>= either failed settle
  LookAgain -> working look
  OpenGroup id -> working do
    chooseGroup id
    refresh
    look
  CloseGroup -> working do
    liftEffect (Browser.save "group" "" *> Browser.setAddressGroup "")
    H.modify_ _ { group = Nothing, loaded = Nothing, outside = false, adding = Nothing }
    look
  Refresh -> working do
    synced
    refresh
    look
  NameMember i -> do
    name <- String.trim <$> input ("name-" <> i)
    when (name /= "") (rename i name)
  CreateGroup -> working createGroup
  AskAdd -> working askAdd
  ConfirmAdd -> working do
    H.gets _.adding >>= traverse_ \adding -> do
      done <- sign "Added." (encodeJson { t: "add", member: adding.identity })
      when done do
        for_ adding.name \name -> do
          names <- H.gets _.names
          unless (Object.member adding.identity names) (rename adding.identity name)
        H.modify_ \s -> s { adding = Nothing, inputs = Object.delete "add" s.inputs }
  NotAdd -> H.modify_ _ { adding = Nothing }
  Sign done payload -> working (void (sign done payload))
  SignAmount done make key -> do
    text <- input key
    case readAmount text of
      Nothing -> failed { error: "notAnAmount", detail: "Write an amount like 12.50." }
      Just v -> do
        H.modify_ \s -> s { inputs = Object.delete key s.inputs }
        working (void (sign done (make v)))
  AskVote stem target -> working do
    st <- H.get
    for_ st.loaded \l -> do
      let
        used = map _.question l.view.money.questions <> map _.question l.view.money.decisions
        free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
      void $ sign "The admins can vote now."
        (money (encodeJson { t: "askMoney", question: free 1, target: targetJson target }))
  Pay p -> working do
    permitted <-
      if p.permitted then pure true
      else sign "" (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
    when permitted $
      void (sign "Paid from your cash." (money (encodeJson { t: "closePurchase", purchase: p.purchase })))
  Copy what text -> do
    liftEffect (Browser.copy text)
    say (what <> " copied.")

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

-- | A person reads their own identifiers as "me".
myself :: forall o m. MonadAff m => String -> Handler o m
myself i = H.gets _.names >>= \names -> unless (Object.member i names) (rename i "me")

input :: forall o m. String -> H.HalogenM State Action () o m String
input key = fromMaybe "" <<< Object.lookup key <$> H.gets _.inputs

failed :: forall o m. Trouble -> Handler o m
failed t = H.modify_ _ { trouble = Just t, said = Nothing }

say :: forall o m. String -> Handler o m
say text = H.modify_ _ { said = if text == "" then Nothing else Just text }

working :: forall o m. Handler o m -> Handler o m
working go = do
  H.modify_ _ { busy = true, trouble = Nothing, said = Nothing }
  go
  H.modify_ _ { busy = false }

-- | What is kept now: another tab may have added to it.
reload :: forall o m. MonadAff m => H.HalogenM State Action () o m Home
reload = do
  home <- liftEffect Home.read
  H.modify_ _ { home = home }
  for_ home.entries (myself <<< _.identity)
  pure home

-- | Bring the list of groups up to date. What the person asked for does not
-- | depend on it, so a failure only says so.
synced :: forall o m. MonadAff m => Handler o m
synced = do
  r <- liftAff Groups.sync
  _ <- reload
  case r of
    Right _ -> pure unit
    Left t -> failed
      { error: "notSynced"
      , detail: "The list of your groups on the server could not be brought up to date: another browser of yours may not see all of them. " <> t.detail
      }

-- | What is shown around the group in view.
look :: forall o m. MonadAff m => Handler o m
look = do
  lookForFounding
  lookForCopy
  lookForStandings

lookForStandings :: forall o m. MonadAff m => Handler o m
lookForStandings = do
  home <- reload
  server <- H.gets _.server
  standings <- liftAff $ for (Home.here server home) \e -> Tuple e.identity <$> Groups.standing home.secrets e
  H.modify_ _ { standings = Object.fromFoldable standings }

chooseGroup :: forall o m. MonadAff m => String -> Handler o m
chooseGroup id = do
  liftEffect (Browser.save "group" id *> Browser.setAddressGroup id)
  H.modify_ _ { group = Just id, loaded = Nothing, outside = false, adding = Nothing }

-- | The identity of this person in the group in view.
inView :: forall o m. MonadAff m => H.HalogenM State Action () o m (Maybe Entry)
inView = do
  home <- reload
  st <- H.get
  pure (st.group >>= \g -> Home.entryOf st.server g home)

refresh :: forall o m. MonadAff m => Handler o m
refresh = inView >>= case _ of
  Nothing -> H.modify_ _ { loaded = Nothing, outside = false }
  Just entry -> do
    home <- H.gets _.home
    liftAff (Server.signIn home.secrets entry >>>= Server.see) >>= case _ of
      Right l -> H.modify_ _ { loaded = Just l, outside = false }
      Left t
        | t.error == "notAMember" || (t.error == Server.wrongKeys.error && Home.unsent entry) ->
            H.modify_ _ { loaded = Nothing, outside = true }
      Left t -> failed t

-- | Sign something in the group in view; whether it was recorded.
sign :: forall o m. MonadAff m => String -> Json -> H.HalogenM State Action () o m Boolean
sign done payload = inView >>= case _ of
  Nothing -> pure false
  Just entry -> do
    st <- H.get
    liftAff (Server.send st.home.secrets entry st.loaded payload) >>= case _ of
      Left t -> do
        refresh
        failed t
        pure false
      Right there -> do
        H.modify_ _ { loaded = there, outside = isNothing there }
        say done
        pure true

-- | Ask to join the group in view, or the one written. What did not reach the
-- | server is finished by asking again.
askToJoin :: forall o m. MonadAff m => Handler o m
askToJoin = do
  st <- H.get
  gid <- maybe (String.trim <$> input "join-group") pure st.group
  introduce <- input "introduce"
  if gid == "" then failed { error: "notFilled", detail: "Write the identifier of the group." }
  else do
    synced
    home <- reload
    made <- case Home.entryOf st.server gid home of
      Just entry -> pure (Right entry)
      Nothing -> do
        tag <- liftEffect randomHex
        nonce <- liftEffect randomHex
        r <- liftAff (asking st.server home gid tag nonce introduce)
        for_ r (liftEffect <<< Home.keep)
        pure r
    case made of
      Left t -> failed t
      Right entry -> do
        home' <- reload
        liftAff (Groups.announced home'.secrets entry) >>= case _ of
          Left t -> do
            refresh
            failed t
          Right _ -> do
            H.modify_ \s -> s { inputs = Object.delete "join-group" (Object.delete "introduce" s.inputs) }
            chooseGroup gid
            synced
            refresh
            look
            say
              if isNothing (entry.pending >>= _.request) then ""
              else "Send your request to an admin of the group, who can add you with it."
  where
  asking server home gid tag nonce introduce =
    vouching server home introduce >>>= \vouched ->
      ask
        ( "ask" := "request"
            ~> "secrets" := home.secrets
            ~> "tag" := tag
            ~> "group" := gid
            ~> "nonce" := nonce
            ~> "vouching" := vouched
            ~> jsonEmptyObject
        )
        >>>= (pure <<< decoded)
        >>>= \(r :: { identity :: String, event :: Json, signed :: String, request :: String }) -> pure $ Right
          { server
          , group: gid
          , identity: r.identity
          , tag
          , pending: Just { event: stringify r.event, signed: r.signed, request: Just r.request, sent: false }
          }
  -- The identity of this person in a group whose members should know them
  vouching server home there = case Home.entryOf server there home of
    Nothing -> pure (Right jsonNull)
    Just theirs ->
      Server.signIn home.secrets theirs >>>= Server.history >>>= \events ->
        pure (Right (encodeJson { group: there, tag: theirs.tag, history: events }))

-- | Show who asks to be added, before adding. An identifier alone is added as
-- | it is.
askAdd :: forall o m. MonadAff m => Handler o m
askAdd = do
  text <- String.trim <$> input "add"
  H.modify_ _ { adding = Nothing }
  if isNothing (String.stripPrefix (String.Pattern "reactivegas-request:") text) then do
    done <- sign "Added." (encodeJson { t: "add", member: text })
    when done $ H.modify_ \s -> s { inputs = Object.delete "add" s.inputs }
  else do
    st <- H.get
    for_ st.group \gid -> do
      r <- liftAff $ ask ("ask" := "asked" ~> "request" := text ~> "group" := gid ~> jsonEmptyObject)
        >>>= (pure <<< decoded)
      case r of
        Left t -> failed t
        Right (asked :: { identity :: String, introducedBy :: Maybe { identity :: String, group :: String } }) -> do
          shown <- case asked.introducedBy of
            Nothing -> pure
              { shown: "No introduction comes with this request: compare the identifier with them before adding."
              , name: Nothing
              }
            Just by -> introduced text by
          H.modify_ _ { adding = Just { identity: asked.identity, shown: shown.shown, name: shown.name } }

-- | What the introduction of a request shows, checked here against the group
-- | it comes from.
introduced
  :: forall o m
   . MonadAff m
  => String
  -> { identity :: String, group :: String }
  -> H.HalogenM State Action () o m { shown :: String, name :: Maybe String }
introduced text by = do
  st <- H.get
  case Home.entryOf st.server by.group st.home of
    Nothing -> pure (unchecked "you are not in the group it comes from")
    Just theirs ->
      liftAff (Server.signIn st.home.secrets theirs >>>= \actor -> map (map (Tuple actor)) (Server.see actor)) >>= case _ of
        Left _ -> pure (unchecked "you are not in the group it comes from")
        Right (Tuple actor there) -> do
          r <- liftAff $ Server.memberHistory actor by.identity >>>= \events ->
            ask
              ( "ask" := "introduced"
                  ~> "request" := text
                  ~> "history" := events
                  ~> "members" := there.view.members
                  ~> jsonEmptyObject
              )
              >>>= (pure <<< decoded)
          pure case r of
            Left _ -> unchecked "who signed it is not a member of that group"
            Right (c :: { checked :: Boolean, why :: Maybe String })
              | c.checked ->
                  { shown: "This is " <> called st.names by.identity <> ", as you know them in the group " <> groupCalled st.names by.group <> " (checked)."
                  , name: Object.lookup by.identity st.names
                  }
              | otherwise -> unchecked (fromMaybe "it does not hold" c.why)
  where
  unchecked why =
    { shown: "The introduction could not be checked: " <> why <> ". Compare the identifier with them before adding."
    , name: Nothing
    }

-- | Create a group, as the identity made to found it.
createGroup :: forall o m. MonadAff m => Handler o m
createGroup = do
  st <- H.get
  config <- settings
  case config, st.founding of
    Nothing, _ -> failed { error: "notFilled", detail: "Fill in the three rules with whole numbers." }
    _, Nothing -> pure unit
    Just c, Just { founder: first } -> do
      liftEffect (Home.keep first)
      home <- reload
      r <- liftAff $ Groups.announced home.secrets first >>>= \_ ->
        Server.send home.secrets first Nothing (encodeJson { t: "genesis", config: c })
      case r of
        Left t -> failed t
        Right there -> do
          liftEffect (Browser.save "founder" "")
          H.modify_ _ { founding = Nothing }
          chooseGroup first.group
          H.modify_ _ { loaded = there }
          synced
          look

-- | The identity that would found a group here: the same one until it does,
-- | since a server that gives permissions gives them to it.
founder :: forall o m. MonadAff m => H.HalogenM State Action () o m (Either Trouble Entry)
founder = do
  home <- reload
  server <- H.gets _.server
  stored "founder" >>= case _ of
    Just entry | entry.server == server -> pure (Right entry)
    _ -> do
      tag <- liftEffect randomHex
      r <- liftAff $
        ask
          ( "ask" := "identity"
              ~> "secrets" := home.secrets
              ~> "tag" := tag
              ~> "group" := jsonNull
              ~> jsonEmptyObject
          )
          >>>= (pure <<< decoded)
      case r of
        Left t -> pure (Left t)
        Right (made :: { identity :: String, event :: Json, signed :: String }) -> do
          let
            entry =
              { server
              , group: made.identity
              , identity: made.identity
              , tag
              , pending: Just { event: stringify made.event, signed: made.signed, request: Nothing, sent: false }
              }
          keep "founder" (encodeJson entry)
          pure (Right entry)

-- | Whether this person can create a group here. Asked only when it is shown.
lookForFounding :: forall o m. MonadAff m => Handler o m
lookForFounding = do
  st <- H.get
  when (isNothing st.group && not (Array.null st.home.secrets)) $
    founder >>= case _ of
      Left t -> failed t
      Right entry -> do
        r <- liftAff $ map (_ >>= parsed) (request (Browser.get "/new-groups")) >>>= \(how :: { contact :: Maybe String }) ->
          map (_ >>= parsed) (request (Browser.get ("/new-groups/" <> entry.identity))) >>>= \(may :: { allowed :: Boolean }) ->
            pure (Right { contact: how.contact, allowed: may.allowed, founder: entry })
        either failed (\f -> H.modify_ _ { founding = Just f }) r

-- | Whether there is a copy on the server.
lookForCopy :: forall o m. MonadAff m => Handler o m
lookForCopy = do
  st <- H.get
  r <- liftAff (Carry.holder (Home.here st.server st.home))
  H.modify_ _ { copied = map isJust (hush r) }

-- | Take a new secret and put every identity on its keys.
newKey :: forall o m. MonadAff m => Handler o m
newKey = do
  synced
  home <- reload
  server <- H.gets _.server
  let mine = Home.here server home
  -- A browser whose keys were replaced already changes nothing
  tried <- liftAff (traverse (Server.signIn home.secrets) mine)
  let
    refused = Array.any (either (eq Server.wrongKeys.error <<< _.error) (const false)) tried
    some = Array.any (either (const false) (const true)) tried
  if refused && not some then failed Server.wrongKeys
  else liftAff (Carry.holder mine) >>= case _ of
    Left t -> failed t
    Right Nothing -> replaceKeys Nothing
    Right (Just entry) -> do
      name <- input "identity-name"
      secret <- input "identity-password"
      there <- liftAff $ Carry.opener name secret >>>= \by -> map (by <$ _) (Carry.thereIs by)
      case there of
        Right by -> replaceKeys (Just { entry, by })
        Left { error: "noCopy" } -> failed
          { error: "copyNotOpen"
          , detail: "Your copy on the server must get the new key too. Write its name and its password under Your identity and press again, or delete the copy first. Your key was not replaced."
          }
        Left t -> failed t

-- | The new secret is kept, here and in the copy, before anything is
-- | announced: no interruption can lose it.
replaceKeys :: forall o m. MonadAff m => Maybe { entry :: Entry, by :: Opener } -> Handler o m
replaceKeys copy = do
  secret <- liftEffect randomHex
  liftEffect (Home.addSecrets [ secret ])
  home <- reload
  names <- H.gets _.names
  server <- H.gets _.server
  for_ copy \c -> liftAff (Carry.leaveCopy c.entry c.by (Carry.kept home names))
  let mine = Home.here server home
  left <- liftAff $ for mine \e -> map (Tuple e) (Groups.moveKeys home.secrets e)
  synced
  let
    failures =
      Array.mapMaybe
        ( \(Tuple e r) -> either
            (\t -> Just ("In group " <> groupCalled names e.group <> " it could not be replaced: " <> t.detail))
            (const Nothing)
            r
        )
        left
        <> map (\s -> "Your identity on " <> s <> " keeps the old key: replace it there too.")
          (Array.nub (Array.filter (_ /= server) (map _.server home.entries)))
  forget
  -- Another browser may have put another copy in its place meanwhile, or the
  -- first one
  whole <- liftAff case copy of
    Just c -> Carry.hasSecret c.by secret
    Nothing -> map (Array.all (either (const false) (not <<< _.copy))) (traverse (Carry.copyState <<< _.identity) mine)
  lookForCopy
  lookForStandings
  refresh
  if Array.null failures then say "Your key was replaced. The old one signs nothing any more, on any device."
  else failed
    { error: "notReplaced"
    , detail: String.joinWith " " (failures <> [ "Press again when that can be done." ])
    }
  unless whole $ failed
    { error: "copyWithoutKey"
    , detail: "Your key was replaced, but a copy on the server may not have the new key: another device changed it meanwhile, or the server did not answer. If you keep one there, leave it again."
    }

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

-- | Keep here what a file or a copy has.
take :: forall o m. MonadAff m => Kept -> Handler o m
take what = do
  server <- H.gets _.server
  names <- H.gets _.names
  liftEffect do
    Home.addSecrets what.secrets
    Home.addPlaces (moved server what.identities)
  let all = Object.union names what.names
  H.modify_ _ { names = all }
  keep "names" (encodeJson all)
  void reload

-- | The groups of a file or a copy: if they are all on one server, that is
-- | this one's address now.
moved :: String -> Array Home.Place -> Array Home.Place
moved server places =
  if Array.length (Array.nub (map _.server places)) == 1 then map (_ { server = server }) places
  else places

-- | Use here what was opened, beside what this browser has of it.
settle :: forall o m. MonadAff m => Kept -> Handler o m
settle what = do
  home <- reload
  server <- H.gets _.server
  let onIt = Array.filter (\p -> p.server == server) (moved server what.identities)
  tried <- liftAff $ for onIt \p -> Server.signIn what.secrets
    { server: p.server, group: p.group, identity: p.identity, tag: p.tag, pending: Nothing }
  let
    refused = Array.any (either (eq Server.wrongKeys.error <<< _.error) (const false)) tried
    opened = Array.mapMaybe hush tried
    silent = Array.head (Array.mapMaybe (either Just (const Nothing)) tried)
    shared = Array.any (_ `Array.elem` home.secrets) what.secrets
  if not (Array.null home.entries) && not shared then failed
    { error: "anotherIdentity", detail: "This is the identity of somebody else. Use another browser, or another profile of this one." }
  else if refused && Array.null opened then failed
    { error: "oldKeys"
    , detail: "This is from before your key was replaced, and no longer works. Open a newer file, or the copy on the server."
    }
  else case silent of
    Just t | Array.null opened -> failed t
    _ -> do
      take what
      forget
      synced
      refresh
      look
      -- Saved while a key was being replaced, it may sign and not replace
      replaces <- liftAff $ for opened \actor ->
        Server.history actor >>>= \events ->
          ask
            ( "ask" := "replace"
                ~> "secrets" := what.secrets
                ~> "tag" := actor.entry.tag
                ~> "history" := events
                ~> jsonEmptyObject
            )
      say $ "Your identity is in this browser." <>
        if Array.all (either (const false) (const true)) replaces then ""
        else " It signs, but it was saved while your key was being replaced, and cannot replace it everywhere. If you have a newer file or copy, open that too."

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
    <>
      if Array.null st.home.secrets then [ welcome st, card "I already have an identity" (bring st) ]
      else case st.group of
        Nothing -> entrance st <> [ yourIdentity st ]
        Just g -> groupView st g <> [ yourIdentity st ]

groupView :: forall m. State -> String -> Array (Html m)
groupView st g = case Home.entryOf st.server g st.home, st.loaded of
  Nothing, _ ->
    [ card "Join this group"
        ( [ note "You are not in this group. Ask to join it: the page writes a request that you send to one of its admins."
          , HH.code_ [ HH.text g ]
          ]
            <> introduceField st g
            <> [ row [ button st AskToJoin "Ask to join", button st CloseGroup "Your groups" ] ]
        )
    ]
  Just entry, Just l -> groupPage st entry.identity l
  Just entry, Nothing
    | st.outside -> [ outsideCard st entry ]
    | otherwise -> [ card "This group" [ HH.code_ [ HH.text g ], row [ button st Refresh "Read again", button st CloseGroup "Another group" ] ] ]

outsideCard :: forall m. State -> Entry -> Html m
outsideCard st entry =
  if Home.unsent entry then unsent
  else case entry.pending >>= _.request of
    Just asked -> card "You are not a member of this group"
      ( [ note "If you have just asked to join, send this request to one of its admins, who adds you with it. The group shows here once you are added."
        , HH.code [ cls "request" ] [ HH.text asked ]
        , row [ button st (Copy "Request" asked) "Copy the request" ]
        , note "Your identifier in this group:"
        , HH.code_ [ HH.text entry.identity ]
        ]
          <> [ row [ button st Refresh "Read again", button st CloseGroup "Another group" ] ]
      )
    Nothing -> card "You are not a member of this group"
      [ note "No admin has added you, or you are no longer in it. Your identifier in this group:"
      , HH.code_ [ HH.text entry.identity ]
      , row [ button st Refresh "Read again", button st CloseGroup "Another group" ]
      ]
  where
  unsent = card "You are not a member of this group"
    [ note "Your request has not reached the server yet."
    , row [ button st AskToJoin "Send it again", button st CloseGroup "Another group" ]
    ]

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
  [ note "Create your identity on this server. Its secret stays in this browser: whoever holds it signs as you. You get a separate identifier in each group, and you can use them all in other browsers too."
  , row [ button st CreateIdentity "Create my identity" ]
  ]

-- | Where one's identity is, and the ways to have it elsewhere. Each is the
-- | person's choice: the page says what it risks.
yourIdentity :: forall m. State -> Html m
yourIdentity st = card "Your identity"
  [ note "It is in this browser, for this address. Clearing the browser's data loses it, and an admin of each group must then add your new one. To avoid that, and to use it in other browsers, save it to a file, leave a copy on the server, do both, or do neither."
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
          ( "Replace your key, in every group: the lost device signs nothing any more. A file saved before stops working: save a new one."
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

entrance :: forall m. State -> Array (Html m)
entrance st =
  [ groupsCard st
  , card "Ask to join a group"
      ( [ note "Write the identifier of the group, as one of its members gives it to you."
        , field st "join-group" "Group identifier"
        ]
          <> introduceField st ""
          <> [ row [ button st AskToJoin "Ask to join" ] ]
      )
  ] <> case st.founding of
    Just { contact: Just address, allowed: false, founder: who } -> [ letter st who.identity address ]
    Just _ ->
      [ card "Start a new group"
          ( [ note "You will be its first admin. The admins can change these rules later by a vote." ]
              <> settingsFields st
              <> [ row [ button st CreateGroup "Create the group" ] ]
          )
      ]
    Nothing -> []

-- | The person's groups on this server.
groupsCard :: forall m. State -> Html m
groupsCard st = card "Your groups" $
  if Array.null mine then [ note "You are in no group yet." ]
  else map
    ( \e -> row
        [ HH.span [ cls "who" ] [ HH.text (groupCalled st.names e.group) ]
        , HH.span [ cls "note" ] [ HH.text (fromMaybe "" (Object.lookup e.identity st.standings)) ]
        , button st (OpenGroup e.group) "Open"
        ]
    )
    mine
  where
  mine = Home.here st.server st.home

-- | Whom to be introduced by: one of the other groups one is in.
introduceField :: forall m. State -> String -> Array (Html m)
introduceField st asked =
  if Array.null others then []
  else
    [ HH.label_
        [ HH.span_ [ HH.text "A group of yours whose members should recognise you" ]
        , HH.select [ HP.name "introduce", HE.onValueChange (Type "introduce") ]
            ( Array.cons (HH.option [ HP.value "" ] [ HH.text "none" ])
                ( map
                    ( \e -> HH.option
                        [ HP.value e.group, HP.selected (Object.lookup "introduce" st.inputs == Just e.group) ]
                        [ HH.text (groupCalled st.names e.group) ]
                    )
                    others
                )
            )
        ]
    , note "The admins of the new group who are also in that one see that it is you. To them, the two identifiers are then one person."
    ]
  where
  others = Array.filter
    (\e -> e.group /= asked && Object.lookup e.identity st.standings == Just "you are a member")
    (Home.here st.server st.home)

-- | The email that asks for a new group. It goes from the person's own mail
-- | program: the server never sees it.
letter :: forall m. State -> String -> String -> Html m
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
        <> [ "The first admin:\n" <> me ]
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
groupPage st me l =
  [ HK.div_ $
      [ Tuple "me" mine ]
        <> (if v.money.stalled then [ Tuple "stalled" stalled ] else [])
        <> map (\p -> Tuple ("purchase " <> p.purchase) (purchaseCard p)) v.money.purchases
        <> (if admin then [ Tuple "open" newPurchase ] else [])
        <> [ Tuple "members" membersCard ]
        <> (if admin then [ Tuple "cash" cashCard ] else [])
        <> [ Tuple "fund" fundCard, Tuple "proposals" decisionsCard, Tuple "rules" rulesCard, Tuple "group" groupCard, Tuple "groups" (groupsCard st) ]
  ]
  where
  v = l.view
  name = called st.names
  member = Array.elem me v.members
  admin = isAdmin v me
  alone = v.admins == [ me ] || (admin && v.presentAdmins == [ me ])
  amountButton key label done make =
    row [ field st key "Amount", button st (SignAmount done make key) label ]

  stalled = HH.p [ cls "trouble" ]
    [ HH.text "The common fund is negative: no money goes out until a donation." ]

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
      owner = p.referente == me && admin
      myPledge = Object.member me p.accepted || Object.member me p.pending
      total = Array.foldl (+) 0.0 (Object.values p.accepted)
      outcome = decided v target
      question = questionOn v target
      event t = money (encodeJson { t, purchase: p.purchase })
      about t u = money (encodeJson { t, member: u, purchase: p.purchase })
    in
      card p.purchase $
        [ note
            ( "Opened by " <> name p.referente <> ". " <> showAmount total <> " pledged and accepted. "
                <>
                  if p.permitted || outcome == Just "yes" then "The vote said yes."
                  else if outcome == Just "no" then "The vote said no."
                  else if isJust question then "The admins are voting."
                  else "Collecting pledges."
            )
        ]
          <> map (\(Tuple u a) -> HH.p_ [ HH.text (name u <> ": " <> showAmount a) ]) (pairs p.accepted)
          <> map
            ( \(Tuple u a) -> row $
                [ HH.span_ [ HH.text (name u <> ": " <> showAmount a <> ", waiting to be accepted") ] ]
                  <>
                    if owner then
                      [ button st (Sign "Pledge accepted." (about "acceptPledge" u)) "Accept"
                      , button st (Sign "Pledge refused and returned." (about "refusePledge" u)) "Refuse"
                      ]
                    else []
            )
            (pairs p.pending)
          <> (if member && not myPledge then [ amountButton ("pledge-" <> p.purchase) "Pledge" "Pledged." \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a }) ] else [])
          <> (if Object.member me p.pending then [ amountButton ("change-" <> p.purchase) "Change my pledge (0 withdraws it)" "Pledge changed." \a -> money (encodeJson { t: "correctPledge", member: me, purchase: p.purchase, amount: a }) ] else [])
          <> maybe [] (\q -> voting q.question q.yes q.no) question
          <>
            ( if admin && isNothing question && isNothing outcome && not p.permitted then
                [ row [ button st (AskVote ("purchase-" <> p.purchase) target) "Ask the admins to vote" ] ]
              else []
            )
          <> (if owner && (p.permitted || outcome == Just "yes") then [ row [ button st (Pay p) "Pay the supplier" ] ] else [])
          <>
            ( if outcome == Just "no" && admin then
                [ row [ button st (Sign "Cancelled, every pledge returned." (event "denyPermission")) "Close it and return the pledges" ] ]
              else if owner then
                [ row [ button st (Sign "Cancelled, every pledge returned." (event "failPurchase")) "Cancel the purchase" ] ]
              else []
            )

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
              [ field st "add" "Request of a new member, or their identifier"
              , button st AskAdd "Add"
              ]
          ] <> maybe []
            ( \a ->
                [ HH.div [ cls "proposal" ]
                    [ note "Who asks to be added:"
                    , HH.code_ [ HH.text a.identity ]
                    , HH.p_ [ HH.text a.shown ]
                    , row [ button st ConfirmAdd "Add them", button st NotAdd "Not now" ]
                    ]
                ]
            )
            st.adding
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
    , if member && Array.null v.presentAdmins && not (isAdmin v i) && not (Array.elem i v.silent) then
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
        [ button st (SignAmount "Deposit recorded." (cash "deposit") "cash") "They gave me cash"
        , button st (SignAmount "Withdrawal recorded." (cash "withdraw") "cash") "I gave them cash back"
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

  cash t a = money (encodeJson { t, member: typed "cash-member", amount: a })

  fundCard = card "Common fund" $
    [ HH.p [ cls "big" ] [ HH.text (showAmount v.money.commonFund) ] ]
      <>
        if admin then
          [ amountButton "donate" "Record a donation" "Added to the common fund." \a -> money (encodeJson { t: "donate", amount: a })
          , row [ field st "share" "Return to each member", shareButton ]
          ]
        else []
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
                  [ row
                      [ HH.span_ [ HH.text ("The vote said yes to " <> showAmount x <> " each.") ]
                      , button st (Sign "Returned to every member." (money (encodeJson { t: "shareOut", amount: x }))) "Return it now"
                      ]
                  ]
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
            election = map _.t p.change.mutation == Just "elect"
            may = (if election then member else admin) && not (Array.elem me p.approvals)
              && (p.proposer /= me || alone || election)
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

  groupCard = card "This group"
    [ note "Share this page's address with the members, and with who asks to join."
    , HH.code_ [ HH.text l.group ]
    , row
        [ field st ("name-" <> groupKey l.group) "A name for this group, only you see it"
        , button st (NameMember (groupKey l.group)) "Save"
        ]
    , note "Your identifier in this group:"
    , HH.code [ cls "mine" ] [ HH.text me ]
    , row
        [ button st (Copy "Group identifier" l.group) "Copy the identifier"
        , button st Refresh "Read again"
        , button st CloseGroup "Another group"
        ]
    , if member then row [ button st (Sign "You left the group." (encodeJson { t: "leave" })) "Leave the group" ] else HH.text ""
    ]

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable

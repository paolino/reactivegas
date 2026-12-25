-- | The page: one's groups on this server, and the one in view.
module Reactivegas.App (app) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify, toNumber)
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Foldable (for_, maximum, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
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
import Halogen.Subscription as HS
import Reactivegas.Past as Past
import Reactivegas.Memory as Memory
import Reactivegas.Browser as Browser
import Reactivegas.Carry (Kept, Opener)
import Reactivegas.Carry as Carry
import Reactivegas.Groups (Standing(..))
import Reactivegas.Groups as Groups
import Reactivegas.Home (Entry, Home)
import Reactivegas.Home as Home
import Reactivegas.Languages (languages, speaking)
import Reactivegas.May (Missing(..), Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Departure, Names, Purchase, Target, at, called, closing, decided, departure, groupCalled, groupKey, isAdmin, questionsOn, readAmount, share, showAmount)
import Reactivegas.Moving as Moving
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (Loaded, Stopped(..))
import Reactivegas.Server as Server
import Reactivegas.Still (Still)
import Reactivegas.Still as Still
import Reactivegas.Talk (decoded, parsed, request, (>>>=))
import Reactivegas.Tell as Tell
import Reactivegas.Words (Words, refused)

type State =
  { server :: String
  , home :: Home
  , names :: Names
  , group :: Maybe String
  , loaded :: Maybe Loaded
  -- | Who is signed in to look for news, while the server takes the session
  , signed :: Maybe Server.Actor
  -- | The server did not answer the last look for news
  , unanswered :: Boolean
  -- | The server says this person does not read the group in view
  , outside :: Boolean
  -- | It takes none of the keys kept for the group in view
  -- | Why this server takes none of one's keys for the group in view, in its
  -- word, which can be none
  , untaken :: Maybe String
  -- | The newest action this browser had seen of the group in view, to say
  -- | to who is no longer let in
  , readBefore :: Maybe Number
  -- | The server the person is about to propose to move the group to
  , moving :: Maybe Moving.Place
  -- | Whom to ask before this server takes a group in
  , permission :: Maybe { group :: String, contact :: String }
  , standings :: Object Standing
  , adding :: Maybe Adding
  , overdrawn :: Maybe Overdrawn
  -- The language of the page, and what it last has to say, in any language
  , words :: Words
  , trouble :: Maybe (Words -> String)
  -- Asked to leave: the page has said what happens and waits for the answer
  , leaving :: Boolean
  -- | What the periods typed for a new group leave to approve an election
  , electionTime :: Maybe { asked :: Periods, seconds :: Number }
  , said :: Maybe (Words -> String)
  , founding :: Maybe Founding
  -- | Nothing until the server says
  , copied :: Maybe Boolean
  , busy :: Boolean
  -- The email could not be copied: it is shown, to be selected
  , uncopied :: Boolean
  , inputs :: Object String
  , chosen :: Maybe String
  , chosenGroup :: Maybe String
  }

-- | How a group is created on this server: by anybody, or by those who asked
-- | at an address and were allowed; and the identity that would found it.
type Founding = { contact :: Maybe String, allowed :: Boolean, founder :: Entry }

-- | Somebody who asks to be added, and what their introduction shows.
-- | Who asks to be added, with the first event their request brings.
type Adding = { identity :: String, event :: Maybe Json, shown :: Words -> String, name :: Maybe String }

-- | Cash about to be recorded past what the admin who hands it over holds.
type Overdrawn = { from :: String, amount :: Number, held :: Number }

data Action
  = Start
  | Type String String
  | CreateIdentity
  | AskToJoin
  | LookAgain
  | OpenGroup String
  | CloseGroup
  | Refresh
  -- | Look for news; true when time alone may have changed what is shown
  | Notice Boolean
  | GoOn
  | NameMember String
  | CreateGroup
  | AskAdd
  | ConfirmAdd
  | NotAdd
  -- | What is missing before anything can be signed
  | Unwritten (Words -> String)
  | Speak String
  | Leaving Boolean
  | LeaveNow Departure
  | FileChosen
  | Sign (Words -> String) Json
  | SignAmount (Words -> String) (Number -> Json) String
  | AskVote Still String Target
  | Pay Purchase
  -- | Sign only if the group still says what the button showed
  | SignShown Still (Words -> String) Json
  | SignAmountShown Still (Words -> String) (Number -> Json) String
  | Collect String Number
  | CollectAnyway Overdrawn
  | NotCollect
  | NewKey
  | DownloadGroup
  | AskMove
  | MoveNow String
  | NotMove
  | StartFromFile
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
      { server: ""
      , home: { secrets: [], entries: [], filed: [], copied: [] }
      , names: Object.empty
      , group: Nothing
      , loaded: Nothing
      , signed: Nothing
      , unanswered: false
      , outside: false
      , untaken: Nothing
      , readBefore: Nothing
      , moving: Nothing
      , permission: Nothing
      , standings: Object.empty
      , adding: Nothing
      , overdrawn: Nothing
      , words: speaking "en"
      , trouble: Nothing
      , leaving: false
      , electionTime: Nothing
      , said: Nothing
      , founding: Nothing
      , copied: Nothing
      , busy: false
      , uncopied: false
      , inputs: Object.empty
      , chosen: Nothing
      , chosenGroup: Nothing
      }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Start }
  }

-- ----------------------------------------------------------
-- What the buttons do
-- ----------------------------------------------------------

type Handler o m = H.HalogenM State Action () o m Unit

handleAction :: forall o m. MonadAff m => Action -> Handler o m
handleAction action = do
  -- the answer to the last button goes when the next one is pressed
  when (pressed action) $ H.modify_ _ { trouble = Nothing, said = Nothing }
  act action *> matchCaption
  where
  pressed = case _ of
    Start -> false
    Type _ _ -> false
    FileChosen -> false
    Speak _ -> false
    Notice _ -> false
    _ -> true

-- | The file named beside the file choice is the one the browser holds: the
-- | input is replaced, or keeps its file, as the page changes around it.
matchCaption :: forall o m. MonadAff m => Handler o m
matchCaption = do
  identity <- liftEffect (Browser.chosenName "open-file")
  group <- liftEffect (Browser.chosenName "group-file")
  H.modify_ _ { chosen = named identity, chosenGroup = named group }
  where
  named name = if name == "" then Nothing else Just name

act :: forall o m. MonadAff m => Action -> Handler o m
act = case _ of
  Start -> do
    chosen <- liftEffect (Browser.load "language")
    browsers <- liftEffect Browser.language
    speak (speaking (fromMaybe browsers chosen))
    liftEffect Browser.letAnswersGo
    liftEffect Browser.keepCursor
    { emitter, listener } <- liftEffect HS.create
    _ <- H.subscribe emitter
    liftEffect (Browser.whileSeen (HS.notify listener <<< Notice))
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
  Speak code -> do
    liftEffect (Browser.save "language" code)
    speak (speaking code)
  Type key value -> do
    H.modify_ \s -> s { inputs = Object.insert key value s.inputs }
    when (key == "silence" || key == "wait") askElectionTime
  FileChosen -> pure unit
  CreateIdentity -> working do
    secret <- liftEffect randomHex
    liftEffect (Home.addSecrets [ secret ] *> Browser.persist)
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
        liftEffect do
          Browser.saveFile ("reactivegas-" <> name <> ".json") text
          Home.addFiled home.secrets
        void reload
        forget
        say _.done.savedToFile
  LeaveCopy -> working $ withPassword \secret -> do
    name <- input "identity-name"
    if String.trim name == "" then complain _.problem.copyName
    else do
      synced
      home <- reload
      server <- H.gets _.server
      names <- H.gets _.names
      let mine = Home.here server home
      liftAff (Carry.holder mine) >>= case _ of
        Left t -> failed t
        Right holder -> case maybe (Array.head mine) Just holder of
          Nothing -> complain _.problem.nothingToKeep
          Just entry -> liftAff (Carry.opener name secret >>>= \by -> Carry.leaveCopy entry by (Carry.kept home names)) >>= case _ of
            Left t -> failed t
            Right what -> do
              take Home.addCopied what
              H.modify_ _ { copied = Just true }
              forget
              say _.done.copyLeft
  DeleteCopy -> working do
    home <- reload
    server <- H.gets _.server
    r <- liftAff $ Carry.holder (Home.here server home) >>>= maybe (pure (Right unit)) (Carry.deleteCopy home.secrets)
    case r of
      Left t -> failed t
      Right _ -> H.modify_ _ { copied = Just false } *> say _.done.copyDeleted
  OpenCopy -> working do
    name <- input "open-name"
    secret <- input "open-password"
    r <- liftAff (Carry.opener name secret >>>= Carry.openCopy)
    either failed (settle Home.addCopied) r
  OpenFile -> working do
    secret <- input "open-password"
    text <- liftAff (attempt (Browser.chosenFile "open-file"))
    case text of
      Left e -> failed { error: "notAFile", detail: message e }
      Right "" -> complain _.problem.chooseFile
      Right t -> liftAff (Carry.unlock secret t) >>= either failed (settle Home.addFiled)
  LookAgain -> working do
    look
    st <- H.get
    case st.founding of
      Just { allowed: false } | isNothing st.trouble -> say _.letter.notYet
      _ -> pure unit
  OpenGroup id -> working do
    chooseGroup id
    refresh
    look
  CloseGroup -> working do
    liftEffect (Browser.save "group" "" *> Browser.setAddressGroup "")
    H.modify_ _ { group = Nothing, loaded = Nothing, outside = false, untaken = Nothing, moving = Nothing, adding = Nothing, overdrawn = Nothing, leaving = false }
    look
  -- What was on show when it was said, not what has come since
  GoOn -> H.gets _.loaded >>= traverse_ \l -> do
    liftEffect (Memory.goOn l.group l.view.actions)
    H.modify_ _ { loaded = Just l { view = l.view { missing = Nothing } }, trouble = Nothing }
    say _.lost.wentOn
  Refresh -> working do
    synced
    refresh
    look
  Notice thorough -> notice thorough
  DownloadGroup -> working do
    st <- H.get
    inView >>= traverse_ \entry ->
      liftAff (Moving.download st.home.secrets entry) >>= case _ of
        Left t -> failed t
        Right text -> do
          liftEffect (Browser.saveFile ("reactivegas-group-" <> String.take 10 entry.group <> ".json") text)
          say _.done.downloaded
  AskMove -> working do
    written <- input "move"
    liftAff (Moving.place written) >>= either failed \there -> H.modify_ _ { moving = Just there }
  MoveNow address -> do
    H.modify_ \s -> s { moving = Nothing, inputs = Object.delete "move" s.inputs }
    sign _.done.proposed (encodeJson { t: "propose", mutation: { t: "move", to: address } })
  NotMove -> H.modify_ _ { moving = Nothing }
  StartFromFile -> working startFromFile
  NameMember i -> do
    name <- String.trim <$> input ("name-" <> i)
    when (name /= "") (rename i name)
  CreateGroup -> working createGroup
  AskAdd -> working askAdd
  ConfirmAdd -> H.gets _.adding >>= traverse_ \adding -> do
    -- The server may have given their place to another since they asked
    traverse_ (liftAff <<< Server.offer) adding.event
    sign _.done.added (encodeJson { t: "add", member: adding.identity })
    after <- H.get
    when (isNothing after.trouble) do
      for_ adding.name \name ->
        unless (Object.member adding.identity after.names) (rename adding.identity name)
      H.modify_ \s -> s { adding = Nothing, inputs = Object.delete "add" s.inputs }
  NotAdd -> H.modify_ _ { adding = Nothing }
  Leaving asked -> H.modify_ _ { leaving = asked }
  -- Confirmed is what was read: on a group where leaving would do something
  -- else, it is asked again
  LeaveNow shown -> inView >>= traverse_ \entry ->
    signUnless
      (\l -> if departure l.view entry.identity == shown then Nothing else Just _.group.leaveChanged)
      _.done.left
      (encodeJson { t: "leave" })
  Sign done payload -> sign done payload
  Unwritten why -> complain why
  SignAmount done make key -> do
    text <- input key
    case readAmount text of
      Nothing -> complain _.problem.amount
      Just v -> do
        H.modify_ \s -> s { inputs = Object.delete key s.inputs }
        sign done (make v)
  AskVote still stem target -> fresh \l -> do
    let
      used = map _.question l.view.money.questions <> map _.question l.view.money.decisions
      free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
    signUnless (still <<< _.view) _.done.canVote
      (money (encodeJson { t: "askMoney", question: free 1, target: targetJson target }))
  SignShown still done payload -> signShown still done payload
  SignAmountShown still done make key -> do
    text <- input key
    case readAmount text of
      Nothing -> complain _.problem.amount
      Just v -> do
        H.modify_ \s -> s { inputs = Object.delete key s.inputs }
        signShown still done (make v)
  -- Cash past what an admin holds has a meaning, so it is not refused: it is
  -- said, with both figures, and asked again
  Collect from shown -> do
    H.modify_ _ { overdrawn = Nothing }
    text <- input "cash"
    case readAmount text of
      Nothing -> complain _.problem.amount
      Just v -> do
        st <- H.get
        let still = Still.holds (called st.names) from shown
        if v > shown then fresh \l -> case still l.view of
          Just why -> complain why
          Nothing -> H.modify_ _ { overdrawn = Just { from, amount: v, held: shown } }
        else do
          H.modify_ \s -> s { inputs = Object.delete "cash" s.inputs }
          signShown still _.done.collected (handedOver from v)
  CollectAnyway over -> do
    names <- H.gets _.names
    H.modify_ \s -> s { overdrawn = Nothing, inputs = Object.delete "cash" s.inputs }
    signShown (Still.holds (called names) over.from over.held) _.done.collected (handedOver over.from over.amount)
  NotCollect -> H.modify_ _ { overdrawn = Nothing }
  Pay p -> fresh \l -> do
    -- Two actions: what both need is looked up on the group before the first
    -- is sent, and again on every group either of them is about to be signed on
    st <- H.get
    inView >>= traverse_ \entry -> do
      let
        name = called st.names
        shown = Still.agreed [ Still.open name p.purchase, Still.total name p.purchase (accepted p) ]
      case shown l.view <|> payable entry.identity p _.problem.nothingSent l of
        Just why -> complain why
        Nothing -> do
          unless (Array.any (\x -> x.purchase == p.purchase && x.permitted) l.view.money.purchases) $
            signUnless (payable entry.identity p _.problem.nothingSent) (const "")
              (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
          after <- H.get
          let
            held = maybe [] _.view.money.purchases after.loaded
            total = accepted (fromMaybe p (Array.find (\x -> x.purchase == p.purchase) held))
          when (isNothing after.trouble) $
            signUnless (payable entry.identity p _.problem.notPaid) (\w -> w.done.paid (w.amount total))
              (money (encodeJson { t: "closePurchase", purchase: p.purchase }))
  Copy what text -> do
    done <- liftAff (Browser.copy text)
    if done then H.modify_ _ { trouble = Nothing, uncopied = false, said = Just what }
    else do
      complain _.problem.cannotCopy
      H.modify_ _ { uncopied = true }

-- | Cash an admin hands to the one who records it.
handedOver :: String -> Number -> Json
handedOver from amount = money (encodeJson { t: "transferCash", from, amount })

-- | Read the group again, then do this on it.
fresh :: forall o m. MonadAff m => (Loaded -> Handler o m) -> Handler o m
fresh go = working do
  st <- H.get
  inView >>= traverse_ \entry -> liftAff (Server.signIn st.home.secrets entry >>>= Server.see) >>= case _ of
    Left t -> failed t
    Right l -> do
      H.modify_ _ { loaded = Just l }
      -- What it shows is judged only on a group that lost no action
      if isJust l.view.missing then complain _.lost.nothingSigned else go l

-- | Every button that signs for something it showed goes through here: the
-- | group is read again, and nothing is signed unless it still says that.
signShown :: forall o m. MonadAff m => Still -> (Words -> String) -> Json -> Handler o m
signShown still done payload = fresh \_ -> signUnless (still <<< _.view) done payload

-- | What the accepted pledges of a purchase come to.
accepted :: Purchase -> Number
accepted p = Array.foldl (+) 0.0 (Object.values p.accepted)

-- | Why this purchase cannot be paid by this person on this group, if it
-- | cannot.
payable :: String -> Purchase -> (Words -> String -> String) -> Loaded -> Maybe (Words -> String)
payable me p told l =
  map (\why w -> told w (why w)) case Array.find (\x -> x.purchase == p.purchase) l.view.money.purchases of
    Nothing -> Just _.problem.purchaseClosed
    Just now -> case May.pay l.view me now of
      Offered -> Nothing
      Lacking m -> Just \w -> lacking w m
      NotYours -> Just _.problem.cannotPay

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

speak :: forall o m. MonadAff m => Words -> Handler o m
speak words = do
  liftEffect (Browser.setLanguage words.code)
  H.modify_ _ { words = words }

failed :: forall o m. Trouble -> Handler o m
failed t = complain \w -> refused w t

complain :: forall o m. (Words -> String) -> Handler o m
complain why = H.modify_ _ { trouble = Just why, said = Nothing }

say :: forall o m. (Words -> String) -> Handler o m
say what = H.modify_ _ { said = Just what }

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
    Left t -> complain \w -> w.problem.notSynced (refused w t)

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
  H.modify_ _ { group = Just id, loaded = Nothing, outside = false, untaken = Nothing, moving = Nothing, permission = Nothing, adding = Nothing, overdrawn = Nothing, leaving = false }

-- | The identity of this person in the group in view.
inView :: forall o m. MonadAff m => H.HalogenM State Action () o m (Maybe Entry)
inView = do
  home <- reload
  st <- H.get
  pure (st.group >>= \g -> Home.entryOf st.server g home)

refresh :: forall o m. MonadAff m => Handler o m
refresh = do
  group <- H.gets _.group
  before <- maybe (pure []) (liftEffect <<< Memory.remembered) group
  H.modify_ _ { untaken = Nothing, readBefore = maximum (map snd before) }
  inView >>= case _ of
    Nothing -> arrived
    Just entry -> do
      home <- H.gets _.home
      entered <- liftAff (Server.signIn home.secrets entry) >>= case _ of
        -- An admin who adds somebody who had lost their place sends their
        -- first event alone: a replacement of the key is sent again
        Right actor | actor.older -> do
          liftAff (Groups.moveKeys home.secrets entry) >>= case _ of
            Right _ -> say _.done.olderSent
            Left t -> complain \w -> w.problem.olderKept (refused w t)
          liftAff (Server.signIn home.secrets entry)
        answer -> pure answer
      liftAff (either (pure <<< Left) Server.see entered) >>= case _ of
        Right l -> do
          H.modify_ _ { loaded = Just l, outside = false, unanswered = false }
          when (isJust (entry.pending >>= _.request)) do
            liftEffect (Home.keep entry { pending = Nothing })
            void reload
        Left t
          | t.error == "notAMember" || (t.error == Server.wrongKeys.error && Home.unsent entry) ->
              H.modify_ _ { loaded = Nothing, outside = true }
        Left t -> do
          H.modify_ _ { untaken = untakenBy t }
          failed t

-- | Look for news of the group in view without a word. Nothing is touched
-- | while a button works, if what is shown changed meanwhile, or under the
-- | hands of somebody: then it looks again a little later.
notice :: forall o m. MonadAff m => Boolean -> Handler o m
notice thorough = do
  before <- H.get
  unless (before.busy || isJust before.untaken) $ inView >>= traverse_ \entry -> do
    let known = if map _.entry before.signed == Just entry then before.signed else Nothing
    found <- liftAff (Server.news before.home.secrets known entry before.loaded thorough)
    st <- H.get
    still <- liftEffect Browser.still
    when (not st.busy && st.group == before.group && map _.head st.loaded == map _.head before.loaded) case found of
      Server.Unanswered -> H.modify_ _ { unanswered = true }
      Server.Same actor -> H.modify_ _ { signed = actor, unanswered = false }
      _ | not still -> liftEffect Browser.soon
      Server.Newer actor l -> H.modify_ _ { loaded = Just l, signed = Just actor, unanswered = false }
      Server.Otherwise -> do
        H.modify_ _ { signed = Nothing, unanswered = false }
        refresh
        look

-- | There is no identity here for the group in view, but there may be one kept
-- | for another address: the group may have moved here.
arrived :: forall o m. MonadAff m => Handler o m
arrived = do
  st <- H.get
  case st.group >>= \g -> Array.find (\e -> e.group == g) st.home.entries of
    Nothing -> H.modify_ _ { loaded = Nothing, outside = false }
    Just entry -> do
      let here = entry { server = st.server }
      liftAff (Server.signIn st.home.secrets here >>>= Server.see) >>= case _ of
        Right l -> do
          liftEffect (Home.keep here)
          _ <- reload
          H.modify_ _ { loaded = Just l, outside = false }
        Left t
          | t.error == "notAMember" -> do
              liftEffect (Home.keep here)
              _ <- reload
              H.modify_ _ { loaded = Nothing, outside = true }
        Left t -> do
          H.modify_ _ { loaded = Nothing, untaken = untakenBy t }
          unless (t.error == Server.wrongKeys.error) (failed t)

untakenBy :: Trouble -> Maybe String
untakenBy t = if t.error == Server.wrongKeys.error then Just t.detail else Nothing

-- | Give this server the file of a group its admins moved here.
startFromFile :: forall o m. MonadAff m => Handler o m
startFromFile = do
  H.modify_ _ { permission = Nothing }
  liftAff (attempt (Browser.chosenFile "group-file")) >>= case _ of
    Left e -> failed { error: "notAFile", detail: message e }
    Right "" -> complain _.problem.chooseFile
    Right text -> liftAff (Moving.readCopy text Nothing) >>= case _ of
      Left t -> failed t
      Right { group } -> liftAff (Moving.start group text) >>= case _ of
        Right _ -> there group _.done.started
        Left { error: "stillServed" } -> there group _.done.alreadyHere
        Left t | t.error == "notAllowed" -> liftAff Moving.contact >>= case _ of
          Right (Just contact) -> H.modify_ _ { permission = Just { group, contact } }
          _ -> failed t
        Left t -> failed t
  where
  there group done = do
    chooseGroup group
    synced
    refresh
    look
    say done

sign :: forall o m. MonadAff m => (Words -> String) -> Json -> Handler o m
sign = signUnless (const Nothing)

-- | Sign something in the group in view, unless the group it would be signed
-- | on says why not.
signUnless :: forall o m. MonadAff m => (Loaded -> Maybe (Words -> String)) -> (Words -> String) -> Json -> Handler o m
signUnless against done payload = working $ inView >>= traverse_ \entry -> do
  st <- H.get
  liftAff (Server.send st.home.secrets entry st.loaded against payload) >>= case _ of
    -- the reason and the figures it was found on appear together
    Left (Found why there) -> do
      H.modify_ _ { loaded = Just there }
      complain why
    -- nothing to confirm is left until the group has been read again
    Left (Refused t) -> do
      H.modify_ _ { leaving = false }
      refresh
      -- what the group says now explains it better than the refusal does
      now <- H.gets _.loaded
      maybe (failed t) complain (now >>= against)
    Right there -> do
      -- Who left, or took themselves out, reads the group no more
      when (isNothing there) (liftEffect (Memory.forget entry.group))
      H.modify_ _ { loaded = there, outside = isNothing there, leaving = false, readBefore = if isNothing there then Nothing else st.readBefore }
      say done

-- | Ask to join the group in view, or the one written. What did not reach the
-- | server is finished by asking again.
askToJoin :: forall o m. MonadAff m => Handler o m
askToJoin = do
  st <- H.get
  gid <- maybe (String.trim <$> input "join-group") pure st.group
  introduce <- input "introduce"
  if gid == "" then complain _.problem.groupNeeded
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
            -- What the server refuses for its group is not kept: nothing
            -- would ever come of it
            when (Home.unsent entry && Array.elem t.error [ "noGroupNamed", "movedAway" ]) do
              liftEffect (Home.forget entry)
              H.modify_ \s -> s { names = Object.delete entry.identity s.names }
              H.gets _.names >>= keep "names" <<< encodeJson
            refresh
            failed t
          Right _ -> do
            H.modify_ \s -> s { inputs = Object.delete "join-group" (Object.delete "introduce" s.inputs) }
            chooseGroup gid
            synced
            refresh
            look
            say
              if isNothing (entry.pending >>= _.request) then const ""
              else _.done.requestReady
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
  if text == "" then complain _.problem.identifierNeeded
  else if isNothing (String.stripPrefix (String.Pattern "reactivegas-request:") text) then
    H.modify_ _ { adding = Just { identity: text, event: Nothing, shown: _.adding.bare, name: Nothing } }
  else do
    st <- H.get
    for_ st.group \gid -> do
      r <- liftAff $ ask ("ask" := "asked" ~> "request" := text ~> "group" := gid ~> jsonEmptyObject)
        >>>= (pure <<< decoded)
      case r of
        Left t -> failed t
        Right (asked :: { identity :: String, event :: Json, introducedBy :: Maybe { identity :: String, group :: String } }) -> do
          shown <- case asked.introducedBy of
            Nothing -> pure { shown: _.adding.noIntroduction, name: Nothing }
            Just by -> introduced text by
          H.modify_ _ { adding = Just { identity: asked.identity, event: Just asked.event, shown: shown.shown, name: shown.name } }

-- | What the introduction of a request shows, checked here against the group
-- | it comes from.
introduced
  :: forall o m
   . MonadAff m
  => String
  -> { identity :: String, group :: String }
  -> H.HalogenM State Action () o m { shown :: Words -> String, name :: Maybe String }
introduced text by = do
  st <- H.get
  case Home.entryOf st.server by.group st.home of
    Nothing -> pure (unchecked _.adding.notInThatGroup)
    Just theirs ->
      liftAff (Server.signIn st.home.secrets theirs >>>= \actor -> map (map (Tuple actor)) (Server.see actor)) >>= case _ of
        Left _ -> pure (unchecked _.adding.notInThatGroup)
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
            Left _ -> unchecked _.adding.notAMemberThere
            Right (c :: { checked :: Boolean, why :: Maybe String })
              | c.checked ->
                  { shown: \w -> w.adding.checked (called st.names by.identity) (groupCalled st.names by.group)
                  , name: Object.lookup by.identity st.names
                  }
              | otherwise -> unchecked case c.why of
                  Just "notAMemberThere" -> _.adding.notAMemberThere
                  Just "notSignedByThem" -> _.adding.notSignedByThem
                  _ -> _.adding.notOfThisRequest
  where
  unchecked why = { shown: \w -> w.adding.unchecked (why w), name: Nothing }

-- | Create a group, as the identity made to found it.
createGroup :: forall o m. MonadAff m => Handler o m
createGroup = do
  st <- H.get
  config <- settings
  case config, st.founding of
    Nothing, _ -> complain _.problem.threeRules
    _, Nothing -> pure unit
    Just c, Just { founder: first } -> do
      liftEffect (Home.keep first)
      home <- reload
      r <- liftAff $ Groups.announced home.secrets first >>= case _ of
        Left t -> pure (Left (Refused t))
        Right _ -> Server.send home.secrets first Nothing (const Nothing) (encodeJson { t: "genesis", config: c })
      case r of
        Left (Found why _) -> complain why
        Left (Refused t) -> failed t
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
    refusedHere = Array.any (either (eq Server.wrongKeys.error <<< _.error) (const false)) tried
    some = Array.any (either (const false) (const true)) tried
  if refusedHere && not some then failed Server.wrongKeys
  else liftAff (Carry.holder mine) >>= case _ of
    Left t -> failed t
    Right Nothing -> replaceKeys Nothing
    Right (Just entry) -> do
      name <- input "identity-name"
      secret <- input "identity-password"
      there <- liftAff $ Carry.opener name secret >>>= \by -> map (by <$ _) (Carry.thereIs by)
      case there of
        Right by -> replaceKeys (Just { entry, by })
        Left { error: "noCopy" } -> complain _.problem.copyNeedsKey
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
            (\t -> Just \w -> w.problem.notReplaced (groupCalled names e.group) (refused w t))
            (const Nothing)
            r
        )
        left
        <> map (\s w -> w.problem.keepsOld s)
          (Array.nub (Array.filter (_ /= server) (map _.server home.entries)))
  forget
  -- Another browser may have put another copy in its place meanwhile, or the
  -- first one
  whole <- liftAff case copy of
    Just c -> Carry.hasSecret c.by secret
    Nothing -> map (Array.all (either (const false) (not <<< _.copy))) (traverse (Carry.copyState <<< _.identity) mine)
  for_ copy \_ -> when whole do
    liftEffect (Home.addCopied home.secrets)
    void reload
  lookForCopy
  lookForStandings
  refresh
  if Array.null failures then say _.done.keyReplaced
  else complain \w -> String.joinWith " " (map (_ $ w) failures <> [ w.problem.pressAgain ])
  unless whole $ complain _.problem.copyWithoutKey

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

-- | Keep here what a file or a copy has, and note where its secrets are.
take :: forall o m. MonadAff m => (Array String -> Effect Unit) -> Kept -> Handler o m
take note what = do
  names <- H.gets _.names
  liftEffect do
    Home.addSecrets what.secrets
    note what.secrets
    Home.addPlaces what.identities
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

refusedKeys :: forall a. Either Trouble a -> Boolean
refusedKeys = either (eq Server.wrongKeys.error <<< _.error) (const false)

-- | The server has no history of this identity: its group is not there.
notHere :: forall a. Either Trouble a -> Boolean
notHere = either (\t -> t.error == Server.wrongKeys.error && t.detail == "notHere") (const false)

-- | Use here what was opened, beside what this browser has of it.
settle :: forall o m. MonadAff m => (Array String -> Effect Unit) -> Kept -> Handler o m
settle note what = do
  home <- reload
  server <- H.gets _.server
  -- Each identity that may be of this server is asked of it. One whose group
  -- is not here stays where it was, so that its link is kept
  asked <- liftAff $ for (Array.zip what.identities (moved server what.identities)) \(Tuple kept p) ->
    if p.server /= server then pure (Tuple kept Nothing)
    else
      Server.signIn what.secrets
        { server: p.server, group: p.group, identity: p.identity, tag: p.tag, pending: Nothing }
        <#> \answer -> Tuple (if notHere answer then kept else p) (Just answer)
  let
    places = map fst asked
    tried = Array.mapMaybe snd asked
    onIt = tried
    -- Kept for another address: this server may not have its group yet, so
    -- that it takes none of these keys does not show them old
    elsewhere = Array.any (\p -> p.server /= server) places
    refusedHere = Array.any (\answer -> refusedKeys answer && not (notHere answer)) tried
    usedBefore = Array.any (either (\t -> t.error == Server.wrongKeys.error && t.detail == "olderKey") (const false)) tried
    opened = Array.mapMaybe hush tried
    silent = Array.head (Array.mapMaybe (either Just (const Nothing)) tried)
    shared = Array.any (_ `Array.elem` home.secrets) what.secrets
  if not (Array.null home.entries) && not shared then complain _.problem.somebodyElse
  else if Array.null opened && (usedBefore || refusedHere && not elsewhere) then failed { error: "oldKeys", detail: "" }
  else case silent of
    Just t | Array.null opened && not (elsewhere && t.error == Server.wrongKeys.error) -> failed t
    _ -> do
      take note what { identities = places }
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
      say
        if Array.null opened && not (Array.null onIt) then _.done.identityWaiting
        else if Array.all (either (const false) (const true)) replaces then _.done.identityHere
        else _.done.identityOld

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
  , HH.div [ cls "answers" ]
      ( maybe [] (\t -> [ HH.p [ cls "trouble", HP.attr (HH.AttrName "role") "alert" ] [ HH.text (t w) ] ]) st.trouble
          <> maybe [] (\t -> if t w == "" then [] else [ HH.p [ cls "said", HP.attr (HH.AttrName "role") "status" ] [ HH.text (t w) ] ]) st.said
      )
  ]
    <>
      if Array.null st.home.secrets then
        [ place
            [ welcome st
            , card w.join.already [ place memberAlready, folded w.identity.replaced (bring st) ]
            , card w.moved.startTitle [ folded w.moved.file (startRows st) ]
            ]
        ]
      else
        [ place (if st.unanswered && isJust st.group then [ note w.problem.unanswered ] else [])
        , place case st.group of
            Nothing -> entrance st
            Just g -> groupView st g
        , yourIdentity st
        ]
  where
  w = st.words
  memberAlready = if isJust st.group then [ note w.moved.memberAlready ] else []

groupView :: forall m. State -> String -> Array (Html m)
groupView st g = case st.untaken, st.loaded of
  Just "notHere", Nothing ->
    [ card st.words.moved.notHereTitle
        ([ note st.words.moved.notHere ] <> known <> about)
    , startCard st
    ]
  Just "olderKey", Nothing ->
    [ card st.words.moved.untakenTitle ([ note st.words.moved.keyReplaced ] <> about) ]
  Just _, Nothing ->
    [ card st.words.moved.untakenTitle ([ note st.words.moved.untaken ] <> about)
    , startCard st
    ]
  _, _ -> read
  where
  about =
    [ HH.code_ [ HH.text g ]
    , row [ button st Refresh st.words.group.readAgain, button st CloseGroup st.words.group.another ]
    ]
  w = st.words
  known = maybe []
    (\e -> [ note (w.moved.knownAt e.server), row [ thereLink w e.server e.group ] ])
    (Array.find (\e -> e.group == g && e.server /= st.server) st.home.entries)
  read =
    case Home.entryOf st.server g st.home, st.loaded of
      Nothing, _ ->
        [ card w.groups.joinTitle
            ( [ note w.groups.joinExplain
              , note w.moved.memberAlready
              , HH.code_ [ HH.text g ]
              ]
                <> introduceField st g
                <> [ row [ button st AskToJoin w.groups.ask, button st CloseGroup w.groups.title ] ]
            )
        ]
      Just entry, Just l -> groupPage st entry.identity l
      Just entry, Nothing
        | st.outside -> [ outsideCard st entry ]
        | otherwise -> [ card w.group.title [ HH.code_ [ HH.text g ], row [ button st Refresh w.group.readAgain, button st CloseGroup w.group.another ] ] ]

-- | The way to the group on another server. The address was kept or received:
-- | it is a link only if it is a web address.
thereLink :: forall m. Words -> String -> String -> Html m
thereLink w address group = case Browser.webOrigin address of
  "" -> HH.text ""
  server -> HH.a [ cls "button", HP.href (server <> "/#group=" <> group) ] [ HH.text w.moved.openThere ]

outsideCard :: forall m. State -> Entry -> Html m
outsideCard st entry =
  if Home.unsent entry then card w.account.outside
    [ note w.groups.notSent
    , row [ button st AskToJoin w.groups.sendAgain, button st CloseGroup w.group.another ]
    ]
  else case entry.pending >>= _.request of
    Just asked -> card w.account.outside
      [ note w.groups.sendRequest
      , HH.code [ cls "request" ] [ HH.text asked ]
      , row [ button st (Copy _.done.requestCopied asked) w.groups.copyRequest ]
      , note w.groups.willBeAsked
      , note w.groups.yourIdentifier
      , HH.code_ [ HH.text entry.identity ]
      , row [ button st Refresh w.group.readAgain, button st CloseGroup w.group.another ]
      ]
    Nothing -> card w.account.outside
      ( [ note w.groups.notAdded ]
          <> maybe [] (\t -> [ note (w.lost.before (Past.onDay w.code t)) ]) st.readBefore
          <>
            [ HH.code_ [ HH.text entry.identity ]
            , row
                [ button st (Copy _.done.identifierCopied entry.identity) w.group.copyIdentifier
                , button st Refresh w.group.readAgain
                , button st CloseGroup w.group.another
                ]
            ]
      )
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

-- | A place of its own for what may be there or not, or be more or fewer: what
-- | stands below it keeps its own place, so a field there is not drawn again
-- | under somebody who is typing in it.
place :: forall m. Array (Html m) -> Html m
place = HH.div_

card :: forall m. String -> Array (Html m) -> Html m
card title rows = HH.section_ ([ HH.h2_ [ HH.text title ] ] <> rows)

note :: forall m. String -> Html m
note text = HH.p [ cls "note" ] [ HH.text text ]

row :: forall m. Array (Html m) -> Html m
row = HH.div [ cls "row" ]

welcome :: forall m. State -> Html m
welcome st = card w.join.title
  [ note w.join.explain
  , row [ button st CreateIdentity w.join.button ]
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
  , if Array.all elsewhere st.home.secrets then HH.text "" else note w.identity.mayLose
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
  -- a copy since deleted, here or in another browser, holds nothing
  elsewhere secret =
    Array.elem secret st.home.filed
      || st.copied /= Just false && Array.elem secret st.home.copied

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

entrance :: forall m. State -> Array (Html m)
entrance st =
  [ groupsCard st
  , card w.groups.askTitle
      ( [ note w.groups.askExplain
        , field st "join-group" w.entrance.groupIdentifier
        ]
          <> introduceField st ""
          <> [ row [ button st AskToJoin w.groups.ask ] ]
      )
  , place founding
  , startCard st
  ]
  where
  w = st.words
  founding = case st.founding of
    Just { contact: Just address, allowed: false, founder: who } -> [ letter st who.identity address ]
    Just _ ->
      [ card w.entrance.startTitle
          ( [ note w.entrance.firstAdmin ]
              <> settingsFields st
              <> [ row [ button st CreateGroup w.entrance.create ] ]
          )
      ]
    Nothing -> []

-- | Start here a group its admins moved to this server, from its file. Where
-- | a group moves in on request, it says whom to ask.
startCard :: forall m. State -> Html m
startCard st = card st.words.moved.startTitle (startRows st)

startRows :: forall m. State -> Array (Html m)
startRows st =
  [ note w.moved.startExplain
  , HH.div [ cls "row" ]
      [ HH.label [ cls "button" ]
          [ HH.text w.identity.chooseFile
          , HH.input [ HP.type_ HP.InputFile, HP.name "group-file", cls "unseen", HP.attr (HH.AttrName "aria-label") w.moved.file, HE.onChange \_ -> FileChosen ]
          ]
      , HH.span [ cls "note" ] [ HH.text (fromMaybe w.identity.noFile st.chosenGroup) ]
      ]
  , row [ button st StartFromFile w.moved.start ]
  ]
    <> maybe []
      ( \p ->
          [ note (w.moved.askFirst p.contact)
          , HH.code_ [ HH.text p.group ]
          , row
              [ HH.a [ cls "button", HP.href (Browser.mailto p.contact w.moved.subject p.group) ] [ HH.text w.letter.write ]
              , button st (Copy _.done.groupCopied p.group) w.group.copyIdentifier
              ]
          ]
      )
      st.permission
  where
  w = st.words

-- | The person's groups on this server.
groupsCard :: forall m. State -> Html m
groupsCard st = card w.groups.title
  if Array.null mine && Array.null elsewhere then [ note w.groups.none ]
  else (map elsewhereRow elsewhere <> _) $ map
    ( \e -> row
        [ HH.span [ cls "who" ] [ HH.text (groupCalled st.names e.group) ]
        , HH.span [ cls "note" ] [ HH.text (maybe "" standing (Object.lookup e.identity st.standings)) ]
        , button st (OpenGroup e.group) w.entrance.open
        ]
    )
    mine
  where
  w = st.words
  mine = Home.here st.server st.home
  elsewhere = Array.nubBy (comparing _.group)
    (Array.filter (\e -> e.server /= st.server && not (Array.any (\m -> m.group == e.group) mine)) st.home.entries)
  elsewhereRow e = row
    [ HH.span [ cls "who" ] [ HH.text (groupCalled st.names e.group) ]
    , HH.span [ cls "note" ] [ HH.text (w.groups.elsewhere e.server) ]
    , thereLink w e.server e.group
    ]
  standing = case _ of
    Member -> w.groups.member
    NotMember -> w.groups.notMember
    Unsent -> w.groups.unsent
    Unknown t -> refused w t

-- | Whom to be introduced by: one of the other groups one is in.
introduceField :: forall m. State -> String -> Array (Html m)
introduceField st asked =
  if Array.null others then []
  else
    [ HH.label_
        [ HH.span_ [ HH.text w.groups.introduceBy ]
        , HH.select [ HP.name "introduce", HE.onValueChange (Type "introduce") ]
            ( Array.cons (HH.option [ HP.value "" ] [ HH.text w.groups.introduceNone ])
                ( map
                    ( \e -> HH.option
                        [ HP.value e.group, HP.selected (Object.lookup "introduce" st.inputs == Just e.group) ]
                        [ HH.text (groupCalled st.names e.group) ]
                    )
                    others
                )
            )
        ]
    , note w.groups.introduceNote
    ]
  where
  w = st.words
  others = Array.filter
    (\e -> e.group /= asked && Object.lookup e.identity st.standings == Just Member)
    (Home.here st.server st.home)

-- | The email that asks for a new group. It goes from the person's own mail
-- | program: the server never sees it.
letter :: forall m. State -> String -> String -> Html m
letter st me address = card w.letter.title $
  [ note w.letter.explain
  , field st "ask-name" w.letter.name
  , longField st "ask-who" w.letter.who
  , longField st "ask-history" w.letter.history
  , longField st "ask-place" w.letter.place
  , longField st "ask-why" w.letter.why
  ]
    <> email
    <>
      [ note w.letter.identifier
      , HH.code_ [ HH.text me ]
      , row
          [ button st (Copy _.done.identifierCopied me) w.group.copyIdentifier
          , button st LookAgain w.letter.lookAgain
          ]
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
  email =
    if Array.any (eq "" <<< snd) told then [ note w.letter.fillIn ]
    else
      [ row
          [ HH.a [ cls "button", HP.href (Browser.mailto address subject body) ] [ HH.text w.letter.write ]
          , button st (Copy _.done.emailCopied body) w.letter.copy
          ]
      , note (w.letter.otherwise address)
      , if st.uncopied then HH.textarea [ HP.name "email-text", HP.value body, HP.readOnly true, HP.rows 10 ]
        else HH.text ""
      ]
  subject = w.letter.subject (typed "ask-name")
  body = String.joinWith "\n\n"
    ( map (\(Tuple what text) -> what <> ":\n" <> text) told
        <> [ w.letter.firstAdmin <> ":\n" <> me ]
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
  , note w.settings.needsHelp
  , field st "silence" w.settings.silence
  , note w.settings.silenceHelp
  , field st "wait" w.settings.wait
  , note w.settings.waitHelp
  ] <> case periods st.inputs, st.electionTime of
    Just typed, Just { asked, seconds } | asked == typed ->
      [ note
          if seconds <= 0.0 then w.settings.electionNever
          else w.settings.electionTime (String.joinWith w.and (Tell.spans w seconds))
      ]
    _, _ -> []
  where
  w = st.words

-- | The two periods of a new group, in seconds, once both are typed in days
type Periods = { silence :: Number, wait :: Number }

periods :: Object String -> Maybe Periods
periods inputs = do
  silence <- days "silence"
  wait <- days "wait"
  pure { silence, wait }
  where
  days key = do
    n <- Int.fromString (String.trim (fromMaybe "" (Object.lookup key inputs)))
    if n > 0 then Just (Int.toNumber n * 86400.0) else Nothing

-- | How long the periods typed leave to approve an election, as the rules
-- | work it out
askElectionTime :: forall o m. MonadAff m => Handler o m
askElectionTime = H.gets (periods <<< _.inputs) >>= traverse_ \typed -> do
  answer <- liftAff $ ask
    ( "ask" := "electionTime" ~> "silence" := typed.silence ~> "wait" := typed.wait
        ~> jsonEmptyObject
    )
  case answer of
    Right json | Just seconds <- toNumber json ->
      H.modify_ _ { electionTime = Just { asked: typed, seconds } }
    _ -> pure unit

groupPage :: forall m. State -> String -> Loaded -> Array (Html m)
groupPage st reader l =
  [ HK.div_ $
      [ Tuple "title" (HH.h2 [ cls "group-name" ] [ HH.text (groupCalled st.names l.group) ]) ]
        <> maybe [] (\gone -> [ Tuple "lost" (lostCard gone) ]) v.missing
        <> maybe [] (\url -> [ Tuple "moved" (movedCard url) ]) v.movedTo
        <> [ Tuple "me" mine ]
        <> maybe [] (\giver -> [ Tuple "comesFrom" (note (w.unproven.comesFrom (name giver))) ]) v.comesFrom
        <> (if v.money.stalled then [ Tuple "stalled" stalled ] else [])
        <> map (\p -> Tuple ("purchase " <> p.purchase) (purchaseCard p)) v.money.purchases
        <> (if admin then [ Tuple "open" newPurchase ] else [])
        <>
          [ Tuple "movements" (Past.movements reading reader v.movements)
          , Tuple "over" (Past.purchasesOver reading v.over)
          , Tuple "members" membersCard
          ]
        <> (if admin then [ Tuple "cash" cashCard ] else [])
        <> [ Tuple "fund" fundCard, Tuple "proposals" decisionsCard ]
        <> (if Array.null v.notCounted then [] else [ Tuple "notCounted" notCountedCard ])
        <> [ Tuple "rules" rulesCard, Tuple "group" groupCard, Tuple "groups" (groupsCard st) ]
  ]
  where
  v = l.view
  w = st.words
  name = called st.names
  member = Array.elem reader v.members
  -- Who is no member signs nothing here, and nobody does once the group has
  -- moved: every card below is drawn for nobody
  me = if member && isNothing v.movedTo then reader else ""
  admin = isAdmin v me
  amountButton key label done make =
    row [ field st key w.purchase.amount, button st (SignAmount done make key) label ]
  shownAmountButton still key label done make =
    row [ field st key w.purchase.amount, button st (SignAmountShown still done make key) label ]

  going = departure v me

  reading = { code: w.code, words: w.past, amount: w.amount, name }

  stalled = HH.p [ cls "trouble" ]
    [ HH.text w.account.stalled ]

  lostCard gone = card w.lost.title
    [ note (w.lost.missing gone.count (Past.onDay w.code gone.since))
    , note w.lost.who
    , note w.lost.nothing
    , row [ button st GoOn w.lost.goOn ]
    ]
  movedCard url = card w.moved.title
    [ note (w.moved.gone url)
    , note w.moved.takeIdentity
    , note w.moved.notThereYet
    , row [ thereLink w url l.group ]
    , row [ button st DownloadGroup w.moved.download ]
    ]

  mine = card w.account.title $
    [ HH.p [ cls "big" ] [ HH.text (w.amount (at reader v.money.accounts)) ]
    , if isAdmin v reader then note (inHand (at reader v.money.cashBoxes)) else HH.text ""
    -- an ordinary member has a say only while no admin counts
    , if Array.elem me v.silent && (isAdmin v me || Array.null v.presentAdmins) then row
        [ note w.account.silent
        , button st (Sign _.done.present (encodeJson { t: "present" })) w.account.present
        ]
      else HH.text ""
    , if me /= "" && Array.null v.presentAdmins && not (isAdmin v me) then note w.account.chooseAdmin
      else HH.text ""
    ] <> howMoneyGetsThere

  -- Below nothing there is no cash in hand: the admin put in their own
  inHand held =
    if held < 0.0 then w.account.youOwed (w.amount (negate held))
    else w.account.youHold (w.amount held)

  -- On an empty account with nothing open, or the purchase says it
  howMoneyGetsThere
    | me == "" || at me v.money.accounts > 0.0 || not (Array.null v.money.purchases) = []
    | not admin = [ note w.account.putMoney ]
    | v.admins == [ me ] = [ note w.account.anotherRecords, note w.account.secondAdmin ]
    | otherwise = [ note w.account.anotherRecords ]

  purchaseCard p =
    let
      target = closing p.purchase
      isOwner = May.owner v me p
      pledging = May.pledge v me p
      accepting = May.accept v me p
      paying = May.pay v me p
      closingIt = May.close v me p
      cancelling = if closingIt == Offered then NotYours else May.cancel v me p
      total = accepted p
      outcome = decided v target
      questions = questionsOn v target
      event t = money (encodeJson { t, purchase: p.purchase })
      about t u = money (encodeJson { t, member: u, purchase: p.purchase })
      corrected u x = money (encodeJson { t: "correctPledge", member: u, purchase: p.purchase, amount: x })
    in
      card p.purchase
        [ place $
            [ note
                ( w.purchase.openedBy (name p.referente) (w.amount total) <> " "
                    <>
                      if p.permitted || outcome == Just "yes" then w.purchase.votedYes
                      else if not (Array.null questions) then w.purchase.voting
                      else if outcome == Just "no" then w.purchase.votedNo
                      else w.purchase.collecting
                )
            ]
              <> Array.mapMaybe
                ( \voted ->
                    if voted == total then Nothing
                    else Just (note (w.purchase.votedOn (w.amount voted) (w.amount total)))
                )
                (Array.fromFoldable (Object.lookup p.purchase v.votedTotals))
              <> map (\silent -> note (w.purchase.votedWithout (voters silent)))
                (Array.fromFoldable (Object.lookup p.purchase v.votedWithout))
              <> map (\c -> note (w.purchase.changedYours (name c.by) (w.amount c.from) (w.amount c.to)))
                (Array.filter (\c -> c.purchase == p.purchase) v.pledgesChanged)
        , HK.div_ $ map
            ( \(Tuple u a) -> Tuple u
                if isOwner then
                  row
                    [ HH.span_ [ HH.text (name u <> ": " <> w.amount a) ]
                    , field st ("accepted-" <> p.purchase <> "-" <> u) w.purchase.newAmount
                    , button st
                        ( SignAmountShown (Still.accepted name p.purchase u a) _.done.pledgeChanged (corrected u)
                            ("accepted-" <> p.purchase <> "-" <> u)
                        )
                        w.purchase.changeThis
                    ]
                else HH.p_ [ HH.text (name u <> ": " <> w.amount a) ]
            )
            (pairs p.accepted)
        , place $ map
            ( \(Tuple u a) -> row $
                [ HH.span_ [ HH.text (w.purchase.waiting (name u) (w.amount a)) ] ]
                  <> offered accepting [ button st (SignShown (Still.waiting name p.purchase u a) _.done.pledgeAccepted (about "acceptPledge" u)) w.purchase.accept ]
                  <>
                    if isOwner then [ button st (SignShown (Still.waiting name p.purchase u a) _.done.pledgeRefused (about "refusePledge" u)) w.purchase.refuse ]
                    else []
            )
            (pairs p.pending)
        , place $ offered pledging [ shownAmountButton (Still.open name p.purchase) ("pledge-" <> p.purchase) w.purchase.pledge _.done.pledged \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a }) ]
        , place $ maybe []
            ( \own -> [ shownAmountButton (Still.mine name p.purchase me own) ("change-" <> p.purchase) w.purchase.changeMine _.done.pledgeChanged (corrected me) ]
            )
            (Object.lookup me p.pending)
        , place $
            (if Object.member me p.accepted && not isOwner then [ note (w.purchase.onlyBuyer (name p.referente)) ] else [])
              <> Array.concatMap
                ( \q -> voting (Still.agreed [ Still.voting q.question, Still.total name p.purchase total ])
                    (Just p.referente)
                    q.question
                    q.yes
                    q.no
                )
                questions
              <> offered (May.askVote v me p) [ row [ button st (AskVote (Still.asking name p) ("purchase-" <> p.purchase) target) w.purchase.ask ] ]
              <> offered paying [ row [ button st (Pay p) (w.purchase.pay (w.amount total)) ] ]
              <> offered closingIt [ row [ button st (SignShown (Still.closing name p.purchase) _.done.cancelled (event "denyPermission")) w.purchase.close ] ]
              <> offered cancelling [ row [ button st (SignShown (Still.open name p.purchase) _.done.cancelled (event "failPurchase")) w.purchase.cancel ] ]
              <> instead w [ pledging, accepting, paying, cancelling ]
        ]

  voting shown buyer question yes no =
    [ note (w.vote.tally (voters yes) (voters no)) ]
      <> Array.concatMap still (Array.fromFoldable (Object.lookup question v.lacking))
      <>
        if admin then
          [ row
              [ button st (SignShown shown _.done.votedYes (ballot "yes")) w.vote.yes
              , button st (SignShown shown _.done.votedNo (ballot "no")) w.vote.no
              ]
          ]
        else []
    where
    ballot b = money (encodeJson { t: "vote", question, ballot: b })
    still lacks = map note
      ( map w.vote.missing (Array.fromFoldable lacks.missing)
          <> (if Array.null lacks.toVote then [] else [ w.vote.stillToVote (voters lacks.toVote) ])
          <> (if Array.null lacks.uncounted then [] else [ w.vote.notCounted (voters lacks.uncounted) ])
          <> (if Array.null lacks.silentCanReturn then [] else [ w.vote.silentCanReturn (voters lacks.silentCanReturn) ])
          <> (if Array.null lacks.noHolds then [] else [ w.vote.onlyIfChanged (voters lacks.noHolds) ] <> cancels)
      )

    cancels = case buyer of
      Just who
        | who == me -> [ w.vote.youCanCancel ]
        | otherwise -> [ w.vote.buyerCanCancel (name who) ]
      Nothing -> []

  voters = case _ of
    [] -> w.nobody
    some -> String.joinWith ", " (map name some)

  newPurchase = card w.purchase.openTitle
    [ field st "purchase" w.purchase.name
    , row
        [ button st
            ( if itsName == "" then Unwritten _.problem.purchaseName
              else Sign _.done.opened (money (encodeJson { t: "openPurchase", purchase: itsName }))
            )
            w.purchase.open
        ]
    ]

  itsName = String.trim (typed "purchase")

  typed key = fromMaybe "" (Object.lookup key st.inputs)

  membersCard = card w.members.title $
    [ HK.div_ (map (\i -> Tuple i (memberRow i)) v.members) ]
      <>
        if admin then
          [ row
              [ field st "add" w.members.newMember
              , button st AskAdd w.members.add
              ]
          ] <> maybe []
            ( \a ->
                [ HH.div [ cls "proposal" ]
                    [ note w.adding.who
                    , HH.code_ [ HH.text a.identity ]
                    , HH.p_ [ HH.text (a.shown w) ]
                    , row [ button st ConfirmAdd w.adding.add, button st NotAdd w.adding.notNow ]
                    ]
                ]
            )
            st.adding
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
    [ place (if Array.null howMoneyGetsThere then [ note w.account.anotherRecords ] else []) ]
      <>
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
                button st (Collect (typed "cash-member") (at (typed "cash-member") v.money.cashBoxes)) w.cash.collect
              else HH.text ""
            ]
        ]
      <> maybe []
        ( \over ->
            if over.from /= typed "cash-member" then []
            else
              [ HH.div [ cls "proposal" ]
                  [ HH.p [ cls "trouble" ] [ HH.text (w.cash.over (name over.from) (w.amount over.held) (w.amount over.amount)) ]
                  , row [ button st (CollectAnyway over) w.cash.anyway, button st NotCollect w.adding.notNow ]
                  ]
              ]
        )
        st.overdrawn
      <> instead w [ May.deposit v me, May.giveBack v me ]

  cash t a = money (encodeJson { t, member: typed "cash-member", amount: a })

  -- the common fund's name among the accounts, as the rules keep it
  commonFund = "comune"

  fundCard = card w.fund.title $
    [ HH.p [ cls "big" ] [ HH.text (w.amount v.money.commonFund) ]
    , note w.fund.whose
    ]
      <>
        ( if admin then
            [ amountButton "donate" w.fund.donate _.done.donated \a -> money (encodeJson { t: "donate", amount: a })
            , row [ field st "share" w.fund.each, shareButton ]
            ] <> tooMuch
          else []
        )
      <> Array.concatMap
        ( \q -> case q.target of
            Just { t: "share", amount: Just a } ->
              [ HH.p_ [ HH.text (w.fund.voteOn (w.amount a)) ] ] <> voting (Still.voting q.question) Nothing q.question q.yes q.no
            _ -> []
        )
        v.money.questions
      <> Array.concatMap
        ( \a -> case a.target of
            { t: "share", amount: Just x } | a.result == "yes" && admin ->
              [ row $
                  [ HH.span_ [ HH.text (w.fund.saidYes (w.amount x)) ] ]
                    <> offered (May.returnShare v me x) [ button st (SignShown (Still.returning a.question) _.done.shared (money (encodeJson { t: "shareOut", amount: x }))) w.fund.returnIt ]
              ]
                <> instead w [ May.returnShare v me x ]
            _ -> []
        )
        v.money.authorizations
      <> [ Past.fundMovements reading commonFund v.movements ]

  -- said before the admins are asked; they may still be asked, for the
  -- donation that is on its way
  tooMuch = case readAmount (typed "share") of
    Just a
      | total <- a * Int.toNumber (Array.length v.members)
      , total > v.money.commonFund -> [ note (w.fund.tooMuch (w.amount total) (w.amount v.money.commonFund)) ]
    _ -> []

  shareButton = case readAmount (typed "share") of
    Just a -> button st (AskVote (const Nothing) ("share-" <> showAmount a) (share a)) w.purchase.ask
    Nothing -> HH.button [ HP.disabled true ] [ HH.text w.purchase.ask ]

  decisionsCard = card w.proposals.title $
    ( if Array.null v.proposals then [ note w.proposals.none ]
      else map
        ( \p ->
            let
              may = p.mayApprove
              waiting = Array.delete me p.awaited
            in
              HH.div [ cls "proposal" ] $
                [ HH.p_ [ HH.text (Tell.change w st.names p.change) ]
                , note
                    ( w.proposals.by (name p.proposer) (voters p.approvals)
                        <> maybe "" (\d -> " " <> w.proposals.takesEffect (Tell.duration w (max 0.0 (d - v.time)))) p.due
                    )
                ]
                  <> (if p.othersDecide then [ note w.proposals.aboutYou ] else [])
                  <> map (note <<< Tell.moot w st.names) (Array.fromFoldable p.moot)
                  <> consequences p
                  <>
                    [ if may && p.proposer == me then note w.proposals.yoursCounts else HH.text ""
                    -- what takes effect with time waits for nobody
                    , if may || me == "" || isJust p.due || Array.null waiting then HH.text "" else note (w.proposals.waitsFor (voters waiting))
                    , if may then row [ button st (Sign _.done.approved (encodeJson { t: "approve", proposal: p.proposal })) w.proposals.approve ]
                      else HH.text ""
                    ]
        )
        v.proposals
    ) <> map (note <<< Tell.stopped w st.names me) v.stopped
      <> map (\x -> note (if x == me then w.proposals.chosenYou else w.proposals.chosen (name x))) v.chosen

  -- What approving a removal, or the end of an admin's role, does to the money
  -- of whoever it is about. With the role go the cash and the purchases; the
  -- account and the pledges stay theirs.
  consequences p = case p.change.mutation of
    Just { t: "remove", member: Just x } | Array.elem x v.members ->
      map note (accountOf x <> cashOf x w.proposals.removing w.proposals.removingYou <> notesOf x <> purchasesOf x <> pledgesOf x)
    Just { t: "revoke", member: Just x } | isAdmin v x ->
      map note (cashOf x w.proposals.revoking w.proposals.revokingYou <> notesOf x <> purchasesOf x)
    _ -> []

  accountOf x =
    let
      gone = departure v x
    in
      [ if gone.account > 0.0 then
          if x == me then w.proposals.removingYou.account (w.amount gone.account)
          else w.proposals.removing.account (name x) (w.amount gone.account)
        else if x == me then w.proposals.removingYou.nothing
        else w.proposals.removing.nothing (name x)
      ]

  cashOf
    :: forall r s
     . String
    -> { cash :: String -> String -> String, owed :: String -> String -> String | r }
    -> { cash :: String -> String, owed :: String -> String | s }
    -> Array String
  cashOf x they you =
    let
      gone = departure v x
    in
      (if gone.cash > 0.0 then [ if x == me then you.cash (w.amount gone.cash) else they.cash (name x) (w.amount gone.cash) ] else [])
        <> (if gone.cash < 0.0 then [ if x == me then you.owed (w.amount (negate gone.cash)) else they.owed (name x) (w.amount (negate gone.cash)) ] else [])

  notesOf x = if (departure v x).cash > 0.0 then [ w.proposals.byDonation ] else []

  purchasesOf x =
    let
      gone = departure v x
      names = String.joinWith ", " gone.purchases
    in
      if Array.null gone.purchases then []
      else [ if x == me then w.proposals.removingYou.purchases names else w.proposals.removing.purchases (name x) names ]

  pledgesOf x =
    let
      gone = departure v x
      pledged = String.joinWith ", " (map (\pledge -> pledge.purchase <> " " <> w.amount pledge.amount) gone.pledged)
    in
      if Array.null gone.pledged then []
      else [ if x == me then w.proposals.removingYou.pledged pledged else w.proposals.removing.pledged (name x) pledged ]

  rulesCard = card w.rules.title $
    (if v.rulesChanged then [ note w.rules.changed ] else [])
      <> map (\t -> HH.p_ [ HH.text t ]) (Tell.settingsText w v.rules.config)
      <>
        if admin && isNothing v.movedTo then
          [ note w.rules.change
          , HH.p_ [ HH.code_ [ HH.text "reactivegas group change-rules --majority PART --silence TIME --wait TIME" ] ]
          , note w.rules.choices
          , note w.rules.identity
          , HH.p_ [ HH.code_ [ HH.text "reactivegas identity load FILE --server ADDRESS" ] ]
          , HH.p [ cls "note" ] [ HH.a [ HP.href w.rules.howAt ] [ HH.text w.rules.how ] ]
          ]
        else []

  notCountedCard = card w.unproven.title $
    [ note w.unproven.explain ] <> map
      ( \n -> HH.p_
          [ HH.text
              ( w.unproven.signed (name n.by) (Tell.duration w (v.time - n.time)) case n.why of
                  "sawOther" -> w.unproven.sawOther
                  "notReadable" -> w.unproven.notReadable
                  _ -> w.unproven.againstTheRules
              )
          ]
      )
      v.notCounted

  groupName = row
    [ field st ("name-" <> groupKey l.group) w.groups.name
    , button st (NameMember (groupKey l.group)) w.members.save
    ]

  identifiers =
    if l.group == reader then
      [ note w.group.sameIdentifier, HH.code [ cls "mine" ] [ HH.text reader ], groupName ]
    else
      [ HH.code_ [ HH.text l.group ]
      , groupName
      , note w.groups.yourIdentifier
      , HH.code [ cls "mine" ] [ HH.text reader ]
      ]

  groupCard = card w.group.title $
    [ place (if isJust v.movedTo then [] else [ note w.group.share ]) ] <> identifiers
      <>
        [ row $
            (if isJust v.movedTo then [] else [ button st (Copy _.done.groupCopied l.group) w.group.copyIdentifier ])
              <>
                [ button st Refresh w.group.readAgain
                , button st CloseGroup w.group.another
                ]
        ]
      <> [ place leaving, place download ]
      <> (if admin then [ move ] else [])

  leaving =
    offered (May.leave v me)
      ( if st.leaving then
          [ note
              if going.account > 0.0 then w.group.leaving (w.amount going.account)
              else w.group.leavingNothing
          ]
            <> (if going.cash > 0.0 then [ note (w.group.leavingCash (w.amount going.cash)) ] else [])
            <> (if going.cash < 0.0 then [ note (w.group.leavingOwed (w.amount (negate going.cash))) ] else [])
            <> (if Array.null going.purchases then [] else [ note (w.group.leavingPurchases (String.joinWith ", " going.purchases)) ])
            <>
              ( if Array.null going.pledged then []
                else [ note (w.group.leavingPledged (String.joinWith ", " (map (\pledge -> pledge.purchase <> " " <> w.amount pledge.amount) going.pledged))) ]
              )
            <>
              [ row
                  [ button st (LeaveNow going) w.group.leaveNow
                  , button st (Leaving false) w.group.stay
                  ]
              ]
        else [ row [ button st (Leaving true) w.group.leave ] ]
      )
      <> instead w [ May.leave v me ]

  -- A moved group is downloaded from the card that says where it went
  download =
    if isJust v.movedTo then []
    else [ row [ button st DownloadGroup w.moved.download ], note w.moved.downloadNote ]

  move = folded w.moved.moveTitle case st.moving of
    Nothing ->
      [ field st "move" w.moved.address
      , row [ button st AskMove w.moved.propose ]
      ]
    Just there ->
      [ note (w.moved.before there.url)
      , row [ button st (MoveNow there.address) w.moved.confirm, button st NotMove w.moved.notNow ]
      ]

-- | What is shown only where the rules would accept it.
offered :: forall a. Offer -> Array a -> Array a
offered offer what = if offer == Offered then what else []

-- | In the place of the buttons that are missing, what they wait for.
instead :: forall m. Words -> Array Offer -> Array (Html m)
instead w = map (note <<< lacking w) <<< May.missing

lacking :: Words -> Missing -> String
lacking w = case _ of
  PledgesWaiting -> w.missing.pledgesWaiting
  CancelWaiting -> w.missing.cancelWaiting
  FundNegative -> w.missing.fundNegative
  FundShort total -> w.missing.fundShort (w.amount total)
  LastAdmin -> w.missing.lastAdmin
  EmptyAccount -> w.missing.emptyAccount
  EmptyAccountAdmin -> w.missing.emptyAccountAdmin
  EmptyAccountOnlyAdmin -> w.missing.emptyAccountOnlyAdmin
  NobodyElse -> w.missing.nobodyElse
  NothingHeld -> w.missing.nothingHeld

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable

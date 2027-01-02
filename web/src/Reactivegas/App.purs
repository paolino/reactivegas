-- | The page: one's groups on this server, and the one in view.
module Reactivegas.App
  ( app
  -- what the page's unit checks draw, without a browser
  , blank
  , groupPage
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..), snd)
import Effect.Aff (Aff, Milliseconds(..), attempt, delay)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Properties as HP
import Reactivegas.Past as Past
import Reactivegas.Memory as Memory
import Reactivegas.Browser as Browser
import Reactivegas.Groups (Standing(..))
import Reactivegas.Groups as Groups
import Reactivegas.Home (Entry)
import Reactivegas.Home as Home
import Reactivegas.Invitation as Invitation
import Reactivegas.Kept as Kept
import Reactivegas.Languages (languages, speaking)
import Reactivegas.May as May
import Reactivegas.Page.Decisions (decisionsCard, notCountedCard, proposalsOf)
import Reactivegas.Page.Members (askAdd, confirmAdd, invite, inviting, membersCard, nameMember, notAdd)
import Reactivegas.Page.Joining (Opened, arrive, askerCard, copyRequest, groupOf, invitedCard, meetInviter, passRequest, readLink, remember, waitingCard)
import Reactivegas.Page.Money (betweenCard, cashCard, collect, collectAnyway, fundCard, myAccount, notCollect)
import Reactivegas.Page.Offers (addGood, quantityTyped, readOffer, noDraft, offerCard, removeGood, signOffer)
import Reactivegas.Page.Assistant (askOwn, assistantCards, checkOwn, forgetOwn, forgetTalk, keepOwn, leaveStep, leaveSteps, readAnswer, showStep, stepCard, takeIn, tellAssistant)
import Reactivegas.Page.Orders (keepBoxes, order, orderShown, tookIt)
import Reactivegas.Page.Opinions as Opinions
import Reactivegas.Page.Producers (endingSaid, listCard, producerCard, proposeCard, voteCard)
import Reactivegas.Page.Days (arriving)
import Reactivegas.Page.Purchases (askVote, asksDays, hasScreen, newPurchase, openAgain, partsFrom, pay, purchaseCard, purchaseLine)
import Reactivegas.Page.Requests (askCard, latestOffer, requestCard, requestLine)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Page.Talk (talk, talkLine)
import Reactivegas.Page.Frame as Frame
import Reactivegas.Page.Alerts as Alerts
import Reactivegas.Page.Help (explained, helpPage, officialNames)
import Reactivegas.Page.Identity (bring, createIdentity, deleteCopy, leaveCopy, newKey, openCopy, openFile, saveFile, suggestPassword, keeping, welcome, firstStep, keptElsewhere, settled, yourIdentity)
import Reactivegas.Page.Owner as Owner
import Reactivegas.Page.Html (Html, explain, ownName, button, card, cls, danger, field, folded, instead, line, lines, listed, longField, movedLink, movedRows, note, offered, only, outermost, reading, rest, row, shownLink, slot, strong, thereLink, typed, keyed, strongKeyed)
import Reactivegas.Page.Html as Html
import Reactivegas.Page.Part (Part(..))
import Reactivegas.Page.Part as Part
import Reactivegas.Page.Parts as Parts
import Reactivegas.Page.Settings as Settings
import Reactivegas.Page.State (Action(..), Handler, State, atHome, renaming, besides, canStart, firstly, paged, screenOf, starting, startSteps, chooseGroup, chooseLanguage, clearPasswords, complain, copy, failed, forgetPasswords, forgetWritten, goTo, inView, input, keep, keepWritten, learnNames, look, madeBefore, money, notice, ofNewGroup, onlyReading, openHelp, prepare, readAgain, readForAi, refresh, reload, say, settle, showing, sign, signAmount, signAmountShown, signShown, signUnless, signName, signWritten, signWrittenIf, speakAsChosen, start, stored, synced, told, working)

import Reactivegas.Contacts (reachMe)
import Reactivegas.Manual as Manual
import Reactivegas.Model (View, at, boughtTime, called, contactsOf, departure, groupCalled, groupKey, invitedTo, isAdmin, membersChoose, namesakes, offName, overTime, producerCalled, saysCalled, seenBy, showOfficial, showsOfficial, talkKey, talkedOf, wishKey)
import Reactivegas.Moving as Moving
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (Holding(..), Loaded, Stopped(..))
import Reactivegas.Server as Server
import Reactivegas.Talk (decoded, (>>>=))
import Reactivegas.Tell (duration)
import Reactivegas.Words (refused)

-- | The page before it has read anything.
blank :: State
blank =
  { server: ""
  , home: { secrets: [], entries: [], filed: [], copied: [] }
  , names: Object.empty
  , group: Nothing
  , loaded: Nothing
  , signed: Nothing
  , unanswered: false
  , aged: false
  , held: Nothing
  , removingCopy: false
  , following: false
  , looks: 0
  , heard: 0
  , part: Purchases
  , thing: []
  , outside: false
  , untaken: Nothing
  , readBefore: Nothing
  , moving: Nothing
  , permission: Nothing
  , standings: Object.empty
  , adding: Nothing
  , joining: Nothing
  , nameless: false

  , knownAdmin: []
  , seenAdmin: []
  , putAway: []
  , asked: Nothing
  , shown: Nothing
  , overdrawn: Nothing
  , words: speaking "en"
  , trouble: Nothing
  , leaving: Nothing
  , electionTime: Nothing
  , rulesTime: Nothing
  , said: Nothing
  , noted: Nothing
  , founding: Nothing
  , foundingAsks: 0
  , owner: Nothing
  , choosing: false
  , copied: Nothing
  , busy: false
  , linking: false
  , unopened: false
  , task: 0
  , reading: false
  , opening: Nothing
  , uncopied: false
  , inputs: Object.empty
  , chosen: Nothing
  , chosenGroup: Nothing
  , drafts: Object.empty
  , costs: Object.empty
  , boxes: Nothing
  , forAi: Nothing
  , assistantHow: Nothing
  , steps: []
  , onward: false
  , own: Nothing
  , ownModels: []
  , chat: []
  , talk: { group: Nothing, read: Object.empty, opened: Nothing }
  , help: Nothing
  , manual: Object.empty
  , manualUnread: false
  , lean: false
  , alerts: Nothing
  , toldAs: []
  }

app :: forall q i o m. MonadAff m => H.Component q i o m
app = H.mkComponent
  { initialState: const blank
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Start }
  }

-- ----------------------------------------------------------
-- What the buttons do
-- ----------------------------------------------------------

handleAction :: forall o m. MonadAff m => Action -> Handler o m
handleAction action = do
  -- the answer to the last button goes when the next one is pressed
  when (pressed action) $ H.modify_ \s -> s { trouble = Nothing, said = Nothing, noted = Nothing, shown = Nothing }
  before <- H.get
  act action *> goOn *> keepBoxes before *> matchCaption *> meetInviter *> Alerts.keepTelling
  -- what was open can be gone: a purchase is paid, somebody is let in
  H.modify_ standing
  Settings.readRules
  case action of
    Notice _ -> outdated before
    _ -> pure unit
  attend
  showing case action of
    CloseGroup -> Browser.Backward
    CloseHelp -> Browser.Backward
    Outward -> Browser.Backward
    StartStep _ | Settings.begun before -> Browser.Backward
    Linked -> Browser.Here
    _ | pressed action -> Browser.Onward
    _ -> Browser.Here
  where
  pressed = case _ of
    Start -> false
    Type _ _ -> false
    Quantity _ _ _ _ -> false
    FileChosen -> false
    Speak _ -> false
    Notice _ -> false
    _ -> true

-- | One thing an assistant prepared is done with: on to the form of the next.
goOn :: forall o m. MonadAff m => Handler o m
goOn = do
  st <- H.get
  when st.onward do
    H.modify_ _ { onward = false }
    when (isNothing st.trouble && not (Array.null st.steps)) (working showStep)

-- | News of what others did can close what was open, and what the page had
-- | answered there is then of another time. And once the server is heard again
-- | it is no longer said that it does not answer.
outdated :: forall o m. State -> Handler o m
outdated before = do
  st <- H.get
  when (st.thing /= before.thing) (H.modify_ _ { said = Nothing })
  when (st.heard > before.heard) case st.trouble <*> Just st.words of
    Just said
      | said == st.words.refusals.noAnswer -> H.modify_ _ { trouble = Nothing }
      -- whoever pressed has to know that it was for nothing, also when the
      -- server is back before they look
      | said == st.words.refusals.nothingRecorded -> complain _.refusals.pressLost
    _ -> pure unit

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
  Start -> liftEffect Browser.ownerLink >>= \link ->
    if link.here then prepare *> Owner.arrive link.asks
    else do
      -- reading a link takes it out of the address
      asked <- liftEffect Browser.helpAsked
      drafted <- liftEffect Browser.addressDraft
      H.modify_ _ { help = if asked == "" then Nothing else Just asked }
      speakAsChosen
      opened <- openLink
      -- before the page writes its own address over it
      when opened.unheard (liftEffect Browser.stays)
      remember opened
      start
      when (drafted /= "") (working (takeIn drafted))
      -- the answers for a new group may be from before the page was closed
      Settings.askElectionTime "start wait"
      arrive opened
  -- the owner's page and the others share nothing: from one to the other is
  -- as opening it anew
  Linked -> linked
  Travelled -> travelled
  Invite -> invite
  Join -> askByLink
  PassRequest request -> passRequest request
  Speak code -> chooseLanguage code
  Type key value -> do
    Settings.begin key
    H.modify_ \s -> s { inputs = Object.insert key value s.inputs }
    -- what one key opens another may not
    when (key == "own key") (H.modify_ _ { ownModels = [] })
    -- a purchase from a producer goes by their latest offer, unless another is
    -- chosen: without one everybody would work out an amount alone
    for_ (if key == "purchase-producer" then Just "purchase-offer" else if key == "request-producer" then Just "request-offer" else Nothing) \chosen -> H.modify_ \s -> s
      { inputs = Object.insert chosen (fromMaybe "" (s.loaded >>= \l -> latestOffer l.view value)) s.inputs }
    -- a page that shows nothing of a new group has read nothing of it either
    when (ofNewGroup key) keepWritten
    when (Settings.asksTime key) (Settings.askElectionTime key)
  PartsFrom p -> partsFrom p
  Fill written -> H.modify_ \s -> s { inputs = Array.foldl (\kept (Tuple key value) -> Object.insert key value kept) s.inputs written }
  FileChosen -> pure unit
  Notice thorough -> notice thorough
  Hush -> pure unit
  Open thing -> H.get >>= \st -> do
    -- what is listed beside a group that is not one's own is not of that group
    if besides st && st.part /= You then closeGroupFor thing
    else do
      when (isNothing st.group && thing /= [ "start" ]) stopStarting
      goTo (if isJust st.group then st.part else (atHome st).part) thing
  Outward -> H.get >>= \st -> do
    stopStarting
    goTo st.part (Part.outer (atHome st).thing)
  OpenHelp at -> openHelp at
  FollowHelp which -> liftEffect which >>= \at -> when (at /= "") (openHelp at)
  CloseHelp -> H.modify_ _ { help = Nothing } *> liftEffect (Browser.toTop "" "")
  Explained shown -> do
    liftEffect (Browser.save "lean" (if shown then "" else "1"))
    H.modify_ _ { lean = not shown }
  StartTelling -> working Alerts.startTelling
  StopTelling -> working Alerts.stopTelling
  ThenOpen thing first -> do
    from <- H.get
    act first
    st <- H.get
    -- whoever went elsewhere meanwhile stays there
    when (isNothing st.trouble && st.group == from.group && st.part == from.part && st.thing == from.thing) (goTo st.part thing)
  GoTo part -> do
    -- the parts stand beside the help too, and lead out of it
    H.modify_ _ { help = Nothing }
    goTo part []
    readForAi
  Begin part thing written -> do
    H.modify_ _ { help = Nothing }
    goTo part thing
    for_ written \(Tuple key value) -> act (Type key value)
  CreateIdentity -> createIdentity
  OnlyHere -> clearPasswords *> settled
  StartStep to -> forgetPasswords *> Settings.startStep to
  NextQuestion -> Settings.nextQuestion
  AskToJoin -> working askToJoin
  OpenLink -> do
    written <- String.trim <$> input "invitation-link"
    let part = maybe "" (\at -> String.drop at written) (String.indexOf (String.Pattern "#") written)
    if (isNothing (Invitation.read part) && not (Invitation.isShort part)) || Browser.webOrigin written == "" then complain _.invite.notWhole
    else liftEffect (Browser.follow written)
  TryLink -> liftEffect Browser.openAgain
  LeaveLink -> H.modify_ _ { unopened = false }
  PutAway away group -> do
    H.modify_ \s -> s { putAway = (if away then flip Array.snoc group else identity) (Array.delete group s.putAway) }
    H.gets _.putAway >>= keep "put-away" <<< encodeJson
    when away (closeGroup *> H.modify_ _ { noted = Just { refused: false, what: _.done.putAway } })
  KnowAdmin here -> do
    H.modify_ \s -> s { knownAdmin = Array.snoc s.knownAdmin here }
    H.gets _.knownAdmin >>= keep "admin-told" <<< encodeJson
  KnowNoAdmin here -> do
    H.modify_ \s -> s { knownAdmin = Array.delete here s.knownAdmin, seenAdmin = Array.delete here s.seenAdmin }
    H.gets _.knownAdmin >>= keep "admin-told" <<< encodeJson
    H.gets _.seenAdmin >>= keep "admin-seen" <<< encodeJson
  CopyRequest asked -> copyRequest asked
  ThenTell producer first -> do
    act first
    st <- H.get
    when (isNothing st.trouble && isJust st.said) do
      for_ (st.loaded >>= \l -> Array.find (\e -> e.producer == producer) l.view.endings) \e -> say (endingSaid e)
      for_ st.loaded \l -> for_ (Array.find (\d -> d.producer == producer) l.view.recordsDecided) \d -> say (Opinions.decidedSaid l.view d)
  NewKey -> working newKey
  SuggestPassword -> suggestPassword
  Keeping which -> keeping which
  SaveFile -> saveFile
  LeaveCopy -> leaveCopy
  DeleteCopy -> deleteCopy
  OpenCopy -> openCopy
  OpenFile -> openFile
  OwnerDoes what -> Owner.does what
  LookAgain -> working do
    look
    st <- H.get
    case st.founding of
      Just { allowed: false } | isNothing st.trouble -> say _.letter.notYet
      _ -> pure unit
  OpenGroup id -> onlyReading do
    chooseGroup id
    refresh
    look
  CloseGroup -> closeGroup
  SaveProof proof -> do
    H.gets _.loaded >>= traverse_ \l ->
      liftEffect (Browser.saveFile ("reactivegas-proof-" <> String.take 10 l.group <> ".json") (stringify proof))
    say _.server.proofSaved
  Refresh -> readAgain
  OpenNewest -> working do
    liftAff Browser.openNewest
    -- still this page: the other did not arrive
    failed { error: "noAnswer", detail: "" }
  SaveCopy -> H.gets _.group >>= traverse_ \group -> do
    here <- liftAff (Kept.logged group)
    -- who keeps only what the group has come to asks the server for the rest
    there <- case here of
      Just _ -> pure here
      Nothing -> do
        secrets <- H.gets _.home.secrets
        inView >>= case _ of
          Just entry -> hush <$> liftAff (Server.signIn secrets entry >>>= Server.everything)
          Nothing -> pure Nothing
    case there of
      Nothing -> complain _.kept.notThere
      Just histories -> do
        liftEffect (Browser.saveFile ("reactivegas-group-" <> String.take 10 group <> ".json") (Kept.file group histories))
        say _.kept.saved
  AskRemoveCopy asked -> H.modify_ _ { removingCopy = asked }
  Earlier -> H.gets _.loaded >>= traverse_ \l -> inView >>= traverse_ \entry -> do
    more <- liftAff (Server.withOlder entry.identity (2 * l.older.many) l)
    H.modify_ \s -> s { loaded = s.loaded <#> \now -> if now.group == l.group && now.head == l.head then more else now }
  RemoveCopy -> H.gets _.group >>= traverse_ \group -> do
    liftAff (Kept.refuse group)
    H.modify_ \s -> s { loaded = s.loaded <#> _ { copied = false }, held = Nothing, removingCopy = false }
    say _.kept.removed
  AllowCopy -> do
    H.gets _.group >>= traverse_ (liftEffect <<< Kept.allow)
    refresh
    there <- maybe false _.copied <$> H.gets _.loaded
    if there then say _.kept.keptNow else complain _.kept.cannot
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
    liftAff (Moving.placeOf written) >>= either failed \there -> H.modify_ _ { moving = Just there }
  MoveNow there -> do
    typed <- input "move-key"
    known <- case there.key of
      Just key -> pure (Just key)
      Nothing -> liftAff (Moving.place there.url (Just typed)) >>= either (\t -> failed t $> Nothing) (pure <<< _.key)
    for_ known \key -> do
      H.modify_ \s -> s { moving = Nothing, inputs = Object.delete "move" (Object.delete "move-key" s.inputs) }
      sign _.done.proposed (encodeJson { t: "propose", mutation: { t: "move", to: there.address, key } })
  NotMove -> H.modify_ _ { moving = Nothing }
  StartFromFile -> working startFromFile
  ComeHere address -> working do
    liftAff (Server.signsWith "") >>= either failed \key ->
      sign _.done.comeSigned (encodeJson { t: "come", to: address, key })
  GoThere -> working do
    H.gets _.loaded >>= traverse_ \l -> for_ (l.question >>= _.key) \key -> do
      liftEffect (Memory.agree l.group key)
      readAgain
  NameMember i -> nameMember i
  UseOfficialName key -> renaming (offName key)
  OfficialNames shown -> renaming (showOfficial shown)
  SignName key done event -> signName key done event
  CreateGroup -> working createGroup
  AskAgain -> askAgain
  AskAdd -> working askAdd
  ConfirmAdd -> confirmAdd
  NotAdd -> notAdd
  Leaving asked -> H.modify_ _ { leaving = asked }
  -- Confirmed is what was read: on a group where leaving would do something
  -- else, it is asked again
  LeaveNow shown -> inView >>= traverse_ \entry ->
    signUnless
      (\l -> if departure l.view entry.identity == shown then Nothing else Just _.group.leaveChanged)
      ( \w -> String.joinWith " "
          ( [ w.done.left ]
              <> (if shown.account > 0.0 then [ w.done.leftFund (w.amount shown.account) ] else [])
              <> (if shown.cash > 0.0 then [ w.done.leftCash (w.amount shown.cash) ] else [])
              <> (if Array.null shown.purchases then [] else [ w.done.leftPurchases (String.joinWith ", " shown.purchases) ])
          )
      )
      (encodeJson { t: "leave" })
  Sign done payload -> sign done payload
  Unwritten why -> complain why
  SignAmount done make key -> signAmount done make key
  AskVote still stem target -> askVote still stem target
  SignWritten keys done payload -> signWritten keys done payload
  SignWrittenIf still keys done payload -> signWrittenIf still keys done payload
  Quantity stem goods now written -> quantityTyped stem goods now written
  Order purchase pledging -> order purchase pledging
  OrderPledging purchase shown -> orderShown purchase shown
  ReadOffer producer -> working (readOffer producer)
  TellAssistant withNames -> tellAssistant withNames
  ReadAnswer -> working readAnswer
  ShowStep -> working showStep
  LeaveStep step -> leaveStep step
  LeaveSteps -> leaveSteps
  CheckOwn -> onlyReading checkOwn
  KeepOwn withNames -> onlyReading (keepOwn withNames)
  ForgetOwn -> forgetOwn
  AskOwn -> onlyReading askOwn
  ForgetTalk -> forgetTalk
  AddGood producer -> addGood producer
  RemoveGood producer code -> removeGood producer code
  NoDraft producer -> noDraft producer
  SignOffer producer -> signOffer producer
  SignShown still done payload -> signShown still done payload
  ProposeRules still payload -> do
    signShown still _.done.proposed payload
    -- done, or on rules that others have changed: the questions start again
    -- from what is in force
    H.gets (\s -> isNothing s.trouble || isJust (s.loaded >>= still <<< _.view)) >>= flip when Settings.forgetChange
  SignAmountShown still done make key -> signAmountShown still done make key
  Collect from shown -> collect from shown
  CollectAnyway over -> collectAnyway over
  NotCollect -> notCollect
  Pay p read -> pay p read
  Copy what text -> copy what text

-- | From the page of a group to the list of one's groups.
leaveGroup :: forall o m. MonadAff m => Handler o m
leaveGroup = do
  liftEffect (Browser.save "group" "")
  forgetPasswords
  H.modify_ \s -> s { group = Nothing, part = Group, thing = [], steps = [], chat = [], help = Nothing, loaded = Nothing, held = Nothing, removingCopy = false, outside = false, untaken = Nothing, moving = Nothing, drafts = Object.empty, costs = Object.empty, adding = Nothing, joining = Nothing, asked = Nothing, shown = Nothing, overdrawn = Nothing, leaving = Nothing, inputs = Object.delete "introduce" s.inputs }

-- | To one's groups. What is being signed is for the group in view: that
-- | finishes first, and how it went is said there.
closeGroup :: forall o m. MonadAff m => Handler o m
closeGroup = closeGroupFor []

-- | To the list, or to one thing of it, which is there at once: what the server
-- | says of one's groups comes when it comes.
closeGroupFor :: forall o m. MonadAff m => Part.Thing -> Handler o m
closeGroupFor thing = do
  st <- H.get
  if st.busy && not st.reading then liftAff (delay (Milliseconds 50.0)) *> closeGroupFor thing
  else telling st $ onlyReading do
    when (thing /= [ "start" ]) stopStarting
    leaveGroup
    if thing == [] then showing Browser.Backward *> liftEffect (Browser.toTop "" "")
    else goTo Group thing *> showing Browser.Onward
    look

-- | The questions about a new group are left for something else, with what was
-- | answered kept.
-- | The questions about a new group are left, also where it is not known yet
-- | that one can be started: they would open by themselves over something else.
-- | While a yes is waited for they are not on show, and go on where they were.
stopStarting :: forall o m. MonadAff m => Handler o m
stopStarting = H.get >>= \st -> when (Settings.begun st && not (awaiting st)) (Settings.startStep "")

-- | A yes to start a group is waited for.
awaiting :: State -> Boolean
awaiting st = isJust st.founding && not (canStart st)

-- | Open what a link followed in the page says.
linked :: forall o m. MonadAff m => Handler o m
linked = do
  st <- H.get
  link <- liftEffect Browser.ownerLink
  -- what is being signed is for the group in view: that finishes first
  if st.busy && not st.reading then liftAff (delay (Milliseconds 50.0)) *> linked
  else if link.here || isJust st.owner then liftEffect Browser.openAgain
  else do
    asked <- liftEffect Browser.helpAsked
    drafted <- liftEffect Browser.addressDraft
    opened <- openLink
    -- only now: what was going on when the link was tapped may end while the
    -- server is asked, and would put its own address over the link
    liftEffect Browser.opening
    if asked /= "" then openHelp asked
    else do
      H.modify_ _ { help = Nothing }
      remember opened
      telling st do
        for_ opened.link \to -> onlyReading do
          current <- H.gets _.group
          when (current /= Just (groupOf to)) (chooseGroup (groupOf to))
          for_ opened.view \at -> goTo at.part at.thing
          refresh
          look
          when (drafted /= "") (takeIn drafted)
        arrive opened

-- | What a short link says is asked of the server: until it answers, the page
-- | says that the link is being opened.
openLink :: forall o m. MonadAff m => H.HalogenM State Action () o m Opened
openLink = do
  short <- liftEffect Invitation.shortHere
  H.modify_ _ { linking = short, unopened = false }
  opened <- liftAff readLink
  H.modify_ _ { linking = false }
  pure opened

-- | What was said or refused before going there is said there.
telling :: forall o m. State -> Handler o m -> Handler o m
telling before go = do
  go
  H.modify_ \s -> s { trouble = s.trouble <|> before.trouble, said = s.said <|> before.said, noted = s.noted <|> before.noted }

-- | Show the screen the browser went back or forward to. What is being signed
-- | is let finish first, unless the screen is of the same group, and how it
-- | went is said there.
travelled :: forall o m. MonadAff m => Handler o m
travelled = do
  st <- H.get
  -- the owner's page and the others share nothing
  if isJust st.owner then liftEffect Browser.openAgain
  else liftEffect Browser.wanted >>= traverse_ \to ->
    let
      { help, screen } = Manual.unframed to.screen
    in
      case Part.called screen of
        Just at | to.group /= "" && st.group == Just to.group -> do
          goTo at.part at.thing
          helped help
          reached to (at.part /= st.part || at.thing /= st.thing || help /= st.help)
        _ | st.busy && not st.reading -> liftAff (delay (Milliseconds 50.0)) *> travelled
        Just at | to.group /= "" -> telling st $ onlyReading do
          chooseGroup to.group
          goTo at.part at.thing
          helped help
          reached to true
          refresh
          look
        of' -> telling st do
          let
            asked = Array.elem screen startSteps
            -- the questions about a new group are there while there is something
            -- answered: once it is created they are over
            step = if asked && canStart st && Settings.answering st then screen else ""
            at = fromMaybe { part: Group, thing: if step /= "" then [ "start" ] else [] } of'
          when (isJust st.group) leaveGroup
          goTo at.part at.thing
          when (Settings.step st /= step && not (awaiting st)) (Settings.startStep step)
          there <- H.gets screenOf
          reached { group: "", screen: Manual.framed help there } (isJust st.group || there /= screenOf st || help /= st.help)
          helped help
          when (isJust st.group) (onlyReading look)
  where
  helped = maybe (H.modify_ _ { help = Nothing }) openHelp
  reached to changed = liftEffect (Browser.reached to changed)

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
        Right waits -> there group (if isJust waits then _.done.waits else _.done.started)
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
    untold <- settle gid
    unknown <- if introduce == "" then pure Nothing else settle introduce
    home <- reload
    -- an identity for this group is the one, also if the group was elsewhere
    -- when it was made
    let
      kept = Array.filter (\e -> e.group == gid) home.entries
      there = (_ { server = st.server }) <$> (Array.find (not <<< Home.unsent) kept <|> Array.head kept)
    made <- case untold <|> unknown, Home.entryOf st.server gid home <|> there of
      -- another one is not asked with where one of them may be in already
      Just t, _ -> pure (Left t)
      Nothing, Just entry -> pure (Right entry)
      Nothing, Nothing -> do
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
          -- Made by an older version, so no server takes it now: another one
          Left t | t.error == "noQuantumKey" && Home.olderMade entry -> do
            letGo entry
            askToJoin
            H.gets _.trouble >>= \trouble -> when (isNothing trouble) (say _.done.olderRequest)
          Left t -> do
            -- What the server refuses for its group is not kept: nothing
            -- would ever come of it
            when (Home.unsent entry && Array.elem t.error [ "noGroupNamed", "movedAway" ]) (letGo entry)
            refresh
            failed t
          Right _ -> do
            H.modify_ \s -> s { inputs = Array.foldr Object.delete s.inputs [ "join-group", "introduce", "your-name" ] }
            chooseGroup gid
            synced
            refresh
            look
            -- which came here without a request: it is written again, or one
            -- is a member
            if isNothing entry.pending && entry.identity /= entry.group then writeAgain entry
            else say
              if isNothing (entry.pending >>= _.request) then const ""
              else _.done.requestReady
  where
  letGo entry = do
    liftEffect (Home.forget entry)
    H.modify_ \s -> s { names = Object.delete entry.identity s.names }
    H.gets _.names >>= keep "names" <<< encodeJson

-- | A new identity for this group, and the request that asks to join it.
asking :: String -> Home.Home -> String -> String -> String -> String -> Aff (Either Trouble Entry)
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

-- | The identity of this person in a group whose members should know them.
vouching :: String -> Home.Home -> String -> Aff (Either Trouble Json)
vouching server home there = case Home.entryOf server there home of
  Nothing -> pure (Right jsonNull)
  Just theirs ->
    Server.signIn home.secrets theirs >>>= Server.history >>>= \events ->
      pure (Right (encodeJson { group: there, tag: theirs.tag, history: events }))

-- | Write again the request of an identity that came here without it, and pass
-- | it on to an admin. No second identity is made.
askAgain :: forall o m. MonadAff m => Handler o m
askAgain = working $ H.gets _.group >>= traverse_ \group -> settle group >>= case _ of
  Just t -> failed t
  Nothing -> inView >>= traverse_ writeAgain

-- | From the history the server keeps of it; where the server has none, from
-- | the identity itself, which takes its place again; where neither can be
-- | done, say where the request can still be sent from.
writeAgain :: forall o m. MonadAff m => Entry -> Handler o m
writeAgain entry = do
  st <- H.get
  let
    pass request = passRequest { group: entry.group, request, who: st.joining >>= _.who }
    noSignIn t = if t.error == Server.wrongKeys.error then fromItself else failed t
    fromItself = liftAff (firstMade st.home.secrets (Array.length st.home.secrets)) >>= case _ of
      Left t -> failed t
      Right Nothing -> liftAff (older st.home.secrets) >>= case _ of
        Left t -> failed t
        Right ({ older: false } :: { older :: Boolean }) -> complain _.problem.cannotWrite
        Right _ -> anew
      Right (Just made) -> liftAff (Groups.announced st.home.secrets made) >>= case _ of
        Left t -> failed t
        Right _ -> do
          H.modify_ _ { trouble = Nothing }
          refresh
          for_ (made.pending >>= _.request) pass
  liftAff (Server.signIn st.home.secrets entry) >>= case _ of
    Left t -> noSignIn t
    Right actor -> liftAff (Server.see actor) >>= case _ of
      Right _ -> say _.done.memberThere
      Left t | t.error /= "notAMember" -> failed t
      Left _ -> do
        written <- liftAff $ Server.history actor >>>= \events ->
          ask ("ask" := "written" ~> "group" := entry.group ~> "history" := events ~> jsonEmptyObject) >>>= (pure <<< decoded)
        case written of
          Left t -> failed t
          Right ({ request, introduced } :: { request :: String, introduced :: Boolean }) -> do
            pass request
            when introduced $ H.modify_ \s -> s { said = Just \w -> maybe "" (\before -> before w <> " ") s.said <> w.done.introductionLost }
  where
  -- Made by an older version, so no server takes it: another one asks. The old
  -- one is not forgotten, since a file or the server's list would bring it
  -- back, but the new one is taken before it
  anew = do
    st <- H.get
    tag <- liftEffect randomHex
    nonce <- liftEffect randomHex
    liftAff (asking st.server st.home entry.group tag nonce "") >>= case _ of
      Left t -> failed t
      Right new -> do
        liftEffect (Home.keep new)
        liftAff (Groups.announced st.home.secrets new) >>= case _ of
          Left t -> failed t
          Right _ -> do
            liftEffect (Home.prefer new)
            H.modify_ _ { trouble = Nothing }
            synced
            refresh
            for_ (new.pending >>= _.request) \request -> passRequest { group: entry.group, request, who: st.joining >>= _.who }
            say _.done.olderRequest
  older secrets =
    ask ("ask" := "older" ~> "secrets" := secrets ~> "tag" := entry.tag ~> "group" := entry.group ~> "identity" := entry.identity ~> jsonEmptyObject)
      >>>= (pure <<< decoded)
  -- the first event of an identity nothing introduces, made with the secrets
  -- there were then
  firstMade secrets count
    | count == 0 = pure (Right Nothing)
    | otherwise = do
        nonce <- liftEffect randomHex
        made <-
          ask
            ( "ask" := "request"
                ~> "secrets" := Array.take count secrets
                ~> "tag" := entry.tag
                ~> "group" := entry.group
                ~> "nonce" := nonce
                ~> "vouching" := jsonNull
                ~> jsonEmptyObject
            )
            >>>= (pure <<< decoded)
        case made of
          Left t -> pure (Left t)
          Right (r :: { identity :: String, event :: Json, signed :: String, request :: String })
            | r.identity == entry.identity -> pure $ Right $ Just entry
                { pending = Just { event: stringify r.event, signed: r.signed, request: Just r.request, sent: false } }
            | otherwise -> firstMade secrets (count - 1)

-- | Ask to be added to the group of an invitation, under the name written, with
-- | an identity made now if there is none, and pass the request on.
askByLink :: forall o m. MonadAff m => Handler o m
askByLink = do
  written <- String.trim <$> input "your-name"
  st <- H.get
  let who = if written == "" then Nothing else Just written
  -- a name is asked for once: who presses again goes without
  if isNothing who && not st.nameless then do
    H.modify_ _ { nameless = true }
    complain _.invite.noName
  else working do
    when (Array.null st.home.secrets) do
      secret <- liftEffect randomHex
      liftEffect (Home.addSecrets [ secret ] *> Browser.persist)
      void reload
    for_ st.group \g ->
      keep ("joining:" <> g) (encodeJson { name: st.joining >>= _.name, by: st.joining >>= _.by, from: st.joining >>= _.from, who, passed: st.joining >>= _.passed, copied: st.joining >>= _.copied })
    before <- inView
    askToJoin
    -- one that came here without a request has been passed on already
    unless (maybe false (isNothing <<< _.pending) before) $ inView >>= traverse_ \entry -> unless (Home.unsent entry) do
      for_ (entry.pending >>= _.request) \request -> do
        -- the group is called here as the invitation calls it
        names <- invitedTo entry.group (st.joining >>= _.name) <$> H.gets _.names
        H.modify_ _ { names = names }
        keep "names" (encodeJson names)
        passRequest { group: entry.group, request, who }

-- | Create a group, as the identity made to found it. A creation stopped before
-- | its answer leaves a group that is there: that one is opened, with the rules
-- | it has, whatever is chosen here now.
createGroup :: forall o m. MonadAff m => Handler o m
createGroup = do
  st <- H.get
  let
    config = Settings.startSettings st
    named = String.trim (Settings.groupName st)
    opened group there = do
      forgetWritten
      chooseGroup group
      H.modify_ _ { loaded = there }
      traverse_ learnNames there
      synced
      look
    -- it is there, and this identity reads it no more: another one is needed
    spent = do
      liftEffect (Browser.save "founder" "")
      H.modify_ _ { founding = Nothing }
      complain _.problem.groupNotYours
      look
  case config, st.founding of
    Nothing, _ -> complain _.problem.chooseFirst
    _, Nothing -> pure unit
    Just c, Just { founder: first } -> do
      known <- reload
      liftAff (Server.signIn known.secrets first >>>= Server.see) >>= case _ of
        Right l -> do
          madeBefore first l
          -- opening brings the list up to date, and a failure of that takes
          -- the place of what was said: it is said again
          before <- H.gets _.said
          opened first.group (Just l)
          for_ before say
        Left t
          | t.error /= "notAMember" && t.error /= Server.wrongKeys.error -> failed t
          | otherwise -> do
              liftEffect (Home.keep first)
              home <- reload
              replaced <- maybe false (Array.elem first.identity) <$> stored "founders-moved"
              -- a server forgets who is in no group, and with them that their key
              -- was replaced: the group begins with the new one all the same
              let
                begins = Groups.announced home.secrets first >>>= \_ ->
                  if replaced then Groups.moveKeys home.secrets first else pure (Right unit)
              r <- liftAff $ begins >>= case _ of
                Left refusal -> pure (Left (Refused refusal))
                Right _ -> Server.signsWith "" >>= case _ of
                  Left refusal -> pure (Left (Refused refusal))
                  Right server -> Server.send home.secrets first Nothing (const Nothing) (encodeJson { t: "genesis", config: c, server })
              case r of
                Left (Found why _) -> complain why
                Left (Refused refusal)
                  | refusal.error == "groupExists" -> spent
                  -- the yes was taken back: there is no group, and the identity
                  -- can still be allowed again
                  | refusal.error == "notAllowed" -> do
                      liftEffect (Home.forget first)
                      _ <- reload
                      look
                      failed refusal
                  | otherwise -> failed refusal
                -- the group is there: the identity that founded it is done with
                -- first of all, so that the list of one's groups has it
                Right there -> do
                  liftEffect (told first)
                  H.modify_ _ { founding = Nothing }
                  opened first.group there
                  -- its first admin says what it is called with the same press,
                  -- and what is said first is that the group is there
                  if named == "" then say _.done.groupStarted
                  else sign _.done.groupStarted (money (encodeJson { t: "callGroup", name: named }))

-- ----------------------------------------------------------
-- What is shown
-- ----------------------------------------------------------

render :: forall m. State -> Html m
render st = Frame.frame
  { marks: (if st.lean then [ "lean" ] else []) <> (if helped then [ "helping" ] else [])
  , back:
      if atLink then Nothing
      else if helped then Just { label: w.help.close, kind: "", press: CloseHelp }
      else if inside then Just { label: outside, kind: "", press: Outward }
      else if besides st && here.part == Group then Just { label: w.groups.title, kind: "to-groups", press: CloseGroup }
      else Nothing
  , title:
      if helped then HH.h1_ [ HH.text w.help.title ]
      -- the name of the group is the way to one's other groups, wherever one is
      else if paged st then
        HH.h1 [ cls "group-name" ]
          [ HH.button [ cls "to-groups", HP.title w.groups.change, HE.onClick (const CloseGroup) ]
              [ HH.span_ [ HH.text (groupCalled st.names (fromMaybe "" st.group)) ] ]
          ]
      else HH.h1_ [ HH.text "Reactivegas" ]
  , corner:
      if helped || atLink then [ language st ]
      else
        [ if paged st then balance else if unparted st then language st else HH.text ""
        , if isJust st.owner then HH.text ""
          else HH.button [ cls "ask", HP.attr (HH.AttrName "aria-label") w.help.open, HP.title w.help.open, HE.onClick (const (OpenHelp inViewHelp)) ] [ HH.text "?" ]
        -- what comes by itself has its own line, and moves nothing. A group
        -- shown from the browser's own copy says it itself, on the list
        , if st.busy then HH.span [ cls "busy" ] [ HH.text w.working ]
          else if isJust st.group && not st.aged && (if maybe false (\l -> l.own && isNothing l.view.missing) st.loaded then st.thing /= [] else st.unanswered) then
            HH.span [ cls "late", HP.attr (HH.AttrName "role") "status" ] [ HH.text w.problem.unanswered ]
          else HH.text ""
        ]
  , said: answers st
  -- the parts stay beside the help too, and lead out of it
  , menu: if unparted st || atLink then Nothing else Just (menu st (if helped then Nothing else Just here.part))
  , screens:
      -- whatever is on show, this page can do nothing more with it
      [ { shown: st.aged
        , rows:
            if not st.aged then []
            else
              [ HH.div [ HP.attr (HH.AttrName "role") "alert" ]
                  [ card w.aged.title [ note w.aged.why, row [ strong st OpenNewest w.aged.open ], note w.aged.slow ] ]
              ]
        }
      , { shown: atLink
        , rows:
            if st.linking then [ card w.invite.openingTitle [ note w.invite.opening ] ]
            else if st.unopened then
              [ HH.div [ HP.attr (HH.AttrName "role") "alert" ]
                  [ card w.invite.unheardTitle [ note w.invite.unheard, row [ strong st TryLink w.invite.tryAgain, button st LeaveLink w.invite.leaveLink ] ] ]
              ]
            else []
        }
      , { shown: helped && not atLink, rows: maybe [] (\at -> [ helpPage st at ]) st.help }
      -- it stays as it was under the help, with what was written in it
      , { shown: not helped && not atLink
        , rows: case st.group of
            Just g | paged st -> [ slot (twiceNote st), slot (groupView st g) ]
            _ -> [ slot (if unparted st then [] else twiceNote st), homePage st ]
        }
      ]
  }
  where
  atLink = st.linking || st.unopened
  w = st.words
  -- the page of the help about what is in view
  inViewHelp
    | paged st || here.part == You = Manual.about here.part here.thing
    | firstly st || here.thing == [ "start" ] = "guide/start-a-group"
    | isJust st.group = "guide/first-purchase"
    | otherwise = "index"
  helped = isJust st.help
  here = atHome st
  -- one thing of a part is open, and this is what it was opened from
  inside = isNothing st.owner && here.thing /= []
  outside = if paged st then opener else if unparted st then w.start.back else if here.part == You then w.parts.you else w.groups.title
  opener = case Part.outer st.thing of
    [ "open" ] -> w.purchase.openTitle
    [ "over" ] -> w.past.overTitle
    [ "open", _ ] -> w.days.lastTitle
    [ _, _, _ ] -> w.days.lastTitle
    -- a producer is known by a number, and shown by its name
    [ _, name ] | st.part == Producers -> maybe name (\l -> producerCalled l.view name) st.loaded
    [ _, name ] -> name
    _ -> Parts.heading w st.part
  balance = case st.loaded, st.group >>= \g -> Home.entryOf st.server g st.home of
    Just l, Just entry | not inside && st.part /= Money ->
      HH.button [ cls "balance", HE.onClick (const (GoTo Money)) ]
        [ HH.text (w.amount (at entry.identity l.view.money.accounts)), HH.small_ [ HH.text w.parts.yourMoney ] ]
    _, _ -> HH.text ""

-- | Before there is an identity, and until it is seen to, there are no parts to
-- | go to; nor has the page of who runs the server any.
unparted :: State -> Boolean
unparted st = isJust st.owner || Array.null st.home.secrets || firstly st

-- | The parts to go to: those of the group in view, or one's groups and oneself.
menu :: forall m. State -> Maybe Part -> Html m
menu st here = case st.loaded, st.group >>= \g -> Home.entryOf st.server g st.home of
  Just l, Just entry -> partsBar st (actsAs entry.identity l) l.view here
  -- a group one is not in is there to go back to from the help and from oneself
  _, _ -> Parts.homeBar st.words here
    ( \part ->
        if part /= Group then GoTo part
        else if isJust st.group && (isJust st.help || st.part == You) then GoTo Purchases
        else CloseGroup
    )

-- | The page outside a group, made as a group's is.
homePage :: forall m. State -> Html m
homePage st = HH.div_ (map drawn (if unparted st then [ Group ] else [ Group, You ]))
  where
  w = st.words
  here = atHome st
  drawn part = Frame.pane
    { key: Part.key part
    , shown: part == here.part
    , pick: if here.thing /= [] || part == Group && (unparted st || isJust st.group) then Nothing else Just w.parts.pick
    }
    (if part == You then oneself else groups)
  alone name one = Tuple name (only here [ name ] [ one ])
  front = Frame.front (here.thing == [])
  list = Frame.list { shown: here.thing == [], onPhone: true }

  oneself =
    [ list [ lines here (aboutOneself st) ] ] <> map (\t -> alone t.name (t.card unit)) (oneselfCards st)

  groups
    | Just o <- st.owner =
        [ front [ Owner.page st o ]
        , list [ HH.div [ cls "lines" ] [ HH.a [ HP.href "/" ] [ HH.span_ [ HH.b_ [ HH.text w.owner.toGroups ] ] ] ] ]
        ]
    -- who comes from the address the group left was a member there: a new
    -- identity would be another one, without their money
    | Array.null st.home.secrets, st.following, isJust st.group =
        [ front [ card w.moved.wereIn ([ note w.moved.wereInWhy ] <> bring st), invitedCard st [] [] ] ]
    | Array.null st.home.secrets =
        -- an invitation comes first: the identity is made by asking
        [ front [ slot asker, if Array.null asker then maybe (welcome st) (const (invitedCard st [] [])) st.group else HH.text "" ]
        , list [ lines here ([ already ] <> if invited then [] else [ fromFile ]) ]
        , alone "already" (card already.title ([ note w.join.elsewhere, slot memberAlready ] <> bring st))
        ] <> if invited then [] else [ alone "file" (startCard st) ]
    | firstly st =
        [ front [ firstStep st ], list [ lines here [ already ] ], alone "already" (card already.title (bring st)) ]
    | Just g <- st.group =
        [ front (groupView st g)
        , Frame.list { shown: true, onPhone: false } listed'
        ]
    | otherwise =
        [ list listed', alone "ask" (askToJoinCard st) ]
          <> (if isJust st.founding then [ alone "start" (if starting st then Settings.wizard st else card foundingTitle founding) ] else [])
          <> [ alone "file" (startCard st) ]
  -- who came by an invitation has no file of a group to start it from
  invited = isJust st.joining
  -- and who opened the request of somebody else is not invited by it
  asker = askerCard st { members: [], namesakes: const [], admin: false }
  memberAlready = if isJust st.group then [ note w.moved.memberAlready ] else []
  already = line [ "already" ] (if invited then w.invite.member else w.join.already) w.join.alreadyWhy ""
  fromFile = line [ "file" ] w.moved.startTitle "" ""

  listed' =
    (if said then [ HH.div [ cls "needs" ] [ HH.h2 [ cls "part" ] [ HH.text w.parts.needsYou ], lines here [ line [ "start" ] foundingTitle w.start.yes "" ] ] ] else [])
      <>
        [ groupsList st
        , HH.h2 [ cls "part" ] [ HH.text w.parts.more ]
        , lines here $
            [ line [ "ask" ] w.groups.askTitle "" "" ]
              <> (if isJust st.founding && not said then [ line [ "start" ] foundingTitle "" "" ] else [])
              <> [ fromFile ]
        ]
  -- the yes to a group of one's own came: that is what is left to do
  said = case st.founding of
    Just { contact: Just _, allowed: true } -> true
    _ -> false
  foundingTitle = case st.founding of
    Just { contact: Just _, allowed: false, manages } | not manages -> w.letter.title
    _ -> w.entrance.startTitle
  founding = case st.founding of
    Just { contact: Just _, allowed: false, manages: true, founder: who } -> Owner.startOwn st who.identity
    Just { contact: Just address, allowed: false, founder: who } -> letter st who.identity address
    Just { contact } -> Settings.startOffer st (isJust contact)
    Nothing -> []

-- | What is about oneself and of no group: the same lines in a group and outside.
aboutOneself :: State -> Array Html.Entry
aboutOneself st =
  [ line [ "identity" ] w.identity.title (if keptElsewhere st then "" else w.identity.onlyHereShort) ""
  , line [ "alerts" ] w.alerts.title "" (Alerts.short st)
  , line [ "language" ] w.language "" ""
  , line [ "names" ] w.called.officialTitle "" (if showsOfficial st.names then w.called.officialOn else w.called.officialOff)
  , line [ "explained" ] w.help.explained "" (if st.lean then w.help.off else w.help.on)
  ]
  where
  w = st.words

oneselfCards :: forall m. State -> Array { name :: String, card :: Unit -> Html m }
oneselfCards st =
  [ { name: "identity", card: \_ -> yourIdentity st }
  , { name: "alerts", card: \_ -> Alerts.tellMe st }
  , { name: "language", card: \_ -> card st.words.language [ language st ] }
  , { name: "names", card: \_ -> officialNames st }
  , { name: "explained", card: \_ -> explained st }
  ]

-- | All that the page has to say, in the one place it says it: under the title,
-- | in view wherever the person has scrolled to, until they close it or press
-- | something else.
answers :: forall m. State -> Html m
answers st = HH.div [ cls "answers" ] $
  maybe [] (\t -> told "alert" "trouble" (t w)) st.trouble
    <> maybe [] (\t -> told "status" "said" (t w)) st.said
    <> maybe [] (\n -> if n.refused then told "alert" "trouble" (n.what w) else told "status" "said" (n.what w)) (if st.busy then Nothing else st.noted)
    <>
      ( if st.busy && isNothing st.loaded && isJust st.opening && st.opening == st.group then
          [ said "status" "said" w.group.opening ]
        else []
      )
  where
  w = st.words
  said role kind text = HH.p [ cls kind, HP.attr (HH.AttrName "role") role ] [ HH.text text ]
  told role kind text =
    if text == "" then []
    else
      [ HH.div [ cls ("told " <> kind) ]
          [ HH.p [ HP.attr (HH.AttrName "role") role ] [ HH.text text ]
          , HH.button [ HE.onClick (const Hush), HP.attr (HH.AttrName "aria-label") w.parts.close ] [ HH.text "×" ]
          ]
      ]

-- | Who is a member of the group in view under two identifiers or more is told,
-- | with what a removal does. It is read from the group on show, so it comes and
-- | goes with it.
twiceNote :: forall m. State -> Array (Html m)
twiceNote st = case st.loaded of
  Just l | st.group == Just l.group ->
    let
      members = Array.filter
        (\e -> e.group == l.group && Array.elem e.identity l.view.members)
        (Home.here st.server st.home)
    in
      if Array.length members < 2 then []
      else [ note (st.words.group.twice (map (String.take 10 <<< _.identity) members)) ]
  _ -> []

-- | The languages, the one in use chosen.
language :: forall m. State -> Html m
language st = HH.select [ HP.name "language", HP.attr (HH.AttrName "aria-label") st.words.language, HE.onValueChange Speak ]
  (map (\l -> HH.option [ HP.value l.code, HP.selected (l.code == st.words.code) ] [ HH.text l.own ]) languages)

groupView :: forall m. State -> String -> Array (Html m)
groupView st g = case st.untaken, st.loaded of
  Just "notHere", Nothing ->
    -- the server has no trace of this identity, and no more than that is known:
    -- the request comes first
    [ card st.words.moved.notHereTitle
        ((if Array.null again then [] else [ note st.words.moved.notHereWaiting ] <> again) <> [ note st.words.moved.notHere ] <> known <> heldHere st <> about)
    , startCard st
    ]
  Just "olderKey", Nothing ->
    [ card st.words.moved.untakenTitle ([ note st.words.moved.keyReplaced ] <> about) ]
  Just _, Nothing ->
    -- or somebody else has the place of who waited in the list: who came here
    -- without their request can have it written again
    [ card st.words.moved.untakenTitle ([ note st.words.moved.untaken ] <> about <> again)
    , startCard st
    ]
  _, _ -> read
  where
  again = case Home.entryOf st.server g st.home of
    Just e | isNothing e.pending && e.identity /= e.group -> [ row [ button st AskAgain st.words.groups.askAgain ] ]
    _ -> []
  about =
    [ HH.code_ [ HH.text g ]
    , row [ button st Refresh st.words.group.readAgain ]
    ]
  w = st.words
  known = maybe []
    (\e -> [ note (w.moved.knownAt e.server), row [ thereLink w e.server e.group ] ])
    (Array.find (\e -> e.group == g && e.server /= st.server) st.home.entries)
  asker = askerCard st { members: [], namesakes: const [], admin: false }
  read =
    case Home.entryOf st.server g st.home, st.loaded of
      Nothing, _ ->
        if not Array.null asker then asker
        -- who is known in it at another address is being looked for here, and
        -- is not invited
        else if Array.any (\e -> e.group == g) st.home.entries then
          [ card w.group.title [ HH.code_ [ HH.text g ], row [ button st Refresh w.group.readAgain ] ] ]
        else
          [ invitedCard st (introduceField st g)
              [ note w.moved.memberAlready
              , HH.code_ [ HH.text g ]
              ]
          ]
      Just entry, Just l -> groupPage st entry.identity l
      Just entry, Nothing
        | st.outside -> asker <> [ outsideCard st entry ]
        -- on a bad line the request is long in the making: who waits knows by it
        -- that nothing went to anybody yet
        | isJust (entry.pending >>= _.request) && (st.joining >>= _.copied) /= Just true ->
            [ card (fromMaybe w.group.title (st.joining >>= _.name))
                [ HH.p [ HP.attr (HH.AttrName "role") "status" ] [ HH.text w.groups.preparing ]
                , row [ button st Refresh w.group.readAgain ]
                ]
            ]
        | otherwise -> [ card w.group.title [ HH.code_ [ HH.text g ], row [ button st Refresh w.group.readAgain ] ] ]

outsideCard :: forall m. State -> Entry -> Html m
outsideCard st entry =
  if Home.unsent entry then card w.groups.notSentTitle
    [ note w.groups.notSent
    , row [ strong st AskToJoin w.groups.sendAgain ]
    ]
  else case entry.pending >>= _.request of
    Just asked -> waitingCard st entry asked
    Nothing -> card w.account.outside
      ( [ note if passed then w.invite.waitingHow else if copied then w.invite.pasteToAny else if isJust st.readBefore then w.groups.noMore else w.groups.notAdded ]
          <> heldHere st
          <> (if passed || copied then [ note w.groups.yourIdentifier ] else [])
          <>
            [ HH.code_ [ HH.text entry.identity ]
            -- who founded it has no request to send
            , slot if entry.identity == entry.group then [] else [ row [ button st AskAgain if passed then w.invite.sendAgain else if copied then w.invite.copyAgain else w.groups.askAgain ] ]
            , slot (maybe [] (\link -> [ shownLink link ]) st.shown)
            , row
                [ button st (Copy _.done.identifierCopied entry.identity) w.group.copyIdentifier
                , button st Refresh w.group.readAgain
                ]
            , slot if passed || copied then [] else [ row [ button st (PutAway (not away) entry.group) (if away then w.groups.putBack else w.groups.putAway) ] ]
            -- seldom so, and said apart: whoever was removed has nothing to look for
            , slot (maybe [] (\t -> [ folded w.groups.notRemoved [ note (w.lost.before (Past.onDay w.code t)) ] ]) st.readBefore)
            ]
      )
  where
  w = st.words
  -- who was out and has sent the request is told to send nothing, and who has
  -- it copied, to paste it
  passed = (st.joining >>= _.passed) == Just true
  copied = (st.joining >>= _.copied) == Just true
  away = Array.elem entry.group st.putAway

askToJoinCard :: forall m. State -> Html m
askToJoinCard st = card w.groups.askTitle $
  [ explain w.groups.askExplain
  , field st "join-group" w.entrance.groupIdentifier
  ]
    <> introduceField st ""
    <> [ row [ strongKeyed [ "join-group" ] st AskToJoin w.groups.ask ] ]
  where
  w = st.words

-- | Start here a group its admins moved to this server, from its file. Where
-- | a group moves in on request, it says whom to ask.
startCard :: forall m. State -> Html m
startCard st = card st.words.moved.startTitle (startRows st)

startRows :: forall m. State -> Array (Html m)
startRows st =
  [ explain w.moved.startExplain
  , HH.div [ cls "row" ]
      [ HH.label [ cls "button" ]
          [ HH.text w.identity.chooseFile
          , HH.input [ HP.type_ HP.InputFile, HP.name "group-file", cls "unseen", HP.attr (HH.AttrName "aria-label") w.moved.file, HE.onChange \_ -> FileChosen ]
          ]
      , HH.span [ cls "note" ] [ HH.text (fromMaybe w.identity.noFile st.chosenGroup) ]
      ]
  , row [ strong st StartFromFile w.moved.start ]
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

-- | The person's groups: a line each, which opens it.
groupsList :: forall m. State -> Html m
groupsList st = HH.section [ cls "bare" ]
  [ HH.h2 [ cls "part" ] [ HH.text w.groups.title ]
  , if Array.null mine && Array.null elsewhere then note w.groups.none
    else HH.div [ cls "lines" ] $
      map
        ( \e -> HH.button
            ( [ HP.type_ HP.ButtonButton, HE.onClick (const (OpenGroup e.group)), HP.disabled st.busy ]
                <> if st.group == Just e.group then [ HP.attr (HH.AttrName "aria-current") "true" ] else []
            )
            [ HH.span_
                [ HH.b_ [ HH.text (groupCalled st.names e.group) ]
                -- told by the server a moment later: it has its line already
                , HH.small [ cls "standing" ] [ HH.text (maybe "" standing (Object.lookup e.identity st.standings)) ]
                ]
            , HH.span [ cls "aside" ] []
            ]
        )
        mine <> map elsewhereLine elsewhere
  -- an identity brought from another address knows its groups by that one: one
  -- that moved here is opened from here
  , slot if Array.null elsewhere then []
    else
      [ note w.groups.cameHere
      , row (map (\e -> button st (OpenGroup e.group) (w.groups.openHere (groupCalled st.names e.group))) elsewhere)
      ]
  ]
  where
  w = st.words
  -- a group once, as the identity taken for it
  mine = Array.filter onList $ Array.mapMaybe (\group -> Home.entryOf st.server group st.home) (Array.nub (map _.group (Home.here st.server st.home)))
  -- one taken off the list is there again as soon as one is a member again
  onList e = not (Array.elem e.group st.putAway) || Object.lookup e.identity st.standings == Just Member || st.group == Just e.group
  elsewhere = Array.nubBy (comparing _.group)
    (Array.filter (\e -> e.server /= st.server && not (Array.any (\m -> m.group == e.group) mine)) st.home.entries)
  -- an address that is none of the web's opens nothing, and is no link
  elsewhereLine e =
    ( case Browser.webOrigin e.server of
        "" -> HH.div [ cls "still" ]
        server -> HH.a [ HP.href (server <> "/#group=" <> e.group) ]
    )
      [ HH.span_ [ HH.b_ [ HH.text (groupCalled st.names e.group) ], HH.small_ [ HH.text (w.groups.elsewhere e.server) ] ]
      , HH.span [ cls "aside" ] []
      ]
  standing = case _ of
    Member -> w.groups.member
    NotMember -> w.groups.notMember
    Unsent -> w.groups.unsent
    Unknown t -> refused w t

-- | Whom to be introduced by: one of the other groups one is in.
introduceField :: forall m. State -> String -> Array (Html m)
introduceField st asked =
  -- there as soon as there is another group here, though which of them one is a
  -- member of is told a moment later: coming then, it moved what stands below
  if Array.null kept then []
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
  kept = Array.filter (\e -> e.group /= asked) (Home.here st.server st.home)
  others = Array.nubBy (comparing _.group) $ Array.filter
    (\e -> Object.lookup e.identity st.standings == Just Member)
    kept

-- | The email that asks for a new group. It goes from the person's own mail
-- | program: the server never sees it.
letter :: forall m. State -> String -> String -> Array (Html m)
letter st me address =
  [ note w.letter.explain
  , HH.ol [ cls "road" ] (map (\s -> HH.li_ [ HH.text s ]) w.letter.road)
  , note w.letter.keepHere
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
        -- a link for whoever runs the server, who signs in with their own key
        <>
          [ w.letter.comeBack <> ":\n" <> st.server <> "/"
          , w.letter.toAllow <> ":\n" <> st.server <> "/#allow=" <> me
          , w.letter.firstAdmin <> ":\n" <> me
          ]
    )

-- | What was written about a purchase counts as read once it is on the screen.
-- | The browser remembers it, for each group.
attend :: forall o m. MonadAff m => Handler o m
attend = do
  st <- H.get
  for_ st.group \group -> do
    let kept = "talk:" <> group
    read <- if st.talk.group == Just group then pure st.talk.read else fromMaybe Object.empty <$> stored kept
    let
      open =
        if isJust st.help then Nothing
        else st.loaded >>= \l -> case st.thing of
          [ "purchase", name, "talk" ] -> Just { name, time: boughtTime l.view name, view: l.view }
          [ "talk", name, time ] -> { name, time: _, view: l.view } <$> Int.fromString time
          _ -> Nothing
      now = open <#> \o -> { key: talkKey o.name o.time, there: Array.length (talkedOf o.view o.name o.time) }
      had key = fromMaybe 0 (Object.lookup key read)
      opened = now <#> \n -> case st.talk.opened of
        Just o | o.key == n.key && st.talk.group == Just group -> o
        _ -> { key: n.key, from: had n.key }
      found = case st.help, st.loaded, st.thing of
        Nothing, Just l, [ "purchase", name ] | Object.member name l.view.wished -> Object.insert (wishKey name (boughtTime l.view name)) 1 read
        _, _, _ -> read
      after = maybe found (\n -> Object.insert n.key (max n.there (had n.key)) found) now
    H.modify_ _ { talk = { group: Just group, read: after, opened } }
    when (after /= read) (keep kept (encodeJson after))
    -- who asked is in: there is nobody to add any more, also if they leave
    -- again. One who left may still look a member here for a moment: only who was
    -- seen out, and then in, has been added
    for_ st.loaded \l -> for_ st.adding \a ->
      if not (Array.elem a.identity l.view.members) then H.modify_ _ { adding = Just a { out = true } }
      else when (st.thing /= [ "asker" ] && a.out) (H.modify_ _ { adding = Nothing, asked = Nothing })

-- | What is open can be gone: then one is back where it was opened from. A
-- | purchase that is over is shown as it ended, and who was writing an order in
-- | it is told that it was not sent.
standing :: State -> State
standing st = case st.loaded of
  Just l | not (stands st l st.thing) -> case next l st.thing of
    -- what was asked for has become a purchase, or nobody asks for it any more,
    -- while it was being read: who did it themselves is told so already
    thing | st.part == Purchases, [ "request", name ] <- Array.take 2 st.thing, not (stands st l [ "request", name ]) ->
      case Array.find (\b -> b.request == Just name && Array.any (\p -> p.purchase == b.purchase) l.view.money.purchases) l.view.supply.buys of
        Just b | Just b.buyer /= (_.identity <$> Home.entryOf st.server l.group st.home) -> st { thing = [ "purchase", b.purchase ], said = Nothing, noted = st.noted <|> Just { refused: false, what: \w -> w.changed.requestOpened name } }
        Nothing | isNothing st.said -> standing st { thing = [], noted = st.noted <|> Just { refused: false, what: \w -> w.changed.requestGone name } }
        _ -> standing st { thing = thing }
    thing@[ "over", name ] -> standing (unsent name st { thing = thing })
    thing -> standing st { thing = thing }
  _ -> st
  where
  unsent name s =
    let
      -- the name of a quantity is that of the order and the code of the good
      written = (\text -> String.take (String.length text - 1) text) (stringify (encodeJson [ "take " <> name ])) <> ","
      { yes, no } = Array.partition (\(Tuple key _) -> key == "pledge-" <> name || isJust (String.stripPrefix (String.Pattern written) key)) (Object.toUnfoldable s.inputs)
    in
      if Array.all (\(Tuple _ x) -> String.trim x == "") yes then s
      else s { inputs = Object.fromFoldable no, noted = s.noted <|> Just { refused: false, what: \w -> w.changed.overMeanwhile name } }
  next l thing = case thing of
    [ "purchase", name ] | st.part == Purchases, Array.any (\o -> o.purchase == name) l.view.over -> [ "over", name ]
    _ -> Part.outer thing

-- | Whether what is open is drawn in this part for who reads the page: nothing is
-- | left open on an empty screen. An address can name anything.
stands :: State -> Loaded -> Part.Thing -> Boolean
stands st l thing = thing == [] || case st.part of
  Assistant -> false
  Purchases -> case thing of
    [ "purchase", name ] -> isJust (purchase name)
    [ "purchase", name, which ] -> maybe false (\p -> hasScreen v me p which) (purchase name)
    [ "request", name ] -> request name
    [ "request", name, "until" ] -> admin && request name && named name
    [ "request", name, "until", "arrives" ] -> admin && request name && named name && arriving (typed st) ("open " <> name <> " ")
    [ "ask" ] -> me /= ""
    [ "open" ] -> admin
    [ "open", which ] -> admin && asksDays (typed st) [ which ]
    [ "open", which, next ] -> admin && asksDays (typed st) [ which, next ]
    [ "over" ] -> true
    [ "over", name ] -> Array.any (\o -> o.purchase == name) v.over
    [ "talk", name, time ] -> Array.any (\o -> o.purchase == name && show (overTime o) == time) v.over
    _ -> false
  Producers -> case thing of
    [ "vote", name ] | Just known <- v.supply.written -> Array.any (\k -> k.producer == name && isJust k.change) known
    [ "change", name ] -> me /= "" && Array.any (\k -> k.producer == name) (fromMaybe [] v.supply.written)
    [ "remove", name ] -> admin && Array.any (\k -> k.producer == name) (fromMaybe [] v.supply.written)
    [ "vote", name ] -> Array.any (\p -> p.producer == name && isJust p.vote) v.supply.producers
    [ "producer", name ] -> Array.any (\p -> p.producer == name) v.supply.producers
    [ "producer", name, offer ] -> Array.any (\o -> o.producer == name && o.offer == offer) v.supply.offers
    [ "propose" ] -> me /= ""
    _ -> false
  Money -> case thing of
    [ "cash" ] -> admin
    [ "between" ] -> admin
    [ "held" ] -> admin
    _ -> Array.elem thing [ [ "fund" ], [ "moves" ] ]
  Group -> case thing of
    [ "asker" ] -> isJust st.asked && isJust st.adding && isNothing v.movedTo
    [ "absent" ] -> Parts.absent v me
    [ "notCounted" ] -> not (Array.null v.notCounted)
    _ -> Array.elem thing [ [ "members" ], [ "proposals" ], [ "said" ], [ "rules" ], [ "group" ], [ "copy" ] ]
  You -> case thing of
    [ "called" ] -> me /= "" && not (nameAsked st v me)
    [ "reach" ] -> me /= ""
    _ -> Array.elem thing [ [ "leave" ], [ "identity" ], [ "alerts" ], [ "language" ], [ "names" ], [ "explained" ] ]
  where
  purchase name = Array.find (\p -> p.purchase == name) v.money.purchases
  request name = Array.any (\r -> r.request == name && isNothing r.purchase) v.supply.requests
  named name = String.trim (typed st ("open " <> name)) /= ""
  me = maybe "" (\e -> actsAs e.identity l) (Home.entryOf st.server l.group st.home)
  admin = isAdmin v me
  v = l.view

-- | Who the cards of a group are drawn for. Who is no member signs nothing here,
-- | and nobody does once the group has moved, or while its server does not
-- | answer: then they are drawn for nobody.
actsAs :: String -> Loaded -> String
actsAs reader l =
  if Array.elem reader v.members && isNothing v.movedTo && isNothing v.waiting && isNothing l.question && not l.own then reader else ""
  where
  v = l.view

-- | They gave a name when they asked to join, and the group has not heard it: it
-- | is asked on top of every part.
nameAsked :: State -> View -> String -> Boolean
nameAsked st v me = Parts.waiting v st.talk.read me You > 0 && isJust (st.joining >>= _.who)

-- | The parts of the group, with how much waits in each for who reads it.
partsBar :: forall m. State -> String -> View -> Maybe Part -> Html m
partsBar st me v here =
  Parts.bar st.words here (\p -> if p == Assistant then (if me == "" then 0 else Array.length st.steps) else Parts.waiting v st.talk.read me p + if p == Group && asked then 1 else 0) GoTo
  where
  asked = isAdmin v me && isJust st.asked && maybe false (\a -> not (Array.elem a.identity v.members)) st.adding

groupPage :: forall m. State -> String -> Loaded -> Array (Html m)
groupPage kept reader l =
  [ slot $ pure $ only st [] $ pure $ HK.div_ $
      (if l.own && not st.aged && isNothing v.missing then [ Tuple "own" ownCard ] else [])
        <> (if isJust v.waiting || isJust l.question then [] else maybe [] (\gone -> [ Tuple "lost" (lostCard gone) ]) v.missing)
        <> maybe [] (\url -> [ Tuple "moved" (movedCard url) ]) v.movedTo
        -- where the group waits there is nothing to say yes to: what is missing
        -- is said with the waiting
        <> (if isJust v.waiting then [] else maybe [] (\question -> [ Tuple "question" (questionCard question) ]) l.question)
        -- where it went comes before where it is waited for
        -- until an admin signs, a longer file can be brought here too: one that
        -- holds the admins' vote ends the waiting
        <> maybe []
          ( \there ->
              if isJust v.movedTo then []
              else [ Tuple "waiting" (waitingCard there) ]
                <> (if Array.null there.said then [ Tuple "newer" (card w.moved.startTitle [ folded w.moved.file (startRows st) ]) ] else [])
          )
          v.waiting
        <> (if isJust v.movedTo || isJust v.waiting || (l.own && isNothing v.missing) then [] else map (Tuple "server") (serverCard v.server))
        -- who has just come in is told first where they are
        <> (if st.part == Purchases && not l.own && May.greeted v me then [ Tuple "welcome" welcomeCard ] else [])
        <> (if admin && not l.own && me /= l.group && not (Array.elem adminHere st.knownAdmin) then [ Tuple "newAdmin" newAdminCard ] else [])
        <> (if not admin && Array.elem me v.members && Array.elem adminHere (st.knownAdmin <> st.seenAdmin) then [ Tuple "noMoreAdmin" noMoreAdminCard ] else [])
        <> (if v.money.stalled then [ Tuple "stalled" stalled ] else [])
        <> (if askedByName then [ Tuple "called" (HH.div [ cls "needs" ] [ calledCard ]) ] else [])
  -- what an assistant prepared stands above whatever is open
  , slot (if me == "" then [] else stepCard c)
  , HK.div_ $ map (\p -> Tuple (Part.key p) (Frame.pane { key: Part.key p, shown: p == st.part, pick: if st.thing == [] && p /= Assistant then Just w.parts.pick else Nothing } (inPart p)))
      Part.parts
  ]
  where

  -- A part begins with the list of what is in it: what waits for the reader
  -- first, and why. A line opens one thing, alone on the screen.
  inPart = case _ of
    Assistant -> [ list "assistant" (if me == "" then [ note w.assistant.onlyMembers ] else assistantCards c) ]
    Purchases ->
      let
        shared = Array.partition (Parts.needsMe v st.talk.read me) v.money.purchases
        talked = Parts.overTalked v st.talk.read me
        waited = Array.filter (isNothing <<< _.purchase) v.supply.requests
        ended older = Past.purchasesOver (reading c) (rest c older) \o ->
          tookIt c o <> openAgain c o <> [ lines st [ talkLine c (Part.talkOver o.purchase (overTime o)) o.purchase (overTime o) ] ]
      in
        [ list "purchases" $
            -- alone, there is nobody to buy with yet
            (if admin && v.members == [ me ] then [ card w.invite.alone ([ note w.invite.aloneWhy ] <> inviting c) ] else [])
              <> needing
                ( map (purchaseLine c) shared.yes
                    <> (if Array.null talked then [] else [ line [ "over" ] w.past.overTitle (w.talk.over (String.joinWith ", " (Array.nub (map _.purchase talked)))) "" ])
                )
              <> titled w.parts.openNow (map (purchaseLine c) shared.no)
              <> (if Array.null v.money.purchases then [ note w.parts.nothingOpen ] else [])
              -- who looks for the button that opens one is told whose it is
              <> (if admin || me == "" || Array.null v.presentAdmins then [] else [ note (w.parts.whoOpens (listed c v.presentAdmins)) ])
              <> titled w.supply.requests (map (requestLine c) waited)
              <> titled w.parts.more
                ( (if me == "" then [] else [ line [ "ask" ] w.supply.askFor "" "" ])
                    <> (if admin then [ line [ "open" ] w.purchase.openTitle "" "" ] else [])
                    <> (if Array.null talked then [ line [ "over" ] w.past.overTitle "" (show (l.older.over + Array.length v.over)) ] else [])
                )
        ]
          <> map (\p -> Tuple ("purchase " <> p.purchase) (outermost st [ "purchase", p.purchase ] (purchaseCard c p))) v.money.purchases
          <> map (\r -> let thing = [ "request", r.request ] in Tuple (String.joinWith "\n" thing) (outermost st thing (requestCard c r))) waited
          <> (if me == "" then [] else [ alone [ "ask" ] (askCard c) ])
          <> (if admin then [ Tuple "open" (outermost st [ "open" ] (newPurchase c)) ] else [])
          <> [ alone [ "over" ] (ended l.older.over v.over) ]
          <>
            -- only the one that is open: a name can have been used more than once
            ( case st.thing of
                [ "over", name ] -> [ alone st.thing (ended 0 (Array.filter (\o -> o.purchase == name) v.over)) ]
                _ -> []
            )
          <>
            -- only the one that is open: there may be many
            ( Array.filter (\o -> st.thing == Part.talkOver o.purchase (overTime o)) v.over <#> \o ->
                let
                  time = overTime o
                in
                  alone (Part.talkOver o.purchase time) (card o.purchase (talk c { name: o.purchase, time, buyer: o.buyer }))
            )
    Producers | Just known <- v.supply.written ->
      let
        votes k = Object.lookup k.producer v.recordVotes
        voted = Array.partition (maybe false (Array.elem me <<< _.toVote) <<< votes) (Array.filter (isJust <<< _.change) known)
        vote why k = line [ "vote", k.producer ] (producerCalled v k.producer) why ""
        opened k = maybe "" _.opened (votes k)
      in
        [ list "votes" $
            needing (map (vote w.opinions.youVote) voted.yes)
              <> [ lines st (map (vote w.opinions.adminsOnly) voted.no) ]
        , list "producers" [ Opinions.knownList c known ]
        ]
          -- another vote is another card: its buttons are new ones
          <> map (\k -> Tuple ("vote " <> opened k <> " " <> k.producer) (only st [ "vote", k.producer ] [ Opinions.changeCard c k ])) (voted.yes <> voted.no)
          <> map (\k -> alone [ "producer", k.producer ] (Opinions.knownCard c k)) known
          -- what is written there now, which its fields begin with
          <> (if me == "" then [] else map (\k -> Tuple ("change " <> show k.edition <> " " <> k.producer) (only st [ "change", k.producer ] [ Opinions.recordCard c k ])) known)
          <> (if admin then map (\k -> alone [ "remove", k.producer ] (Opinions.removeCard c k)) known else [])
          <> map (\o -> alone (Part.offerThing o.producer o.offer) (offerCard c o)) v.supply.offers
          <> (if me == "" then [] else [ list "more" [ lines st [ line [ "propose" ] w.opinions.write "" "" ] ], alone [ "propose" ] (Opinions.writeCard c) ])
    Producers ->
      let
        voted = Array.partition (Parts.undecided me) (Array.filter (isJust <<< _.vote) v.supply.producers)
        -- another vote is another card: its buttons are new ones
        opened p = maybe "" _.opened (Object.lookup p.producer v.producerVotes)
        vote why p = line [ "vote", p.producer ] p.producer why ""
      in
        [ list "votes" $
            needing (map (vote w.why.producerVote) voted.yes)
              <> [ lines st (map (vote w.why.producerVoted) voted.no) ]
        ]
          <> map (\p -> Tuple ("vote " <> opened p <> " " <> p.producer) (only st [ "vote", p.producer ] [ voteCard c p ])) (voted.yes <> voted.no)
          <> [ list "producers" [ listCard c ] ]
          <> map (\p -> alone [ "producer", p.producer ] (producerCard c p)) v.supply.producers
          <> map (\o -> alone (Part.offerThing o.producer o.offer) (offerCard c o)) v.supply.offers
          <> (if me == "" then [] else [ list "more" [ lines st [ line [ "propose" ] w.supply.propose "" "" ] ], alone [ "propose" ] (proposeCard c) ])
    Money ->
      let
        fund why = line [ "fund" ] w.fund.title why (w.amount v.money.commonFund)
      in
        [ list "waits" (needing (if waits Money then [ fund (if Parts.toShareOut v me then w.why.shareOut else w.why.vote) ] else []))
        , Tuple "me" (only st [] [ myAccount c ])
        , list "more"
            [ lines st
                ( (if admin then [ line [ "cash" ] w.cash.title "" "", line [ "between" ] w.between.title w.between.byReceiver "" ] else [])
                    <> (if waits Money then [] else [ fund "" ])
                    <> [ line [ "moves" ] w.past.title "" "" ]
                    <> (if admin then [ line [ "held" ] w.past.heldTitle "" "" ] else [])
                )
            ]
        ]
          <> (if admin then [ alone [ "cash" ] (cashCard c), alone [ "between" ] (betweenCard c), alone [ "held" ] (movedRows c _.cash reader Past.heldMovements) ] else [])
          <> [ alone [ "fund" ] (fundCard c), alone [ "moves" ] (movedRows c _.own reader Past.movements) ]
    Group ->
      let
        asker = if isNothing v.movedTo then askerCard st { members: v.members, namesakes: namesakes v st.names, admin } else []
        absent = Parts.absent v me
        proposals why = line [ "proposals" ] w.proposals.title why (show (Array.length v.proposals))
      in
        [ list "group" $ (if membersChoose v me then [ note w.account.chooseAdmin ] else []) <>
            needing
              ( (if Array.null asker || maybe false (\a -> Array.elem a.identity v.members) st.adding then [] else [ line [ "asker" ] w.adding.who w.why.asks "" ])
                  <> (if absent then [ line [ "absent" ] w.account.presentTitle "" "" ] else [])
                  <> (if deciding then [ proposals (w.parts.waiting (Parts.deciding v me)) ] else [])
              )
              <>
                [ lines st
                    ( [ line [ "members" ] w.members.title "" (show (Array.length v.members)) ]
                        <> (if deciding then [] else [ proposals (if Array.any _.othersDecide v.proposals then w.proposals.oneAboutYou else "") ])
                        <> (if Array.null v.notCounted then [] else [ line [ "notCounted" ] w.unproven.title "" (show (l.older.notCounted + Array.length v.notCounted)) ])
                        <> [ line [ "said" ] w.supply.saidGroup w.supply.saidGroupWhy (show (Array.length (Array.filter (\s -> s.about.t == "group") v.supply.statements))) ]
                        <> [ line [ "rules" ] w.rules.title "" "", line [ "group" ] w.group.title "" "", line [ "copy" ] w.kept.cardTitle "" "" ]
                    )
                ]
        ]
          <> map (alone [ "asker" ]) asker
          <> (if absent then [ alone [ "absent" ] absentCard ] else [])
          <> [ alone [ "members" ] (membersCard c), alone [ "proposals" ] (decisionsCard c) ]
          <> (if Array.null v.notCounted then [] else [ alone [ "notCounted" ] (notCountedCard c l.older.notCounted) ])
          <> [ alone [ "said" ] (card w.supply.saidGroup (statements c { t: "group", name: Nothing })) ]
          <> [ alone [ "rules" ] (Settings.rulesCard st v me), alone [ "group" ] groupCard, alone [ "copy" ] copyCard ]
    You ->
      let
        called' why = line [ "called" ] w.called.title why (fromMaybe "" (saysCalled v me))
      in
        [ list "you" $
            needing (if waits You && not askedByName then [ called' w.why.nameless ] else [])
              <>
                [ lines st
                    ( (if waits You || me == "" then [] else [ called' "" ])
                        <>
                          (if me == "" then [] else [ line [ "reach" ] w.reach.title "" (if Array.null (contactsOf v me) then "" else show (Array.length (contactsOf v me))) ])
                        <>
                          aboutOneself st
                        <> [ line [ "leave" ] w.group.leaveTitle w.group.leaveWhy "" ]
                    )
                ]
        ]
          <> (if me == "" || askedByName then [] else [ alone [ "called" ] calledCard ])
          <> (if me == "" then [] else [ alone [ "reach" ] (reachMe c) ])
          <>
            map (\t -> alone [ t.name ] (t.card unit)) (oneselfCards st)
          <> [ alone [ "leave" ] leaveCard ]

  -- the list of a part, and the things in it, can have the same name
  list name = Tuple ("list " <> name) <<< only st []
  -- joined by what no name can hold: one producer is not the offer of another
  alone thing one = Tuple (String.joinWith "\n" thing) (only st thing [ one ])
  titled title = case _ of
    [] -> []
    some -> [ HH.h2 [ cls "part" ] [ HH.text title ], lines st some ]
  needing = case _ of
    [] -> []
    some -> [ HH.div [ cls "needs" ] [ HH.h2 [ cls "part" ] [ HH.text w.parts.needsYou ], lines st some ] ]

  -- somebody who can be added now, from the link they sent
  waits p = Parts.waiting v st.talk.read me p > 0
  askedByName = nameAsked st v me
  deciding = Parts.deciding v me > 0

  -- the page speaks to who reads it, by name only to the others
  st = kept { names = Object.update (\own -> Just (if own == "me" then kept.words.members.you else own)) reader (seenBy reader kept.names) }
  v = l.view
  w = st.words
  name = called st.names
  me = actsAs reader l
  -- an admin of a group that waits signs that alone, whatever else holds
  admin' = Array.elem reader v.admins
  admin = isAdmin v me
  c = { st, view: v, me, admin, name, words: w, reader, group: l.group }

  stalled = HH.p [ cls "trouble" ]
    [ HH.text (w.account.stalled (w.amount (negate v.money.commonFund))) ]

  -- a slow server is not said to be gone while it is still being asked
  ownCard = card (if st.busy then w.kept.notYet else w.kept.title)
    ( [ note (w.kept.shown (Past.onDay w.code l.read))
      , note w.kept.goesOn
      ]
        <>
          ( if st.busy then []
            else if admin' then [ note w.kept.adminsNext ]
            else if Array.null v.admins then []
            else [ note (w.kept.talkTo (listed c v.admins)) ]
          )
        <> [ row ([ strong st Refresh w.group.readAgain ] <> if l.copied && Kept.whole l.base then [ button st SaveCopy w.kept.save ] else []) ]
    )

  -- the group as this server has it, waiting for its admins
  waitingCard there = card w.elsewhere.waitingTitle
    ( [ note (w.elsewhere.waits there.url)
      , note (maybe w.elsewhere.fromFile w.elsewhere.knownAt l.from)
      , note (w.elsewhere.signedUpTo (Past.onDay w.code there.signedUpTo) (Past.atTime w.code there.signedUpTo))
      , note (w.elsewhere.admins (listed c v.admins))
      , note
          ( (if Array.null there.said then w.elsewhere.noneSaid else w.elsewhere.haveSaid (listed c there.said))
              <> " "
              <> w.elsewhere.more there.needed
          )
      ]
        <> (if lacking then [ note (w.elsewhere.waitsWithout which) ] else [])
        <> (if isJust v.missing then keepThem else [])
        <>
          if not admin' then []
          else if Array.elem reader there.said then [ note w.elsewhere.youSaid ]
          else
            [ note w.elsewhere.youSign
            , slot if Array.null there.said then [ note w.elsewhere.firstSign ] else []
            , row [ strong st (ComeHere there.address) w.elsewhere.sign ]
            ]
    )

  -- a file with one's identity says that something was seen, and not what
  lacking = isJust v.missing || maybe false _.lacks l.question
  which = maybe "" (\gone -> w.elsewhere.which gone.count (Past.onDay w.code gone.since) (listed c gone.keys)) v.missing

  -- where it came and, if the person knew it somewhere else, from where; a
  -- vote may have moved it on since
  arrivedOn from came =
    let
      day = Past.onDay w.code came.at
      before = Array.find (_ /= came.url) (Array.fromFoldable from)
    in
      if came.url == st.server then [ note (maybe (w.elsewhere.came day) (w.elsewhere.cameFrom day) before) ]
      else [ note (w.elsewhere.cameThere came.url day) ] <> maybe [] (\url -> [ note (w.elsewhere.knownAt url) ]) before

  questionCard question = card w.elsewhere.questionTitle
    ( maybe [] (arrivedOn question.from) question.arrived
        <> (if goes then [] else [ note w.elsewhere.lacks, note w.lost.who ])
        <> (if goes && lacking then [ note (w.elsewhere.chosen which) ] else [])
        <> [ note (w.elsewhere.admins (listed c v.admins)) ]
        <> maybe [] (\them -> [ note (w.elsewhere.adminsThen (listed c them)) ]) question.knew
        <>
          ( let
              missing = Array.filter (\a -> not (Array.elem a v.admins)) (fromMaybe [] question.knew)
            in
              if Array.null missing then [] else [ note (w.elsewhere.gone (listed c missing)) ]
          )
        <> (if Array.null l.dropped then [] else [ note w.elsewhere.dropped, HH.ul [ cls "past" ] (Past.rowsOf (reading c) reader l.dropped) ])
        <> (if isJust v.missing then keepThem else [])
        <>
          [ note (if goes then w.elsewhere.nothingReplaced else w.elsewhere.nothingLost)
          , row ((if goes then [ button st GoThere w.elsewhere.goOn ] else []) <> [ strong st CloseGroup w.elsewhere.notThisOne ])
          ]
    )
    where
    goes = isJust question.key

  keepThem
    | l.copied && l.holding /= Nought = [ note w.elsewhere.stillHere, row [ button st SaveCopy w.kept.save ] ]
    | otherwise = []

  -- the only place that still has the group, or some of it, is not emptied with
  -- one press
  last = Kept.whole l.base && (l.own || st.unanswered || isJust v.missing)
  copyCard = card w.kept.cardTitle
    if l.copied && last && st.removingCopy then
      [ note w.kept.lastOne
      , row [ button st SaveCopy w.kept.save, danger st RemoveCopy w.kept.removeAnyway, button st (AskRemoveCopy false) w.kept.leaveIt ]
      ]
    else if l.copied then
      [ explain (if Kept.whole l.base then w.kept.hereWhole else w.kept.here) ]
        <> (if l.own || isJust v.movedTo then [] else [ note w.kept.inAFile, row [ button st (Open [ "group" ]) w.group.title ] ])
        <> [ row [ button st (if last then AskRemoveCopy true else RemoveCopy) w.kept.remove ] ]
    else
      -- there is nothing to keep until a server shows it
      [ note w.kept.none ] <> if l.own || st.unanswered then [] else [ row [ button st AllowCopy w.kept.allow ] ]

  lostCard gone = card (if gone.count == 0 then w.lost.keyTitle else w.lost.title)
    ( (if gone.count == 0 then [] else [ note (w.lost.missing gone.count (Past.onDay w.code gone.since)) ])
        <> (if Array.null gone.keys then [] else [ note (w.lost.keys (listed c gone.keys)) ])
        <> maybe [] (\s -> [ note ((if s.byAnother then w.server.anotherHadSigned else w.server.hadSigned) s.count (Past.onDay w.code s.at)) ]) gone.signed
        <> (if not l.copied || l.holding == Nought then [] else [ note (if l.holding == All then w.kept.hasMissing else w.kept.hasSome) ])
        <>
          [ note w.lost.who
          , note (if l.own then w.lost.kept else w.lost.notKept)
          , row
              ( maybe [] (\s -> [ button st (SaveProof s.proof) (if s.byAnother then w.server.saveSigned else w.server.saveProof) ]) gone.signed
                  <> (if not l.copied || l.holding == Nought then [] else [ strong st SaveCopy w.kept.save ])
              )
          ]
    )

  -- what it signs is said only when there is something to do about it
  serverCard s = case s.worth, s.key of
    "agreed", _ -> []
    "otherKey", Just key ->
      [ card w.server.title
          [ note (w.server.otherKey key)
          , if admin && not (Array.any (\p -> (_.key =<< p.change.mutation) == Just key) v.proposals) then row [ button st (Sign _.done.proposed (encodeJson { t: "propose", mutation: { t: "accept", key } })) w.server.accept ]
            else note w.server.adminsAccept
          ]
      ]
    _, _ -> [ card w.server.title [ note w.server.unsigned ] ]

  movedCard url = card w.moved.title
    [ note (w.moved.gone url)
    , note w.moved.takeIdentity
    , note w.moved.notThereYet
    , row [ movedLink w url l.group ]
    , if l.own then HH.text "" else row [ button st DownloadGroup w.moved.download ]
    ]

  welcomeCard = card w.welcome.title
    [ HH.p_ [ HH.text (w.welcome.youAreIn (groupCalled st.names l.group)) ]
    , HH.p_
        [ HH.text
            if not admin && not (Array.null v.admins) then w.welcome.giveCash (listed c v.admins)
            else w.welcome.lookAround
        ]
    ]
  adminHere = l.group <> " " <> me
  newAdminCard = card w.newAdmin.became
    [ HH.p_ [ HH.text w.newAdmin.can ]
    , note (w.settings.silentAfter (duration w v.rules.config.silence))
    , row [ button st (KnowAdmin adminHere) w.newAdmin.understood ]
    ]
  noMoreAdminCard = card w.newAdmin.ended
    [ HH.p_ [ HH.text w.newAdmin.stays ]
    , row [ button st (KnowNoAdmin adminHere) w.newAdmin.understood ]
    ]

  absentCard = card w.account.presentTitle
    [ note w.account.silent
    , slot if admin then [ note (w.settings.silentAfter (duration w v.rules.config.silence)) ] else []
    , row [ strong st (Sign _.done.present (encodeJson { t: "present" })) w.account.present ]
    ]

  -- an admin says the official one to everybody, and each can write their own
  groupName =
    HH.div_ ((if admin then
      [ slot (maybe [] (\now -> [ note (w.groups.nowCalled now) ]) v.supply.groupName)
      , row [ field st "group-name" w.groups.nameForAll
      , keyed [ "group-name" ] st (SignName "group-name" _.done.groupNamed "callGroup") w.groups.sayName
      ] ] else []) <> [ note w.groups.whoNames, ownName st (groupKey l.group) w.groups.name ])

  calledCard = card w.called.title
    [ case saysCalled v me of
        Just now -> HH.p_ [ HH.text (w.called.now now) ]
        Nothing -> note (w.called.letters (String.take 10 me))
    , row
        [ field st "own-name" w.called.name
        , (if waits You then strongKeyed else keyed) [ "own-name" ] st (SignName "own-name" _.done.called "callMe") w.called.save
        ]
    , note w.called.proves
    ]

  identifiers =
    if l.group == reader then
      [ note w.group.sameIdentifier, HH.code [ cls "mine" ] [ HH.text reader ], groupName ]
    else
      [ HH.code_ [ HH.text l.group ]
      , groupName
      ]

  groupCard = card w.group.title $
    [ slot (if isJust v.movedTo then [] else [ explain w.group.share ]) ] <> identifiers
      <>
        [ row $
            (if isJust v.movedTo then [] else [ button st (Copy _.done.groupCopied l.group) w.group.copyIdentifier ])
        ]
      <> [ slot download ]
      <> (if admin then [ move ] else [])

  leaveCard = card w.group.leaveTitle $ whatIAm
    <>
      ( if l.group == reader then []
        else [ note w.groups.yourIdentifier, HH.code [ cls "mine" ] [ HH.text reader ] ]
      )
    <> [ slot leaving ]

  -- what one is here, which the group's own list says of everybody; nothing
  -- while the page asks not to rely on the group yet
  whatIAm
    | not (Array.elem reader v.members) || isJust v.movedTo || isJust v.waiting || isJust l.question = []
    | v.admins == [ reader ] = [ HH.p_ [ HH.text w.group.youOnlyAdmin ] ]
    | admin' = [ HH.p_ [ HH.text w.group.youAdmin ] ]
    | otherwise = [ HH.p_ [ HH.text (w.group.youMember (String.joinWith ", " (map name v.admins))) ] ]

  leaving =
    offered (May.leave v me)
      ( case st.leaving of
          Just going ->
            -- what was read stays as it was read, and is not said to be so still
            [ slot if stale going then [ note w.group.leavingStale ] else []
            , note
                if going.account > 0.0 then w.group.leaving (w.amount going.account)
                else w.group.leavingNothing
            ]
              -- it is more than the account says now
              <> (let back = going.account - at me v.money.accounts in if back > 0.0 && not (stale going) then [ note (w.group.leavingBack (w.amount back)) ] else [])
              <> (if going.cash > 0.0 then [ note (w.group.leavingCash (w.amount going.cash)) ] else [])
              <> (if going.cash < 0.0 then [ note (w.group.leavingOwed (w.amount (negate going.cash))) ] else [])
              <> (if Array.null going.purchases then [] else [ note (w.group.leavingPurchases (String.joinWith ", " going.purchases)) ])
              <>
                ( if Array.null going.pledged then []
                  else
                    [ note (w.group.leavingPledged (String.joinWith ", " (map (\pledge -> pledge.purchase <> " " <> w.amount pledge.amount) going.pledged)))
                    , note (w.group.leavingPledgedHow (String.joinWith ", " (Array.nub (map name (buyersOf going.pledged)))))
                    , row [ button st (GoTo Purchases) (Parts.heading w Purchases) ]
                    ]
                )
              <>
                map note (proposalsOf c me)
              <>
                ( case Array.filter (\k -> Array.any (\o -> o.author == me) k.opinions) (fromMaybe [] v.supply.written) of
                    [] -> []
                    some -> [ note (w.group.leavingOpinions (String.joinWith ", " (map (producerCalled v <<< _.producer) some))) ]
                )
              <>
                [ note w.group.leavingAfter
                , row
                    -- nobody says yes to figures that are no longer so
                    [ if stale going then strong st (Leaving (Just (departure v me))) w.group.leavingReread else danger st (LeaveNow going) w.group.leaveNow
                    , button st (Leaving Nothing) w.group.stay
                    ]
                ]
          Nothing ->
            [ note w.group.leaveFirst
            , slot case (departure v me).purchases of
                [] -> []
                names -> [ note (w.group.leavingPurchases (String.joinWith ", " names)) ]
            , row [ danger st (Leaving (Just (departure v me))) w.group.leave ]
            ]
      )
      <> instead w [ May.leave v me ]

  stale going = departure v me /= going

  buyersOf pledged = Array.mapMaybe (\pledge -> _.referente <$> Array.find (\p -> p.purchase == pledge.purchase) v.money.purchases) pledged

  -- A moved group is downloaded from the card that says where it went
  download =
    if isJust v.movedTo then []
    -- while the server does not answer, the browser's own copy is offered above
    else if l.own then []
    else [ row [ button st DownloadGroup w.moved.download ], note w.moved.downloadNote ]

  move = folded w.moved.moveTitle case st.moving of
    Nothing ->
      [ slot if Array.any (\p -> map _.t p.change.mutation == Just "move") v.proposals then [ note w.moved.already, row [ button st (Open [ "proposals" ]) w.proposals.title ] ] else []
      , field st "move" w.moved.address
      , row [ keyed [ "move" ] st AskMove w.moved.propose ]
      ]
    Just there ->
      [ note (w.moved.before there.url) ]
        <> case there.key of
          Just key -> [ note (w.moved.theirKey key) ]
          Nothing -> [ note (w.server.keyNotKnown there.url), field st "move-key" w.server.itsKey ]
        <> [ row [ strong st (MoveNow there) w.moved.confirm, button st NotMove w.moved.notNow ] ]

-- | The copy of a group whose server does not show it, or not to this member:
-- | often the last there is, so it is removed only after asking.
heldHere :: forall m. State -> Array (Html m)
heldHere st = st.held # maybe [] \t ->
  if st.removingCopy then
    [ note w.lastOne
    , row [ button st SaveCopy w.save, danger st RemoveCopy w.removeAnyway, button st (AskRemoveCopy false) w.leaveIt ]
    ]
  else
    [ note (w.held (Past.onDay st.words.code t))
    , row [ button st SaveCopy w.save, button st (AskRemoveCopy true) w.remove ]
    ]
  where
  w = st.words.kept

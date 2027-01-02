-- | What the page knows, what a person can do on it, and what every card's
-- | buttons are done with: saying and failing, reading again, signing.
module Reactivegas.Page.State
  ( Action(..)
  , Adding
  , Founding
  , Handler
  , Joining
  , Overdrawn
  , Periods
  , State
  , atHome
  , besides
  , canStart
  , firstly
  , paged
  , starting
  , startSteps
  , chooseGroup
  , chooseLanguage
  , clearPasswords
  , busily
  , complain
  , copy
  , failed
  , forgetPasswords
  , forgetSent
  , fresh
  , goTo
  , partKey
  , priceKey
  , heard
  , inView
  , input
  , keep
  , keepSteps
  , ownKey
  , learnNames
  , noticeWords
  , keptAs
  , look
  , lookForFounding
  , madeBefore
  , lookForCopy
  , lookForStandings
  , money
  , notice
  , ofOwner
  , onlyReading
  , openHelp
  , passOn
  , readAgain
  , readForAi
  , refresh
  , stillIn
  , reload
  , rename
  , renaming
  , say
  , founder
  , identityOf
  , forgetWritten
  , givenYes
  , inRequest
  , keepWritten
  , ofNewGroup
  , setAside
  , screenOf
  , showing
  , speakAsChosen
  , signers
  , waitingFor
  , toFoundWith
  , sign
  , signAmount
  , signAmountShown
  , signShown
  , signUnless
  , signName
  , tellName
  , signWritten
  , signWrittenIf
  , start
  , prepare
  , Owner
  , OwnerAct(..)
  , OwnersServer
  , stored
  , synced
  , settle
  , told
  , working
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify)
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Foldable (foldMap, for_, maximum, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Halogen as H
import Halogen.Subscription as HS
import Reactivegas.Alerts as Alerts
import Reactivegas.Assistant (Step, alike)
import Reactivegas.Assistant.Asking as Asking
import Reactivegas.Browser as Browser
import Reactivegas.Carry as Carry
import Reactivegas.Groups (Standing(..))
import Reactivegas.Groups as Groups
import Reactivegas.Home (Entry, Home)
import Reactivegas.Home as Home
import Reactivegas.Invitation (Shared(..))
import Reactivegas.Invitation as Invitation
import Reactivegas.Kept as Kept
import Reactivegas.Languages (speaking)
import Reactivegas.Memory as Memory
import Reactivegas.Model (Departure, Good, Line, Names, Offered, Purchase, Settled, Target, departure, groupCalled, groupKey, invitedTo, learned, readAmount, cameAs, seenBy)
import Reactivegas.Moving as Moving
import Reactivegas.Manual as Manual
import Reactivegas.Page.Part (Part(..))
import Reactivegas.Page.Part as Part
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (Loaded, Stopped(..))
import Reactivegas.Server as Server
import Reactivegas.Tell as Tell
import Reactivegas.Still (Still)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))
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
  -- | The server said that this page is older than it is: it takes nothing from
  -- | it until another is open
  , aged :: Boolean
  -- | When this browser last read the group that no longer lets one in, if it
  -- | keeps a copy
  , held :: Maybe Number
  , removingCopy :: Boolean
  -- | Whether the page was opened by the link of a group that moved here
  , following :: Boolean
  -- | How many looks for news have begun, and the last of them that had begun
  -- | when the server was last heard: one that gives up later says nothing
  , looks :: Int
  , heard :: Int
  -- | The part of the group's page in view, and what is open in it
  , part :: Part
  , thing :: Part.Thing
  -- | The server says this person does not read the group in view
  , outside :: Boolean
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
  -- | What is known of how the person comes into the group in view
  , joining :: Maybe Joining
  -- | Asked to join once with no name, and told: the next press goes on
  , nameless :: Boolean

  -- | Where one was told of being an admin, by group and identity
  , knownAdmin :: Array String
  -- where this browser has seen the reader be an admin, told so or not
  , seenAdmin :: Array String
  -- | Groups one is in no more and has taken off one's list
  , putAway :: Array String
  -- | The request link last opened, to add who it is about
  , asked :: Maybe Invitation.Request
  -- | A link that could not be passed on: it is shown, to be selected
  , shown :: Maybe String
  , overdrawn :: Maybe Overdrawn
  -- The language of the page, and what it last has to say, in any language
  , words :: Words
  , trouble :: Maybe (Words -> String)
  -- | Asked to leave: what the page said happens, and waits for the answer to.
  -- | It stays what was read while the group goes on changing
  , leaving :: Maybe Departure
  -- | What the periods chosen for a group's rules leave to approve an election
  , electionTime :: Maybe { asked :: Periods, seconds :: Number }
  -- | The same for the rules in force, asked when they are read
  , rulesTime :: Maybe { asked :: Periods, seconds :: Number }
  , said :: Maybe (Words -> String)
  -- | What is said of a copy, or of a link sent. It comes a moment after the
  -- | press, so it stands where it moves nothing
  , noted :: Maybe { refused :: Boolean, what :: Words -> String }
  , founding :: Maybe Founding
  -- | How many times it was asked whether a group can be founded
  , foundingAsks :: Int
  -- | The page of whoever runs the server, when it is the one in view
  , owner :: Maybe Owner
  -- | A new identity was made here, and how to keep it is not chosen yet
  , choosing :: Boolean
  -- | Nothing until the server says
  , copied :: Maybe Boolean
  , busy :: Boolean
  -- a short link is being opened
  , linking :: Boolean
  -- its server did not answer: it is still in the address, to be tried again
  , unopened :: Boolean
  -- | How many times it was busy, and whether what it does now only reads
  , task :: Int
  , reading :: Boolean
  -- The group being read for the first time, when that is taking long
  , opening :: Maybe String
  -- The email could not be copied: it is shown, to be selected
  , uncopied :: Boolean
  , inputs :: Object String
  , chosen :: Maybe String
  , chosenGroup :: Maybe String
  -- | The offers being written, by the producer each is of
  , drafts :: Object Offered
  -- | What each order being written costs, by its fields, with the lines it is
  -- | the cost of: of other lines it says nothing
  , costs :: Object { lines :: Array Line, cost :: Number }
  -- | The group whose quantities are among the fields
  , boxes :: Maybe String
  -- | What to tell an AI that reads a price list, once the server gave it
  , forAi :: Maybe String
  -- | The same for an order
  , assistantHow :: Maybe String
  -- | What an assistant prepared for this person to sign in the group in view
  , steps :: Array Step
  -- | One of them is done with, and the next is to be shown
  , onward :: Boolean
  -- | The assistant this person brought with their key, the models of the one
  -- | being brought, and the talk with it about the group in view
  , own :: Maybe Asking.Own
  , ownModels :: Array Asking.Model
  , chat :: Array Asking.Line
  -- | How much of what was written about each purchase this browser has shown,
  -- | in which group; and of the one that is open, how much it had when it was
  -- | opened
  , talk :: { group :: Maybe String, read :: Object Int, opened :: Maybe { key :: String, from :: Int } }
  -- | The page of the help that is open, and its pages in the languages read
  , help :: Maybe String
  , manual :: Object (Array Manual.Leaf)
  -- | The pages of the help could not be read, the last time they were asked for
  , manualUnread :: Boolean
  -- | Without the sentences that only explain
  , lean :: Boolean
  -- | Whether this browser is told when something waits, and if not why, once
  -- | the browser said it: see Reactivegas.Alerts
  , alerts :: Maybe String
  -- | Whom the server was last asked to tell here
  , toldAs :: Array String
  }

-- | How a group is created on this server: by anybody, or by those who asked
-- | at an address and were allowed; and the identity that would found it.
-- | `manages` is for who runs the server, in the browser they do it from: they
-- | have nobody to ask.
type Founding = { contact :: Maybe String, allowed :: Boolean, founder :: Entry, manages :: Boolean }

-- | The owner's page: who asks for a group, if a link said it; what the server
-- | says of its owner; whether this browser spoke with that key before; and who
-- | was allowed, once the server said it.
type Owner =
  { asks :: Maybe String
  , server :: OwnersServer
  , here :: Boolean
  , allowed :: Maybe (Array { identifier :: String, group :: Maybe String })
  }

-- | The key that speaks for the owner, whether a PIN is taken or too many wrong
-- | ones were tried, and whether groups are given on request at all.
type OwnersServer = { key :: Maybe String, open :: Boolean, worn :: Boolean, onRequest :: Boolean }

data OwnerAct
  = TakeOver
  | Allow String
  -- | Allow this identity of one's own, and start its group
  | StartOwn String
  | AllowWritten
  | Disallow String
  | ShowAllowed
  | NotNow

-- | Somebody who asks to be added, with the first event their request brings,
-- | and what their introduction shows.
type Adding =
  { identity :: String
  , event :: Maybe Json
  , shown :: Words -> String
  , name :: Maybe String
  -- | The name a link gives them, which proves nothing
  , claimed :: Maybe String
  -- | Whether they were seen out of the group since
  , out :: Boolean
  }

-- | The group's name and who invites, as the invitation said them, their
-- | identifier until the group has been opened, and the name the person wrote
-- | when they asked to be added.
-- | `passed` is whether a share menu took the request; `copied`, whether it was
-- | copied, which sends nothing.
type Joining = { name :: Maybe String, by :: Maybe String, from :: Maybe String, who :: Maybe String, passed :: Maybe Boolean, copied :: Maybe Boolean }

-- | Cash about to be recorded past what the admin who hands it over holds.
type Overdrawn = { from :: String, amount :: Number, held :: Number }

data Action
  = Start
  | Type String String
  -- | Work out what each part came to, from what each good really cost
  | PartsFrom Purchase
  -- | Write these in their fields
  | Fill (Array (Tuple String String))
  | CreateIdentity
  -- | Go on with a new identity kept only here
  | OnlyHere
  -- | Show this question of those a group is started with, or none
  | StartStep String
  -- | Go on to the next question, if this one is answered
  | NextQuestion
  | AskToJoin
  -- | Send somebody an invitation to the group in view
  | Invite
  -- | Ask to be added under the name written, and pass the request on
  | Join
  -- | Pass on the link of a request to be added
  | PassRequest Invitation.Request
  -- | The address has another link, in a page that was open already
  | Linked
  -- | The browser went back or forward to another screen
  | Travelled
  | LookAgain
  | OwnerDoes OwnerAct
  | OpenGroup String
  -- | Open the link pasted on the first page
  | OpenLink
  | TryLink
  | LeaveLink
  | KnowAdmin String
  -- | Take a group one is in no more off one's list, or put it back
  | PutAway Boolean String
  | KnowNoAdmin String
  | CopyRequest String
  | CloseGroup
  | Refresh
  | OpenNewest
  -- | Look for news; true when time alone may have changed what is shown
  | Notice Boolean
  | GoTo Part
  -- | The same, to one thing of it, with these written in its fields
  | Begin Part Part.Thing (Array (Tuple String String))
  -- | Open one thing of the part in view, alone on the screen
  | Open Part.Thing

  -- | Back to what it was opened from
  | Outward
  -- | Do this, and if it was done show this thing
  | ThenOpen Part.Thing Action
  -- | Take away what is said
  | Hush
  | SaveProof Json
  | NameMember String
  | UseOfficialName String
  | OfficialNames Boolean
  -- | Say to the group the name written in a field
  | SignName String (Words -> String) String
  | CreateGroup
  -- | Pass on the request of an identity that came here without it
  | AskAgain
  | AskAdd
  | ConfirmAdd
  | NotAdd
  -- | What is missing before anything can be signed
  | Unwritten (Words -> String)
  | Speak String
  -- | Open the help at this page of it, follow a link in it, and leave it
  | OpenHelp String
  | FollowHelp (Effect String)
  | CloseHelp
  -- | Show the sentences that explain, or not
  | Explained Boolean
  -- | Be told on this device when something waits, or no more
  | StartTelling
  | StopTelling
  | Leaving (Maybe Departure)
  | LeaveNow Departure
  | FileChosen
  | Sign (Words -> String) Json
  | SignAmount (Number -> Words -> String) (Number -> Json) String
  | AskVote Still String Target
  -- | Sign this, and when it is done empty these fields
  | SignWritten (Array String) (Words -> String) Json
  | SignWrittenIf Still (Array String) (Words -> String) Json
  -- | So much of a good, in an order or a request: its fields, the goods, what
  -- | they started from, and what was written
  | Quantity String (Array Good) (Array Line) (Object String)
  -- | One's order in this purchase, and the pledge for it if asked
  | Order Purchase Boolean
  -- | The order the fields say, with its money: over the order that was there
  -- | when the button was drawn, for the amount the button said
  | OrderPledging Purchase { standing :: Array Line, cost :: Maybe Number, none :: Boolean }
  -- | Read the pasted answer as an offer of this producer
  | ReadOffer String
  -- | Copy the group for an assistant, with the names of the members or not
  | TellAssistant Boolean
  -- | Read its pasted answer as things to sign: nothing is signed
  | ReadAnswer
  -- | Show where the first of them is done, with its form filled
  | ShowStep
  -- | Do without one, or without all of them
  | LeaveStep Step
  | LeaveSteps
  -- | Bring one's own assistant: see what its key opens, then keep it here, to be
  -- | told the names or not
  | CheckOwn
  | KeepOwn Boolean
  | ForgetOwn
  | AskOwn
  | ForgetTalk
  | AddGood String
  | RemoveGood String String
  | NoDraft String
  | SignOffer String
  | Pay Purchase Settled
  -- | Sign only if the group still says what the button showed
  | SignShown Still (Words -> String) Json
  | SignAmountShown Still (Number -> Words -> String) (Number -> Json) String
  -- | Do this, and say how the vote on this producer ended, if it has
  | ThenTell String Action
  | Collect String Number
  | CollectAnyway Overdrawn
  | NotCollect
  | NewKey
  -- | Save to a file the copy this browser keeps, take it away, keep one again
  | SaveCopy
  | AskRemoveCopy Boolean
  | RemoveCopy
  -- More of what the disk has of the past
  | Earlier
  | AllowCopy
  | DownloadGroup
  | AskMove
  | MoveNow Moving.Place
  | NotMove
  | StartFromFile
  -- | Sign, as an admin, that the group goes on at this server, at the
  -- | address it waits at
  | ComeHere String
  -- | Go on with a group that is not simply the one the person knew
  | GoThere
  | SuggestPassword
  -- | Open one of the lines about one's identity
  | Keeping String
  | SaveFile
  | LeaveCopy
  | DeleteCopy
  | OpenCopy
  | OpenFile
  | Copy (Words -> String) String
  -- | Propose other rules, if those the form started from are still in force
  | ProposeRules Still Json

-- | The two periods of a group's rules, in seconds
type Periods = { silence :: Number, wait :: Number }

-- | What every page needs, whoever opens it.
prepare :: forall o m. MonadAff m => Handler o m
prepare = do
  speakAsChosen
  liftEffect Browser.keepCursor
  liftEffect Browser.enterPresses
  { emitter, listener } <- liftEffect HS.create
  _ <- H.subscribe emitter
  liftEffect (Browser.whileSeen (HS.notify listener <<< Notice))
  liftEffect (Browser.onAddress (HS.notify listener Linked))
  liftEffect (Browser.onTravel (HS.notify listener Travelled))
  server <- liftEffect Browser.origin
  -- Whoever reads what is kept here writes it again: the names come first
  names <- stored "names"
  H.modify_ _ { server = server, names = fromMaybe Object.empty names }
  void $ H.fork do
    now <- liftAff Alerts.standing
    H.modify_ \st -> st { alerts = st.alerts <|> Just now }

-- | The page as it is opened.
start :: forall o m. MonadAff m => Handler o m
start = do
  prepare
  knownAdmin <- stored "admin-told"
  seenAdmin <- stored "admin-seen"
  putAway <- stored "put-away"
  kept <- liftEffect (Browser.load "group")
  named <- liftEffect Browser.addressGroup
  following <- liftEffect Browser.addressMoved
  -- A link cut in the middle of the group names none
  left <- liftEffect Browser.leftAt
  view <- liftEffect Browser.addressView
  let
    group =
      if isJust (Invitation.read ("#group=" <> named)) then Just named
      -- the list of the groups was left, and is what one comes back to
      else if isJust left then Nothing
      else kept
  let
    screen = Manual.unframed <<< _.screen <$> left
    -- a link, or a bookmark, says what to open as well
    at = maybe (if group == Just named then Part.called view else Nothing) (Part.called <<< _.screen) screen
  H.modify_ \s -> s { following = following, group = group, part = maybe s.part _.part at, thing = maybe [] _.thing at, knownAdmin = fromMaybe [] knownAdmin, seenAdmin = fromMaybe [] seenAdmin, putAway = fromMaybe [] putAway }
  lean <- liftEffect (Browser.load "lean")
  H.modify_ \s -> s { lean = lean == Just "1", help = s.help <|> (_.help =<< screen) }
  choosing <- isJust <$> liftEffect (Browser.load "choosing")
  -- what was written in a request for a group, and not yet answered
  letter <- stored "letter"
  H.modify_ \s -> s { choosing = choosing, inputs = Object.union (fromMaybe Object.empty letter) s.inputs }
  home <- reload
  -- a creation was tried and not heard of: the group may be there, and the list
  -- of one's groups is shown before the questions. The answers stay
  trying <- liftEffect Home.founders
  when (Array.any (\f -> Array.any (\e -> e.identity == f.identity) home.entries) (Array.take 1 trying)) $
    H.modify_ \s -> s { inputs = Object.delete "start step" s.inputs }
  showing Browser.Here
  H.gets _.help >>= traverse_ openHelp
  from <- H.get
  during true do
    meanwhile
    synced
    -- the page could be used since then
    refreshFrom from
    -- what the group on show says of the server is enough
    own <- maybe false _.own <$> H.gets _.loaded
    when own (H.modify_ _ { trouble = Nothing })
    look
    readForAi

chooseLanguage :: forall o m. MonadAff m => String -> Handler o m
chooseLanguage code = do
  liftEffect (Browser.save "language" code)
  speak (speaking code)
  H.gets _.help >>= traverse_ openHelp

-- | Open the help at this page. Its pages are fetched once in each language, and
-- | the browser keeps them with the page.
openHelp :: forall o m. MonadAff m => String -> Handler o m
openHelp at = do
  H.modify_ _ { help = Just at }
  liftEffect (Browser.toSection (Manual.section at))
  { words, manual } <- H.get
  unless (Object.member words.code manual) do
    H.modify_ _ { manualUnread = false }
    liftAff (request (Browser.get ("/help/" <> words.code <> ".json"))) >>= \read -> case read of
      Left t -> H.modify_ _ { manualUnread = true } *> failed t
      Right text -> case Manual.leaves text of
        Nothing -> H.modify_ _ { manualUnread = true } *> complain _.help.unread
        Just pages -> do
          H.modify_ \s -> s { manual = Object.insert words.code pages s.manual, manualUnread = false }
          still <- H.gets _.help
          when (still == Just at) (liftEffect (Browser.toSection (Manual.section at)))

-- | Where the buyer writes what a member's part came to.
partKey :: String -> String -> String
partKey purchase member = "part-" <> purchase <> "-" <> member

-- | The field for what a good really cost in a purchase.
priceKey :: String -> String -> String
priceKey purchase code = "price-" <> purchase <> "-" <> code

ofClosing :: String -> Boolean
ofClosing key = isJust (String.stripPrefix (String.Pattern "part-") key)

goTo :: forall o m. MonadAff m => Part -> Part.Thing -> Handler o m
goTo part thing = do
  before <- H.get
  -- what was written there is not left in the page
  when (before.part /= part || before.thing /= thing) do
    forgetPasswords
    -- nor are the figures of a closing: it starts with none, however one comes.
    -- What leaving would do is asked again too: it may have changed meanwhile
    H.modify_ \s -> s { inputs = Object.filterKeys (not <<< ofClosing) s.inputs, leaving = Nothing }
  H.modify_ _ { part = part, thing = thing }
  liftEffect (Browser.toTop (if before.part == part then opened before.thing else "") (opened thing))
  -- what others have done meanwhile is looked for now: somebody may have come
  -- here because they were told of it. Not when the page itself stays where it
  -- is: reading the group again would ask for another look, without end
  when (before.part /= part || before.thing /= thing) (liftEffect Browser.atOnce)
  where
  opened = String.joinWith "/"

-- | What an AI is told to read offers with, or to prepare an order. Copying is
-- | allowed only straight from a press, so it is fetched as soon as the producers,
-- | or the purchases, are in view.
readForAi :: forall o m. MonadAff m => Handler o m
readForAi = do
  st <- H.get
  when (st.part == Producers && isNothing st.forAi) $ fetched "/offer-for-ai.txt" \text -> _ { forAi = Just text }
  when (st.part == Assistant && isNothing st.own) $ stored ownKey >>= \own -> H.modify_ _ { own = own }
  when (st.part == Assistant && isNothing st.assistantHow) $ fetched "/assistant.txt" \text -> _ { assistantHow = Just text }
  where
  fetched file with = liftAff (request (Browser.get file)) >>= either (const (pure unit)) (H.modify_ <<< with)

-- | Passwords do not stay in the page.
clearPasswords :: forall o m. Handler o m
clearPasswords = H.modify_ \s -> s
  { inputs = Array.foldr Object.delete s.inputs [ "suggested", "identity-password", "identity-again", "open-password", "file-password", "owner-password", "shown identity-password", "shown identity-again", "shown open-password", "shown file-password", "shown owner-password" ] }

-- | Nor when one goes elsewhere, and what could be done with them is shut.
forgetPasswords :: forall o m. Handler o m
forgetPasswords = do
  clearPasswords
  H.modify_ \s -> s { inputs = Object.delete "keeping" s.inputs }

-- | What a person asks for who wants to see what the server has now.
readAgain :: forall o m. MonadAff m => Handler o m
readAgain = onlyReading do
  synced
  refresh
  look

-- | Sign what takes the amount written in this field.
signAmount :: forall o m. MonadAff m => (Number -> Words -> String) -> (Number -> Json) -> String -> Handler o m
signAmount done make key = do
  text <- input key
  whose <- input "cash-member"
  case readAmount text of
    _ | key == "cash" && whose == "" -> complain _.problem.whoseCash
    Nothing -> complain _.problem.amount
    Just v -> do
      H.modify_ \s -> s { inputs = Object.delete key s.inputs }
      sign (done v) (make v)
      after <- H.gets _.trouble
      -- nobody is still chosen for the cash of the next one
      when (key == "cash" && isNothing after) $ H.modify_ \s -> s { inputs = Object.delete "cash-member" s.inputs }

signAmountShown :: forall o m. MonadAff m => Still -> (Number -> Words -> String) -> (Number -> Json) -> String -> Handler o m
signAmountShown still done make key = do
  text <- input key
  case readAmount text of
    Nothing -> complain _.problem.amount
    Just v -> do
      H.modify_ \s -> s { inputs = Object.delete key s.inputs }
      signShown still (done v) (make v)

-- | Say to the group the name in this field: one's own, or the group's.
signName :: forall o m. MonadAff m => String -> (Words -> String) -> String -> Handler o m
signName key done event = do
  name <- String.trim <$> input key
  if name == "" then complain _.refusals.nameMissing
  else signWritten [ key ] done (money (encodeJson { t: event, name }))

-- | Tell the group the name somebody gave to be recognised by: when they asked
-- | to join, or invited somebody. The form said that everybody will see it. If it
-- | cannot be signed now nothing is made of it: the page goes on asking for it.
tellName :: forall o m. MonadAff m => String -> Handler o m
tellName name = do
  before <- H.gets \s -> { trouble: s.trouble, said: s.said, noted: s.noted, shown: s.shown }
  sign (const "") (money (encodeJson { t: "callMe", name }))
  H.modify_ _ { trouble = before.trouble, said = before.said, noted = before.noted, shown = before.shown }

-- | Sign what these fields say. Done, they are emptied for the next one; what is
-- | refused stays, to be changed, and so does what was typed meanwhile.
signWritten :: forall o m. MonadAff m => Array String -> (Words -> String) -> Json -> Handler o m
signWritten = signWrittenIf (const Nothing)

-- | The same, if the group still says what one saw.
signWrittenIf :: forall o m. MonadAff m => Still -> Array String -> (Words -> String) -> Json -> Handler o m
signWrittenIf still keys done payload = do
  before <- H.gets _.inputs
  signShown still done payload
  after <- H.get
  let same key = Object.lookup key before == Object.lookup key after.inputs
  when (isNothing after.trouble) $
    H.modify_ \s -> s { inputs = Array.foldl (flip Object.delete) s.inputs (Array.filter same keys) }

copy :: forall o m. MonadAff m => (Words -> String) -> String -> Handler o m
copy what text = do
  done <- liftAff (Browser.copy text)
  H.modify_ _ { trouble = Nothing, said = Nothing, uncopied = not done }
  if done then note what
  else H.modify_ _ { noted = Just { refused: true, what: _.problem.cannotCopy } }

type Handler o m = H.HalogenM State Action () o m Unit

-- | Pass on a link of this page, with these words before it, and say how it
-- | left, if it did. To be done straight from a press: browsers give
-- | their share menu and their clipboard only soon after one, so the link is
-- | made short only if the server answers at once.
passOn :: forall o m. MonadAff m => String -> (String -> String) -> H.HalogenM State Action () o m Invitation.Shared
passOn text link = do
  address <- liftEffect Browser.pageAddress
  H.modify_ _ { shown = Nothing }
  url <- liftAff (Invitation.shorten (link (fromMaybe address (Array.head (String.split (String.Pattern "#") address)))))
  how <- liftAff (Invitation.share text url)
  case how of
    SentByMenu -> note _.invite.sent
    MenuClosed -> pure unit
    Copied -> do
      -- a short one can be read, and written by hand
      when (String.length url < 120) $ H.modify_ _ { shown = Just url }
      note _.invite.copied
    ToSelect -> do
      H.modify_ _ { shown = Just url }
      note _.invite.select
  pure how

-- | Read the group again, then do this on it.
fresh :: forall o m. MonadAff m => (Loaded -> Handler o m) -> Handler o m
fresh go = working do
  st <- H.get
  inView >>= traverse_ \entry -> liftAff (Server.signIn st.home.secrets entry >>>= Server.see) >>= case _ of
    Left t -> unsigned t
    Right l -> do
      H.modify_ _ { loaded = Just l }
      learnNames l
      -- What it shows is judged only on a group that lost no action
      if isJust l.view.missing then complain _.lost.nothingSigned else go l

-- | Every button that signs for something it showed goes through here: the
-- | group is read again, and nothing is signed unless it still says that.
signShown :: forall o m. MonadAff m => Still -> (Words -> String) -> Json -> Handler o m
signShown still done payload = fresh \_ -> signUnless (still <<< _.view) done payload

stored :: forall a o m. DecodeJson a => MonadAff m => String -> H.HalogenM State Action () o m (Maybe a)
stored key = do
  text <- liftEffect (Browser.load key)
  pure (text >>= (hush <<< parsed))

keep :: forall o m. MonadAff m => String -> Json -> Handler o m
keep key = liftEffect <<< Browser.save key <<< stringify

-- | What an assistant prepared is kept on this device until it is signed or left
-- | out: the page may be closed in between.
keepSteps :: forall o m. MonadAff m => String -> Handler o m
keepSteps group = H.gets _.steps >>= \steps ->
  if Array.null steps then liftEffect (Browser.remove (stepsKey group)) else keep (stepsKey group) (encodeJson steps)

-- | What was signed is prepared no more, whoever wrote it in the end.
settledStep :: forall o m. MonadAff m => String -> Json -> Handler o m
settledStep group payload = do
  steps <- H.gets _.steps
  for_ (Array.findIndex (\s -> alike s.payload payload) steps) \n -> do
    H.modify_ _ { steps = fromMaybe steps (Array.deleteAt n steps), onward = true }
    keepSteps group

-- | Whose assistant this person brought, on this device alone.
ownKey :: String
ownKey = "own assistant"

stepsKey :: String -> String
stepsKey = ("to sign:" <> _)

rename :: forall o m. MonadAff m => String -> String -> Handler o m
rename i name = do
  renaming (Object.insert i name)

-- | Change the names kept here. The official ones of the group in view are
-- | looked up again beside them.
renaming :: forall o m. MonadAff m => (Names -> Names) -> Handler o m
renaming change = do
  H.modify_ \s ->
    let
      names = change s.names
    in
      s { names = maybe names (\l -> learned l.group l.view names) s.loaded }
  H.gets _.names >>= keep "names" <<< encodeJson
  noticeWords

-- | Keep the names a group just read says, and that the reader is an admin of
-- | it: who is no more is told, whether or not they had read that they were.
learnNames :: forall o m. MonadAff m => Loaded -> Handler o m
learnNames l = do
  names <- H.gets _.names
  -- who came by an invitation in an earlier version has its name as their own
  called <- H.gets (_.joining >=> _.name)
  let next = learned l.group l.view (invitedTo l.group called names)
  when (next /= names) do
    H.modify_ _ { names = next }
    keep "names" (encodeJson next)
  st <- H.get
  for_ (_.identity <$> Home.entryOf st.server l.group st.home) \me -> do
    let here = l.group <> " " <> me
    when (Array.elem me l.view.admins && not (Array.elem here st.seenAdmin)) do
      let seen = Array.snoc st.seenAdmin here
      H.modify_ _ { seenAdmin = seen }
      keep "admin-seen" (encodeJson seen)

-- | Call somebody as they were called when they came, until they or this reader
-- | say another name. Who is already here by that name is told apart.
heard :: forall o m. MonadAff m => String -> String -> Handler o m
heard i name = do
  H.modify_ \s ->
    let
      names = cameAs i name s.names
    in
      s { names = maybe names (\l -> learned l.group l.view names) s.loaded }
  H.gets _.names >>= keep "names" <<< encodeJson

-- | A person reads their own identifiers as "me".
myself :: forall o m. MonadAff m => String -> Handler o m
myself i = H.gets _.names >>= \names -> unless (Object.member i names) (rename i "me")

input :: forall o m. String -> H.HalogenM State Action () o m String
input key = fromMaybe "" <<< Object.lookup key <$> H.gets _.inputs

-- | The language chosen here, or the browser's own.
speakAsChosen :: forall o m. MonadAff m => Handler o m
speakAsChosen = do
  chosen <- liftEffect (Browser.load "language")
  browsers <- liftEffect Browser.language
  speak (speaking (fromMaybe browsers chosen))

speak :: forall o m. MonadAff m => Words -> Handler o m
speak words = do
  liftEffect (Browser.setLanguage words.code)
  H.modify_ _ { words = words }
  noticeWords

-- | Keep what is said on this device when something waits, as the reader calls
-- | their groups.
noticeWords :: forall o m. MonadAff m => Handler o m
noticeWords = H.get >>= \st -> when (st.alerts == Just "on") do
  let
    called = Array.mapMaybe (\e -> Tuple e.group <<< st.words.alerts.waitsIn <$> (if Object.member (groupKey e.group) st.names then Just (groupCalled st.names e.group) else Nothing)) st.home.entries
  liftEffect (Alerts.remember { groups: Object.fromFoldable called, other: st.words.alerts.waits })

-- | The same of something to be signed: with no answer, nothing was.
unsigned :: forall o m. Trouble -> Handler o m
unsigned t = if Server.unreachable t then complain _.refusals.nothingRecorded else failed t

failed :: forall o m. Trouble -> Handler o m
failed t
  -- the page says it by itself, whatever is on show. It is a trouble without
  -- words all the same: whoever pressed something reads there that it was not
  -- taken, and keeps what was written
  | t.error == "olderProgram" = do
      complain (const "")
      H.modify_ _ { aged = true, unanswered = false }
  | otherwise = complain \w -> refused w t

complain :: forall o m. (Words -> String) -> Handler o m
complain why = H.modify_ _ { trouble = Just why, said = Nothing }

say :: forall o m. (Words -> String) -> Handler o m
say what = H.modify_ _ { said = Just what }

note :: forall o m. (Words -> String) -> Handler o m
note what = H.modify_ _ { noted = Just { refused: false, what } }

working :: forall o m. MonadAff m => Handler o m -> Handler o m
working go = do
  busily go
  -- The answer puts other buttons where the pressed one was: a second tap
  -- would press one of them
  liftEffect Browser.settle

-- | The same, for what nobody pressed for: the first tap after it counts.
busily :: forall o m. Handler o m -> Handler o m
busily = during false

-- | The same as `working`, for what signs nothing: who goes back to another
-- | screen does not wait for it.
onlyReading :: forall o m. MonadAff m => Handler o m -> Handler o m
onlyReading go = do
  during true go
  liftEffect Browser.settle

during :: forall o m. Boolean -> Handler o m -> Handler o m
during reading go = do
  H.modify_ \s -> s { busy = true, reading = reading, task = s.task + 1, trouble = Nothing, said = Nothing, noted = Nothing }
  task <- H.gets _.task
  go
  -- another may have begun meanwhile, after going back from this one: whether
  -- the page is busy, and with what, is then for that one to say
  H.modify_ \s -> if s.task == task then s { busy = false, reading = false } else s

-- | Unless another group is in view by now: nothing of this one is put there.
stillIn :: forall o m. String -> Handler o m -> Handler o m
stillIn group act = H.gets _.group >>= \now -> when (now == Just group) act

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
  { server, standings: before } <- H.get
  found <- liftAff (Groups.standings home.secrets (Home.here server home))
  let
    ofGroup group = Array.filter (\(Tuple e _) -> e.group == group) found
    -- where it cannot be told whether one is a member, that is said
    shown (Tuple e standing) = Tuple e.identity case Groups.untold (ofGroup e.group) of
      Just t | Array.length (ofGroup e.group) > 1 -> Unknown t
      _ -> standing
  liftEffect $ for_ (Array.nub (map (\(Tuple e _) -> e.group) found)) \group -> takeFirst server group (ofGroup group)
  _ <- reload
  -- what came to be known while this was on its way is newer
  H.modify_ \s -> if s.standings == before then s { standings = Object.fromFoldable (map shown found) } else s
  for_ (Array.nub (map (\(Tuple e _) -> e.group) (Array.filter (\(Tuple _ standing) -> standing == Member) found))) forgetSent

-- | For who is in, the request is history: out again, they have sent nothing.
forgetSent :: forall o m. MonadAff m => String -> Handler o m
forgetSent group = do
  kept :: Maybe Joining <- stored ("joining:" <> group)
  for_ kept \joining -> when (isJust joining.passed || isJust joining.copied) do
    let after = joining { passed = Nothing, copied = Nothing }
    keep ("joining:" <> group) (encodeJson after)
    H.modify_ \s -> if s.group == Just group then s { joining = Just after } else s

-- | Of several identities kept for a group, take the one the server says most
-- | of. With no member among them, what kept it from telling.
settle :: forall o m. MonadAff m => String -> H.HalogenM State Action () o m (Maybe Trouble)
settle group = do
  home <- reload
  server <- H.gets _.server
  let theirs = Array.filter (\e -> e.group == group) (Home.here server home)
  if Array.length theirs < 2 then pure Nothing
  else do
    found <- liftAff (Groups.standings home.secrets theirs)
    liftEffect (takeFirst server group found)
    void reload
    pure (Groups.untold found)

-- | Where another identity of a group is said more of than the one taken for
-- | it, take that one.
takeFirst :: String -> String -> Array (Tuple Entry Standing) -> Effect Unit
takeFirst server group found = do
  home <- Home.read
  let
    taken = map _.identity (Home.entryOf server group home)
    now = maybe (Groups.rank Unsent) (Groups.rank <<< snd) (Array.find (\(Tuple e _) -> Just e.identity == taken) found)
  for_ (Array.head (Groups.ranked found)) \(Tuple best standing) -> when (Groups.rank standing < now) do
    -- one the server knows has reached it, whatever was noted here
    when (Groups.rank standing < Groups.rank (Unknown Server.wrongKeys)) $
      Home.keep best { pending = map (_ { sent = true }) best.pending }
    Home.prefer best { pending = map (_ { sent = true }) best.pending }

-- | Whether a group can be started here now, by this person.
canStart :: State -> Boolean
canStart st = case st.founding of
  Just { contact: Just _, allowed: false } -> false
  Just _ -> true
  Nothing -> false

-- | Say to the browser which screen is in view, so that its back button finds
-- | it again. The page of who runs the server is one screen, at its address.
showing :: forall o m. MonadAff m => Browser.Way -> Handler o m
showing way = H.get >>= \st -> when (isNothing st.owner) $ liftEffect $ Browser.showing way
  { group: fromMaybe "" st.group, screen: Manual.framed st.help (screenOf st) }

-- | The name of the screen in view: the questions about a new group have one each.
screenOf :: State -> String
screenOf st
  | isJust st.group = Part.screen st.part st.thing
  | starting st = fromMaybe "" (Object.lookup "start step" st.inputs)
  | otherwise = let here = atHome st in Part.screen here.part here.thing

-- | The page of a group is in view, with its parts.
paged :: State -> Boolean
paged st = isJust st.loaded && isJust (st.group >>= \g -> Home.entryOf st.server g st.home)

-- | A group is in view whose page is not: not read yet, or not one's own.
besides :: State -> Boolean
besides st = not (paged st) && isJust st.group && isNothing st.owner && not (Array.null st.home.secrets)

-- | A new identity is seen to before anything of a group, unless a link brought
-- | the person here.
firstly :: State -> Boolean
firstly st = st.choosing && isNothing st.group && isNothing st.joining && (isNothing st.asked || isNothing st.adding)
  && not (Array.null st.home.secrets)
  && Array.null (Home.here st.server st.home)

-- | The questions before a group is started, in turn, and what was chosen.
startSteps :: Array String
startSteps = [ "name", "needs", "silence", "wait", "done" ]

-- | They are being asked: they are what is open.
starting :: State -> Boolean
starting st = isNothing st.group && st.part /= You && canStart st
  && Array.elem (fromMaybe "" (Object.lookup "start step" st.inputs)) startSteps

-- | Outside a group the page has two parts, one's groups and oneself, and is
-- | drawn as a group is: which one is in view, and what is open in it. What is
-- | not there, or is no more, is not open.
atHome :: State -> State
atHome st
  | paged st = st
  | Array.null st.home.secrets = inPart Group ([ [ "already" ] ] <> if isJust st.joining then [] else [ [ "file" ] ]) st
  | firstly st = inPart Group [ [ "already" ] ] st
  | st.part == You = inPart You [ [ "identity" ], [ "alerts" ], [ "language" ], [ "names" ], [ "explained" ] ] st
  | isJust st.group = inPart Group [] st
  | starting st = st { part = Group, thing = [ "start" ] }
  | otherwise = inPart Group ([ [ "ask" ], [ "file" ] ] <> if isJust st.founding then [ [ "start" ] ] else []) st

-- | This part in view, with what is open in it if it is one of these.
inPart :: Part -> Array Part.Thing -> State -> State
inPart part there st = st { part = part, thing = if Array.elem st.thing there then st.thing else [] }

chooseGroup :: forall o m. MonadAff m => String -> Handler o m
chooseGroup id = do
  liftEffect (Browser.save "group" id)
  forgetPasswords
  -- whom to be recognised by was chosen for the group left
  H.modify_ \s -> s { group = Just id, loaded = Nothing, held = Nothing, steps = [], chat = [], removingCopy = false, part = Purchases, thing = [], outside = false, untaken = Nothing, moving = Nothing, permission = Nothing, drafts = Object.empty, costs = Object.empty, adding = Nothing, joining = Nothing, asked = Nothing, shown = Nothing, overdrawn = Nothing, leaving = Nothing, inputs = Object.delete "introduce" s.inputs }
  -- its address is that of the page from now, also if it is slow to come
  showing Browser.Onward

-- | The identity of this person in the group in view.
inView :: forall o m. MonadAff m => H.HalogenM State Action () o m (Maybe Entry)
inView = do
  home <- reload
  st <- H.get
  pure (st.group >>= \g -> Home.entryOf st.server g home)

refresh :: forall o m. MonadAff m => Handler o m
refresh = H.get >>= refreshFrom

-- | The same, where what was on show has been there for a while already.
refreshFrom :: forall o m. MonadAff m => State -> Handler o m
refreshFrom from = do
  meanwhile
  group <- H.gets _.group
  untold <- maybe (pure Nothing) settle group
  before <- maybe (pure []) (liftEffect <<< Memory.remembered) group
  joining <- maybe (pure Nothing) (stored <<< ("joining:" <> _)) group
  steps <- maybe (pure Nothing) (stored <<< stepsKey) group
  -- whoever went back meanwhile sees nothing of the group they left
  here group $ H.modify_ _ { untaken = Nothing, readBefore = maximum (map snd before), joining = joining, steps = fromMaybe [] steps }
  here group $ inView >>= case _ of
    Nothing -> arrived (toldOut from)
    -- it cannot be told whether one of them is a member: nothing is said of
    -- another one
    Just entry | Just t <- untold, not (Groups.replaced t) -> do
      H.modify_ _ { outside = false }
      unread entry t
    Just entry -> do
      home <- H.gets _.home
      first <- liftAff (Server.signIn home.secrets entry)
      -- An admin who adds somebody who had lost their place sends their first
      -- event alone: a replacement of the key is sent again
      let older = either (const false) _.older first
      entered <-
        if older then do
          liftAff (Groups.moveKeys home.secrets entry) >>= case _ of
            Right _ -> say _.done.olderSent
            Left t -> complain \w -> w.problem.olderKept (refused w t)
          liftAff (Server.signIn home.secrets entry)
        else pure first
      liftAff (either (pure <<< Left) Server.see entered) >>= \seen -> here group case seen of
        Right l -> do
          H.modify_ \s -> s { loaded = Just l, outside = false, unanswered = false, heard = s.looks }
          learnNames l
          -- however it was opened, the group is on show
          liftEffect (told entry)
          when (entry.identity == entry.group) (H.modify_ _ { founding = Nothing })
          when (isJust (entry.pending >>= _.request)) do
            liftEffect (Home.keep entry { pending = Nothing })
            -- in the group, that the request left is no news
            unless older (H.modify_ _ { said = Nothing, noted = Nothing })
            void reload
          -- a group made here and not heard of until now goes in the list
          when (maybe false (isNothing <<< _.request) entry.pending) do
            liftEffect (Home.keep entry { pending = Nothing })
            synced
        Left t
          | t.error == "notAMember" || (t.error == Server.wrongKeys.error && Home.unsent entry) -> do
              held <- liftAff (Kept.wholeSince entry.group)
              here group do
                toldOut from
                H.modify_ _ { loaded = Nothing, outside = true, held = held }
        Left t -> do
          held <- liftAff (Kept.wholeSince entry.group)
          here group do
            -- a group on show stays there, with what is said of it
            H.gets _.loaded >>= \shown -> when (isJust (untakenBy t) && isNothing shown) (toldOut from)
            H.modify_ _ { untaken = untakenBy t, held = held }
            unread entry t
  where
  here group act = H.gets _.group >>= \now -> when (now == group) act

-- | The group could not be read. If its server does not answer, it is shown as
-- | this browser last read it.
unread :: forall o m. MonadAff m => Entry -> Trouble -> Handler o m
unread entry t = do
  shown <- H.gets _.loaded
  if not (Server.unreachable t) || maybe false (not <<< _.own) shown then failed t
  else do
    newer <- if isNothing shown then showCopy entry else pure false
    own <- isJust <$> H.gets _.loaded
    there <- (_ == Just entry.group) <$> H.gets _.group
    -- what was said of the copy says more than that the server is silent
    if not there then pure unit
    else if own then H.modify_ _ { unanswered = true }
    else unless newer (failed t)

-- | Show the copy this browser has, if it can be read. Whether something was
-- | said of it instead.
showCopy :: forall o m. MonadAff m => Entry -> H.HalogenM State Action () o m Boolean
showCopy entry = do
  secrets <- H.gets _.home.secrets
  liftAff (Server.fromCopy secrets entry) >>= case _ of
    Left t -> failed t $> true
    Right found -> do
      for_ found \l -> do
        st <- H.get
        -- the server may have answered meanwhile, or another group is in view
        when (isNothing st.loaded && st.group == Just l.group && not st.outside) do
          H.modify_ _ { loaded = Just l, unanswered = true }
          learnNames l
      pure false

-- | A server that is gone can take a minute to be given up. Whoever opens the
-- | page then sees the copy before that.
meanwhile :: forall o m. MonadAff m => Handler o m
meanwhile = do
  patient
  void $ H.fork do
    liftAff (delay (Milliseconds 8000.0))
    st <- H.get
    when (st.busy && isNothing st.loaded) (inView >>= traverse_ (void <<< showCopy))

-- | Reading a group this browser never read can take long: then that is said.
patient :: forall o m. MonadAff m => Handler o m
patient = do
  H.modify_ _ { opening = Nothing }
  void $ H.fork do
    liftAff (delay (Milliseconds 3000.0))
    st <- H.get
    when (st.busy && isNothing st.loaded)
      ( inView >>= traverse_ \entry -> do
          kept <- liftAff (Kept.kept entry.group)
          when (isNothing kept) (H.modify_ _ { opening = Just entry.group })
      )

-- | Look for news of the group in view without a word. Nothing is touched
-- | while a button works, if what is shown changed meanwhile, or under the
-- | hands of somebody: then it looks again a little later.
notice :: forall o m. MonadAff m => Boolean -> Handler o m
notice thorough = do
  before <- H.get
  unless (before.busy || isJust before.untaken || before.aged) $ inView >>= traverse_ \entry -> do
    let this = before.looks + 1
    H.modify_ _ { looks = this }
    let known = if map _.entry before.signed == Just entry then before.signed else Nothing
    found <- liftAff (Server.news before.home.secrets known entry before.loaded thorough)
    st <- H.get
    still <- liftEffect Browser.still
    when (not st.busy && st.group == before.group && map _.head st.loaded == map _.head before.loaded) case found of
      -- one that began before the server was last heard is old news
      -- newer than what was last said of a copy, which leaves it the line
      Server.Unanswered -> when (this > st.heard) $ H.modify_ \s -> s { unanswered = true, noted = if s.unanswered then s.noted else Nothing }
      Server.Same actor -> H.modify_ \s -> s { signed = actor, unanswered = false, heard = max this s.heard }
      _ | not still -> liftEffect Browser.soon
      Server.Newer actor l -> do
        liftEffect Browser.settle
        H.modify_ \s -> s { loaded = Just l, signed = Just actor, unanswered = false, heard = max this s.heard }
        learnNames l
      Server.Otherwise -> do
        liftEffect Browser.settle
        H.modify_ \s -> s { signed = Nothing, unanswered = false, heard = max this s.heard }
        refresh
        -- the whole page may be another now: a press on its way was meant for
        -- what stood there
        liftEffect Browser.settle
        look

-- | Who turns out not to be in the group in view reads so there, whatever they
-- | had open. It is said once, and not over what was opened while a group that
-- | was not on show was being read.
toldOut :: forall o m. MonadAff m => State -> Handler o m
toldOut from = H.get >>= \st ->
  when (isJust st.loaded || (not from.outside && isNothing from.untaken && st.part == from.part && st.thing == from.thing))
    (when (st.part /= Purchases || st.thing /= []) (goTo Purchases []))

-- | There is no identity here for the group in view, but there may be one kept
-- | for another address: the group may have moved here.
arrived :: forall o m. MonadAff m => Handler o m -> Handler o m
arrived out = do
  st <- H.get
  let theirs = map (_ { server = st.server }) (Array.filter (\e -> st.group == Just e.group) st.home.entries)
  -- of several kept for other addresses, the one this server says most of
  found <-
    if Array.length theirs < 2 then pure []
    else liftAff (Groups.standings st.home.secrets theirs)
  case map (\(Tuple e _) -> e) (Array.head (Groups.ranked found)) <|> Array.head theirs of
    Nothing -> H.modify_ _ { loaded = Nothing, outside = false }
    Just _ | Just t <- Groups.untold found, not (Groups.replaced t) -> do
      H.modify_ _ { loaded = Nothing, outside = false }
      failed t
    Just here -> do
      liftAff (Server.signIn st.home.secrets here >>>= Server.see) >>= \seen -> stillIn here.group case seen of
        Right l -> do
          liftEffect (Home.keep here)
          _ <- reload
          H.modify_ _ { loaded = Just l, outside = false }
          learnNames l
        Left t
          | t.error == "notAMember" -> do
              liftEffect (Home.keep here)
              _ <- reload
              out
              H.modify_ _ { loaded = Nothing, outside = true }
        Left t -> do
          held <- liftAff (Kept.wholeSince here.group)
          when (isJust (untakenBy t)) out
          H.modify_ _ { loaded = Nothing, untaken = untakenBy t, held = held }
          unless (t.error == Server.wrongKeys.error) (failed t)

untakenBy :: Trouble -> Maybe String
untakenBy t = if t.error == Server.wrongKeys.error then Just t.detail else Nothing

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
      stillIn entry.group do
        H.modify_ \s -> s { loaded = Just there, leaving = departure there.view entry.identity <$ s.leaving }
        learnNames there
      complain why
    -- nothing to confirm is left until the group has been read again
    Left (Refused t) -> do
      stillIn entry.group do
        H.modify_ _ { leaving = Nothing }
        refresh
      -- what the group says now explains it better than the refusal does
      now <- H.gets _.loaded
      -- but not what may have been recorded: read again, the group can have it
      if t.error == "notKnown" then failed t
      else maybe (unsigned t) complain (Array.find (\l -> l.group == entry.group) (Array.fromFoldable now) >>= against)
    Right there -> do
      -- Who left, or took themselves out, reads the group no more
      when (isNothing there) (liftEffect (Memory.forget entry.group) *> liftAff (Kept.drop entry.group))
      stillIn entry.group do
        when (isNothing there) (toldOut st *> H.modify_ \s -> s { standings = Object.insert entry.identity NotMember s.standings })
        H.modify_ \s -> s { loaded = there, outside = isNothing there, leaving = Nothing, readBefore = if isNothing there then Nothing else st.readBefore, unanswered = false, heard = s.looks }
        traverse_ learnNames there
        for_ there \_ -> settledStep entry.group payload
      say \w -> String.joinWith " " (Array.cons (done w) (foldMap (broughtAbout w st.names entry.identity st.loaded) there))
      for_ (Array.zip (Array.fromFoldable st.loaded) (Array.fromFoldable there)) \(Tuple before now) ->
        tellOthers entry (Alerts.newlyAwaited entry.identity before.view now.view)

-- | What else came with what this person has just signed, which the next thing
-- | they sign would take away unread: a choice that ended because they count
-- | again, and that what they proposed waits for nobody but them.
broughtAbout :: Words -> Names -> String -> Maybe Loaded -> Loaded -> Array String
broughtAbout w names me before now =
  map (Tell.stopped (Tell.changesText w v.rules.config) w (seenBy me names) me)
    (Array.filter (\s -> s.who == Just me && s.why == "adminCounts" && not (Array.elem s (maybe [] _.view.stopped before))) v.stopped)
    <>
      ( if Array.any (\p -> p.proposer == me && p.mayApprove && not (Array.elem p.proposal (maybe [] (map _.proposal <<< _.view.proposals) before))) v.proposals then [ w.proposals.yoursCounts ]
        else []
      )
  where
  v = now.view

-- | Have the members told for whom something waits now. The server learns whom,
-- | not why; nothing hangs on whether it does it.
tellOthers :: forall o m. MonadAff m => Entry -> Array String -> Handler o m
tellOthers entry who = unless (Array.null who) $ void $ H.fork do
  st <- H.get
  void $ liftAff $ Server.signIn st.home.secrets entry
    >>>= \actor -> request (Browser.postAs actor.session "/alerts/wake" (stringify (encodeJson { who })))

-- | The identity that would found a group here: the same one until it does,
-- | since a server that gives permissions gives them to it. One made by an
-- | older version is replaced before anything is asked with it.
founder :: forall o m. MonadAff m => H.HalogenM State Action () o m (Either Trouble Entry)
founder = do
  home <- reload
  server <- H.gets _.server
  before <- stored "founder"
  -- one that is in its group already, which a file or the list brought here,
  -- founds no other; and what was written for that group is answered
  let done = Array.any (inGroup home) (Array.fromFoldable before)
  when done forgetWritten
  case before of
    Just entry | entry.server == server && not (Home.olderMade entry) && not done -> pure (Right entry)
    _ -> do
      -- one made by an older version is taken by no server: it is let go
      for_ (Array.filter Home.olderMade (Array.fromFoldable before)) \old -> do
        liftEffect (Home.forget old)
        say _.done.olderFounder
      tag <- liftEffect randomHex
      r <- liftAff (identityOf server home.secrets tag)
      for_ r (keep "founder" <<< encodeJson)
      pure r

-- | The identity these secrets and this tag give, to found a group with: its
-- | first event is signed, and not sent.
identityOf :: String -> Array String -> String -> Aff (Either Trouble Entry)
identityOf server secrets tag =
  ask
    ( "ask" := "identity"
        ~> "secrets" := secrets
        ~> "tag" := tag
        ~> "group" := jsonNull
        ~> jsonEmptyObject
    )
    >>>= (pure <<< decoded)
    >>>= \(made :: { identity :: String, event :: Json, signed :: String }) -> pure $ Right
      { server
      , group: made.identity
      , identity: made.identity
      , tag
      , pending: Just { event: stringify made.event, signed: made.signed, request: Nothing, sent: false }
      }

-- | Whether this identity is known to be in the group it founded.
inGroup :: Home -> Entry -> Boolean
inGroup home entry = Array.any (\e -> e.identity == entry.identity && isNothing e.pending) home.entries

-- | The identity kept here to found a group of this server with, if there is one.
toFoundWith :: forall o m. MonadAff m => H.HalogenM State Action () o m (Maybe Entry)
toFoundWith = Array.head <$> (stored "founder" >>= toFound <<< Array.fromFoldable)

-- | Those of these identities that can still found a group of this server.
toFound :: forall o m. MonadAff m => Array Entry -> H.HalogenM State Action () o m (Array Entry)
toFound entries = do
  home <- reload
  server <- H.gets _.server
  pure (Array.filter (\e -> e.server == server && not (Home.olderMade e) && not (inGroup home e)) entries)

-- | Others made to found a group with, which came to this browser in a file or a
-- | copy, or were here when one came: a yes is for one identity, and none that
-- | may have it is thrown away.
aside :: forall o m. MonadAff m => H.HalogenM State Action () o m (Array Entry)
aside = stored "founders" >>= toFound <<< fromMaybe []

setAside :: forall o m. MonadAff m => Entry -> Handler o m
setAside entry = do
  others <- aside
  keep "founders" (encodeJson (Array.nubByEq (\a b -> a.identity == b.identity) (others <> [ entry ])))

-- | Ask for a group with this one, and set aside the one in use.
takeUp :: forall o m. MonadAff m => Entry -> Handler o m
takeUp entry = do
  before <- toFoundWith
  others <- aside
  keep "founders" (encodeJson (Array.filter (\e -> e.identity /= entry.identity) (others <> Array.fromFoldable before)))
  keep "founder" (encodeJson entry)

-- | All those a group can be asked for with: the one in use first.
waitingFor :: forall o m. MonadAff m => H.HalogenM State Action () o m (Array Entry)
waitingFor = (<>) <$> (Array.fromFoldable <$> toFoundWith) <*> aside

-- | Whether this one was given a yes, where a group is given on request.
givenYes :: Entry -> Aff Boolean
givenYes entry = map (either (const false) (\f -> isJust f.contact && f.allowed)) (mayFound entry)

-- | Whether a group can be founded here as this identity, and whom to ask.
mayFound :: Entry -> Aff (Either Trouble Founding)
mayFound entry =
  map (_ >>= parsed) (request (Browser.get "/new-groups")) >>>= \(how :: { contact :: Maybe String }) ->
    map (_ >>= parsed) (request (Browser.get ("/new-groups/" <> entry.identity))) >>>= \(may :: { allowed :: Boolean }) ->
      pure (Right { contact: how.contact, allowed: may.allowed, founder: entry, manages: false })

-- | What the server says of its owner.
ofOwner :: Aff (Either Trouble OwnersServer)
ofOwner = map (_ >>= parsed) (request (Browser.get "/owner"))

-- | Under what name this browser keeps the public half of the owner's key, once
-- | it spoke with it: that is how it knows to be the one.
keptAs :: String
keptAs = "owner-key"

-- | Whether who asks for a group here is who gives them. Only a browser that
-- | spoke with the owner's key asks the server whose it is now.
managed :: Founding -> Aff Founding
managed f = liftEffect (Browser.load keptAs) >>= case _ of
  Just key | isJust f.contact && not f.allowed ->
    ofOwner <#> either (const f) (\server -> f { manages = server.key == Just key })
  _ -> pure f

-- | Whether a field is one of those of the request for a group.
inRequest :: String -> Boolean
inRequest = eq "ask-" <<< String.take 4

-- | Whether a field is of a group not created yet: its request, its name, the
-- | answers about its rules.
ofNewGroup :: String -> Boolean
ofNewGroup key = inRequest key || String.take 6 key == "start " || key == "new-group"

-- | What is written of a new group stays in the browser until it is created.
keepWritten :: forall o m. MonadAff m => Handler o m
keepWritten = H.gets _.inputs >>= keep "letter" <<< encodeJson <<< Object.filterKeys ofNewGroup

forgetWritten :: forall o m. MonadAff m => Handler o m
forgetWritten = do
  H.modify_ \s -> s { inputs = Object.filterKeys (not <<< ofNewGroup) s.inputs }
  liftEffect (Browser.save "letter" "")

-- | The identities this browser can sign its copy as: those of its groups, and
-- | those kept to found a group with.
signers :: forall o m. MonadAff m => H.HalogenM State Action () o m (Array Entry)
signers = do
  home <- reload
  server <- H.gets _.server
  made <- waitingFor
  let mine = Home.here server home
  pure (mine <> Array.filter (\f -> not (Array.any (\e -> e.identity == f.identity) mine)) made)

-- | Whether this person can create a group here. Asked only when it is shown.
lookForFounding :: forall o m. MonadAff m => Handler o m
lookForFounding = do
  st <- H.modify \s -> s { foundingAsks = s.foundingAsks + 1 }
  when (isNothing st.group && not (Array.null st.home.secrets)) $
    founder >>= case _ of
      Left t -> failed t
      Right entry -> do
        r <- liftAff (mayFound entry)
        others <- aside
        -- the yes may be for another of those kept here
        let refusedThis = either (const false) (not <<< _.allowed) r
        yes <- if refusedThis then liftAff (firstOf givenYes others) else pure Nothing
        either failed
          ( \f -> for_ yes takeUp *>
              if isJust yes then lookForFounding
              else do
                home <- reload
                -- A group made has used the permission: the identity that made it
                -- is not one to ask with. One never tried here is not asked about,
                -- which takes a while: the list of one's groups would have it
                if f.allowed || not (Array.any (\e -> e.identity == entry.identity) home.entries) then
                  offered st.foundingAsks f
                else liftAff (Server.signIn home.secrets entry >>>= Server.see) >>= case _ of
                  -- in the list, and not let in: the group it made is there, and
                  -- it can ask for no other
                  Left t | t.error == "notAMember", inGroup home entry -> liftEffect (Browser.save "founder" "") *> lookForFounding
                  Left t -> do
                    -- a creation that never arrived made none
                    when (t.error == "notAMember") do
                      liftEffect (Home.forget entry)
                      void reload
                    offered st.foundingAsks f
                  Right l -> madeBefore entry l *> lookForFounding
          )
          r
  where
  -- Two looks can be on their way at once, and the one that began first be
  -- answered last: what it heard is older, and would take back a yes
  offered began f = liftAff (managed f) >>= \g ->
    H.modify_ \s -> if s.foundingAsks == began then s { founding = Just g } else s
  firstOf ask from = case Array.uncons from of
    Nothing -> pure Nothing
    Just { head, tail } -> ask head >>= if _ then pure (Just head) else firstOf ask tail

-- | A creation stopped before its answer leaves a group that is there, and an
-- | identity that can found no other. Say so, with the rules it has, and be
-- | done with creating it.
madeBefore :: forall o m. MonadAff m => Entry -> Loaded -> Handler o m
madeBefore entry l = do
  liftEffect (Home.foundThere entry)
  H.modify_ _ { founding = Nothing }
  synced
  liftEffect (Home.keep entry { pending = Nothing })
  written <- H.gets _.inputs
  let
    named = Array.any (\key -> maybe false (notEq "" <<< String.trim) (Object.lookup key written)) [ "new-group", "ask-name" ]
    unnamed = isNothing l.view.supply.groupName
  say \w -> String.joinWith " "
    ( [ w.done.groupThere ] <> Tell.settingsText w l.view.rules.config
        <> if named && unnamed then [ w.done.groupUnnamed ] else []
    )
  liftEffect (told entry)
  forgetWritten

-- | Who made this identity to create a group has been told of the group: the
-- | next one is created with another.
told :: Entry -> Effect Unit
told entry = do
  kept <- Browser.load "founder"
  let made = kept >>= (hush <<< parsed) :: Maybe Entry
  when (map _.identity made == Just entry.identity) do
    Browser.save "founder" ""
    -- the request it was asked with is answered
    Browser.save "letter" ""

-- | Whether there is a copy on the server.
lookForCopy :: forall o m. MonadAff m => Handler o m
lookForCopy = do
  before <- H.gets _.copied
  mine <- signers
  r <- liftAff (Carry.holder mine)
  -- what came to be known while this was on its way is newer
  H.modify_ \s -> if s.copied == before then s { copied = map isJust (hush r) } else s

money :: Json -> Json
money event = encodeJson { t: "app", data: event }

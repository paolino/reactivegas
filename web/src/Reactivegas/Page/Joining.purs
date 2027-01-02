-- | Coming into a group by links: what somebody invited sees, what they see
-- | while they wait, what is seen by who opens their request, and what a link
-- | does when it is opened.
module Reactivegas.Page.Joining
  ( Opened
  , arrive
  , askerCard
  , copyRequest
  , groupOf
  , invitedCard
  , meetInviter
  , passRequest
  , readLink
  , remember
  , waitingCard
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry)
import Reactivegas.Home as Home
import Reactivegas.Invitation (Link(..), Request, Shared(..))
import Reactivegas.Invitation as Invitation
import Reactivegas.Model (saysCalled)
import Reactivegas.Page.Html (Html, explain, button, card, cls, field, folded, note, row, shownLink, slot, strong, strongKeyed)
import Reactivegas.Page.Members (whoAsks)
import Reactivegas.Page.Part (Part(..), Thing)
import Reactivegas.Page.Part as Part
import Reactivegas.Page.State (Action(..), Handler, Joining, State, complain, copy, forgetSent, inView, keep, passOn, reload, heard, stored, tellName, working)

-- | What the address said when it was read: a link, or one that is not whole.
-- | And what is open in the group it is of.
type Opened = { unheard :: Boolean, cut :: Boolean, link :: Maybe Link, view :: Maybe { part :: Part, thing :: Thing } }

-- | What the address says, read once: only the group stays in it, and what is
-- | open there.
readLink :: Aff Opened
readLink = Invitation.openShort >>= if _ then liftEffect written else pure { unheard: true, cut: false, link: Nothing, view: Nothing }

written :: Effect Opened
written = do
  address <- Browser.pageAddress
  let whole = maybe "" (\at -> String.drop at address) (String.indexOf (String.Pattern "#") address)
  help <- Browser.helpAsked
  link <- Invitation.take
  said <- Part.called <$> Browser.addressView
  let
    -- the group's own address is that of its first screen
    view = case link of
      Just (Invited { name: Nothing, by: Nothing, from: Nothing }) -> said <|> Just { part: Purchases, thing: [] }
      _ -> Nothing
  pure { unheard: false, cut: String.length whole > 1 && isNothing link && help == "", link, view }

groupOf :: Link -> String
groupOf = case _ of
  Invited i -> i.group
  Asking r -> r.group

-- | Keep what an invitation says of its group, for when the page is opened
-- | again.
remember :: forall o m. MonadAff m => Opened -> Handler o m
remember { link } = case link of
  Just (Invited i) | isJust i.name || isJust i.by -> do
    kept :: Maybe Joining <- stored ("joining:" <> i.group)
    home <- reload
    server <- liftEffect Browser.origin
    -- Who is in already meets nobody by an invitation; who has asked and
    -- waits is not in yet
    let
      isIn = maybe false (\e -> isNothing (e.pending >>= _.request)) (Home.entryOf server i.group home)
      from = if isIn then Nothing else i.from
    keep ("joining:" <> i.group) (encodeJson { name: i.name, by: i.by, from, who: kept >>= _.who, passed: kept >>= _.passed, copied: kept >>= _.copied })
  _ -> pure unit

-- | Once the group opens, who invited is called by the name their invitation
-- | gave, if they are a member of it and no name is kept for them. And who is
-- | in has nothing on its way.
meetInviter :: forall o m. MonadAff m => Handler o m
meetInviter = do
  st <- H.get
  let
    here act = for_ st.loaded \l -> for_ st.joining \joining -> when (st.group == Just l.group) (act l joining)
  -- the name they asked to join with is told to everybody, as the form said. It
  -- is left written where one says what one is called: if it was not taken, one
  -- press says it, and here it is tried only once
  here \l joining -> for_ joining.who \name ->
    unless (Object.member "own-name" st.inputs) $ for_ (_.identity <$> Home.entryOf st.server l.group st.home) \me ->
      when (Array.elem me l.view.members && isNothing (saysCalled l.view me)) do
        H.modify_ \s -> s { inputs = Object.insert "own-name" name s.inputs }
        when (isNothing l.view.movedTo && isNothing l.view.waiting && isNothing l.view.missing && isNothing l.question && not l.own) (tellName name)
  here \l joining -> for_ joining.from \from -> do
    for_ joining.by \name ->
      when (Array.elem from l.view.members && not (Object.member from st.names)) (heard from name)
    let met = joining { from = Nothing }
    keep ("joining:" <> l.group) (encodeJson met)
    H.modify_ _ { joining = Just met }
  here \l _ -> for_ (_.identity <$> Home.entryOf st.server l.group st.home) \me ->
    when (Array.elem me l.view.members) $ forgetSent l.group

-- | What a link asks for, once its group is in view. Opening only shows: who
-- | a request is about is added by a press.
arrive :: forall o m. MonadAff m => Opened -> Handler o m
arrive { unheard, cut, link } = do
  case link of
    Just (Asking r) -> do
      H.modify_ _ { part = Group, thing = [ "asker" ], asked = Just r, adding = Nothing }
      working (whoAsks r.who r.request)
    _ -> pure unit
  when cut (complain _.invite.notWhole)
  when unheard do
    liftEffect Browser.stays
    H.modify_ _ { unopened = true }

-- | Pass on a request to be added, to whoever can add.
passRequest :: forall o m. MonadAff m => Request -> Handler o m
passRequest r = do
  st <- H.get
  mine <- inView
  let
    known i = String.take 10 i
    who = r.who <|> map (known <<< _.identity) st.adding <|> map (known <<< _.identity) mine
    -- what said to send it is so no longer
    told what = H.modify_ \s -> if map (\said -> said s.words) s.said == Just (what s.words) then s { said = Nothing } else s
  how <- passOn (maybe "" st.words.invite.requestText who) \page -> Invitation.asking page r
  case how of
    SentByMenu -> do
      told _.done.requestReady
      keptOf r.group _ { passed = Just true }
    Copied -> do
      told _.done.requestReady
      -- who asks for themselves reads it in the card that waits for them
      when (isNothing st.adding) (H.modify_ _ { noted = Nothing })
      keptOf r.group _ { copied = Just true }
    MenuClosed -> pure unit
    ToSelect -> pure unit

-- | Keep how far the request has gone, for when the page is opened again.
keptOf :: forall o m. MonadAff m => String -> (Joining -> Joining) -> Handler o m
keptOf group gone = do
  kept :: Maybe Joining <- stored ("joining:" <> group)
  let joining = gone (fromMaybe { name: Nothing, by: Nothing, from: Nothing, who: Nothing, passed: Nothing, copied: Nothing } kept)
  keep ("joining:" <> group) (encodeJson joining)
  H.modify_ \s -> if s.group == Just group then s { joining = Just joining } else s

-- | Copy the request, to be sent by hand.
copyRequest :: forall o m. MonadAff m => String -> Handler o m
copyRequest asked = do
  copy _.done.requestCopied asked
  after <- H.get
  when (isNothing after.trouble) $ traverse_ (\group -> keptOf group _ { copied = Just true }) after.group

-- | What somebody sees who is invited: the group and who invites, as the link
-- | says them, and one button to ask.
invitedCard :: forall m. State -> Array (Html m) -> Array (Html m) -> Html m
invitedCard st introduce after = card (maybe w.invite.invited w.invite.invitedTo (st.joining >>= _.name)) $
  maybe [] (\inviter -> [ HH.p_ [ HH.text (w.invite.invitedBy inviter) ] ]) by
    <>
      [ slot if isJust by || isJust (st.joining >>= _.name) then [ note w.invite.unproven ] else []
      , explain w.invite.explain
      , field st "your-name" w.invite.yourName
      , slot if Array.null introduce then [] else [ folded w.invite.recognised introduce ]
      , slot if Array.null st.home.secrets then [ note w.join.secret ] else []
      , row [ strongKeyed [ "your-name" ] st Join (maybe w.invite.ask w.invite.askOne by) ]
      ]
    <> after
  where
  w = st.words
  by = st.joining >>= _.by


-- | An identifier with the letters two people read to each other set apart.
toCheck :: forall m. String -> Array (Html m)
toCheck identity = [ HH.strong_ [ HH.text (String.take 8 identity) ], HH.text (String.drop 8 identity) ]

-- | What somebody sees who has asked, until they are added.
waitingCard :: forall m. State -> Entry -> String -> Html m
waitingCard st entry asked = card title
  [ HH.p_ [ HH.text how ]
  , row [ strong st (PassRequest { group: entry.group, request: asked, who: st.joining >>= _.who }) (if passed then w.invite.sendAgain else if copied then w.invite.copyAgain else w.invite.send) ]
  , slot (maybe [] (\link -> [ shownLink link ]) st.shown)
  , note w.groups.willBeAsked
  , note w.groups.yourIdentifier
  , HH.code [ cls "mine" ] (toCheck entry.identity)
  , folded w.invite.byHandSend
      [ note w.groups.sendRequest
      , HH.code [ cls "request" ] [ HH.text asked ]
      , row [ button st (CopyRequest asked) w.groups.copyRequest ]
      ]
  , row [ button st Refresh w.group.readAgain ]
  ]
  where
  w = st.words
  by = st.joining >>= _.by
  -- nobody waits for what has not left
  passed = (st.joining >>= _.passed) == Just true
  -- with no way of its own to send, this device only copies
  copied = (st.joining >>= _.copied) == Just true
  title
    | not passed = w.invite.oneStep
    | otherwise = maybe w.invite.waiting w.invite.waitingFor by
  how
    | not passed && copied = maybe w.invite.pasteToAny w.invite.pasteTo by
    | not passed = maybe w.invite.sendFirstAny w.invite.sendFirst by
    | otherwise = maybe w.invite.waitingHow w.invite.waitingFrom by

-- | What is shown to who opens a request link: an admin adds with a press,
-- | anybody else is told that only an admin does, and can pass the link on.
askerCard :: forall m. State -> { members :: Array String, namesakes :: String -> Array String, admin :: Boolean } -> Array (Html m)
askerCard st reader = case st.asked, st.adding of
  Just asked, Just a -> Array.singleton $ card w.adding.who $
    maybe [] (\name -> [ HH.p_ [ HH.text (w.invite.claims name) ] ]) a.claimed
      <> maybe [] (\name -> if Array.elem a.identity reader.members then [] else map (note <<< w.invite.namesake name <<< String.take 10) (reader.namesakes name)) a.claimed
      <>
      if Array.elem a.identity reader.members then [ note w.invite.already ]
      else if reader.admin then
        [ HH.code_ (toCheck a.identity)
        -- the name in the link has asked for the same check already
        , slot if isJust a.claimed && a.shown w == w.adding.noIntroduction then [] else [ HH.p_ [ HH.text (a.shown w) ] ]
        , row [ strong st ConfirmAdd w.adding.add, button st NotAdd w.adding.notNow ]
        ]
      else
        -- a messaging app may open a link in a window that is in no group
        [ slot if Array.null reader.members then [ HH.p_ [ HH.text w.invite.elsewhere ] ] else []
        , note w.invite.onlyAdmin
        , HH.code_ [ HH.text a.identity ]
        , row [ strong st (PassRequest asked) w.invite.send, button st NotAdd w.adding.notNow ]
        , slot (maybe [] (\link -> [ shownLink link ]) st.shown)
        ]
  _, _ -> []
  where
  w = st.words

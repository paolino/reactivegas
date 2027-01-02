-- | A group's members: who they are, adding somebody, naming them and
-- | proposing changes about them.
module Reactivegas.Page.Members
  ( askAdd
  , confirmAdd
  , invite
  , inviting
  , membersCard
  , nameMember
  , notAdd
  , whoAsks
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Reactivegas.Home as Home
import Reactivegas.Invitation as Invitation
import Reactivegas.Contacts (reached)
import Reactivegas.May as May
import Reactivegas.Model (aside, at, called, contactsOf, groupCalled, groupKey, isAdmin, membersChoose, officialName, saysCalled, seenBy)
import Reactivegas.Page.Decisions (ifRemoved, ifRevoked)
import Reactivegas.Page.Html (Card, Html, button, card, cls, danger, field, folded, inOrder, listed, note, ownName, row, shownLink, slot, strong, keyed, strongKeyed, typed)
import Reactivegas.Page.State (Action(..), Handler, State, complain, failed, heard, input, inView, passOn, rename, settle, sign, tellName)
import Reactivegas.Rules (ask)
import Reactivegas.Server as Server
import Reactivegas.Talk (decoded, (>>>=))
import Reactivegas.Tell (vouched)
import Reactivegas.Words (Words, refused)

-- | Who is in the group, and for an admin the way to add somebody.
membersCard :: forall m. Card -> Html m
membersCard c = card w.members.title
  -- before the list, which can be many screens long
  [ slot if membersChoose v me then [ note w.account.chooseAdmin ] else []
  , slot if me == "" then [] else inviting c
  , slot if admin then [ byHand ] else []
  , slot if many then [ field st "find-member" w.members.find ] else []
  , HK.div_ (map (\i -> Tuple i (memberRow c i)) found)
  , slot if many && Array.null found then [ note w.members.notFound ] else []
  ]
  where
  { st, me, admin } = c
  v = c.view
  w = c.words
  -- in a long list somebody is found by writing part of their name
  many = Array.length v.members > 12
  sought = String.toLower (String.trim (typed st "find-member"))
  found
    | many && sought /= "" = Array.filter (\i -> Array.any (String.contains (String.Pattern sought) <<< String.toLower) [ c.name i, i ]) ordered
    | otherwise = ordered
  ordered = inOrder c v.members
  -- A request or an identifier can still be pasted
  byHand = folded w.invite.byHandAdd $
    [ row
        [ field st "add" w.members.newMember
        , keyed [ "add" ] st AskAdd w.members.add
        ]
    ] <> maybe []
      ( \a ->
          [ HH.div [ cls "proposal" ]
              [ note w.adding.who
              , HH.code_ [ HH.text a.identity ]
              , HH.p_ [ HH.text (a.shown w) ]
              , row [ strong st ConfirmAdd w.adding.add, button st NotAdd w.adding.notNow ]
              ]
          ]
      )
      (if isNothing st.asked then st.adding else Nothing)

-- | The button that invites, with the name it goes out under: an invitation
-- | says who sends it, and the name is asked until there is one
inviting :: forall m. Card -> Array (Html m)
inviting c@{ st, view: v, me, name, words: w } =
  [ slot if isNothing (saysCalled v me) && (name me == w.members.you || name me == String.take 10 me) then [ field st "inviter-name" w.invite.yourName ] else []
  , row [ strongKeyed [ "inviter-name" ] st Invite w.invite.somebody ]
  , slot (maybe [] (\link -> [ shownLink link ]) st.shown)
  , note w.invite.forAll
  , slot if c.admin || Array.null v.presentAdmins then [] else [ note (w.invite.whoAdds (listed c v.presentAdmins)) ]
  ]

-- | Send an invitation: it says the group's name and who invites, as they are
-- | called here.
invite :: forall o m. MonadAff m => Handler o m
invite = do
  st <- H.get
  typedName <- String.trim <$> input "inviter-name"
  inView >>= traverse_ \entry -> do
    let
      mine = entry.identity
      by =
        if typedName /= "" then Just typedName
        else (st.loaded >>= \l -> saysCalled l.view mine)
          <|> (Object.lookup mine st.names >>= \kept -> if kept == "me" then Nothing else Just kept)
      -- who comes reads the name everybody knows, not the one given to it here
      name = officialName st.names (groupKey entry.group) <|> Object.lookup (groupKey entry.group) st.names
    void $ passOn st.words.invite.invitationText \page -> Invitation.invitation page { group: entry.group, name, by, from: Just mine }
    when (typedName /= "") do
      rename mine typedName
      H.modify_ \s -> s { inputs = Object.delete "inviter-name" s.inputs }
      tellName typedName

-- | A member: their account, and what can be done about them.
memberRow :: forall m. Card -> String -> Html m
memberRow c i = HH.details_
  [ HH.summary_
      [ HH.span [ cls "who" ] [ HH.text (name i) ]
      , HH.span_ [ HH.text (w.amount (at i v.money.accounts)) ]
      , HH.span [ cls "note" ]
          [ HH.text
              ( String.joinWith ", " $ Array.filter (_ /= "")
                  [ if aside v i > 0.0 then w.members.pledged (w.amount (aside v i)) else ""
                  , if isAdmin v i then w.members.admin else ""
                  , if at i v.money.cashBoxes /= 0.0 then w.members.holds (w.amount (at i v.money.cashBoxes)) else ""
                  -- a member's silence matters only when they choose an admin
                  , if Array.elem i v.silent && (isAdmin v i || Array.all (\a -> Array.elem a v.silent) v.admins) then w.members.silent else ""
                  ]
              )
          ]
      ]
  , slot (if i /= c.reader && Array.null (contactsOf v i) then [ note w.reach.notSaid ] else reached c i)
  , HH.code_ [ HH.text i ]
  , if i == c.reader then HH.text "" else ownName st i w.members.name
  , if admin && i /= me then HH.div_
      -- what it does is read before it is proposed, not only by who approves it
      [ if proposed "remove" then HH.text "" else folded w.members.removing (ifRemoved c i)
      , if isAdmin v i && not (proposed role) then folded w.members.revoking (ifRevoked c i) else HH.text ""
      , row
          [ if proposed "remove" then HH.text "" else danger st (propose "remove" i (w.proposals.remove (name i))) w.members.remove
          , if proposed role then HH.text ""
            else if isAdmin v i then danger st (propose role i (w.proposals.revoke (name i))) w.members.revoke
            else button st (propose role i (w.proposals.grant (name i))) w.members.grant
          ]
      , slot (if proposed "remove" || proposed role then [ note w.members.already, row [ button st (Open [ "proposals" ]) w.proposals.title ] ] else [])
      ]
    -- a member who looks for that button is told whose it is
    else if i /= me && me /= "" && not (Array.null v.presentAdmins) then note (w.members.adminsPropose (listed c v.presentAdmins))
    else HH.text ""
  , if proposed "elect" then note w.members.alreadyChosen
    else if May.elect v me i then
      row [ button st (propose "elect" i (w.proposals.elect (name i))) w.members.elect ]
    else HH.text ""
  ]
  where
  { st, me, admin, name } = c
  v = c.view
  w = c.words
  role = if isAdmin v i then "revoke" else "grant"
  proposed kind = Array.any (\p -> maybe false (\m -> m.t == kind && m.member == Just i) p.change.mutation) v.proposals

-- | Put a change about this member to the admins. What was proposed is said
-- | back with the name: several members can be open on the page at once.
propose :: String -> String -> String -> Action
propose kind i what =
  Sign (\w -> w.done.proposedThis what) (encodeJson { t: "propose", mutation: { t: kind, member: i } })

-- | Show who asks to be added, before adding. An identifier alone is added as
-- | it is.
askAdd :: forall o m. MonadAff m => Handler o m
askAdd = do
  text <- String.trim <$> input "add"
  H.modify_ _ { adding = Nothing, asked = Nothing }
  if text == "" then complain _.problem.identifierNeeded
  else liftAff (Invitation.pasted text) >>= case _ of
    Invitation.NoLink -> case Array.find asksOrNames (String.split (String.Pattern " ") text) of
      Just one -> whoAsks Nothing one
      Nothing -> complain _.problem.identifierNeeded
    Invitation.Unheard -> complain _.invite.unheard
    Invitation.Says (Just (Invitation.Asking r)) -> do
      here <- H.gets _.group
      if here /= Just r.group then complain _.refusals.madeForAnotherGroup
      else do
        -- as if the link had been opened
        H.modify_ \s -> s { thing = [ "asker" ], asked = Just r, inputs = Object.delete "add" s.inputs }
        whoAsks r.who r.request
    Invitation.Says (Just (Invitation.Invited _)) -> complain _.invite.notARequest
    Invitation.Says Nothing -> complain _.invite.notWhole

-- | Whether a word, among those pasted, is a request or has the length of an
-- | identifier.
asksOrNames :: String -> Boolean
asksOrNames word = isJust (String.stripPrefix (String.Pattern "reactivegas-request:") word) || String.length word == 44

-- | Who a request, or an identifier alone, is about. It adds nobody.
whoAsks :: forall o m. MonadAff m => Maybe String -> String -> Handler o m
whoAsks claimed text =
  if isNothing (String.stripPrefix (String.Pattern "reactivegas-request:") text) then
    H.modify_ _ { adding = Just { identity: text, event: Nothing, shown: _.adding.bare, name: Nothing, claimed, out: false } }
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
          H.modify_ _ { adding = Just { identity: asked.identity, event: Just asked.event, shown: shown.shown, name: shown.name, claimed, out: false } }

-- | What the introduction of a request shows, checked here against the group
-- | it comes from.
introduced
  :: forall o m
   . MonadAff m
  => String
  -> { identity :: String, group :: String }
  -> H.HalogenM State Action () o m { shown :: Words -> String, name :: Maybe String }
introduced text by = do
  untold <- settle by.group
  st <- H.get
  case untold, Home.entryOf st.server by.group st.home of
    Just t, _ -> pure (unchecked \w -> refused w t)
    Nothing, Nothing -> pure (unchecked _.adding.notInThatGroup)
    Nothing, Just theirs ->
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
                  { shown: \w -> vouched w (called (seenBy theirs.identity st.names)) theirs.identity by.identity (groupCalled st.names by.group)
                  , name: Object.lookup by.identity st.names
                  }
              | otherwise -> unchecked case c.why of
                  Just "notAMemberThere" -> _.adding.notAMemberThere
                  Just "notSignedByThem" -> _.adding.notSignedByThem
                  _ -> _.adding.notOfThisRequest
  where
  unchecked why = { shown: \w -> w.adding.unchecked (why w), name: Nothing }

-- | Call them by the name written beside them, in this browser.
nameMember :: forall o m. MonadAff m => String -> Handler o m
nameMember i = do
  name <- String.trim <$> input ("name-" <> i)
  when (name /= "") (rename i name)

-- | Add who was shown, and call them as their introduction did.
confirmAdd :: forall o m. MonadAff m => Handler o m
confirmAdd = H.gets _.adding >>= traverse_ \adding -> do
  -- The server may have given their place to another since they asked
  traverse_ (liftAff <<< Server.offer) adding.event
  sign _.done.added (encodeJson { t: "add", member: adding.identity })
  after <- H.get
  -- another admin may have added them just before
  let already = maybe false (Array.elem adding.identity <<< _.view.members) after.loaded
  when (isNothing after.trouble || already) do
    -- what their introduction shows, or else what their link called them
    for_ (adding.name <|> adding.claimed) \name ->
      unless (Object.member adding.identity after.names) (heard adding.identity name)
    H.modify_ \s -> s { adding = Nothing, asked = Nothing, inputs = Object.delete "add" s.inputs }

-- | Who was shown is not added.
notAdd :: forall o m. MonadAff m => Handler o m
notAdd = H.modify_ _ { adding = Nothing, asked = Nothing }

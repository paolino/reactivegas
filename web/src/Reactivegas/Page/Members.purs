-- | A group's members: who they are, adding somebody, naming them and
-- | proposing changes about them.
module Reactivegas.Page.Members
  ( askAdd
  , confirmAdd
  , membersCard
  , nameMember
  , notAdd
  ) where

import Prelude

import Data.Argonaut.Core (Json, jsonEmptyObject)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Reactivegas.Home as Home
import Reactivegas.May as May
import Reactivegas.Model (at, called, groupCalled, isAdmin)
import Reactivegas.Page.Html (Card, Html, button, card, cls, danger, field, note, row, strong)
import Reactivegas.Page.State (Action(..), Handler, State, complain, failed, input, rename, sign)
import Reactivegas.Rules (ask)
import Reactivegas.Server as Server
import Reactivegas.Talk (decoded, (>>>=))
import Reactivegas.Words (Words)

-- | Who is in the group, and for an admin the way to add somebody.
membersCard :: forall m. Card -> Html m
membersCard c = card w.members.title $
  [ HK.div_ (map (\i -> Tuple i (memberRow c i)) v.members) ]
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
                  , row [ strong st ConfirmAdd w.adding.add, button st NotAdd w.adding.notNow ]
                  ]
              ]
          )
          st.adding
      else []
  where
  { st, admin } = c
  v = c.view
  w = c.words

-- | A member: their account, and what can be done about them.
memberRow :: forall m. Card -> String -> Html m
memberRow c i = HH.details_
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
          [ danger st (propose "remove" i) w.members.remove
          , if isAdmin v i then danger st (propose "revoke" i) w.members.revoke
            else button st (propose "grant" i) w.members.grant
          ]
      ]
    else HH.text ""
  , if May.elect v me i then
      row [ button st (propose "elect" i) w.members.elect ]
    else HH.text ""
  ]
  where
  { st, me, admin, name } = c
  v = c.view
  w = c.words

-- | Put a change about this member to the admins.
propose :: String -> String -> Action
propose kind i =
  Sign _.done.proposed (encodeJson { t: "propose", mutation: { t: kind, member: i } })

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
  when (isNothing after.trouble) do
    for_ adding.name \name ->
      unless (Object.member adding.identity after.names) (rename adding.identity name)
    H.modify_ \s -> s { adding = Nothing, inputs = Object.delete "add" s.inputs }

-- | Who was shown is not added.
notAdd :: forall o m. MonadAff m => Handler o m
notAdd = H.modify_ _ { adding = Nothing }

-- | The links by which somebody joins a group: an invitation, which a member
-- | sends, and a request to be added, which the newcomer sends back. Both are
-- | the page's address with something after the @#@, which no server is told.
-- | What they say besides the group and the request is the word of whoever
-- | made the link: the names prove nothing.
module Reactivegas.Invitation
  ( Link(..)
  , Invitation
  , Request
  , invitation
  , asking
  , read
  , isShort
  , shorten
  , openShort
  , shortHere
  , Pasted(..)
  , pasted
  , take
  , Shared(..)
  , share
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)

-- | The group, its name, the name of who invites and their identifier in it.
type Invitation = { group :: String, name :: Maybe String, by :: Maybe String, from :: Maybe String }

-- | The group, the request to be added to it and the newcomer's name.
type Request = { group :: String, request :: String, who :: Maybe String }

data Link
  = Invited Invitation
  | Asking Request

foreign import invitationImpl :: String -> String -> String -> String -> String -> String
foreign import askingImpl :: String -> String -> String -> String -> String
foreign import readImpl
  :: Maybe Link
  -> (String -> String -> String -> String -> Maybe Link)
  -> (String -> String -> String -> Maybe Link)
  -> String
  -> Maybe Link

foreign import isShort :: String -> Boolean
foreign import shortenImpl :: String -> (String -> Effect Unit) -> Effect Unit
foreign import shortHere :: Effect Boolean

foreign import openShortImpl :: (Boolean -> Effect Unit) -> Effect Unit
foreign import pastedImpl
  :: String -> Pasted -> Pasted -> (String -> Pasted) -> (Pasted -> Effect Unit) -> Effect Unit
foreign import takeImpl :: (String -> Maybe Link) -> Effect (Maybe Link)
foreign import shareImpl
  :: String -> String -> Shared -> Shared -> Shared -> Shared -> (Shared -> Effect Unit) -> Effect Unit

-- | The link that invites to a group, from the page at this address. Without
-- | names it is the address as the page writes it for a group.
invitation :: String -> Invitation -> String
invitation page i = invitationImpl page i.group (fromMaybe "" i.name) (fromMaybe "" i.by) (fromMaybe "" i.from)

-- | The link that asks to be added: the request as the rules wrote it.
asking :: String -> Request -> String
asking page r = askingImpl page r.group r.request (fromMaybe "" r.who)

-- | What the part of an address from its @#@ says. A link that is wrong or was
-- | cut gives nothing, or what of it is still whole: never part of a request.
read :: String -> Maybe Link
read = readImpl Nothing
  (\group name by from -> Just (Invited { group, name: given name, by: given by, from: given from }))
  (\group request who -> Just (Asking { group, request, who: given who }))
  where
  given text = if text == "" then Nothing else Just text

-- | A link of sixteen letters that stands for this one, or this one where it
-- | cannot be left on the server.
shorten :: String -> Aff String
shorten url = makeAff \done -> shortenImpl url (done <<< Right) $> nonCanceler

-- | Put in the address what the short link there stands for. False if the
-- | server did not say.
openShort :: Aff Boolean
openShort = makeAff \done -> openShortImpl (done <<< Right) $> nonCanceler

-- | What is in something pasted: no link, one the server did not answer for, or
-- | what it says, if it is whole.
data Pasted = NoLink | Unheard | Says (Maybe Link)

pasted :: String -> Aff Pasted
pasted text = makeAff \done -> pastedImpl text NoLink Unheard (Says <<< read) (done <<< Right) $> nonCanceler

-- | What the address bar says, read once: the request and the names leave it,
-- | and the group stays.
take :: Effect (Maybe Link)
take = takeImpl read

-- | How a link was passed on: by the share menu; not at all, the person having
-- | closed the menu; onto the clipboard; or neither, and it is to be shown for
-- | the person to select.
data Shared
  = SentByMenu
  | MenuClosed
  | Copied
  | ToSelect

-- | Pass on a link, with these words in front where the menu takes them. To be
-- | asked for at a press: browsers give the menu and the clipboard only then.
share :: String -> String -> Aff Shared
share text url = makeAff \done -> do
  shareImpl text url SentByMenu MenuClosed Copied ToSelect (done <<< Right)
  pure nonCanceler

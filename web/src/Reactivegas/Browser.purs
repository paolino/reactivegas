-- | What the page needs of the browser.
module Reactivegas.Browser
  ( Answer
  , get
  , getAs
  , post
  , postAs
  , showFilled
  , toTop
  , toSection
  , helpTarget
  , helpAsked
  , onAddress
  , under
  , origin
  , host
  , load
  , save
  , tabLoad
  , tabSave
  , remove
  , now
  , chance
  , addressDraft
  , addressGroup
  , addressMoved
  , addressView
  , Screen
  , Way(..)
  , showing
  , wanted
  , reached
  , onTravel
  , leftAt
  , pageAddress
  , ownerLink
  , setAddressPart
  , openAgain
  , openNewest
  , opening
  , copy
  , mailto
  , webOrigin
  , nowExactly
  , plain
  , chosenFile
  , chosenName
  , saveFile
  , persist
  , sixWords
  , language
  , setLanguage

  , keepCursor
  , enterPresses
  , follow
  , whileSeen
  , still
  , settle
  , soon
  , stays
  , atOnce
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Exception (Error)

type Answer = { status :: Int, body :: String }

foreign import fetchImpl
  :: String -> String -> String -> String -> (Error -> Effect Unit) -> (Answer -> Effect Unit) -> Effect Unit

foreign import loadImpl :: String -> Effect String
foreign import tabSave :: String -> String -> Effect Unit

foreign import tabLoadImpl :: String -> Effect String

tabLoad :: String -> Effect (Maybe String)
tabLoad key = tabLoadImpl key <#> \s -> if s == "" then Nothing else Just s

foreign import save :: String -> String -> Effect Unit
foreign import remove :: String -> Effect Unit

-- | What is kept under names that begin with this, each with its own.
foreign import under :: String -> Effect (Array { key :: String, value :: String })

-- | The server's address, and its name as a sign-in writes it.
foreign import origin :: Effect String
foreign import host :: Effect String

-- | Seconds since 1970.
foreign import now :: Effect Number

-- | Anything from 0 to 1, for what is no secret.
foreign import chance :: Effect Number

-- | The group named in the page's address, or nothing in it.
foreign import addressGroup :: Effect String

-- | Whether the page was opened by the link of a group that moved here.
foreign import addressMoved :: Effect Boolean

-- | The name of the screen the address says, or nothing.
foreign import addressView :: Effect String

-- | The draft in the address, when a link brings one: nothing in it is signed.
foreign import addressDraft :: Effect String

-- | A screen of the page: of a group, which of its parts; of none, which
-- | question about a new one, if any.
type Screen = { group :: String, screen :: String }

-- | How a screen came in view: gone to, gone back to from the one after it, or
-- | not by a press.
data Way = Onward | Backward | Here

-- | Say which screen is in view: the browser goes back to it from the next.
showing :: Way -> Screen -> Effect Unit
showing = showingImpl <<< case _ of
  Onward -> "onward"
  Backward -> "backward"
  Here -> "here"

foreign import showingImpl :: String -> Screen -> Effect Unit

-- | The screen the browser went back or forward to, if it is not in view yet.
wanted :: Effect (Maybe Screen)
wanted = wantedImpl Nothing Just

foreign import wantedImpl :: (forall a. Maybe a) -> (forall a. a -> Maybe a) -> Effect (Maybe Screen)

-- | What is in view after that, and whether it is another than before.
foreign import reached :: Screen -> Boolean -> Effect Unit

-- | Told when the browser goes back or forward to a screen.
foreign import onTravel :: Effect Unit -> Effect Unit

-- | The screen the page was left at, when the browser comes back to it from
-- | another page or reads it again.
leftAt :: Effect (Maybe Screen)
leftAt = leftAtImpl Nothing Just

foreign import leftAtImpl :: (forall a. Maybe a) -> (forall a. a -> Maybe a) -> Effect (Maybe Screen)
foreign import pageAddress :: Effect String

-- | The link just followed in the page is opened now.
foreign import opening :: Effect Unit

-- | Whether the address is that of the owner's page, and who asks for a group.
foreign import ownerLink :: Effect { here :: Boolean, asks :: String }
foreign import setAddressPart :: String -> Effect Unit
foreign import openAgain :: Effect Unit
foreign import openNewestImpl :: Effect Unit -> Effect Unit
foreign import copyImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit

-- | The browser's language, such as @it-IT@.
foreign import language :: Effect String
foreign import setLanguage :: String -> Effect Unit

-- | The link that opens an email: to whom, about what, and its text.
foreign import mailto :: String -> String -> String -> String

-- | The server at this address, or nothing if it is not a web address.
foreign import webOrigin :: String -> String

-- | Milliseconds since 1970.
foreign import nowExactly :: Effect Number

-- | One form of a text that can be typed in several.
foreign import plain :: String -> String

foreign import chosenFileImpl :: String -> (Error -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import saveFile :: String -> String -> Effect Unit

-- | Ask the browser to keep what the page stored.
foreign import persist :: Effect Unit
foreign import sixWordsImpl :: (Error -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

later :: ((Error -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit) -> Aff String
later go = makeAff \done -> go (done <<< Left) (done <<< Right) $> nonCanceler

foreign import chosenName :: String -> Effect String

-- | The text of the file chosen in the input of this name, or nothing in it.
chosenFile :: String -> Aff String
chosenFile = later <<< chosenFileImpl

-- | Random words for a password, in the reader's language.
sixWords :: Aff String
sixWords = later sixWordsImpl

request :: String -> String -> String -> String -> Aff Answer
request method url session body = makeAff \done -> do
  fetchImpl method url session body (done <<< Left) (done <<< Right)
  pure nonCanceler

get :: String -> Aff Answer
get url = request "GET" url "" ""

-- | Read as a signed-in member.
getAs :: String -> String -> Aff Answer
getAs session url = request "GET" url session ""

post :: String -> String -> Aff Answer
post url = request "POST" url ""

-- | Send as a signed-in member; with no session, as anybody.
postAs :: String -> String -> String -> Aff Answer
postAs session url = request "POST" url session

-- | Open the page the server has now. It comes back only if that did not
-- | arrive.
openNewest :: Aff Unit
openNewest = makeAff \done -> openNewestImpl (done (Right unit)) $> nonCanceler

-- | Put a text on the clipboard, and say whether it is there.
copy :: String -> Aff Boolean
copy text = makeAff \done -> do
  copyImpl text (done <<< Right)
  pure nonCanceler

load :: String -> Effect (Maybe String)
load key = do
  v <- loadImpl key
  pure if v == "" then Nothing else Just v


-- | The field being typed in keeps the cursor when the page is drawn again.
foreign import keepCursor :: Effect Unit

foreign import enterPresses :: Effect Unit

foreign import follow :: String -> Effect Unit

-- | Told to look for news while the page is in view and nobody is busy with it;
-- | true when time alone may have changed what is shown.
foreign import whileSeen :: (Boolean -> Effect Unit) -> Effect Unit

-- | Whether nobody touched the page in the last moments.
foreign import still :: Effect Boolean

-- | For a moment after something arrived, no press counts.
foreign import settle :: Effect Unit

-- | Look again as soon as nobody is busy with the page.
foreign import soon :: Effect Unit

-- | The short link in the address was not opened: it stays there, whatever is in
-- | view, until somebody goes elsewhere.
foreign import stays :: Effect Unit

-- | Look now: another screen has just been opened.
foreign import atOnce :: Effect Unit

-- | Show the button that does what was prepared, or else the first of these
-- | fields, opening what folds it away.
foreign import showFilled :: Array String -> Effect Unit

-- | Another screen is seen from its beginning, and who goes by keyboard or
-- | listens goes on from its title; back in a list, from the line one had
-- | opened. Given what was open and what is.
foreign import toTop :: String -> String -> Effect Unit

-- | A page of the help is seen from this section of it, or from its title.
foreign import toSection :: String -> Effect Unit

-- | The page of the help that a pressed link names, and nothing for any other
-- | press. A link asked for in another tab is left to the browser.
foreign import helpTarget :: forall event. event -> Effect String

-- | The page of the help that the address names, as such a link does.
foreign import helpAsked :: Effect String

-- | Told when the address gets another link in a page that stays open.
foreign import onAddress :: Effect Unit -> Effect Unit

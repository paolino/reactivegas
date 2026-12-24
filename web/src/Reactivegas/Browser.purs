-- | What the page needs of the browser.
module Reactivegas.Browser
  ( Answer
  , get
  , post
  , load
  , save
  , addKey
  , keysOf
  , now
  , addressGroup
  , setAddressGroup
  , pageAddress
  , copy
  , mailto
  , nowExactly
  , plain
  , chosenFile
  , chosenName
  , saveFile
  , sixWords
  , language
  , setLanguage
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Exception (Error)

type Answer = { status :: Int, body :: String }

foreign import fetchImpl
  :: String -> String -> String -> (Error -> Effect Unit) -> (Answer -> Effect Unit) -> Effect Unit

foreign import loadImpl :: String -> Effect String
foreign import save :: String -> String -> Effect Unit

-- | Keep one more key of an identity. None is ever removed.
foreign import addKey :: String -> String -> Effect Unit
foreign import keysOf :: String -> Effect (Array String)

-- | Seconds since 1970.
foreign import now :: Effect Number

-- | The group named in the page's address, or nothing in it.
foreign import addressGroup :: Effect String
foreign import setAddressGroup :: String -> Effect Unit
foreign import pageAddress :: Effect String
foreign import copyImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit

-- | The browser's language, such as @it-IT@.
foreign import language :: Effect String
foreign import setLanguage :: String -> Effect Unit

-- | The link that opens an email: to whom, about what, and its text.
foreign import mailto :: String -> String -> String -> String

-- | Milliseconds since 1970.
foreign import nowExactly :: Effect Number

-- | One form of a text that can be typed in several.
foreign import plain :: String -> String

foreign import chosenFileImpl :: String -> (Error -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import saveFile :: String -> String -> Effect Unit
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

request :: String -> String -> String -> Aff Answer
request method url body = makeAff \done -> do
  fetchImpl method url body (done <<< Left) (done <<< Right)
  pure nonCanceler

get :: String -> Aff Answer
get url = request "GET" url ""

post :: String -> String -> Aff Answer
post = request "POST"

-- | Put a text on the clipboard, and say whether it is there.
copy :: String -> Aff Boolean
copy text = makeAff \done -> do
  copyImpl text (done <<< Right)
  pure nonCanceler

load :: String -> Effect (Maybe String)
load key = do
  v <- loadImpl key
  pure if v == "" then Nothing else Just v

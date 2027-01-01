-- | The whole of a group in a file, and a group taken to another server. A
-- | copy is never taken on trust: the rules replay it before it is used.
module Reactivegas.Moving
  ( Copied
  , Place
  , contact
  , download
  , place
  , placeOf
  , readCopy
  , start
  ) where

import Prelude

import Data.Argonaut.Core (jsonEmptyObject)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry)
import Reactivegas.Rules (Trouble, ask)
import Reactivegas.Server (see, signIn, signsWith)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))

-- | A copy that holds together: its group, and whether it has an action asked
-- | about.
type Copied = { group :: String, holds :: Boolean }

-- | A server, as its admins vote it and as people open it, with the key it
-- | signs with, once it is known.
type Place = { address :: String, url :: String, key :: Maybe String }

-- | Read an address, and a key, as people write them.
place :: String -> Maybe String -> Aff (Either Trouble Place)
place written key =
  ask ("ask" := "place" ~> "written" := written ~> "key" := key ~> jsonEmptyObject)
    >>>= (pure <<< decoded)

-- | The same, asking that server for its key; without it, when it does not
-- | answer from here.
placeOf :: String -> Aff (Either Trouble Place)
placeOf written = place written Nothing >>>= \there ->
  signsWith there.url >>= case _ of
    Left _ -> pure (Right there)
    Right key -> place written (Just key)

readCopy :: String -> Maybe String -> Aff (Either Trouble Copied)
readCopy text action = do
  -- by the clock here: what the server says of its own can be a second late, and
  -- what was signed in that second would be taken for the future
  now <- liftEffect (Number.floor <<< (_ / 1000.0) <$> Browser.nowExactly)
  ask ("ask" := "copy" ~> "copy" := text ~> "holds" := action ~> "now" := now ~> jsonEmptyObject)
    >>>= (pure <<< decoded)

-- | The whole group as its server gives it to a member, the same the command
-- | line writes. It is given on only if it is this group as it stands.
download :: Array String -> Entry -> Aff (Either Trouble String)
download secrets entry =
  signIn secrets entry >>>= \actor ->
    see actor >>>= \loaded ->
      request (Browser.getAs actor.session ("/groups/" <> entry.group <> "/copy")) >>>= \text ->
        readCopy text (Just loaded.head) >>>= \copy ->
          pure
            if copy.group == entry.group && copy.holds then Right text
            else Left
              { error: "groupNotBelievable"
              , detail: "The server gave a copy that is not of this group as it stands."
              }

-- | Ask this server to go on with a group from its copy. Nothing, or the
-- | address it waits at for its admins to say that it goes on there.
start :: String -> String -> Aff (Either Trouble (Maybe String))
start group text =
  map (_ >>= parsed >>> map \(taken :: { waits :: Maybe String }) -> taken.waits)
    (request (Browser.post ("/groups?group=" <> group) text))

-- | Whom to ask on a server that takes groups in on request.
contact :: Aff (Either Trouble (Maybe String))
contact =
  map (_ >>= parsed) (request (Browser.get "/new-groups"))
    >>>= \(how :: { contact :: Maybe String }) -> pure (Right how.contact)

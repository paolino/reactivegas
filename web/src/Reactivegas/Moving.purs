-- | The whole of a group in a file, and a group taken to another server. A
-- | copy is never taken on trust: the rules replay it before it is used.
module Reactivegas.Moving
  ( Copied
  , Place
  , contact
  , download
  , place
  , readCopy
  , start
  ) where

import Prelude

import Data.Argonaut.Core (jsonEmptyObject)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry)
import Reactivegas.Rules (Trouble, ask)
import Reactivegas.Server (see, signIn)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))

-- | A copy that holds together: its group, and whether it has an action asked
-- | about.
type Copied = { group :: String, holds :: Boolean }

-- | A server, as its admins vote it and as people open it.
type Place = { address :: String, url :: String }

-- | Read an address as people write it.
place :: String -> Aff (Either Trouble Place)
place written =
  ask ("ask" := "place" ~> "written" := written ~> jsonEmptyObject)
    >>>= (pure <<< decoded)

readCopy :: String -> Maybe String -> Aff (Either Trouble Copied)
readCopy text action = do
  now <- liftEffect Browser.now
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

-- | Ask this server to go on with a group from its copy.
start :: String -> String -> Aff (Either Trouble Unit)
start group text = map (map (const unit)) (request (Browser.post ("/groups?group=" <> group) text))

-- | Whom to ask on a server that takes groups in on request.
contact :: Aff (Either Trouble (Maybe String))
contact =
  map (_ >>= parsed) (request (Browser.get "/new-groups"))
    >>>= \(how :: { contact :: Maybe String }) -> pure (Right how.contact)

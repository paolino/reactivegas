-- | One's secret in other browsers: in a file, or in a copy on the server.
-- | Both are locked with a password, here, by the Haskell rules.
module Reactivegas.Carry
  ( CopyState
  , Founder
  , Kept
  , Opener
  , copyState
  , deleteCopy
  , hasSecret
  , holder
  , kept
  , leaveCopy
  , lock
  , openCopy
  , opener
  , thereIs
  , unlock
  ) where

import Prelude

import Data.Array as Array
import Data.Argonaut.Core (Json, jsonEmptyObject, stringify, toArray, toObject)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>), (~>?), (:=?))
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Control.Alt ((<|>))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry, Home, Place, place, together)
import Reactivegas.Home as Home
import Reactivegas.Memory as Memory
import Reactivegas.Model (Names)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (history, known, signIn)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))

-- | What moves: the secrets, the identity in each group, the names, and by
-- | group what was seen of it, which is compared with what a new server shows.
type Kept =
  { secrets :: Array String
  , identities :: Array Place
  , names :: Names
  , had :: Maybe (Object Memory.Had)
  , founders :: Array Founder
  }

-- | The identity a group is asked for with, and founded with: in no group yet,
-- | and the one a yes is for. `moved` says that its key was replaced since.
type Founder = { server :: String, identity :: String, tag :: String, moved :: Maybe Boolean }

-- | Where the founders stand in a file or a copy: among what was seen of the
-- | groups, under a name no group has. The command line, and a page from before,
-- | pass it on untouched and read nothing of it.
foundersName :: String
foundersName = "founders"

-- | What moves, as it is locked in a file or a copy.
written :: Kept -> Json
written k = encodeJson
  { secrets: k.secrets
  , identities: k.identities
  , names: k.names
  , had: if Object.isEmpty among then Nothing else Just among
  }
  where
  among = Object.union
    (if Array.null k.founders then Object.empty else Object.singleton foundersName (encodeJson k.founders))
    (maybe Object.empty (map encodeJson) k.had)

kept :: Home -> Names -> Effect Kept
kept home names = do
  server <- Browser.origin
  had <- for (Array.nub (map _.group home.entries)) \group -> do
    seen <- Memory.remembered group
    admins <- Memory.admins group
    case Array.last seen, admins of
      Just (Tuple head time), Just them -> pure (Just (Tuple group { server, head, time, admins: them }))
      -- what an earlier file said, of a group not read here yet
      _, _ -> map (Tuple group) <$> Memory.had group
  made <- Home.founders
  entries <- Home.settled home.entries
  moved <- Browser.load "founders-moved" <#> \stored -> fromMaybe [] (stored >>= (hush <<< parsed)) :: Array String
  let
    founders = made # Array.mapMaybe \e ->
      if e.server /= server || Home.olderMade e || Array.any (\mine -> mine.identity == e.identity) entries then Nothing
      else Just { server, identity: e.identity, tag: e.tag, moved: Just (Array.elem e.identity moved) }
  pure
    { secrets: home.secrets
    , identities: map place entries
    , names
    , had: let all = Array.catMaybes had in if Array.null all then Nothing else Just (Object.fromFoldable all)
    , founders
    }

-- | Of each group, what was seen later.
seen :: Maybe (Object Memory.Had) -> Maybe (Object Memory.Had) -> Maybe (Object Memory.Had)
seen one two = case one, two of
  Just a, Just b -> Just (Object.unionWith (\x y -> if x.time >= y.time then x else y) a b)
  a, b -> a <|> b

-- | What a name and a password make. It is never stored: a lost browser would
-- | open the copy with it.
type Opener = { place :: String, key :: String }

-- | Whether an identity left a copy on this server, and when it changed last.
type CopyState = { copy :: Boolean, time :: Number }

-- | The text of a file that the password opens.
lock :: String -> Kept -> Aff (Either Trouble String)
lock password what = do
  random <- liftEffect (traverse (const randomHex) [ unit, unit ])
  map (map stringify) $ ask
    ( "ask" := "lock"
        ~> "password" := Browser.plain password
        ~> "kept" := written what
        ~> "random" := random
        ~> jsonEmptyObject
    )

unlock :: String -> String -> Aff (Either Trouble Kept)
unlock password text = case parsed text of
  Left _ -> pure (Left { error: "notAFile", detail: "This file is not a locked identity." })
  Right (file :: Json) ->
    ask ("ask" := "unlock" ~> "password" := Browser.plain password ~> "file" := file ~> jsonEmptyObject)
      >>>= (pure <<< readKept)

-- | What was locked. What was seen is read by itself, group by group: what
-- | cannot be read of it leaves the identity whole.
readKept :: Json -> Either Trouble Kept
readKept json = do
  k <- decoded json :: Either Trouble { secrets :: Array String, identities :: Array Place, names :: Names }
  pure
    { secrets: k.secrets
    , identities: k.identities
    , names: k.names
    , had: readable <<< Object.delete foundersName <$> seenThere
    , founders: Array.mapMaybe (hush <<< decodeJson) (fromMaybe [] (seenThere >>= Object.lookup foundersName >>= toArray))
    }
  where
  seenThere = toObject json >>= Object.lookup "had" >>= toObject

  readable :: Object Json -> Object Memory.Had
  readable groups = Object.fromFoldable
    (Array.mapMaybe (\(Tuple group there) -> Tuple group <$> hush (decodeJson there)) (Object.toUnfoldable groups))

opener :: String -> String -> Aff (Either Trouble Opener)
opener name password =
  ask ("ask" := "opener" ~> "name" := Browser.plain name ~> "password" := Browser.plain password ~> jsonEmptyObject)
    >>>= (pure <<< decoded)

copyState :: String -> Aff (Either Trouble CopyState)
copyState identity =
  map (_ >>= parsed) (request (Browser.get ("/copies/of/" <> identity)))

-- | The first of these identities that has a copy on the server, if one does.
holder :: Array Entry -> Aff (Either Trouble (Maybe Entry))
holder entries = case Array.uncons entries of
  Nothing -> pure (Right Nothing)
  Just { head, tail } ->
    copyState head.identity >>>= \state ->
      if state.copy then pure (Right (Just head)) else holder tail

-- | The locked copy, or a refusal if this name and password have none.
thereIs :: Opener -> Aff (Either Trouble String)
thereIs { place: at } =
  map (_ >>= parsed) (request (Browser.get ("/copies/" <> at)))
    >>>= \(r :: { copy :: String }) -> pure (Right r.copy)

openCopy :: Opener -> Aff (Either Trouble Kept)
openCopy by = thereIs by >>>= opened by

opened :: Opener -> String -> Aff (Either Trouble Kept)
opened by copy =
  ask ("ask" := "open" ~> "opener" := by ~> "copy" := copy ~> jsonEmptyObject) >>>= (pure <<< readKept)

-- | Leave a copy, or bring it up to date, as one identity. What other browsers
-- | put there, secrets, groups and names, stays: if one of them changes it
-- | meanwhile, start again from that. The answer is what the copy has now.
leaveCopy :: Entry -> Opener -> Kept -> Aff (Either Trouble Kept)
leaveCopy entry by what = go 5
  where
  go :: Int -> Aff (Either Trouble Kept)
  go tries =
    copyState entry.identity >>>= \before ->
      (if before.copy then theirs else pure (Right Nothing)) >>>= \found -> do
        let
          all = case found of
            Just k | Array.any (_ `Array.elem` what.secrets) k.secrets ->
              { secrets: Array.nub (what.secrets <> k.secrets)
              , identities: together what.identities k.identities
              , names: Object.union what.names k.names
              , had: seen what.had k.had
              , founders: Array.filter (\f -> not (Array.any (\p -> p.identity == f.identity) (what.identities <> k.identities)))
                  (Array.nubByEq (\a b -> a.identity == b.identity) (what.founders <> k.founders))
              }
            _ -> what
        r <- change what.secrets entry before by (Just all)
        case r of
          Left { error: "olderChange" } | tries > 1 -> go (tries - 1)
          _ -> pure (all <$ r)
  -- Only a place known to be empty has nothing to keep. A first copy is of
  -- nobody else's place: the server refuses it there. To ask would be one of
  -- the few tries with a wrong password that it grants to one house.
  theirs = thereIs by >>= case _ of
    Left { error: "noCopy" } -> pure (Right Nothing)
    Left t -> pure (Left t)
    Right copy -> map (map Just) (opened by copy)

-- | Whether the copy holds this secret.
hasSecret :: Opener -> String -> Aff Boolean
hasSecret by secret = openCopy by <#> case _ of
  Right k -> Array.elem secret k.secrets
  Left _ -> false

deleteCopy :: Array String -> Entry -> Aff (Either Trouble Unit)
deleteCopy secrets entry =
  copyState entry.identity >>>= \before -> change secrets entry before { place: "", key: "" } Nothing

change :: Array String -> Entry -> CopyState -> Opener -> Maybe Kept -> Aff (Either Trouble Unit)
change secrets entry before by what =
  known secrets entry >>>= \_ -> signIn secrets entry >>>= \actor -> history actor >>>= \events -> do
    now <- liftEffect Browser.nowExactly
    random <- liftEffect randomHex
    ask
      ( "ask" := "seal"
          ~> "opener" := by
          ~> "history" := events
          ~> "secrets" := secrets
          ~> "tag" := entry.tag
          -- Later than the change before, also when that clock is ahead
          ~> "time" := max now (before.time + 1.0)
          ~> "after" := before.time
          ~> "random" := [ random ]
          ~> ("kept" :=? (written <$> what))
          ~>? jsonEmptyObject
      )
      >>>= \signed -> map (map (const unit)) (request (Browser.post "/copies" (stringify signed)))


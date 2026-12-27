-- | What concerns all of one's groups: the sealed list the server keeps of
-- | them, the first event of each identity, and the replacement of the keys.
module Reactivegas.Groups
  ( Standing(..)
  , announced
  , moveKeys
  , rank
  , ranked
  , replaced
  , standing
  , standings
  , sync
  , taken
  , untold
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), snd)
import Data.Maybe (Maybe(..), maybe)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry, Home, Place)
import Reactivegas.Home as Home
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (Actor, announce, answered, history, signIn, wrongKeys)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))

type Listed = { list :: String, time :: Number }

-- | Where this server keeps the list of one's groups, newest secret first.
listOf :: String -> Aff (Either Trouble (Maybe Listed))
listOf at = request (Browser.get ("/lists/" <> at)) <#> case _ of
  Left { error: "noList" } -> Right Nothing
  Left t -> Left t
  Right text -> Just <$> parsed text

firstList :: Array String -> Aff (Either Trouble (Maybe { at :: Int, listed :: Listed }))
firstList places = go 0
  where
  go i = case Array.index places i of
    Nothing -> pure (Right Nothing)
    Just at -> listOf at >>>= case _ of
      Just listed -> pure (Right (Just { at: i, listed }))
      Nothing -> go (i + 1)

-- | Bring here the groups the list on this server has, and leave there those
-- | this browser adds to it.
sync :: Aff (Either Trouble Unit)
sync = go 5
  where
  go :: Int -> Aff (Either Trouble Unit)
  go tries = do
    server <- liftEffect Browser.origin
    home <- liftEffect Home.read
    if Array.null home.secrets then pure (Right unit)
    else ask ("ask" := "places" ~> "secrets" := home.secrets ~> jsonEmptyObject)
      >>>= (pure <<< decoded)
      >>>= firstList
      >>>= \found -> opened home.secrets found >>>= \theirs -> do
        let there = map (_ { server = server }) theirs
        liftEffect (Home.addPlaces there)
        now <- liftEffect Home.read
        known <- liftEffect (Home.settled (Home.here server now))
        -- An identity the server does not have is nobody else's business yet
        let
          onIt = Array.filter (not <<< Home.unsent) known
          merged = Home.together there (map Home.place onIt)
        -- The list of an older secret is left again for the newest one, which
        -- has none yet: it comes after nothing
        let
          newest = found >>= \f -> if f.at == 0 then Just f.listed else Nothing
          same = maybe (Array.null merged) (\f -> f.at == 0 && merged == theirs) found
        if same then pure (Right unit)
        else write now server merged (maybe 0.0 _.time newest) >>= case _ of
          Left { error: "olderChange" } | tries > 1 -> go (tries - 1)
          r -> pure r

  opened :: Array String -> Maybe { at :: Int, listed :: Listed } -> Aff (Either Trouble (Array Place))
  opened secrets = case _ of
    Nothing -> pure (Right [])
    Just { listed } ->
      ask ("ask" := "openList" ~> "secrets" := secrets ~> "list" := listed.list ~> jsonEmptyObject)
        >>>= (pure <<< decoded)

  write :: Home -> String -> Array Place -> Number -> Aff (Either Trouble Unit)
  write home server places after = do
    time <- liftEffect Browser.nowExactly
    random <- liftEffect randomHex
    ask
      ( "ask" := "sealList"
          ~> "secrets" := home.secrets
          ~> "identities" := places
          -- Later than the change before, also when that clock is ahead
          ~> "time" := max time (after + 1.0)
          ~> "after" := after
          ~> "random" := [ random ]
          ~> jsonEmptyObject
      )
      >>>= \(change :: Json) -> do
        -- A server keeps few lists for people who take part in nothing
        writer <- taken home.secrets (Home.here server home)
        map (map (const unit))
          (request (Browser.postAs (maybe "" _.session writer) "/lists" (stringify change)))

-- | What one is in a group.
data Standing = Member | NotMember | Unsent | Unknown Trouble

derive instance Eq Standing

-- | Where somebody stands is the server's word: only a member is answered. The
-- | group is not read for it, which takes long for a large one.
standing :: Array String -> Entry -> Aff Standing
standing secrets entry =
  signIn secrets entry >>= case _ of
    Left t -> pure (told t)
    Right actor -> answered actor <#> case _ of
      Right _ -> Member
      Left t -> told t
  where
  told t
    | t.error == "notAMember" = NotMember
    | t.error == wrongKeys.error && Home.unsent entry = Unsent
    | otherwise = Unknown t

-- | How much is said of somebody: a member; an identity whose key was replaced
-- | elsewhere; one the server knows; one it cannot be told about; one never
-- | sent.
rank :: Standing -> Int
rank = case _ of
  Member -> 0
  Unknown t | replaced t -> 1
  NotMember -> 2
  Unknown _ -> 3
  Unsent -> 4

-- | The server says the key kept here was replaced.
replaced :: Trouble -> Boolean
replaced t = t.error == wrongKeys.error && t.detail == "olderKey"

-- | Of several identities for one group, each with where it stands. A file does
-- | not say which was never sent, so the server is asked of each.
standings :: Array String -> Array Entry -> Aff (Array (Tuple Entry Standing))
standings secrets = traverse \entry -> Tuple entry <$> standing secrets entry

-- | The one most is said of first; among equals, the order they had.
ranked :: Array (Tuple Entry Standing) -> Array (Tuple Entry Standing)
ranked = Array.sortWith (rank <<< snd)

-- | Where none of them is known to be a member, what keeps from going on with
-- | another: the server not telling, or else a key replaced elsewhere. Any
-- | other refused key is nothing against the others.
untold :: Array (Tuple Entry Standing) -> Maybe Trouble
untold found =
  if Array.any (snd >>> eq Member) found then Nothing
  else Array.find (\t -> t.error /= wrongKeys.error) troubles <|> Array.find replaced troubles
  where
  troubles = Array.mapMaybe (snd >>> trouble) found
  trouble = case _ of
    Unknown t -> Just t
    _ -> Nothing

-- | The first of these identities that the server takes, signed in.
taken :: Array String -> Array Entry -> Aff (Maybe Actor)
taken secrets entries = case Array.uncons entries of
  Nothing -> pure Nothing
  Just { head, tail } -> signIn secrets head >>= either (const (taken secrets tail)) (pure <<< Just)

-- | Send the first event of an identity, again if it was sent already, and
-- | note that the server took it.
announced :: Array String -> Entry -> Aff (Either Trouble Unit)
announced secrets entry = case entry.pending of
  Nothing -> pure (Right unit)
  Just pending -> case parsed pending.event of
    Left t -> pure (Left t)
    Right (json :: Json) ->
      announce secrets entry { event: json, signed: pending.signed } >>>= \_ -> do
        liftEffect (Home.keep entry { pending = Just pending { sent = true } })
        pure (Right unit)

-- | Put one identity on the keys of the newest secret.
moveKeys :: Array String -> Entry -> Aff (Either Trouble Unit)
moveKeys secrets entry = go 3
  where
  go :: Int -> Aff (Either Trouble Unit)
  go tries = signIn secrets entry >>= case _ of
    -- What never reached the server has no key to replace
    Left t | t.error == wrongKeys.error && Home.unsent entry -> pure (Right unit)
    Left t -> pure (Left t)
    Right actor ->
      history actor >>>= \events ->
        ask
          ( "ask" := "replace"
              ~> "secrets" := secrets
              ~> "tag" := entry.tag
              ~> "history" := events
              ~> jsonEmptyObject
          )
          >>>= (pure <<< decoded)
          >>>= \(next :: { event :: Maybe Json, signed :: Maybe String }) -> case next.event, next.signed of
            Just event, Just signed
              | tries > 0 -> announce secrets entry { event, signed } >>>= \_ -> go (tries - 1)
              | otherwise -> pure (Left { error: "oldKeys", detail: "The server keeps showing the old key." })
            _, _ -> pure (Right unit)

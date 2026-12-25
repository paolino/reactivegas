-- | What concerns all of one's groups: the sealed list the server keeps of
-- | them, the first event of each identity, and the replacement of the keys.
module Reactivegas.Groups
  ( Standing(..)
  , announced
  , moveKeys
  , standing
  , sync
  ) where

import Prelude

import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (for, for_)
import Data.Tuple (Tuple(..), fst, snd)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry, Home, Place)
import Reactivegas.Home as Home
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server (announce, answered, history, signIn, wrongKeys)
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
        -- An identity the server does not have is nobody else's business yet
        let
          onIt = Array.filter (not <<< Home.unsent) (Home.here server now)
          merged = Home.together there (map Home.place onIt)
        -- The list of an older secret is left again for the newest one, which
        -- has none yet: it comes after nothing
        let
          newest = found >>= \f -> if f.at == 0 then Just f.listed else Nothing
          same = maybe (Array.null merged) (\f -> f.at == 0 && merged == theirs) found
        liftEffect Home.giveUp
        written <-
          if same then pure (Right unit)
          else write now server merged (maybe 0.0 _.time newest)
        case written of
          Left { error: "olderChange" } | tries > 1 -> go (tries - 1)
          Left t -> pure (Left t)
          Right _ -> Right <$> arrange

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
        writer <- maybe (pure Nothing) (\e -> signIn home.secrets e <#> either (const Nothing) Just)
          (Array.head (Home.here server home))
        map (map (const unit))
          (request (Browser.postAs (maybe "" _.session writer) "/lists" (stringify change)))

-- | Where one has two places in a group, put the one to use first. The server
-- | says which is a member; it stays as it was if it does not answer for each.
arrange :: Aff Unit
arrange = do
  server <- liftEffect Browser.origin
  home <- liftEffect Home.read
  let
    mine = Home.here server home
    places = map (\one -> Array.filter (\e -> e.group == one.group) mine) (Array.nubByEq (\a b -> a.group == b.group) mine)
  for_ (Array.filter (\p -> Array.length p > 1) places) \several -> do
    stands <- for several \e -> Tuple e.identity <$> standing home.secrets e
    when (Array.all (definite <<< snd) stands) do
      used <-
        ask
          ( "ask" := "use"
              ~> "places" := map Home.place several
              ~> "members" := map fst (Array.filter (\s -> snd s == Member) stands)
              ~> jsonEmptyObject
          )
          >>>= (pure <<< decoded)
      case used of
        Right ({ identity } :: { identity :: String }) -> liftEffect (Home.prefer identity)
        Left _ -> pure unit
  where
  -- keys the server does not take for one of them are no member's
  definite = case _ of
    Unknown t -> t.error == wrongKeys.error
    _ -> true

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

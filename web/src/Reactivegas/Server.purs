-- | Signing in as the identity of a group, reading what only its members
-- | read, and sending what is signed.
module Reactivegas.Server
  ( Actor
  , Holding(..)
  , Loaded
  , Question
  , fromCopy
  , News(..)
  , Stopped(..)
  , announce
  , offer
  , answered
  , signsWith
  , history
  , known
  , look
  , memberHistory
  , news
  , see
  , send
  , signIn
  , unreachable
  , wrongKeys
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Foldable (for_, traverse_)
import Data.Tuple (Tuple(..), fst)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry)
import Reactivegas.Home as Home
import Reactivegas.Kept as Kept
import Reactivegas.Memory as Memory
import Reactivegas.Model (Arrival, View)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Talk (decoded, parsed, request, (>>>=))
import Reactivegas.Words (Words)

-- | An identity signed in, with the secrets its keys come from.
-- | Who is signed in; @older@ when the key the server took is not of the
-- | newest secret.
type Actor = { entry :: Entry, secrets :: Array String, session :: String, older :: Boolean }

-- | A group as this person reads it, with the histories it was read from:
-- | what is signed on it is locked for the members they show.
type Loaded =
  { group :: String
  , head :: String
  , histories :: Object (Array Json)
  -- | The names of the checks of changes of key that came out right
  , checked :: Array String
  , view :: View
  -- | When the server gave it, in seconds
  , read :: Number
  -- | Whether this browser has a copy of it
  , copied :: Boolean
  -- | How much of what the server no longer shows is in the copy
  , holding :: Holding
  -- | Whether it is that copy, because the server does not answer
  , own :: Boolean
  -- | What is asked before anything is signed on it
  , question :: Maybe Question
  -- | Another address the person knew it at
  , from :: Maybe String
  }

-- | A group that is not simply the one the person knows: it lacks what they
-- | had seen, or its admins brought it where it is by their own signatures.
type Question =
  { key :: String
  , lacks :: Boolean
  , arrived :: Maybe Arrival
  -- | Where the person knew it, and who its admins were then
  , from :: Maybe String
  , knew :: Maybe (Array String)
  }

data Holding = Nought | Some | All

derive instance Eq Holding

-- | Why nothing was recorded: a refusal, or what the group about to be signed
-- | on says against it, with that group.
data Stopped = Refused Trouble | Found (Words -> String) Loaded

wrongKeys :: Trouble
wrongKeys =
  { error: "wrongKeys"
  , detail: "The keys kept here are not the ones in use: you replaced them elsewhere. Bring the new ones here, from a file or from the copy on the server."
  }

-- | Sign a new challenge of the server with each key the identity could
-- | have, until it takes one.
signIn :: Array String -> Entry -> Aff (Either Trouble Actor)
signIn secrets entry = go 0 wrongKeys.detail >>= case _ of
  -- Who waits to be added can lose the place to another: the first event,
  -- which asked to join, takes one again
  Left t
    | t.error == wrongKeys.error
    , Just { event, request: Just _, sent: true } <- entry.pending
    , Right (json :: Json) <- parsed event -> offer json *> go 0 wrongKeys.detail
  answer -> pure answer
  where
  -- What the server says of the keys it does not take is kept: that the
  -- group is not there, or that one of them is a key used before
  go :: Int -> String -> Aff (Either Trouble Actor)
  go attempt word = do
    name <- liftEffect Browser.host
    map (_ >>= parsed) (request (Browser.post "/challenges" "{}"))
      >>>= \({ challenge } :: { challenge :: String }) ->
        ask
          ( "ask" := "prove"
              ~> "secrets" := secrets
              ~> "tag" := entry.tag
              ~> "host" := name
              ~> "reader" := entry.identity
              ~> "challenge" := challenge
              ~> "attempt" := attempt
              ~> jsonEmptyObject
          )
          >>>= (pure <<< decoded)
          >>>= \({ signature } :: { signature :: Maybe String }) -> case signature of
            Nothing -> pure (Left wrongKeys { detail = word })
            Just s -> do
              answer <- request $ Browser.post "/sessions"
                (stringify (encodeJson { reader: entry.identity, challenge, signature: s }))
              case answer >>= parsed of
                -- The first two keys are those of the newest secret
                Right ({ session } :: { session :: String }) -> pure (Right { entry, secrets, session, older: attempt >= 2 })
                Left { error: "notProven", detail } -> go (attempt + 1)
                  if detail == "notHere" || detail == "olderKey" then detail
                  else word
                Left t -> pure (Left t)

get :: forall a. (String -> Either Trouble a) -> Actor -> String -> Aff (Either Trouble a)
get from actor url = map (_ >>= from) (request (Browser.getAs actor.session url))

-- | One's own history.
history :: Actor -> Aff (Either Trouble (Array Json))
history actor = get parsed actor ("/kel/" <> actor.entry.identity)

-- | The history of a member of one's group.
memberHistory :: Actor -> String -> Aff (Either Trouble (Array Json))
memberHistory actor prefix = get parsed actor ("/groups/" <> actor.entry.group <> "/kel/" <> prefix)

holds :: Actor -> String -> Aff (Either Trouble Boolean)
holds actor signed =
  history actor >>>= \events ->
    ask
      ( "ask" := "holds"
          ~> "identity" := actor.entry.identity
          ~> "history" := events
          ~> "signed" := signed
          ~> jsonEmptyObject
      )
      >>>= (pure <<< decoded)
      >>>= \(r :: { recorded :: Boolean }) -> pure (Right r.recorded)

notThere :: Trouble
notThere =
  { error: "notRecorded"
  , detail: "This is not in the signed history, whatever the server says. Look again before you repeat it."
  }

-- | Send the first event of who asked to be added. What the server answers
-- | does not matter: the addition says whether it knows them.
offer :: Json -> Aff Unit
offer event = void (request (Browser.post "/kel" (stringify event)))

-- | Send a new identity or a new key. The history must hold it afterwards.
announce :: Array String -> Entry -> { event :: Json, signed :: String } -> Aff (Either Trouble Unit)
announce secrets entry { event, signed } = do
  sent <- request (Browser.post "/kel" (stringify event))
  held <- signIn secrets entry >>>= \actor -> holds actor signed
  pure case sent, held of
    _, Right true -> Right unit
    -- there already, and these keys do not sign for it: they were replaced
    Left there, Left keys | there.error == "alreadyHosted" && keys.error == wrongKeys.error -> Left keys
    Left t, _ -> Left t
    _, Left t -> Left t
    _, _ -> Left notThere

-- | Who is in no group is unknown to the server, or forgotten by it after a
-- | while: its first event goes first, and with it the rest is taken.
known :: Array String -> Entry -> Aff (Either Trouble Unit)
known secrets entry = case entry.pending of
  Just { event, signed, request: Nothing, sent: false } -> case parsed event of
    Left t -> pure (Left t)
    Right (json :: Json) -> announce secrets entry { event: json, signed }
  _ -> pure (Right unit)

-- | Whether the server answers this person about their group.
answered :: Actor -> Aff (Either Trouble Unit)
answered actor = map (const unit) <$> tip actor

-- | The newest action of the group, and where the group went: whether there is
-- | anything new to read.
type Tip = { head :: String, movedTo :: Maybe String }

-- | What the server said of where the group is: gone, or not here yet.
type Placed = { movedTo :: Maybe String, waits :: Maybe String }

tip :: Actor -> Aff (Either Trouble Tip)
tip actor = get parsed actor ("/groups/" <> actor.entry.group)

-- | The server did not answer, or failed, or what stands before it says that
-- | nothing is there: the server's own refusals have a name. Nothing is known of
-- | the group.
unreachable :: Trouble -> Boolean
unreachable t = t.error == "noAnswer" || t.error == "status404" || String.take 7 t.error == "status5"

-- | What a look at the group in view finds. `Otherwise` is all that needs the
-- | group to be read from the start: let in, no longer in, other keys.
data News = Same (Maybe Actor) | Newer Actor Loaded | Unanswered | Otherwise

-- | The key a server says it signs with; nothing before the address for the
-- | one this page is from.
signsWith :: String -> Aff (Either Trouble String)
signsWith url =
  map (_ >>= parsed) (request (Browser.get (url <> "/server")))
    >>>= \(it :: { key :: String }) -> pure (Right it.key)

-- | Ask only for the newest action, and read the group if it is another, or if
-- | time alone may have changed it. The session in use serves until the server
-- | wants a new one.
news :: Array String -> Maybe Actor -> Entry -> Maybe Loaded -> Boolean -> Aff News
news secrets known entry loaded thorough = case known of
  Just actor -> tip actor >>= case _ of
    Left { error: "notSignedIn" } -> fresh
    answer -> found actor answer
  Nothing -> fresh
  where
  fresh = signIn secrets entry >>= case _ of
    Left t -> pure (without Nothing t)
    Right actor -> tip actor >>= found actor
  found actor = case _, loaded of
    Left t, _ -> pure (without (Just actor) t)
    Right _, Nothing -> pure Otherwise
    Right newest, Just l
      | not thorough && not l.own && newest.head == l.head && newest.movedTo == l.view.movedTo -> pure (Same (Just actor))
      | otherwise -> either (without (Just actor)) (Newer actor <<< _.loaded) <$> look actor (Just l) ""
  -- who waits to be let in is told nothing until they are
  without actor t
    | unreachable t = Unanswered
    | isNothing loaded = Same actor
    | otherwise = Otherwise

-- | Read a group and let the rules rebuild it from its signed histories.
see :: Actor -> Aff (Either Trouble Loaded)
see actor = map _.loaded <$> look actor Nothing ""

-- | The same, and whether a signed event, by its digest, is part of it. The
-- | server is asked only for what is not here: in the group in view, or else in
-- | the copy.
look :: Actor -> Maybe Loaded -> String -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
look actor shown signed = do
  here <- maybe (maybe Object.empty _.histories <$> Kept.kept actor.entry.group) (pure <<< _.histories) shown
  once here >>= case _ of
    -- Said only if it is still missing on a second reading, made after what is
    -- remembered was read, and from nothing but what the server has
    Right { loaded } | isJust loaded.view.missing -> once Object.empty
    answer -> pure answer
  where
  once here = do
    before <- liftEffect (Memory.remembered actor.entry.group)
    said <- liftEffect (Memory.said actor.entry.group)
    read before said actor here signed

-- | A group as the server gives it to who has some of it: of each history, what
-- | comes after that.
type Given =
  { head :: String
  , kels :: Array { prefix :: String, tip :: String }
  , movedTo :: Maybe String
  , waits :: Maybe String
  , said :: Maybe Json
  , news :: Object (Array Json)
  }

whatIsNew :: Actor -> Object (Array Json) -> Aff (Either Trouble Given)
whatIsNew actor here =
  map (_ >>= parsed) $ request $ Browser.postAs actor.session ("/groups/" <> actor.entry.group <> "/news") $
    stringify (encodeJson { have: map (\events -> Array.length events - 1) (Object.filter (not <<< Array.null) here) })

read :: Memory.Actions -> Maybe Json -> Actor -> Object (Array Json) -> String -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
read before saidBefore actor here signed =
  whatIsNew actor here
    >>>= \index -> do
      now <- liftEffect Browser.now
      let
        group = actor.entry.group
        whole k = Tuple k.prefix (events here <> events index.news)
          where
          events = fromMaybe [] <<< Object.lookup k.prefix
      -- what was found right before is not made again; a reading that
      -- stops leaves what was kept
      earlier <- Kept.kept group
      let
        copy = { read: now, head: index.head, movedTo: fromMaybe "" index.movedTo, histories: Object.fromFoldable (map whole index.kels), checked: maybe [] _.checked earlier }
      answer <- rebuilt actor.secrets actor.entry now copy index.waits { signed, before, said: index.said, saidBefore }
      case answer of
        -- A server put back to an older file may have gone on otherwise: what is
        -- here and what it says next are then no one history. Or it has only
        -- less: the reading takes all that is here, and what the server lacks
        -- shows by where it says the group and every history end: a change of
        -- key is no action of the group. Nothing is kept of either
        _ | not (Object.isEmpty here) && not (agrees index copy.histories answer) -> read before saidBefore actor Object.empty signed
        -- A group that waits, or that the person has not yet said yes
        -- to, takes the place of nothing they have
        Right found@{ loaded: { view, question } }
          | isJust view.waiting || isJust question -> do
              there <- Kept.kept group
              pure (Right found { loaded = found.loaded { copied = isJust there } })
        Right found@{ loaded: { view } } | isNothing view.missing -> do
          when (isNothing view.movedTo) $ liftEffect do
            Memory.keep group view.actions
            -- another tab may have read more meanwhile, with a later answer
            seen <- Memory.remembered group
            when (Array.length seen == Array.length view.actions) $ traverse_ (Memory.keepSaid group) view.server.said
            Memory.keepAdmins group view.admins
            Memory.dropHad group
            Memory.dropFrom group
          copied <- Kept.keep group copy { checked = found.loaded.checked }
          pure (Right found { loaded = found.loaded { copied = copied } })
        -- what is missing now may still be in the copy, which stays as it is
        Right found -> do
          there <- Kept.kept group
          let
            holding = case _.head <$> there of
              Just head
                | Just head == map fst (Array.last before) -> All
                | not (Array.any (\(Tuple shown _) -> shown == head) found.loaded.view.actions) -> Some
              _ -> Nought
          pure (Right found { loaded = found.loaded { copied = isJust there, holding = holding } })
        _ -> pure answer
  where
  agrees index joined = case _ of
    Left t -> not (Array.elem t.error [ "groupNotBelievable", "historyNotBelievable" ])
    Right { loaded } -> map fst (Array.last loaded.view.actions) == Just index.head
      && Array.all (\k -> (digest =<< Array.last =<< Object.lookup k.prefix joined) == Just k.tip) index.kels
  digest event = hush (decodeJson event) <#> \(it :: { event :: { d :: String } }) -> it.event.d

-- | What the rules make of the signed histories of a group.
rebuilt
  :: Array String
  -> Entry
  -> Number
  -> Kept.Copy
  -> Maybe String
  -> { signed :: String, before :: Memory.Actions, said :: Maybe Json, saidBefore :: Maybe Json }
  -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
rebuilt secrets entry now { read: given, head, movedTo, histories, checked } waits { signed, before, said, saidBefore } = do
  had <- liftEffect (Memory.had entry.group)
  knew <- liftEffect (Memory.admins entry.group)
  agreed <- liftEffect (Memory.agreed entry.group)
  known <- liftEffect (Memory.remembered entry.group)
  home <- liftEffect Home.read
  origin <- liftEffect Browser.origin
  -- Where the person was in the group before, on another address: kept, since
  -- the entry that says it is replaced by the one for here
  let elsewhere = _.server <$> Array.find (\e -> e.group == entry.group && e.server /= entry.server) home.entries
  liftEffect (traverse_ (Memory.broughtFrom entry.group) elsewhere)
  left <- liftEffect (Memory.knownFrom entry.group)
  ask
    ( "ask" := "see"
        ~> "group" := entry.group
        ~> "head" := head
        ~> "histories" := histories
        ~> "identity" := entry.identity
        ~> "secrets" := secrets
        ~> "tag" := entry.tag
        ~> "now" := now
        ~> "signed" := signed
        ~> "movedTo" := (if movedTo == "" then Nothing else Just movedTo)
        ~> "waits" := waits
        ~> "had" := map _.head had
        ~> "remembered" := before
        -- who never saw it, by any record there is of it, is not asked of an
        -- arrival
        ~> "knew" := (isJust had || isJust left || not (Array.null known))
        ~> "agreed" := agreed
        ~> "said" := said
        ~> "saidBefore" := saidBefore
        ~> "checked" := checked
        ~> jsonEmptyObject
    ) <#> \answer -> do
    json <- answer
    view <- decoded json
    { recorded } <- decoded json :: Either Trouble { recorded :: Boolean }
    found <- decoded json :: Either Trouble { checked :: Array String }
    let
      from = Array.find (_ /= origin) (Array.catMaybes [ map _.server had, left, elsewhere ])
      knownAdmins = map _.admins had <|> knew
      -- what there is to ask, by the one rule, with what is known here of where
      question = view.question <#> \q ->
        { key: q.key, lacks: q.lacks, arrived: q.arrival, from, knew: knownAdmins }
    pure { loaded: { group: entry.group, head, histories, checked: found.checked, view, read: given, copied: false, holding: Nought, own: false, question, from }, recorded }

-- | The group as this browser last read it, if it kept a copy that can be read.
-- | A copy that only a newer program can judge is told as that.
fromCopy :: Array String -> Entry -> Aff (Either Trouble (Maybe Loaded))
fromCopy secrets entry = Kept.kept entry.group >>= case _ of
  Nothing -> pure (Right Nothing)
  Just copy -> do
    now <- liftEffect Browser.now
    said <- liftEffect (Memory.said entry.group)
    answer <- rebuilt secrets entry now copy Nothing { signed: "", before: [], said, saidBefore: Nothing }
    pure case answer of
      Left t | t.error == "newerKind" -> Left t
      _ -> Right (hush answer <#> \{ loaded } -> loaded { copied = true, own = true, question = Nothing })

-- | Sign a payload on top of a group (or of nothing, to create one) and
-- | send it. It is done when the histories, read again, hold it: the server's
-- | answer alone is never reported. If somebody signed in between, try again
-- | on the new group; a new attempt takes the place of the earlier ones in
-- | one's history, so one press of a button is recorded once at most.
-- |
-- | @against@ says why it must not be signed on a group, and is asked of every
-- | group it is about to be signed on, the ones read for another attempt too.
-- |
-- | The group afterwards, or nothing if the signer reads it no more.
send :: Array String -> Entry -> Maybe Loaded -> (Loaded -> Maybe (Words -> String)) -> Json -> Aff (Either Stopped (Maybe Loaded))
send secrets entry loaded against payload = go 5 [] loaded
  where
  go :: Int -> Array String -> Maybe Loaded -> Aff (Either Stopped (Maybe Loaded))
  go n tried top = case top >>= \l -> map (\why -> Found why l) (lost l <|> against l) of
    Just stopped -> pure (Left stopped)
    Nothing -> map (either (Left <<< Refused) identity) $ signIn secrets entry >>>= \actor -> history actor >>>= \events -> letIn actor >>>= \theirs -> do
      now <- liftEffect Browser.now
      key <- liftEffect randomHex
      nonce <- liftEffect randomHex
      ask
        ( "ask" := "sign"
            ~> "history" := events
            ~> "secrets" := secrets
            ~> "tag" := entry.tag
            ~> "time" := max now (maybe 0.0 _.view.time top)
            ~> "place" := maybe jsonNull (\l -> encodeJson { group: l.group, head: l.head }) top
            ~> "payload" := payload
            ~> "histories" := Object.union theirs (maybe Object.empty _.histories top)
            ~> "random" := [ key, nonce ]
            ~> "tried" := tried
            ~> "checked" := maybe [] _.checked top
            ~> jsonEmptyObject
        )
        >>>= (pure <<< decoded)
        >>>= \(made :: { event :: Maybe Json, signed :: String }) -> do
          sent <- case made.event of
            Just event -> request (Browser.post "/actions" (stringify event))
            Nothing -> pure (Right "")
          after <- signIn secrets entry >>>= \a -> look a top made.signed
          case after, sent of
            Right { recorded: true, loaded: there }, _ -> pure (Right (Right (Just there)))
            Right { loaded: there }, Left t
              | n > 1 && map _.group top == Just there.group && Array.elem t.error [ "prevNotHead", "notTipSuccessor", "keyNeeded", "keyNotForThem" ] ->
                  Right <$> go (n - 1) (Array.cons made.signed tried) (Just there)
            Left { error: "notAMember" }, _ -> map (map Right) (gone made.signed sent)
            Right _, Left t | t.error /= "noAnswer" -> pure (Left t)
            Left _, Left t | not (unreachable t) -> pure (Left t)
            Right _, Right receipt -> either (const (Left notThere)) (Right <<< Left) <$> withheld receipt
            Right _, _ -> pure (Left notThere)
            Left _, _ -> pure (Left notKnown)
  -- The server took the action and shows a group without it. If it signed that
  -- it had it, that is remembered, as if the action had been seen
  withheld receipt = case parsed receipt :: Either Trouble { head :: String, said :: Json } of
    Left t -> pure (Left t)
    Right { head, said } -> do
      now <- liftEffect Browser.now
      before <- liftEffect (Memory.remembered entry.group)
      let withIt = Array.snoc before (Tuple head now)
      signIn secrets entry >>>= (\a -> read withIt (Just said) a Object.empty "") >>= case _ of
        Right { loaded: l } | Just { signed: Just { byAnother } } <- l.view.missing -> do
          liftEffect do
            Memory.keep entry.group [ Tuple head now ]
            Memory.keepSaid entry.group said
          pure (Right (Found (if byAnother then _.lost.withheldByAnother else _.lost.withheld) l))
        Right _ -> pure (Left notThere)
        Left t -> pure (Left t)
  -- Nothing is signed on a group that lost actions until the person goes on
  lost l
    | l.own = Just _.kept.nothingSigned
    | isJust l.question = Just _.elsewhere.nothingSigned
    | otherwise = map (\_ -> \w -> w.lost.nothingSigned) l.view.missing
  -- The key of the group is locked for who is let in: their history has theirs
  letIn actor = case decodeJson payload of
    Right ({ t: "add", member } :: { t :: String, member :: String }) ->
      map (map (Object.singleton member)) (memberHistory actor member)
    _ -> pure (Right Object.empty)
  -- Who left, or was removed meanwhile, has only their own history to see
  gone signed sent =
    (signIn secrets entry >>>= \a -> holds a signed) <#> case _, sent of
      Right true, _ -> Right Nothing
      Right _, Left t | t.error /= "noAnswer" -> Left t
      Left _, Left t | not (unreachable t) -> Left t
      _, _ -> Left notKnown
  notKnown =
    { error: "notKnown"
    , detail: "It is not known whether this was recorded. Read the group again before you repeat it."
    }

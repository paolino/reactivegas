-- | Signing in as the identity of a group, reading what only its members
-- | read, and sending what is signed.
module Reactivegas.Server
  ( Actor
  , Holding(..)
  , Loaded
  , Older
  , Question
  , fromCopy
  , News(..)
  , Stopped(..)
  , announce
  , offer
  , answered
  , signsWith
  , everything
  , history
  , known
  , look
  , memberHistory
  , news
  , see
  , send
  , signIn
  , unreachable
  , withOlder
  , wrongKeys
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, jsonEmptyObject, jsonNull, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Data.Array as Array
import Data.Either (Either(..), either, hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Foldable (traverse_)
import Data.Set as Set
import Data.String as String
import Data.Tuple (Tuple(..), fst, snd)
import Effect.Aff (Aff, Milliseconds(..), delay)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Browser as Browser
import Reactivegas.Home (Entry)
import Reactivegas.Home as Home
import Reactivegas.Kept as Kept
import Reactivegas.Memory as Memory
import Reactivegas.Model (Arrival, NotCounted, View, commonFund)
import Reactivegas.Past (Movement, Over)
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
  -- | What it is read on from. What only grows, its movements and the like, is
  -- | in the view as far as it came after that
  , base :: Kept.Base
  , view :: View
  -- | The latest of what came before
  , older :: Older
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
  -- | What moved the reader's money in this browser's copy and is not in the
  -- | group as it is shown, where the admins chose to go on without some of it
  , dropped :: Array Movement
  -- | Another address the person knew it at
  , from :: Maybe String
  }

-- | A group that is not simply the one the person knows: it lacks what they
-- | had seen, or its admins brought it where it is by their own signatures.
type Question =
  -- | What a yes is kept as; nothing where it lacks something and the admins the
  -- | person knew do not stand by that: no yes goes past it
  { key :: Maybe String
  , arrived :: Maybe Arrival
  -- | Where the person knew it, and who its admins were then
  , from :: Maybe String
  , knew :: Maybe (Array String)
  -- | Whether something they had seen is not there, also where which is not known
  , lacks :: Boolean
  }

-- | Of what moved an account, the latest rows that this browser put away, and how
-- | many there are in all; of the others, how many are not in the view.
type Older =
  { own :: { rows :: Array Movement, count :: Int }
  , fund :: { rows :: Array Movement, count :: Int }
  , cash :: { rows :: Array Movement, count :: Int }
  , over :: Int
  , notCounted :: Int
  -- | How many of those in the view are from there, and how many rows of each
  -- | are asked for
  , brought :: { over :: Int, notCounted :: Int }
  , many :: Int
  }

noneOlder :: Older
noneOlder =
  { own: { rows: [], count: 0 }, fund: { rows: [], count: 0 }, cash: { rows: [], count: 0 }, over: 0, notCounted: 0, brought: { over: 0, notCounted: 0 }, many: latest }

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
type Tip = { head :: String, movedTo :: Maybe String, kels :: Array { prefix :: String, tip :: String } }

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
      | not thorough && (not l.own || isJust l.view.missing) && newest.head == l.head && newest.movedTo == l.view.movedTo && Array.all (\k -> Object.lookup k.prefix l.view.ends == Just k.tip) newest.kels -> pure (Same (Just actor))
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
-- | server is asked only for what is not here: after the group in view, or else
-- | after what is kept.
look :: Actor -> Maybe Loaded -> String -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
look actor shown signed = go 5 shown
  where
  group = actor.entry.group

  go :: Int -> Maybe Loaded -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
  go n top = do
    keeps <- Kept.wanted group
    base <- case top of
      Just { base } | keeps || not (Kept.goesOn base) -> pure base
      _ -> Kept.kept group >>= case _ of
        Just there -> pure there
        Nothing -> if keeps then fromMaybe Kept.inPieces <$> Kept.begun group else pure Kept.atStart
    once base >>= case _ of
      -- another tab has put away more: it is read on from there
      Right (Tuple Kept.Moved _) | n > 1 -> go (n - 1) Nothing
      -- Said only if it is still missing on a second reading, made after what
      -- is remembered was read, and from nothing but what the server has
      Right (Tuple _ { loaded }) | isJust loaded.view.missing -> map snd <$> once Kept.atStart
      answer -> pure (map snd answer)
  once base = do
    before <- if Kept.goesOn base && not base.part then pure [] else remembered group
    said <- liftEffect (Memory.said group)
    read (maybe latest _.older.many shown) before said actor base signed

-- | Every action of a group that was ever read here, with its time.
remembered :: String -> Aff Memory.Actions
remembered group = do
  put <- Kept.actions group
  later <- liftEffect (Memory.remembered group)
  gone <- liftEffect (Memory.givenUp group)
  let there = Set.fromFoldable (gone <> map fst put)
  pure (Array.filter (\a -> not (Array.elem (fst a) gone)) put <> Array.filter (\a -> not (Set.member (fst a) there)) later)

-- | A group as the server gives it to who has some of it: of each history, what
-- | comes after that.
type Given =
  { head :: String
  , kels :: Array { prefix :: String, tip :: String }
  , movedTo :: Maybe String
  , waits :: Maybe String
  , said :: Maybe Json
  , news :: Object (Array Json)
  -- | Where this ends, if there is more after it, and every change of the
  -- | group's key, by which the reader opens what is in it
  , cut :: Maybe String
  , keys :: Maybe Json
  }

whatIsNew :: Actor -> Object Int -> Aff (Either Trouble Given)
whatIsNew actor have = map _.given <$> newsOf actor (encodeJson { have })

-- | The same, some actions at a time. A server that does not know how gives all
-- | of it.
nextOf :: Actor -> Int -> Object Int -> Aff (Either Trouble { given :: Given, size :: Int })
nextOf actor most have = newsOf actor (encodeJson { have, most, keys: true }) >>= case _ of
  Left { error: "notDecodable" } -> newsOf actor (encodeJson { have })
  answer -> pure answer

-- | What is answered, and how long the answer is.
newsOf :: Actor -> Json -> Aff (Either Trouble { given :: Given, size :: Int })
newsOf actor asked =
  map (_ >>= \text -> { given: _, size: String.length text } <$> parsed text) $ request $ Browser.postAs actor.session ("/groups/" <> actor.entry.group <> "/news") (stringify asked)

-- | How many actions are read first by who reads a group from its start.
atOnce :: Int
atOnce = 50

-- | And by who comes back to it: they have rarely missed this many.
whenBack :: Int
whenBack = 300

-- | How many are read next, when this many were an answer of this size: about a
-- | million characters at a time, however much is in an action.
nextTime :: Int -> Int -> Int
nextTime most size = clamp 10 1000 (most * 1000 / max 1 (size / 1000))

-- | Every signed action of a group, from its server.
everything :: Actor -> Aff (Either Trouble (Object (Array Json)))
everything actor = map (map _.news) (whatIsNew actor Object.empty)

read :: Int -> Memory.Actions -> Maybe Json -> Actor -> Kept.Base -> String -> Aff (Either Trouble (Tuple Kept.Kept { loaded :: Loaded, recorded :: Boolean }))
read many before saidBefore actor first = go (if first.part then atOnce else whenBack) first
  where
  group = actor.entry.group

  -- some actions at a time, where what is read can be put away
  go most here signed
    | here.part || Kept.goesOn here = nextOf actor most (Kept.have here) >>>= \{ given, size } -> piece most here signed given size
    | otherwise = all here signed

  -- all there is after what is here
  all here signed = whatIsNew actor (Kept.have here) >>>= toTheEnd here signed

  piece most here signed index size = case index.cut of
    -- Who comes back takes each piece as if they had connected then. Where there
    -- is something to ask them, or to tell, all that is new is read at once
    Just cut | not here.part -> do
      now <- liftEffect Browser.now
      answer <-
        if isJust index.movedTo || isJust index.waits then pure Nothing
        else Just <$> rebuilt actor.secrets actor.entry now (upTo cut now here index) Nothing { signed: "", before, said: Nothing, saidBefore: Nothing, keys: index.keys, theirs: true }
      case answer of
        Just found@(Right { next, answer: { loaded: l } }) | isNothing l.question && isNothing l.view.missing ->
          -- just after members changed there is nothing to go on from
          if isNothing next then go (2 * most) here signed
          else kept here "" index found >>>= \read'@(Tuple put { loaded }) -> case put of
            Kept.Done -> go (nextTime most size) loaded.base signed
            -- another tab has put away more: it is read on from there
            Kept.Moved -> pure (Right read')
            Kept.Not -> all here signed
        _ -> all here signed
    Just cut -> do
      now <- liftEffect Browser.now
      let base = upTo cut now here index
      rebuilt actor.secrets actor.entry now base Nothing { signed: "", before, said: Nothing, saidBefore: Nothing, keys: index.keys, theirs: false } >>= case _ of
        -- just after members changed there is nothing to go on from
        Right { next: Nothing } -> go (2 * most) here signed
        Right found@{ answer: { loaded: l } } -> do
          let { base: next, rows } = away here found l
          Kept.keepPiece group here next base.news rows >>= case _ of
            Kept.Done -> go (nextTime most size) next { part = true } signed
            -- another tab reads it too
            Kept.Moved -> Kept.begun group >>= maybe (whole signed) (\there -> go atOnce there signed)
            Kept.Not -> whole signed
        -- what was read before was of another history
        Left _ | Kept.goesOn here -> whole signed
        Left t -> pure (Left t)
    Nothing -> toTheEnd here signed index

  upTo cut now here index =
    here { read = now, latest = cut, news = Object.filter (not <<< Array.null) (Object.unionWith (<>) here.news index.news) }

  -- all of it at once, from nothing but what the server has
  whole signed = Kept.dropBegun group *> go atOnce Kept.atStart signed

  toTheEnd here signed index = do
    now <- liftEffect Browser.now
    let
      base = here
        { read = now
        , latest = index.head
        , movedTo = fromMaybe "" index.movedTo
        -- who is in the group no more is among them no more
        , news = Object.filter (not <<< Array.null) (Object.unionWith (<>) (Object.filterKeys (\who -> Array.any (\k -> k.prefix == who) index.kels) here.news) index.news)
        }
    answer <- rebuilt actor.secrets actor.entry now base index.waits { signed, before, said: index.said, saidBefore, keys: Nothing, theirs: false }
    case answer of
      -- A server put back to an older file may have gone on otherwise: what is
      -- here and what it says next are then no one history. Or it has only
      -- less: the reading takes all that is here, and what the server lacks
      -- shows by where it says the group and every history end: a change of
      -- key is no action of the group. Nothing is kept of either. Nor is what
      -- was kept of somebody else, or by a program that this one is not
      _ | not (Object.isEmpty (Kept.have here)) && not (agrees index base answer) ->
        if here.part then whole signed
        else do
          all <- if Array.null before then remembered group else pure before
          read many all saidBefore actor Kept.atStart signed
      -- A group that waits, or that the person has not yet said yes
      -- to, takes the place of nothing they have
      Right found@{ answer: { loaded: l@{ view, question } } }
        | isJust view.waiting || (isJust question && (isNothing view.missing || isJust (question >>= _.key))) -> do
            there <- Kept.kept group
            own <- if isNothing view.missing || isNothing there then pure Nothing else join <<< hush <$> fromCopy actor.secrets actor.entry
            let mine shown = Array.filter (\m -> Array.any (\x -> x.account == actor.entry.identity) m.lines) (shown.older.own.rows <> shown.view.movements)
            l' <- withOlder actor.entry.identity many l
            pure (Right (Tuple Kept.Not found.answer { loaded = l' { copied = isJust there, holding = holding there before view, dropped = maybe [] (\o -> Array.filter (\m -> not (Array.elem m view.movements)) (mine o)) own } }))
      -- Who is an admin now has every action here
      Right { answer: { loaded: { view } } }
        | Kept.goesOn here && not here.logged && Array.elem actor.entry.identity view.admins && isNothing view.missing -> do
            all <- remembered group
            keeps <- Kept.wanted group
            if keeps then Kept.begun group >>= \there -> read many all saidBefore actor (fromMaybe Kept.inPieces there) signed else kept here signed index answer
      _ -> kept here signed index answer

  kept here signed index = case _ of
    Right found@{ answer: { loaded: l@{ view } } } | isNothing view.missing -> do
      -- what they go on without is given up first: whatever is interrupted, it
      -- is not missing any more
      liftEffect (Memory.giveUp group found.gaveUp)
      Tuple put loaded <- putAway here found l
      when (isNothing view.movedTo && put /= Kept.Moved) $ liftEffect do
        -- what is put away need not be remembered beside it
        Memory.keep group view.actions
        when (put == Kept.Done && Kept.goesOn loaded.base) (Memory.renew group)
        -- another tab may have read more meanwhile, with a later answer
        seen <- Memory.remembered group
        when (map fst (Array.last seen) == Just index.head) $ traverse_ (Memory.keepSaid group) view.server.said
        Memory.keepAdmins group view.admins
        Memory.keepEnds group view.ends
        Memory.dropHad group
        Memory.dropFrom group
      -- one that was put away by another tab is in no reading that goes on
      recorded <- if found.answer.recorded || signed == "" then pure found.answer.recorded else not <<< Array.null <$> Kept.among group loaded.base [ signed ]
      pure (Right (Tuple put { loaded, recorded }))
    -- What is kept here stays as it is and stays on show, until the server has
    -- again what is missing or the admins choose to go on without. It may still be
    -- here
    Right { answer: found } -> do
      there <- Kept.kept group
      own <- if isNothing there then pure Nothing else join <<< hush <$> fromCopy actor.secrets actor.entry
      let
        now = found.loaded
        shown = maybe now (\l -> l { head = now.head, read = now.read, view = l.view { missing = now.view.missing, server = now.view.server } }) own
      pure (Right (Tuple Kept.Not found { loaded = shown { copied = isJust there, holding = holding there before found.loaded.view } }))
    Left t -> pure (Left t)
  -- How much of what is not in this view this browser still has
  holding there seen view = case there of
    Just base | base.logged || not (Kept.goesOn base) ->
      if Just base.latest == map fst (Array.last seen) then All
      else if not (Array.any (\(Tuple shown _) -> shown == base.latest) view.actions) then Some
      else Nought
    _ -> Nought
  -- What there is to put away: what the group has come to, and what will be told
  -- no more
  away here found l =
    let
      base = l.base { count = l.view.count }
      -- a key changed after somebody's last action is not in it yet
      later have = Object.filter (not <<< Array.null) (Object.mapWithKey (\who -> Array.drop (number have who - number here.have who)) base.news)
      number have who = fromMaybe (-1) (Object.lookup who have)
      next = found.next <#> \k -> base
        { from = k.point, have = k.have, tips = k.tips, head = base.latest, news = later k.have, settled = l.view.count }

      first :: forall a. Int -> Array a -> Array a
      first = Array.take
      rows = case found.next of
        Nothing -> { movements: [], over: [], notCounted: [], actions: [] }
        Just k ->
          { movements: first k.movements found.rows.movements
          , over: first k.over found.rows.over
          , notCounted: first k.notCounted found.rows.notCounted
          , actions: l.view.actions
          }
    in
      { base: fromMaybe base next, next, rows }
  -- What the group has come to is put away, and what brought it there is let go.
  -- Where nothing can be put away, the reading stays as it is in the page
  putAway here found l = do
    let { base, next, rows } = away here found l
    gone <- liftEffect (Memory.givenUp l.group)
    put <- Kept.keep l.group gone (Array.elem actor.entry.identity l.view.admins) here base l.base.news rows
    case put, next, found.next of
      Kept.Done, Just after, Just k -> do
        there <- Kept.kept l.group
        let
          left = l
            { base = after { logged = maybe false _.logged there, part = false }
            , copied = true
            , view = l.view
                { movements = Array.drop k.movements l.view.movements
                , over = Array.drop k.over l.view.over
                , notCounted = Array.drop k.notCounted l.view.notCounted
                , actions = []
                }
            }
        Tuple put <$> withOlder actor.entry.identity many left
      Kept.Moved, _, _ -> pure (Tuple put l)
      _, _, _ -> do
        there <- isJust <$> Kept.kept l.group
        Tuple put <$> withOlder actor.entry.identity many l { copied = there }
  agrees index base = case _ of
    Left t -> not (Array.elem t.error [ "groupNotBelievable", "historyNotBelievable", "notKept" ])
    Right { answer: { loaded } } -> fromMaybe base.head (map fst (Array.last loaded.view.actions)) == index.head
      && Array.all (\k -> tipOf base k.prefix == Just k.tip) index.kels
  tipOf base who = case Array.last =<< Object.lookup who base.news of
    Just event -> digest event
    Nothing -> Object.lookup who base.tips
  digest event = hush (decodeJson event) <#> \(it :: { event :: { d :: String } }) -> it.event.d

-- | How many rows of the past are brought at first.
latest :: Int
latest = 25

-- | The group with the latest of what came before what it was read on from, as
-- | many rows as these, and the purchases over that were written about last.
withOlder :: String -> Int -> Loaded -> Aff Loaded
withOlder me many shown
  | not (Kept.goesOn shown.base) = pure shown
  | otherwise = do
      let
        { brought } = shown.older
        l = shown { view = shown.view { over = Array.drop brought.over shown.view.over, notCounted = Array.drop brought.notCounted shown.view.notCounted } }
        about s = if s.about.t == "purchase" then { purchase: _, time: _ } <$> s.about.name <*> s.about.time else Nothing
        talked = Array.takeEnd latest (Array.nub (Array.mapMaybe about l.view.supply.statements))
      there <- Kept.older l.group l.base { own: me, fund: commonFund, cash: me, many, talked }
      let
        rows :: forall a. DecodeJson a => Array Json -> Array a
        rows = Array.mapMaybe (hush <<< decodeJson)
        moves some = { rows: rows some.rows, count: some.count } :: { rows :: Array Movement, count :: Int }
        recent = rows there.over.rows :: Array Over
        same a b = a.purchase == b.purchase && a.nth == b.nth
        other = Array.filter (\o -> not (Array.any (same o) recent)) (rows there.talked)
        uncounted = rows there.notCounted.rows :: Array NotCounted
      pure l
        { older =
            { own: moves there.own
            , fund: moves there.fund
            , cash: moves there.cash
            , over: there.over.count - Array.length recent - Array.length other
            , notCounted: there.notCounted.count - Array.length uncounted
            , brought: { over: Array.length other + Array.length recent, notCounted: Array.length uncounted }
            , many
            }
        , view = l.view
            { over = Array.sortWith _.time (other <> recent) <> l.view.over
            , notCounted = uncounted <> l.view.notCounted
            }
        }

-- | What the group has come to, to go on from the next time, and how many of
-- | the rows that were found will be told no more.
type Next = { point :: Json, have :: Object Int, tips :: Object String, movements :: Int, over :: Int, notCounted :: Int }

-- | The parts of an answer that are put away as they are.
type Found =
  { answer :: { loaded :: Loaded, recorded :: Boolean }
  , next :: Maybe Next
  -- | What the person had seen and goes on without, by their yes
  , gaveUp :: Array String
  , rows :: { movements :: Array Json, over :: Array Json, notCounted :: Array Json }
  }

-- | What the rules make of a group, going on from what it had come to.
rebuilt
  :: Array String
  -> Entry
  -> Number
  -> Kept.Base
  -> Maybe String
  -> { signed :: String, before :: Memory.Actions, said :: Maybe Json, saidBefore :: Maybe Json, keys :: Maybe Json, theirs :: Boolean }
  -> Aff (Either Trouble Found)
rebuilt secrets entry now base waits { signed, before, said, saidBefore, keys, theirs } = do
  gone <- liftEffect (Memory.givenUp entry.group)
  had <- Array.find (\h -> not (Array.elem h.head gone)) <<< Array.fromFoldable <$> liftEffect (Memory.had entry.group)
  knew <- liftEffect (Memory.admins entry.group)
  ends <- liftEffect (Memory.ends entry.group)
  agreed <- liftEffect (Memory.agreed entry.group)
  known <- liftEffect (Memory.remembered entry.group)
  -- what somebody knew of the group elsewhere, or in a page of before, may be
  -- of long ago: no reading that goes on shows it
  let seenHere = if Kept.goesOn base && not base.part then known else before
  settled <- if Kept.goesOn base then Kept.among entry.group base (Array.fromFoldable (map _.head had) <> map fst seenHere) else pure []
  let unsettled digest = not (Array.elem digest settled)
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
        ~> "head" := base.latest
        ~> "from" := (if Kept.goesOn base then Just base.from else Nothing)
        ~> "histories" := base.news
        ~> "identity" := entry.identity
        ~> "secrets" := secrets
        ~> "tag" := entry.tag
        ~> "now" := now
        ~> "signed" := signed
        ~> "movedTo" := (if base.movedTo == "" then Nothing else Just base.movedTo)
        ~> "waits" := waits
        ~> "had" := Array.find unsettled (Array.fromFoldable (map _.head had))
        ~> "hadTime" := map _.time had
        ~> "admins" := (map _.admins had <|> knew)
        ~> "ends" := ends
        ~> "givenUp" := gone
        ~> "remembered" := Array.filter (unsettled <<< fst) seenHere
        -- who never saw it, by any record there is of it, is not asked of an
        -- arrival
        ~> "knew" := (isJust had || isJust left || not (Array.null known))
        ~> "agreed" := agreed
        ~> "said" := said
        ~> "saidBefore" := saidBefore
        ~> "checked" := base.checked
        ~> "keys" := keys
        ~> "theirs" := theirs
        ~> jsonEmptyObject
    ) <#> \answer -> do
    json <- answer
    view <- decoded json
    { recorded } <- decoded json :: Either Trouble { recorded :: Boolean }
    found <- decoded json :: Either Trouble { checked :: Array String, gaveUp :: Array String, movements :: Array Json, over :: Array Json, notCounted :: Array Json }
    { kept: next } <- decoded json :: Either Trouble { kept :: Maybe Next }
    let
      from = Array.find (_ /= origin) (Array.catMaybes [ map _.server had, left, elsewhere ])
      knownAdmins = map _.admins had <|> knew
      -- what there is to ask, by the one rule, with what is known here of where
      question = view.question <#> \q ->
        { key: q.key, arrived: q.arrival, from, knew: knownAdmins, lacks: q.lacks }
      loaded =
        { group: entry.group
        , head: base.latest
        , base: base { checked = found.checked }
        , view
        , older: noneOlder
        , read: base.read
        , copied: false
        , holding: Nought
        , dropped: []
        , own: false
        , question
        , from
        }
    pure { answer: { loaded, recorded }, next, gaveUp: found.gaveUp, rows: { movements: found.movements, over: found.over, notCounted: found.notCounted } }

-- | The group as this browser last read it, if it kept it and that can be read.
-- | One that only a newer program can judge is told as that.
fromCopy :: Array String -> Entry -> Aff (Either Trouble (Maybe Loaded))
fromCopy secrets entry = Kept.kept entry.group >>= case _ of
  Nothing -> pure (Right Nothing)
  Just base -> do
    now <- liftEffect Browser.now
    said <- liftEffect (Memory.said entry.group)
    answer <- rebuilt secrets entry now base Nothing { signed: "", before: [], said, saidBefore: Nothing, keys: Nothing, theirs: false }
    case answer of
      Left t | t.error == "newerKind" -> pure (Left t)
      Left _ -> pure (Right Nothing)
      Right { answer: { loaded } } -> Right <<< Just <$> withOlder entry.identity latest loaded { copied = true, own = true, question = Nothing }

-- | Sign a payload on top of a group (or of nothing, to create one) and
-- | send it. It is done when the histories, read again, hold it: the server's
-- | answer alone is never reported. If somebody signed in between, try again
-- | on the new group, after a moment that is longer each time and never the same
-- | for two: of many who press together each has a turn. A new attempt takes the place of the earlier ones in
-- | one's history, so one press of a button is recorded once at most.
-- |
-- | @against@ says why it must not be signed on a group, and is asked of every
-- | group it is about to be signed on, the ones read for another attempt too.
-- |
-- | The group afterwards, or nothing if the signer reads it no more.
send :: Array String -> Entry -> Maybe Loaded -> (Loaded -> Maybe (Words -> String)) -> Json -> Aff (Either Stopped (Maybe Loaded))
send secrets entry loaded against payload = go tries [] loaded
  where
  go :: Int -> Array String -> Maybe Loaded -> Aff (Either Stopped (Maybe Loaded))
  go n tried top = case top >>= \l -> map (\why -> Found why l) (lost l <|> against l) of
    Just stopped -> pure (Left stopped)
    Nothing -> map (either (Left <<< Refused) identity) $ signIn secrets entry >>>= \actor -> own actor top >>>= \events -> letIn actor top >>>= \theirs -> do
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
            ~> "from" := (top >>= \l -> if Kept.goesOn l.base then Just l.base.from else Nothing)
            ~> "histories" := Object.union theirs (maybe Object.empty _.base.news top)
            ~> "random" := [ key, nonce ]
            ~> "tried" := tried
            ~> "checked" := maybe [] _.base.checked top
            ~> jsonEmptyObject
        )
        >>>= (pure <<< decoded)
        >>>= \(made :: { event :: Maybe Json, signed :: String }) -> do
          sent <- case made.event of
            Just event -> request (Browser.post "/actions" (stringify event))
            Nothing -> pure (Right "")
          after <- settled now 2 made.signed top
          case after, sent of
            Right { recorded: true, loaded: there }, _ -> pure (Right (Right (Just there)))
            Right { loaded: there }, Left t
              | n > 1 && map _.group top == Just there.group && Array.elem t.error [ "prevNotHead", "notTipSuccessor", "keyNeeded", "keyNotForThem" ] ->
                  Right <$> do
                    part <- liftEffect Browser.chance
                    delay (Milliseconds (part * min 2000.0 (Int.toNumber (150 * Int.pow 2 (tries - n)))))
                    go (n - 1) (Array.cons made.signed tried) (Just there)
            Left { error: "notAMember" }, _ -> map (map Right) (gone made.signed sent)
            Right _, Left t | t.error /= "noAnswer" -> pure (Left t)
            Left _, Left t | not (unreachable t) -> pure (Left t)
            Right _, Right receipt -> either (const (Left notThere)) (Right <<< Left) <$> withheld receipt
            Right _, _ -> pure (Left notThere)
            Left _, _ -> pure (Left notKnown)
  tries = 12

  -- It was sent, and the server cannot be read: the line may be back in a
  -- moment, and then it is known. Not where giving up took long already
  settled :: Number -> Int -> String -> Maybe Loaded -> Aff (Either Trouble { loaded :: Loaded, recorded :: Boolean })
  settled began more signed top = (signIn secrets entry >>>= \a -> look a top signed) >>= case _ of
    Left t | more > 0 && unreachable t -> do
      now <- liftEffect Browser.now
      if now - began > 30.0 then pure (Left t)
      else delay (Milliseconds (if more > 1 then 2000.0 else 5000.0)) *> settled began (more - 1) signed top
    found -> pure found

  -- The server took the action and shows a group without it. If it signed that
  -- it had it, that is remembered, as if the action had been seen
  withheld receipt = case parsed receipt :: Either Trouble { head :: String, said :: Json } of
    Left t -> pure (Left t)
    Right { head, said } -> do
      now <- liftEffect Browser.now
      before <- liftEffect (Memory.remembered entry.group)
      let withIt = Array.snoc before (Tuple head now)
      earlier <- remembered entry.group
      signIn secrets entry >>>= (\a -> read latest (earlier <> Array.filter (\x -> not (Array.elem x earlier)) withIt) (Just said) a Kept.atStart "") >>= case _ of
        Right (Tuple _ { loaded: l }) | Just { signed: Just { byAnother } } <- l.view.missing -> do
          liftEffect do
            Memory.keep entry.group [ Tuple head now ]
            Memory.keepSaid entry.group said
          pure (Right (Found (if byAnother then _.lost.withheldByAnother else _.lost.withheld) l))
        Right _ -> pure (Left notThere)
        Left t -> pure (Left t)
  -- Nothing is signed on a group that lost actions. Where it waits, only that it
  -- comes is signed
  lost l
    | isJust l.view.waiting = Nothing
    | isJust l.view.missing = Just _.lost.nothingSigned
    | l.own = Just _.kept.nothingSigned
    | isJust l.question = Just _.elsewhere.nothingSigned
    | otherwise = Nothing
  -- The key of the group is locked for who is let in: their history has theirs
  -- who was in the group before is known up to some event of theirs
  letIn actor top = case decodeJson payload of
    Right ({ t: "add", member } :: { t :: String, member :: String }) ->
      map (map (Object.singleton member <<< Array.drop (1 + fromMaybe (-1) (Object.lookup member =<< map _.base.have top)))) (memberHistory actor member)
    _ -> pure (Right Object.empty)
  -- One's own events are among those the group is read on with
  own actor top
    | maybe false (Kept.goesOn <<< _.base) top = pure (Right [])
    | otherwise = history actor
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

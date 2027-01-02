-- | What this browser keeps of a group on its disk: what the group had come to
-- | when it was last read, and beside it, a list each, what only grows. The next
-- | reading goes on from there with what was signed since, which is then thrown
-- | away. An admin keeps every signed action too: the server may stop answering
-- | without a word, and it is too late then to ask it for a copy.
module Reactivegas.Kept
  ( Base
  , Kept(..)
  , Older
  , Rows
  , Some
  , among
  , actions
  , atStart
  , begun
  , inPieces
  , keepPiece
  , dropBegun
  , drop
  , refuse
  , allow
  , file
  , goesOn
  , have
  , keep
  , kept
  , logged
  , noOlder
  , older
  , wanted
  , whole
  , wholeSince
  ) where

import Prelude

import Data.Argonaut.Core (Json, isNull, jsonNull, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Browser as Browser

-- | What a group is read from. `from` is what it had come to after its action
-- | `head`, as the rules wrote it, or null for a group read from its beginning;
-- | `have` and `tips` are the number and the digest of the last event of each
-- | person in it, and `news` the events after those. `latest` is the last
-- | action read, `count` how many there are up to it, `settled` up to `head`.
-- | `read` is when, in seconds; `movedTo` is empty for a group that stays;
-- | `checked` names the checks of changes of key that came out right, so the
-- | next reading makes no copy of those. They are kept here and nowhere else: who
-- | could put a name there could make a wrong change be taken. `logged` is
-- | whether every signed action is here too. `part` is said of one that is read
-- | some actions at a time and whose end is not read yet.
type Base =
  { from :: Json
  , have :: Object Int
  , tips :: Object String
  , head :: String
  , news :: Object (Array Json)
  , latest :: String
  , count :: Int
  , settled :: Int
  , read :: Number
  , movedTo :: String
  , checked :: Array String
  , logged :: Boolean
  , part :: Boolean
  }

-- | A group of which nothing is here.
atStart :: Base
atStart =
  { from: jsonNull
  , have: Object.empty
  , tips: Object.empty
  , head: ""
  , news: Object.empty
  , latest: ""
  , count: 0
  , settled: 0
  , read: 0.0
  , movedTo: ""
  , checked: []
  , logged: false
  , part: false
  }

-- | The same, to be read some actions at a time.
inPieces :: Base
inPieces = atStart { part = true }

-- | Whether it is read on from what it had come to, not from its beginning.
goesOn :: Base -> Boolean
goesOn = not <<< isNull <<< _.from

-- | The number of the last event of each person that is here.
have :: Base -> Object Int
have base = Object.unionWith (\more _ -> more) (Object.mapWithKey more (Object.filter (not <<< Array.null) base.news)) base.have
  where
  more who events = fromMaybe (-1) (Object.lookup who base.have) + Array.length events

-- | What goes in the lists: the first of what a reading found, the rest may
-- | still be told otherwise.
type Rows = { movements :: Array Json, over :: Array Json, notCounted :: Array Json, actions :: Array (Tuple String Number) }

-- | `Moved`: another tab has gone on meanwhile, and nothing was written.
data Kept = Done | Moved | Not

derive instance Eq Kept

type Some = { rows :: Array Json, count :: Int }

-- | The latest of each list a reader looks at, and how many are in it; and the
-- | purchases over that were asked for by name and number.
type Older = { own :: Some, fund :: Some, cash :: Some, over :: Some, notCounted :: Some, talked :: Array Json }

noOlder :: Older
noOlder = { own: none, fund: none, cash: none, over: none, notCounted: none, talked: [] }
  where
  none = { rows: [], count: 0 }

type Put =
  { begun :: String
  -- | Whether it goes on from what was read in pieces
  , part :: Boolean
  -- | The actions given up with another history: what stands at one of them gives
  -- | way to a shorter one
  , givenUp :: Array String
  , base :: Base
  , rows :: { movements :: Array Json, over :: Array Json, notCounted :: Array Json, actions :: Json }
  , whole :: Boolean
  , log :: Array { of :: String, sn :: Int, event :: Json }
  }

type Piece =
  { begun :: String
  , base :: Base
  , rows :: { movements :: Array Json, over :: Array Json, notCounted :: Array Json, actions :: Json }
  , log :: Array { of :: String, sn :: Int, event :: Json }
  }

type Of = { group :: String, part :: Boolean }

type Wanted = { own :: String, fund :: String, cash :: String, many :: Int, talked :: Array { purchase :: String, time :: Int } }

foreign import keptImpl :: Maybe Base -> (Base -> Maybe Base) -> String -> (Maybe Base -> Effect Unit) -> Effect Unit
foreign import begunImpl :: Maybe Base -> (Base -> Maybe Base) -> String -> (Maybe Base -> Effect Unit) -> Effect Unit
foreign import keepPieceImpl :: String -> Piece -> (String -> Effect Unit) -> Effect Unit
foreign import dropBegunImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit
foreign import keepImpl :: String -> Put -> (String -> Effect Unit) -> Effect Unit
foreign import olderImpl :: Of -> Wanted -> (Older -> Effect Unit) -> Effect Unit
foreign import amongImpl :: Of -> Array String -> (Array String -> Effect Unit) -> Effect Unit
foreign import actionsImpl :: String -> (Array { digest :: String, time :: Number } -> Effect Unit) -> Effect Unit
foreign import loggedImpl :: Maybe (Object (Array Json)) -> (Object (Array Json) -> Maybe (Object (Array Json))) -> String -> (Maybe (Object (Array Json)) -> Effect Unit) -> Effect Unit
foreign import dropImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit

waitFor :: forall a. ((a -> Effect Unit) -> Effect Unit) -> Aff a
waitFor go = makeAff \done -> go (done <<< Right) $> nonCanceler

-- | Whether the member lets this browser keep the group.
wanted :: String -> Aff Boolean
wanted group = isNothing <$> liftEffect (Browser.load (refused group))

-- | Put away what a reading that went on from the first came to, all of it or
-- | nothing: the second, and the rows it found settled. `admin` keeps the
-- | events too. Nothing is written where the member wants none, or where the
-- | browser stores nothing: a full disk leaves what was there.
keep :: String -> Array String -> Boolean -> Base -> Base -> Object (Array Json) -> Rows -> Aff Kept
keep group givenUp admin before base read rows = wanted group >>= if _ then told <$> waitFor (keepImpl group put) else pure Not
  where
  put =
    { begun: from before
    , part: before.part
    , givenUp
    , base
    , rows: stored rows
    , whole: admin
    , log: if admin then eventsOf before read else []
    }

-- | Put away a piece that was read, after the one before it. Every event of it
-- | is kept: who is an admin is known at the end.
keepPiece :: String -> Base -> Base -> Object (Array Json) -> Rows -> Aff Kept
keepPiece group before base read rows =
  told <$> waitFor (keepPieceImpl group { begun: from before, base, rows: stored rows, log: eventsOf before read })

from :: Base -> String
from before = if goesOn before then before.latest else ""

stored :: Rows -> { movements :: Array Json, over :: Array Json, notCounted :: Array Json, actions :: Json }
stored rows = { movements: rows.movements, over: rows.over, notCounted: rows.notCounted, actions: encodeJson rows.actions }

eventsOf :: Base -> Object (Array Json) -> Array { of :: String, sn :: Int, event :: Json }
eventsOf before read = Array.concatMap events (Object.toUnfoldable read)
  where
  events (Tuple who more) =
    let
      first = 1 + fromMaybe (-1) (Object.lookup who before.have)
    in
      Array.mapWithIndex (\i event -> { of: who, sn: first + i, event }) more

told :: String -> Kept
told = case _ of
  "kept" -> Done
  "moved" -> Moved
  _ -> Not

-- | What was read so far of a group whose end is not read yet: it is gone on
-- | from there, whatever stopped it.
begun :: String -> Aff (Maybe Base)
begun group = waitFor (begunImpl Nothing Just group)

dropBegun :: String -> Aff Unit
dropBegun group = void (waitFor (dropBegunImpl group))

-- | When the group was read whole, if every signed action is here.
wholeSince :: String -> Aff (Maybe Number)
wholeSince group = kept group <#> case _ of
  Just base | whole base -> Just base.read
  _ -> Nothing

whole :: Base -> Boolean
whole base = base.logged || not (goesOn base)

kept :: String -> Aff (Maybe Base)
kept group = waitFor (keptImpl Nothing Just group)

older :: String -> Base -> Wanted -> Aff Older
older group base what = waitFor (olderImpl { group, part: base.part } what)

-- | Which of these actions were read here before.
among :: String -> Base -> Array String -> Aff (Array String)
among _ _ [] = pure []
among group base digests = waitFor (amongImpl { group, part: base.part } digests)

-- | Every action that was read here before what the group is read on from.
actions :: String -> Aff (Array (Tuple String Number))
actions group = map (\a -> Tuple a.digest a.time) <$> waitFor (actionsImpl group)

-- | Every signed action, if they are kept here.
logged :: String -> Aff (Maybe (Object (Array Json)))
logged group = waitFor (loggedImpl Nothing Just group)

drop :: String -> Aff Unit
drop group = void (waitFor (dropImpl group))

-- | The member wants no copy of this group in this browser.
refuse :: String -> Aff Unit
refuse group = liftEffect (Browser.save (refused group) "yes") *> drop group

allow :: String -> Effect Unit
allow group = Browser.remove (refused group)

refused :: String -> String
refused group = "no-copy:" <> group

-- | The file that `group download` writes, and that a server starts a group from.
file :: String -> Object (Array Json) -> String
file group histories =
  stringify (encodeJson { copy: "kelgroups 1", group, kels: Object.values histories })

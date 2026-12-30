-- | Being told in this browser, also with the page closed, that something waits
-- | for the reader in a group; and whom something waits for after an action.
module Reactivegas.Alerts
  ( Here
  , here
  , newlyAwaited
  , off
  , permit
  , remember
  , standing
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (isNothing, maybe)
import Data.Tuple (Tuple(..), fst)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Data.Either (Either(..))
import Effect.Exception (Error)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Model (View)

-- | Where the server reaches this browser, and what a notice is locked with.
type Here = { endpoint :: String, key :: String, auth :: String }

type Told a = (Error -> Effect Unit) -> (a -> Effect Unit) -> Effect Unit

foreign import standingImpl :: Told String
foreign import permitImpl :: Told String
foreign import hereImpl :: String -> Told Here
foreign import offImpl :: Told String

-- | What to say of each group, and of one that is not among them: it is kept
-- | here, and the notice that comes names the group by its identifier alone.
foreign import remember :: { groups :: Object String, other :: String } -> Effect Unit

later :: forall a. Told a -> Aff a
later act = makeAff \done -> act (done <<< Left) (done <<< Right) $> nonCanceler

-- | "on", "off", "denied" by the person or their device, "install" where the
-- | page has to be among the apps first, or "unable".
standing :: Aff String
standing = later standingImpl

-- | Ask the browser to be allowed: "granted", or not.
permit :: Aff String
permit = later permitImpl

-- | Where this browser is reached by the server that has this key.
here :: String -> Aff Here
here = later <<< hereImpl

off :: Aff String
off = later offImpl

-- | Whom something waits for, each with what it is: an approval, a vote, an
-- | order or a pledge to answer, or the group itself for who was just added.
awaited :: View -> Array (Tuple String String)
awaited v = Array.concat
  [ do
      p <- Array.filter (isNothing <<< _.moot) v.proposals
      who <- p.awaited
      pure (Tuple who ("proposal " <> p.proposal))
  , do
      Tuple question lacks <- Object.toUnfoldable v.lacking
      who <- lacks.toVote
      pure (Tuple who ("question " <> question))
  , do
      p <- v.supply.producers
      vote <- maybe [] pure p.vote
      who <- Array.difference v.members (vote.yes <> vote.no)
      pure (Tuple who ("producer " <> p.producer <> " " <> vote.proposer))
  , do
      Tuple producer lacks <- Object.toUnfoldable v.recordVotes
      who <- lacks.toVote
      pure (Tuple who ("record " <> producer <> " " <> lacks.opened))
  , do
      p <- v.money.purchases
      Tuple who amount <- Object.toUnfoldable p.pending
      pure (Tuple p.referente ("pledge " <> p.purchase <> " " <> who <> " " <> show amount))
  , map (\who -> Tuple who "group") v.members
  ]

-- | Whom something waits for now that did not before, without who acted.
newlyAwaited :: String -> View -> View -> Array String
newlyAwaited me before now =
  Array.nub (Array.filter (_ /= me) (map fst (Array.difference (awaited now) (awaited before))))

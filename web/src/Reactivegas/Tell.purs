-- | Sentences put together from a language's words.
module Reactivegas.Tell
  ( change
  , duration
  , settingsText
  ) where

import Prelude

import Data.Array as Array
import Data.Int (floor)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Reactivegas.Model (Change, Names, Settings, called)
import Reactivegas.Words (Words)

-- | A number of seconds in the largest units that fit.
duration :: Words -> Number -> String
duration w seconds = case Array.take 2 (Array.mapMaybe said parts) of
  [] -> w.noTime
  some -> String.joinWith " " some
  where
  s = floor seconds
  parts =
    [ Tuple (s / 86400) w.day
    , Tuple ((s `mod` 86400) / 3600) w.hour
    , Tuple ((s `mod` 3600) / 60) w.minute
    ]
  said (Tuple n unit) = if n == 0 then Nothing else Just (unit n)

settingsText :: Words -> Settings -> Array String
settingsText w c =
  [ w.settings.aPurchaseNeeds (w.settings.threshold (c.threshold.t == "moreThan") fraction)
  , w.settings.silentAfter (duration w c.silence)
  , w.settings.silentWaits (duration w c.wait)
  ]
  where
  fraction = show c.threshold.num <> "/" <> show c.threshold.den

-- | A proposed change as a phrase.
change :: Words -> Names -> Change -> String
change w names proposed = case proposed.mutation of
  Just { t: "remove", member: Just m } -> w.proposals.remove (called names m)
  Just { t: "grant", member: Just m } -> w.proposals.grant (called names m)
  Just { t: "revoke", member: Just m } -> w.proposals.revoke (called names m)
  Just { t: "elect", member: Just m } -> w.proposals.elect (called names m)
  Just { t: "move", to: Just address } -> w.proposals.move address
  Just { t: "configure", config: Just c } -> w.proposals.configure (String.joinWith " " (settingsText w c))
  _ -> w.proposals.unknown

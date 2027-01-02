-- | The days of a purchase, as this browser's calendar and clock have them.
module Reactivegas.Days
  ( dayAfter
  , dayOf
  , stamp
  , dayNamed
  , dayShort
  , lastDay
  , lastDayShort
  , wholeDay
  , overAt
  , instant
  , toCome
  ) where

import Data.Maybe (Maybe(..))
import Effect (Effect)

-- | The day this many days from today, written 2027-01-31.
foreign import dayAfter :: Int -> String

-- | The day that is over at this instant, written in the same way.
foreign import dayOf :: Number -> String

-- | This moment, as a part of a file's name.
foreign import stamp :: Effect String

foreign import overAtImpl :: (forall a. Maybe a) -> (forall a. a -> Maybe a) -> String -> Maybe Number

-- | When a day written so is over here, in seconds; nothing for what is no day.
overAt :: String -> Maybe Number
overAt = overAtImpl Nothing Just

-- | Whether an instant is still to come.
foreign import toCome :: Number -> Boolean

-- | A day in this language, with the day of the week.
foreign import dayNamed :: String -> String -> String

foreign import dayShort :: String -> String -> String

-- | The last day before an instant, in this language.
foreign import lastDay :: String -> Number -> String

-- | An instant, by its day and its hour where the reader is.
foreign import instant :: String -> Number -> String

-- | Whether an instant ends a day, where the reader is.
foreign import wholeDay :: Number -> Boolean

foreign import lastDayShort :: String -> Number -> String

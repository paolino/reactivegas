-- | The languages the page speaks. Another one is added here, beside its words.
module Reactivegas.Languages
  ( languages
  , speaking
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Data.String as String
import Reactivegas.Words (Words)
import Reactivegas.Words.En (en)
import Reactivegas.Words.It (it)

languages :: Array Words
languages = [ en, it ]

-- | The words for a browser's language, such as @it-IT@; English when the page
-- | does not speak it.
speaking :: String -> Words
speaking code = fromMaybe en (Array.find (\w -> w.code == String.take 2 code) languages)

-- | The five parts of a group's page.
module Reactivegas.Page.Part (Part(..), called, key) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)

data Part = Purchases | Producers | Money | Group | You

derive instance Eq Part

-- | The name of a part that is the same in every language.
key :: Part -> String
key = case _ of
  Purchases -> "purchases"
  Producers -> "producers"
  Money -> "money"
  Group -> "group"
  You -> "you"

-- | The part with this name.
called :: String -> Maybe Part
called name = Array.find (\p -> key p == name) [ Purchases, Producers, Money, Group, You ]

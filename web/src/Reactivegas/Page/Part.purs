-- | The five parts of a group's page.
module Reactivegas.Page.Part (Part(..)) where

import Prelude

data Part = Purchases | Producers | Money | Group | You

derive instance Eq Part

-- | The four parts of a group's page.
module Reactivegas.Page.Part (Part(..)) where

import Prelude

data Part = Purchases | Money | Group | You

derive instance Eq Part

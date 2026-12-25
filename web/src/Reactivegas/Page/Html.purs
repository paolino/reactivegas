-- | What every card is drawn with.
module Reactivegas.Page.Html
  ( Html
  , button
  , card
  , cls
  , field
  , folded
  , instead
  , lacking
  , longField
  , note
  , offered
  , password
  , row
  , slot
  , thereLink
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Browser as Browser
import Reactivegas.May (Missing(..), Offer(..))
import Reactivegas.May as May
import Reactivegas.Page.State (Action(..), State)
import Reactivegas.Words (Words)

type Html m = H.ComponentHTML Action () m

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

field :: forall m. State -> String -> String -> Html m
field st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.input
      [ HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HE.onValueInput (Type key)
      ]
  ]

password :: forall m. State -> String -> String -> Html m
password st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.input
      [ HP.type_ HP.InputPassword
      , HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HE.onValueInput (Type key)
      ]
  ]

longField :: forall m. State -> String -> String -> Html m
longField st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.textarea
      [ HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HP.rows 3
      , HE.onValueInput (Type key)
      ]
  ]

button :: forall m. State -> Action -> String -> Html m
button st action label =
  HH.button [ HE.onClick (const action), HP.disabled st.busy ] [ HH.text label ]

-- | A place of its own for what may be there or not, or be more or fewer: what
-- | stands below it keeps its own place, so a field there is not drawn again
-- | under somebody who is typing in it.
slot :: forall m. Array (Html m) -> Html m
slot = HH.div_

card :: forall m. String -> Array (Html m) -> Html m
card title rows = HH.section_ ([ HH.h2_ [ HH.text title ] ] <> rows)

note :: forall m. String -> Html m
note text = HH.p [ cls "note" ] [ HH.text text ]

row :: forall m. Array (Html m) -> Html m
row = HH.div [ cls "row" ]

-- | What is needed rarely: only its title shows until it is opened.
folded :: forall m. String -> Array (Html m) -> Html m
folded title = HH.details_ <<< Array.cons (HH.summary_ [ HH.text title ])

-- | The way to the group on another server. The address was kept or received:
-- | it is a link only if it is a web address.
thereLink :: forall m. Words -> String -> String -> Html m
thereLink w address group = case Browser.webOrigin address of
  "" -> HH.text ""
  server -> HH.a [ cls "button", HP.href (server <> "/#group=" <> group) ] [ HH.text w.moved.openThere ]

-- | What is shown only where the rules would accept it.
offered :: forall a. Offer -> Array a -> Array a
offered offer what = if offer == Offered then what else []

-- | In the place of the buttons that are missing, what they wait for.
instead :: forall m. Words -> Array Offer -> Array (Html m)
instead w = map (note <<< lacking w) <<< May.missing

lacking :: Words -> Missing -> String
lacking w = case _ of
  PledgesWaiting -> w.missing.pledgesWaiting
  CancelWaiting -> w.missing.cancelWaiting
  FundNegative -> w.missing.fundNegative
  FundShort total -> w.missing.fundShort (w.amount total)
  LastAdmin -> w.missing.lastAdmin
  EmptyAccount -> w.missing.emptyAccount
  EmptyAccountAdmin -> w.missing.emptyAccountAdmin
  EmptyAccountOnlyAdmin -> w.missing.emptyAccountOnlyAdmin
  NobodyElse -> w.missing.nobodyElse
  NothingHeld -> w.missing.nothingHeld

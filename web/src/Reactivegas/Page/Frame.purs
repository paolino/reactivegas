-- | The template of the page. Every screen is drawn by it, in a group and
-- | outside: the same top, the same menu, and a part that begins with its list,
-- | with what is opened from it alone on a phone and beside it elsewhere. No
-- | screen has a layout of its own, so none is wider, or elsewhere, than another.
module Reactivegas.Page.Frame (Frame, Pane, Way, frame, front, list, pane) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

-- | The way back, at the start of the top; `kind` says which one it is.
type Way i = { label :: String, kind :: String, press :: i }

type Frame w i =
  { marks :: Array String
  , back :: Maybe (Way i)
  , title :: HH.HTML w i
  -- | What stands at the end of the top
  , corner :: Array (HH.HTML w i)
  -- | What the page has to say, under its top
  , said :: HH.HTML w i
  -- | The parts to go to, where there are any
  , menu :: Maybe (HH.HTML w i)
  -- | What is on show, and what waits under it as it was left
  , screens :: Array { shown :: Boolean, rows :: Array (HH.HTML w i) }
  }

frame :: forall w i. Frame w i -> HH.HTML w i
frame f = HH.main [ cls (String.joinWith " " ((if isNothing f.menu then [ "unparted" ] else []) <> f.marks)) ] $
  [ HH.header_
      [ HH.div [ cls "top" ] $
          [ HH.div_ (maybe [] (\b -> [ HH.button [ cls (Array.intercalate " " [ "back", b.kind ]), HE.onClick (const b.press) ] [ HH.text ("‹ " <> b.label) ] ]) f.back)
          , f.title
          ] <> f.corner
      , f.said
      ]
  ]
    <> map (\s -> HH.div [ hidden (not s.shown) ] s.rows) f.screens
    <> [ maybe (HH.text "") identity f.menu ]

-- | One part: its list, and what can be opened from it. `pick` is said in the
-- | place of what is opened, until something is.
type Pane = { key :: String, shown :: Boolean, pick :: Maybe String }

pane :: forall w i. Pane -> Array (Tuple String (HH.HTML w i)) -> HH.HTML w i
pane p rows = HH.div [ HP.attr (HH.AttrName "data-part") p.key, hidden (not p.shown) ]
  [ HK.div_ (rows <> maybe [] (\text -> [ Tuple "pick" (HH.p [ cls "pick" ] [ HH.text text ]) ]) p.pick) ]

-- | The list of a part. While something comes before it, a phone may have no
-- | room for it.
list :: forall w i. { shown :: Boolean, onPhone :: Boolean } -> Array (HH.HTML w i) -> Tuple String (HH.HTML w i)
list how rows = Tuple "list" $ HH.div
  [ HP.attr (HH.AttrName "data-thing") "", hidden (not how.shown), cls (if how.onPhone then "" else "beside") ]
  rows

-- | What a part is opened for: first on a phone, and beside the list elsewhere,
-- | until something of the list is opened.
front :: forall w i. Boolean -> Array (HH.HTML w i) -> Tuple String (HH.HTML w i)
front shown = Tuple "front" <<< HH.div [ HP.attr (HH.AttrName "data-thing") "front", hidden (not shown) ]

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

hidden :: forall r i. Boolean -> HP.IProp r i
hidden = HP.prop (HH.PropName "hidden")

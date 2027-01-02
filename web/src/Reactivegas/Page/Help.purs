-- | The help: the repository's documentation as pages of this one, and whether
-- | the sentences that explain are shown in all the others.
module Reactivegas.Page.Help (explained, helpPage) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Browser as Browser
import Reactivegas.Manual as Manual
import Reactivegas.Page.Frame as Frame
import Reactivegas.Page.Html (Html, card, cls, note)
import Reactivegas.Page.State (Action(..), State)

-- | One page of it, and the list of all of them: under it on a phone, beside it
-- | where there is room.
helpPage :: forall m. State -> String -> Html m
helpPage st at = HH.div [ cls "manual" ]
  [ Frame.pane { key: "help", shown: true, pick: Nothing } $ case Object.lookup st.words.code st.manual of
      Nothing -> [ Frame.front true [ HH.section_ [ note (if st.manualUnread then w.unread else w.reading) ] ] ]
      Just pages -> maybe [ Frame.front true [ HH.section_ [ note w.unread ] ] ] (shown pages) (Manual.leaf at pages)
  ]
  where
  w = st.words.help
  shown pages this =
    -- the guide, and then what only who runs a server or types commands needs
    let parted = Array.span (\p -> p.name /= "guide/server") pages in
    [ Frame.front true
        [ HH.article [ HE.onClick (FollowHelp <<< Browser.helpTarget), HP.prop (HH.PropName "innerHTML") this.html ] []
        , maybe (HH.text "") (\p -> HH.button [ cls "next", HE.onClick (const (OpenHelp p.name)) ] [ HH.small_ [ HH.text w.next ], HH.text p.title ]) (Manual.next this pages)
        ]
    , Frame.list { shown: true, onPhone: true }
        [ HH.h2 [ cls "part" ] [ HH.text w.pages ]
        , HH.div [ cls "lines" ] (map (one this) parted.init)
        , HH.h2 [ cls "part" ] [ HH.text w.servers ]
        , HH.div [ cls "lines" ] (map (one this) parted.rest)
        , explained st
        ]
    ]
  one this p = HH.button
    ([ HE.onClick (const (OpenHelp p.name)) ] <> if p.name == this.name then [ HP.attr (HH.AttrName "aria-current") "page" ] else [])
    [ HH.span_ [ HH.b_ [ HH.text p.title ] ] ]

-- | Whether the sentences that explain are shown.
explained :: forall m. State -> Html m
explained st = card w.explained
  [ note w.explainedWhat
  , HH.div [ cls "choices", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") w.explained ]
      [ choice (not st.lean) true w.show, choice st.lean false w.hide ]
  ]
  where
  w = st.words.help
  choice pressed to text = HH.button
    [ HP.type_ HP.ButtonButton, HP.attr (HH.AttrName "aria-pressed") (if pressed then "true" else "false"), HE.onClick (const (Explained to)) ]
    [ HH.text text ]

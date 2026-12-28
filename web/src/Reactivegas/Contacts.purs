-- | How members say they can be reached outside the group. Each writes their
-- | own, and nothing checks that it is theirs.
module Reactivegas.Contacts (contactsOf, linkOf, reached, reachMe) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (maybe)
import Data.String as String
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Model (Contact, View)
import Reactivegas.Page.Html (Card, Html, card, cls, explain, field, note, row, strongKeyed, typed)
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Words (Words)

-- | The address a contact opens, or nothing.
foreign import linkOf :: String -> String -> String

contactsOf :: View -> String -> Array Contact
contactsOf v who = maybe [] _.ways (Array.find (\c -> c.member == who) v.supply.contacts)

-- | What the page offers to choose from. They are signed in one language, so
-- | that everybody reads them in their own.
kinds :: Array String
kinds = [ "phone", "email", "WhatsApp", "Telegram", "Signal" ]

kindSaid :: Words -> String -> String
kindSaid w = case _ of
  "phone" -> w.reach.phone
  "email" -> w.reach.email
  kind -> kind

way :: forall m. Words -> Contact -> Array (Html m)
way w c =
  [ HH.b_ [ HH.text (kindSaid w c.kind) ]
  , HH.text ": "
  , case linkOf c.kind c.value of
      "" -> HH.text c.value
      link -> HH.a [ HP.href link, HP.target "_blank", HP.rel "noopener noreferrer" ] [ HH.text c.value ]
  ]

-- | How somebody can be reached, where they are shown.
reached :: forall m. Card -> String -> Array (Html m)
reached c who = case contactsOf c.view who of
  [] -> []
  some -> [ HH.ul [ cls "ways" ] (map (\one -> HH.li_ [ HH.span_ (way c.words one) ]) some) ]

-- | The reader's own contacts: what is there, and one more. They are signed all
-- | together each time.
reachMe :: forall m. Card -> Html m
reachMe c = card w.reach.title $
  [ explain w.reach.what
  , if Array.null mine then note w.reach.none
    else HH.ul [ cls "ways" ] $ mine <#> \one -> HH.li_
      [ HH.span_ (way w one)
      , HH.button
          [ HP.type_ HP.ButtonButton
          , HP.attr (HH.AttrName "aria-label") (w.reach.remove (kindSaid w one.kind))
          , HP.disabled st.busy
          , HE.onClick (const (sign _.reach.taken (Array.filter (_ /= one) mine)))
          ]
          [ HH.text w.reach.takeAway ]
      ]
  , HH.p_ [ HH.text w.reach.choose ]
  , HH.div [ cls "choices", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") w.reach.choose ]
      (map (\k -> choice k (kindSaid w k)) kinds <> [ choice "other" w.reach.other ])
  , HH.div_ $ if chosen == "" then [] else
      [ row $
          (if chosen == "other" then [ field st "reach-other" w.reach.which ] else [])
            <>
              [ field st "reach-value" (hint chosen)
              , strongKeyed [ "reach-other", "reach-value" ] st adding w.reach.add
              ]
      ]
  , note w.reach.stays
  ]
  where
  { st, me } = c
  w = c.words
  mine = contactsOf c.view me
  chosen = typed st "reach-kind"
  kind = if chosen == "other" then String.trim (typed st "reach-other") else chosen
  value = String.trim (typed st "reach-value")
  hint = case _ of
    "phone" -> w.reach.number
    "email" -> w.reach.address
    "WhatsApp" -> w.reach.number
    "other" -> w.reach.write
    _ -> w.reach.name
  adding
    | kind == "" || value == "" = Unwritten _.refusals.contactEmpty
    -- as the server takes them (SupplyJson.hs)
    | String.length kind > 80 || String.length value > 200 = Unwritten _.reach.tooLong
    | otherwise = SignWritten [ "reach-kind", "reach-other", "reach-value" ] _.reach.told (payload (Array.filter (_ /= { kind, value }) mine <> [ { kind, value } ]))
  sign done = Sign done <<< payload
  choice k label = HH.button
    [ HP.type_ HP.ButtonButton
    , HP.attr (HH.AttrName "aria-pressed") (if chosen == k then "true" else "false")
    , HE.onClick (const (Type "reach-kind" (if chosen == k then "" else k)))
    ]
    [ HH.text label ]

payload :: Array Contact -> Json
payload contacts = money (encodeJson { t: "reachMe", contacts })

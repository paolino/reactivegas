-- | What members say of the group, a producer, an offer or a request. It has
-- | no effect: it is there to be read.
module Reactivegas.Page.Statements (statements) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Halogen.HTML as HH
import Reactivegas.Model (About)
import Reactivegas.Page.Html (Card, Html, explain, button, folded, longField, note, row, typed)
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Supply (bare)

statements :: forall m. Card -> { t :: String, name :: Maybe String } -> Array (Html m)
statements c of' =
  (if Array.null there then [] else [ note w.supply.said ])
    <> map (\s -> HH.p_ [ HH.strong_ [ HH.text (name s.author) ], HH.text (": " <> s.text) ]) there
    <>
      if me == "" then []
      else
        [ folded (if about.t == "group" then w.supply.writeAll else w.supply.say)
            [ longField st key w.supply.sayWhat
            , explain w.supply.sayNote
            , row
                [ button st
                    ( if text == "" then Unwritten _.supply.problem.something
                      else SignWritten [ key ] _.supply.sayDone (money (bare (encodeJson { t: "say", about, text })))
                    )
                    w.supply.sayIt
                ]
            ]
        ]
  where
  about = { t: of'.t, name: of'.name, time: Nothing } :: About
  { st, me, name } = c
  w = c.words
  there = Array.filter (\s -> s.about == about) c.view.supply.statements
  key = "say " <> about.t <> " " <> fromMaybe "" about.name
  text = String.trim (typed st key)

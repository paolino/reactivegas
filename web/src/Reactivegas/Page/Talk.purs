-- | Questions and answers about a purchase, open or over: every member reads
-- | them, and nothing written there changes an order.
module Reactivegas.Page.Talk (talk, talkLine) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Reactivegas.Contacts (contactsOf, reached)
import Reactivegas.Model (talkKey, talkedOf, unread)
import Reactivegas.Page.Html (Card, Entry, Html, cls, line, longField, note, row, strong, typed)
import Reactivegas.Page.Part (Thing)
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Supply (bare)

-- | The line that opens them: how many, and what this reader has not read.
talkLine :: Card -> Thing -> String -> Int -> Entry
talkLine c opens name time = line opens w.talk.title
  (if new > 0 then w.talk.new new else "")
  (if there == 0 then "" else show there)
  where
  w = c.words
  there = Array.length (talkedOf c.view name time)
  new = unread c.view c.st.talk.read c.me name time

talk :: forall m. Card -> { name :: String, time :: Int, buyer :: String } -> Array (Html m)
talk c about =
  [ HH.p_ [ HH.strong_ [ HH.text w.talk.title ] ]
  , HH.div_ $ if Array.null all then [ note w.talk.none ] else
      map said (Array.take before all)
        <> (if Array.null (Array.drop before all) then [] else [ HH.p [ cls "new" ] [ HH.text w.talk.fromHere ] ])
        <> map said (Array.drop before all)
  , HH.div_ $ if me == "" then [] else
      [ longField st key w.talk.write
      , note w.talk.stays
      , row
          [ strong st
              ( if text == "" then Unwritten _.supply.problem.something
                -- as the server takes it (SupplyJson.hs)
                else if String.length text > 2000 then Unwritten _.talk.tooLong
                else SignWritten [ key ] _.talk.done (money (bare (encodeJson { t: "say", about: subject, text })))
              )
              w.talk.send
          ]
      ]
  , HH.div_ $ if about.buyer == c.reader || Array.null (contactsOf c.view about.buyer) then [] else
      [ note (w.talk.reachBuyer (name about.buyer)) ] <> reached c about.buyer
  ]
  where
  { st, me, name } = c
  w = c.words
  subject = { t: "purchase", name: Just about.name, time: Just about.time }
  all = talkedOf c.view about.name about.time
  this = talkKey about.name about.time
  -- how many had been read when this was opened, and what one writes after is
  -- not new to oneself
  before = read + Array.length (Array.takeWhile (\s -> s.author == me) (Array.drop read all))
  read = case st.talk.opened of
    Just o | o.key == this -> o.from
    _ -> fromMaybe 0 (Object.lookup this st.talk.read)
  said s = HH.div [ cls (if s.author == me then "turn own" else "turn") ]
    [ HH.b_ [ HH.text (name s.author) ], HH.p_ [ HH.text s.text ] ]
  key = "say purchase " <> this
  text = String.trim (typed st key)

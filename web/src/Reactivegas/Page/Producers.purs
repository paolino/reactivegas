-- | The producers the group buys from: the votes on them, what they offer, and
-- | proposing one.
module Reactivegas.Page.Producers
  ( endingSaid
  , listCard
  , proposeCard
  , voteCard
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Data.Tuple (Tuple(..))
import Reactivegas.Model (Producer)
import Reactivegas.Page.Html (Card, Html, explain, button, card, cls, field, longField, note, row, slot, strong, typed, listed, strongKeyed)
import Reactivegas.Page.Offers (offerRow, writeOffer)
import Reactivegas.Page.Parts (undecided)
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Still as Still
import Reactivegas.Words (Words)

-- | How the latest vote on a producer ended, in a sentence.
endingSaid :: { producer :: String, listed :: Boolean, carried :: Boolean, yes :: Int, no :: Int } -> Words -> String
endingSaid e w =
  ( if e.listed then
      if e.carried then w.supply.ended.listed else w.supply.ended.kept
    else if e.carried then w.supply.ended.removed
    else w.supply.ended.refused
  ) e.producer (show e.yes) (show e.no)

-- | An open vote: all the members decide, not only the admins.
voteCard :: forall m. Card -> Producer -> Html m
voteCard c p = card p.producer $ maybe []
  ( \vote ->
      [ HH.p_ [ HH.text (if p.listed then w.supply.voteToRemove else w.supply.voteToList) ]
      , slot (if p.about == "" then [] else [ HH.p_ [ HH.text p.about ] ])
      , note (w.vote.tally (listed c vote.yes) (listed c vote.no))
      , slot $ maybe []
          ( \lacks ->
              (if lacks.missing > 0 then [ note (w.supply.missing lacks.missing) ] else [])
                <> (if Array.null lacks.toVote then [] else [ note (w.supply.toVote (listed c lacks.toVote)) ])
          )
          (Object.lookup p.producer c.view.producerVotes)
      , slot
          if me == "" then []
          else
            (if undecided me p then [] else [ note w.supply.changeMind ])
              <>
                [ row
                    ( (if Array.elem me vote.yes then [] else [ (if undecided me p then strong else button) st (ballot "yes") w.supply.yes ])
                        <> (if Array.elem me vote.no then [] else [ button st (ballot "no") w.supply.no ])
                        <> (if vote.proposer == me then [ button st (Sign _.supply.withdrawn (event "withdrawProposal")) w.supply.withdraw ] else [])
                    )
                ]
      , slot (statements c { t: "producer", name: Just p.producer })
      ]
  )
  p.vote
  where
  { st, me } = c
  w = c.words
  event t = money (encodeJson { t, producer: p.producer })
  -- who votes last is told what was decided
  ballot b = ThenTell p.producer
    ( SignShown (Still.ballot p.producer (map _.opened (Object.lookup p.producer c.view.producerVotes))) _.supply.voted
        (money (encodeJson { t: "voteProducer", producer: p.producer, ballot: b }))
    )

-- | All the producers known, those on the list first, each opened by its name.
listCard :: forall m. Card -> Html m
listCard c = card w.supply.producers
  [ explain w.supply.producersExplain
  , slot (if Array.null all then [ note w.supply.noProducers ] else [])
  , HK.div_ (map (\p -> Tuple p.producer (one p)) all)
  ]
  where
  { st, me } = c
  v = c.view
  w = c.words
  parted = Array.partition _.listed v.supply.producers
  all = parted.yes <> parted.no
  one p = HH.details_
    [ HH.summary_
        [ HH.span [ cls "who" ] [ HH.text p.producer ]
        , HH.span [ cls "note" ]
            [ HH.text if isJust p.vote then w.supply.beingVoted else if p.listed then w.supply.listed else w.supply.notListed ]
        ]
    , slot (map (\e -> note (endingSaid e w)) (Array.filter (\e -> e.producer == p.producer) v.endings))
    , slot (if p.about == "" then [] else [ HH.p_ [ HH.text p.about ] ])
    , slot
        let
          offers = Array.filter (\o -> o.producer == p.producer) v.supply.offers
        in
          if Array.null offers then [] else [ note w.supply.offers ] <> map (offerRow c) offers
    , slot (if me == "" then [] else [ writeOffer c p.producer ])
    -- an open vote has a card of its own, with what is said
    , slot (if isNothing p.vote then statements c { t: "producer", name: Just p.producer } else [])
    , slot
        if me == "" || not (isNothing p.vote) then []
        else
          [ row
              [ button st (ThenTell p.producer (Sign _.supply.proposed (money (encodeJson { t: "proposeChange", producer: p.producer }))))
                  (if p.listed then w.supply.askToRemove else w.supply.askToList)
              ]
          ]
    ]

proposeCard :: forall m. Card -> Html m
proposeCard c = card w.supply.propose
  [ field st "producer" w.supply.producerName
  , longField st "producer-about" w.supply.producerAbout
  , row
      [ strongKeyed [ "producer" ] st
          ( if named == "" then Unwritten _.supply.problem.name
            else ThenOpen [] $ ThenTell named
              ( SignWritten [ "producer", "producer-about" ] _.supply.proposed
                  (money (encodeJson { t: "proposeProducer", producer: named, about: String.trim (typed st "producer-about") }))
              )
          )
          w.supply.proposeIt
      ]
  ]
  where
  { st } = c
  w = c.words
  named = String.trim (typed st "producer")

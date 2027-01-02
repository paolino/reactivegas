-- | What the page says of the days of a purchase. It is part of
-- | 'Reactivegas.Words': a language that lacks one of these does not compile.
module Reactivegas.Days.Words
  ( Words
  , en
  , it
  ) where

import Prelude

import Reactivegas.Past.Words (toDay)

type Words =
  -- the last day to order
  { askLast :: String
  , askLastPledges :: String
  , lastWhy :: String
  , lastWhyPledges :: String
  , lastExample :: String
  , within :: Int -> String
  , other :: String
  , choose :: String
  , gone :: String
  , notLater :: String
  -- the day of arrival
  , askArrival :: String
  , arrivalWhy :: String
  , arrivalExample :: String
  , notKnown :: String
  , otherArrival :: String
  , chooseArrival :: String
  , sameArrival :: String
  -- in the purchase
  -- the day, and whether it is over at its end where it is read
  , until :: String -> Boolean -> String
  , untilPledges :: String -> Boolean -> String
  , untilShort :: String -> String
  , over :: String -> String
  , overPledges :: String -> String
  , closed :: String
  , dayOver :: String
  , youMove :: String
  , buyerMoves :: String -> String
  , arrives :: String -> String
  , arrivesShort :: String -> String
  -- the same once it is paid, before that day or after it
  , arrival :: String -> String
  , arrivalUnknown :: String
  -- said again by whoever opened it
  , lastTitle :: String
  , lastMissing :: String
  , arrivalTitle :: String
  , askMove :: String
  , addWhy :: String
  , nowLast :: String -> String
  , nowOver :: String -> String
  , onlyLater :: String
  , say :: String
  , lastSaid :: String
  , lastSaidClosed :: String
  , staysClosed :: String
  , moveFirst :: String
  , dayIfReopened :: String -> String
  , arrivalSaid :: String
  , arrivalTaken :: String
  }

en :: Words
en =
  { askLast: "What is the last day to order?"
  , askLastPledges: "What is the last day to pledge?"
  , lastWhy: "After that day nobody can place, change or take away an order, so you know what to ask the producer for. You can move it later, never earlier."
  , lastWhyPledges: "After that day nobody can pledge or change a pledge that waits, so you know how much there is. You can move it later, never earlier."
  , lastExample: "If you write to the producer on Friday morning, choose Thursday."
  , within: case _ of
      1 -> "Tomorrow"
      7 -> "In a week"
      14 -> "In two weeks"
      n -> "In " <> show n <> " days"
  , other: "Or another day"
  , choose: "Choose the last day: one of the buttons, or a whole date with its year."
  , gone: "That day is over. Choose today or a later one."
  , notLater: "The last day can only be moved later: others count on the one you said."
  , askArrival: "When do the goods arrive?"
  , arrivalWhy: "Everybody reads it in the purchase, so they know when to come for their things."
  , arrivalExample: "If the producer has not told you yet, say so here: you can add the day later."
  , notKnown: "Not known yet"
  , otherArrival: "Or the day"
  , chooseArrival: "Choose the day, or say that it is not known yet."
  , sameArrival: "That is what the purchase says already."
  , until: \day whole -> "Orders until " <> day <> if whole then ", that day included." else "."
  , untilPledges: \day whole -> "Pledges until " <> day <> if whole then ", that day included." else "."
  , untilShort: \day -> "until " <> day
  , over: \day -> "The last day to order was " <> day <> "."
  , overPledges: \day -> "The last day to pledge was " <> day <> "."
  , closed: "closed"
  , dayOver: "closed: last day over"
  , youMove: "You can choose a later one."
  , buyerMoves: \buyer -> buyer <> " can choose a later one."
  , arrives: \day -> "The goods are expected on " <> day <> "."
  , arrivesShort: \day -> "Delivery " <> day <> "."
  , arrival: \day -> "The day the goods arrive: " <> day <> "."
  , arrivalUnknown: "The day the goods arrive is not known yet."
  , lastTitle: "The last day to order"
  , lastMissing: "Not said: orders stay open until you stop them."
  , arrivalTitle: "The day the goods are expected"
  , askMove: "Move the last day later?"
  , addWhy: "This purchase was opened without one. After the day you choose, nobody can place, change or take away an order."
  , nowLast: \day -> "Now it is " <> day <> "."
  , nowOver: \day -> "It was " <> day <> ". If you choose a later one, people can order again."
  , onlyLater: "It can only be moved later: others count on the one you said."
  , say: "Tell the group"
  , lastSaid: "The group knows the last day."
  , lastSaidClosed: "The group knows the last day. The orders are still closed: to take them again, press Take orders again, in All the orders."
  , moveFirst: "The last day to order is over: to take orders again, choose a later one first."
  , staysClosed: "You closed the orders yourself, and a later day does not open them again. After it, press Take orders again, in All the orders."
  , dayIfReopened: \day -> "The last day is still to come, " <> day <> ", but for now the orders are closed."
  , arrivalSaid: "The group knows when the goods arrive."
  , arrivalTaken: "The purchase says that the day is not known yet."
  }

it :: Words
it =
  { askLast: "Qual è l'ultimo giorno per ordinare?"
  , askLastPledges: "Qual è l'ultimo giorno per impegnarsi?"
  , lastWhy: "Dopo quel giorno nessuno può più fare, cambiare o togliere un ordine, così sai cosa chiedere al produttore. Puoi spostarlo più avanti, mai prima."
  , lastWhyPledges: "Dopo quel giorno nessuno può più impegnarsi o cambiare un impegno in attesa, così sai quanto c'è. Puoi spostarlo più avanti, mai prima."
  , lastExample: "Se scrivi al produttore venerdì mattina, scegli giovedì."
  , within: case _ of
      1 -> "Domani"
      2 -> "Dopodomani"
      7 -> "Tra una settimana"
      14 -> "Tra due settimane"
      n -> "Tra " <> show n <> " giorni"
  , other: "Oppure un altro giorno"
  , choose: "Scegli l'ultimo giorno: uno dei pulsanti, o una data intera con l'anno."
  , gone: "Quel giorno è passato. Scegli oggi o un giorno più avanti."
  , notLater: "L'ultimo giorno si può solo spostare più avanti: gli altri contano su quello che hai detto."
  , askArrival: "Quando arriva la merce?"
  , arrivalWhy: "Tutti lo leggono nell'acquisto, così sanno quando venire a ritirare."
  , arrivalExample: "Se il produttore non te l'ha ancora detto, scegli che non si sa: puoi aggiungere il giorno dopo."
  , notKnown: "Non si sa ancora"
  , otherArrival: "Oppure il giorno"
  , chooseArrival: "Scegli il giorno, o di' che non si sa ancora."
  , sameArrival: "L'acquisto lo dice già."
  , until: \day whole -> "Si ordina fino a " <> day <> if whole then " compreso." else "."
  , untilPledges: \day whole -> "Ci si impegna fino a " <> day <> if whole then " compreso." else "."
  , untilShort: \day -> "fino " <> toDay "al" day
  , over: \day -> "L'ultimo giorno per ordinare era " <> day <> "."
  , overPledges: \day -> "L'ultimo giorno per impegnarsi era " <> day <> "."
  , closed: "chiuso"
  , dayOver: "chiuso: ultimo giorno passato"
  , youMove: "Puoi sceglierne uno più avanti."
  , buyerMoves: \buyer -> buyer <> " può sceglierne uno più avanti."
  , arrives: \day -> "La merce è attesa per " <> day <> "."
  , arrivesShort: \day -> "Consegna " <> day <> "."
  , arrival: \day -> "Il giorno in cui arriva la merce: " <> day <> "."
  , arrivalUnknown: "Non si sa ancora quando arriva la merce."
  , lastTitle: "L'ultimo giorno per ordinare"
  , lastMissing: "Non detto: si ordina finché non chiudi gli ordini."
  , arrivalTitle: "Il giorno in cui la merce è attesa"
  , askMove: "Sposti più avanti l'ultimo giorno?"
  , addWhy: "Questo acquisto è stato aperto senza. Dopo il giorno che scegli nessuno può più fare, cambiare o togliere un ordine."
  , nowLast: \day -> "Adesso è " <> day <> "."
  , nowOver: \day -> "Era " <> day <> ". Se ne scegli uno più avanti, si può di nuovo ordinare."
  , onlyLater: "Si può solo spostare più avanti: gli altri contano su quello che hai detto."
  , say: "Dillo al gruppo"
  , lastSaid: "Il gruppo sa qual è l'ultimo giorno."
  , lastSaidClosed: "Il gruppo sa qual è l'ultimo giorno. Gli ordini però restano chiusi: per riaprirli premi Riapri gli ordini, in Tutti gli ordini."
  , moveFirst: "L'ultimo giorno per ordinare è passato: per riaprire gli ordini scegline prima uno più avanti."
  , staysClosed: "Gli ordini li hai chiusi tu, e un giorno più avanti non li riapre. Dopo, premi Riapri gli ordini, in Tutti gli ordini."
  , dayIfReopened: \day -> "L'ultimo giorno deve ancora venire, " <> day <> ", ma per adesso gli ordini sono chiusi."
  , arrivalSaid: "Il gruppo sa quando arriva la merce."
  , arrivalTaken: "L'acquisto dice che il giorno non si sa ancora."
  }

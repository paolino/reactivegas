-- | What the page says of what moved the money and of the purchases that are
-- | over. It is part of 'Reactivegas.Words': a language that lacks one of
-- | these does not compile.
module Reactivegas.Past.Words
  ( Words
  , en
  , it
  , theDay
  , toDay
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (isJust)
import Data.String as String

type Words =
  { title :: String
  , nothing :: String
  , fundTitle :: String
  , fundNothing :: String
  -- what moved the cash an admin holds
  , heldTitle :: String
  , heldNothing :: String
  , cashFrom :: String -> String
  , cashBackTo :: String -> String
  , cashGiven :: String
  , cashHandedTo :: String -> String
  , cashHandedBy :: String -> String
  , cashPaid :: String -> String
  , latestOf :: Int -> Int -> String
  , earlier :: Int -> String
  , evenEarlier :: Int -> String
  , after :: String -> String
  , deposit :: String -> String
  , withdrawal :: String -> String
  , donation :: String -> String
  , cashDonation :: String -> String
  , shared :: String -> String
  , pledge :: String -> String
  , pledgePaid :: String -> String
  , changed :: String -> String -> String
  , changedLess :: String -> String -> String
  , refused :: String -> String -> String
  -- what was not spent, when the purchase was closed
  , restBack :: String -> String
  , cancelledBy :: String -> String -> String
  , cancelledByVote :: String -> String
  , cancelledLeft :: String -> String
  , cancelledNotAdmin :: String -> String
  , cancelledRemoved :: String -> String
  , cashOfRemoved :: String -> String
  , accountOfRemoved :: String -> String
  , whenRemoved :: String -> String
  , cashOfGone :: String -> String
  , cashOfNotAdmin :: String -> String
  , accountOfGone :: String -> String
  -- the same, to the one they are about
  , cashOfRemovedYou :: String
  , accountOfRemovedYou :: String
  , whenRemovedYou :: String
  , cashOfGoneYou :: String
  , cashOfNotAdminYou :: String
  , accountOfGoneYou :: String
  , whenLeftYou :: String
  , whenNotAdminYou :: String
  , overTitle :: String
  , noneOver :: String
  , paid :: String -> String -> String -> String
  , cancelled :: String -> String -> String -> String
  , byBuyer :: String -> String
  , byVote :: String
  , whenLeft :: String -> String
  , whenNotAdmin :: String -> String
  , returned :: String -> String -> String
  -- what the reader had ordered in a purchase that was cancelled
  , hadOrdered :: String -> String
  -- of a pledge, what came back
  , rest :: String -> String -> String
  , restToFund :: String -> String -> String
  , toFund :: String -> String -> String
  , strangers :: Boolean -> String -> String
  , strangerYou :: String
  }

en :: Words
en =
  { title: "What moved your account"
  , nothing: "Nothing has moved your account yet."
  , fundTitle: "What moved the common fund"
  , fundNothing: "Nothing has moved the common fund yet."
  , heldTitle: "What moved the cash you hold"
  , heldNothing: "Nothing has moved the cash you hold yet."
  , cashFrom: \who -> "Cash from " <> who
  , cashBackTo: \who -> "Cash given back to " <> who
  , cashGiven: "Cash for the common fund"
  , cashHandedTo: \who -> "Cash handed to " <> who
  , cashHandedBy: \who -> "Cash handed over by " <> who
  , cashPaid: \purchase -> "Paid for " <> purchase
  , latestOf: \n all -> "The latest " <> show n <> " of " <> show all <> ":"
  , earlier: \n -> "Earlier (" <> show n <> ")"
  , evenEarlier: \n -> "Show earlier ones (" <> show n <> " left)"
  , after: \amount -> "then " <> amount
  , deposit: \by -> "Cash in, recorded by " <> by
  , withdrawal: \by -> "Cash given back, recorded by " <> by
  , donation: \by -> "Given to the common fund by " <> by
  , cashDonation: \by -> "Donation, recorded by " <> by
  , shared: \by -> "The common fund shared out by " <> by <> " after the admins' vote"
  , pledge: \purchase -> "Pledge to " <> purchase
  , pledgePaid: \purchase -> "Pledge to " <> purchase <> ", paid later"
  , changed: \purchase by -> "Pledge to " <> purchase <> " changed by " <> by
  , changedLess: \purchase by -> "Back from " <> purchase <> ": order made smaller or taken away by " <> by
  , refused: \purchase by -> "Pledge to " <> purchase <> " refused by " <> by
  , restBack: \purchase -> "Not spent on " <> purchase
  , cancelledBy: \purchase by -> "Back from " <> purchase <> ", cancelled by " <> by
  , cancelledByVote: \purchase -> "Back from " <> purchase <> ", cancelled after the vote said no"
  , cancelledLeft: \purchase -> "Back from " <> purchase <> ", whose buyer left the group"
  , cancelledNotAdmin: \purchase -> "Back from " <> purchase <> ", whose buyer is no admin any more"
  , cancelledRemoved: \purchase -> "Back from " <> purchase <> ", whose buyer was removed from the group"
  , cashOfRemoved: \who -> "The group's cash held by " <> who <> ", who was removed from the group"
  , accountOfRemoved: \who -> "The account of " <> who <> ", who was removed from the group"
  , whenRemoved: \buyer -> "cancelled when " <> buyer <> " was removed from the group"
  , cashOfGone: \who -> "The group's cash held by " <> who <> ", who left the group"
  , cashOfNotAdmin: \who -> "The group's cash held by " <> who <> ", who is no admin any more"
  , accountOfGone: \who -> "The account of " <> who <> ", who left the group"
  , cashOfRemovedYou: "The group's cash you held, as you were removed from the group"
  , accountOfRemovedYou: "Your account, as you were removed from the group"
  , whenRemovedYou: "cancelled when you were removed from the group"
  , cashOfGoneYou: "The group's cash you held, as you left the group"
  , cashOfNotAdminYou: "The group's cash you held, as you are no admin any more"
  , accountOfGoneYou: "Your account, as you left the group"
  , whenLeftYou: "cancelled when you left the group"
  , whenNotAdminYou: "cancelled when you stopped being an admin"
  , overTitle: "Purchases that are over"
  , noneOver: "No purchase is over yet."
  , paid: \buyer total day -> "Bought by " <> buyer <> ", paid " <> total <> " on " <> day
  , cancelled: \buyer why day -> "Opened by " <> buyer <> ", " <> why <> " on " <> day
  , byBuyer: \by -> "cancelled by " <> by
  , byVote: "cancelled after the vote said no"
  , whenLeft: \buyer -> "cancelled when " <> buyer <> " left the group"
  , whenNotAdmin: \buyer -> "cancelled when " <> buyer <> " stopped being an admin"
  , returned: \name amount -> name <> ": " <> amount <> " returned"
  , hadOrdered: \what -> "You had ordered: " <> what <> "."
  , rest: \pledged back -> " of " <> pledged <> " pledged, " <> back <> " back"
  , restToFund: \pledged back -> " of " <> pledged <> " pledged, " <> back <> " to the common fund"
  , toFund: \name amount -> name <> ": " <> amount <> " to the common fund"
  , strangers: \many names -> "; pledged by " <> names <> (if many then ", who were not members then" else ", who was not a member then")
  , strangerYou: "; your pledge: you were not a member then"
  }

it :: Words
it =
  { title: "Cosa ha mosso il tuo conto"
  , nothing: "Niente ha ancora mosso il tuo conto."
  , fundTitle: "Cosa ha mosso la cassa comune"
  , fundNothing: "Niente ha ancora mosso la cassa comune."
  , heldTitle: "Cosa ha mosso i contanti che tieni"
  , heldNothing: "Niente ha ancora mosso i contanti che tieni."
  , cashFrom: \who -> "Contanti ricevuti da " <> who
  , cashBackTo: \who -> "Contanti restituiti a " <> who
  , cashGiven: "Contanti per la cassa comune"
  , cashHandedTo: \who -> "Contanti passati a " <> who
  , cashHandedBy: \who -> "Contanti passati da " <> who
  , cashPaid: \purchase -> "Pagato " <> purchase
  , latestOf: \n all -> "Gli ultimi " <> show n <> " di " <> show all <> ":"
  , earlier: \n -> "Precedenti (" <> show n <> ")"
  , evenEarlier: \n -> "Mostra i precedenti (altri " <> show n <> ")"
  , after: \amount -> "poi " <> amount
  , deposit: \by -> "Contanti versati, registrati da " <> by
  , withdrawal: \by -> "Contanti restituiti, registrati da " <> by
  , donation: \by -> "Dati alla cassa comune da " <> by
  , cashDonation: \by -> "Donazione, registrata da " <> by
  , shared: \by -> "Cassa comune divisa da " <> by <> ", dopo il voto dei responsabili"
  , pledge: \purchase -> "Impegno per " <> purchase
  , pledgePaid: \purchase -> "Impegno per " <> purchase <> ", pagato in seguito"
  , changed: \purchase by -> "Impegno per " <> purchase <> " cambiato da " <> by
  , changedLess: \purchase by -> "Tornati da " <> purchase <> ": ordine ridotto o tolto da " <> by
  , refused: \purchase by -> "Impegno per " <> purchase <> " rifiutato da " <> by
  , restBack: \purchase -> "Non speso per " <> purchase
  , cancelledBy: \purchase by -> "Impegno per " <> purchase <> " restituito: acquisto annullato da " <> by
  , cancelledByVote: \purchase -> "Impegno per " <> purchase <> " restituito: acquisto annullato dopo il no del voto"
  , cancelledLeft: \purchase -> "Impegno per " <> purchase <> " restituito: chi comprava ha lasciato il gruppo"
  , cancelledNotAdmin: \purchase -> "Impegno per " <> purchase <> " restituito: chi comprava non è più responsabile"
  , cancelledRemoved: \purchase -> "Impegno per " <> purchase <> " restituito: chi comprava è stato tolto dal gruppo"
  , cashOfRemoved: \who -> "I contanti del gruppo tenuti da " <> who <> ", che è stato tolto dal gruppo"
  , accountOfRemoved: \who -> "Il conto di " <> who <> ", che è stato tolto dal gruppo"
  , whenRemoved: \buyer -> "annullato quando " <> buyer <> " è stato tolto dal gruppo"
  , cashOfGone: \who -> "I contanti del gruppo tenuti da " <> who <> ", che ha lasciato il gruppo"
  , cashOfNotAdmin: \who -> "I contanti del gruppo tenuti da " <> who <> ", che non è più responsabile"
  , accountOfGone: \who -> "Il conto di " <> who <> ", che ha lasciato il gruppo"
  , cashOfRemovedYou: "I contanti del gruppo che tenevi, perché ti hanno tolto dal gruppo"
  , accountOfRemovedYou: "Il tuo conto, perché ti hanno tolto dal gruppo"
  , whenRemovedYou: "annullato quando ti hanno tolto dal gruppo"
  , cashOfGoneYou: "I contanti del gruppo che tenevi, perché hai lasciato il gruppo"
  , cashOfNotAdminYou: "I contanti del gruppo che tenevi, perché non sei più responsabile"
  , accountOfGoneYou: "Il tuo conto, perché hai lasciato il gruppo"
  , whenLeftYou: "annullato quando hai lasciato il gruppo"
  , whenNotAdminYou: "annullato quando hai smesso di essere responsabile"
  , overTitle: "Acquisti conclusi"
  , noneOver: "Nessun acquisto è ancora concluso."
  , paid: \buyer total day -> "Comprato da " <> buyer <> ", pagato " <> total <> " " <> theDay day
  , cancelled: \buyer why day -> "Aperto da " <> buyer <> ", " <> why <> " " <> theDay day
  , byBuyer: \by -> "annullato da " <> by
  , byVote: "annullato dopo il no del voto"
  , whenLeft: \buyer -> "annullato quando " <> buyer <> " ha lasciato il gruppo"
  , whenNotAdmin: \buyer -> "annullato quando " <> buyer <> " ha smesso di essere responsabile"
  , returned: \name amount -> name <> ": " <> amount <> " restituiti"
  , hadOrdered: \what -> "Avevi ordinato: " <> what <> "."
  , rest: \pledged back -> " su " <> pledged <> " impegnati, " <> back <> " restituiti"
  , restToFund: \pledged back -> " su " <> pledged <> " impegnati, " <> back <> " alla cassa comune"
  , toFund: \name amount -> name <> ": " <> amount <> " alla cassa comune"
  , strangers: \many names -> if many then "; gli impegni erano di " <> names <> ", che allora non erano tra i membri" else "; l'impegno era di " <> names <> ", che allora non era tra i membri"
  , strangerYou: "; era il tuo impegno: allora non eri tra i membri"
  }

-- | A day in Italian with its article, which is another before eight and eleven.
theDay :: String -> String
theDay day = (if withVowel day then "l'" else "il ") <> day

-- | The same after a word that holds the article: "del", "al", "dal".
toDay :: String -> String -> String
toDay word day = word <> (if withVowel day then "l'" else " ") <> day

withVowel :: String -> Boolean
withVowel day = Array.any (\n -> isJust (String.stripPrefix (String.Pattern (n <> " ")) day)) [ "8", "11" ]

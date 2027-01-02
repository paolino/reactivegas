-- | What the page says of an assistant and of what it prepares. It is part of
-- | 'Reactivegas.Words': a language that lacks one of these does not compile.
module Reactivegas.Assistant.Words
  ( Words
  , en
  , it
  ) where

import Prelude

type Words =
  { title :: String
  , toSign :: Int -> String
  , toSignWhy :: String
  -- giving it the group, and taking its answer
  , how :: String
  , sees :: String
  , copyWithNames :: String
  , onlyYou :: String
  , copy :: String
  , copied :: String
  , answer :: String
  , read :: String
  , nothingPasted :: String
  , ready :: Int -> String
  -- one step
  , first :: Int -> String
  , sign :: String
  , signed :: String -> String
  , signedLast :: String -> String
  , change :: String
  , leaveOut :: String
  , leftOut :: String
  , leaveAll :: String
  , cannot :: String
  , changedMeanwhile :: String
  -- why one cannot be read, or be done
  , unreadable :: String
  , nothingThere :: String
  , unsaid :: String
  , noMember :: String -> String
  , twoMembers :: String -> String
  , noDay :: String -> String
  , notOpen :: String -> String
  , noRequest :: String -> String
  , noOffer :: String -> String
  , noVote :: String
  , noProposal :: String
  , noOrderWaits :: String -> String -> String
  , ordersNothing :: String
  , unpriced :: String
  -- what each does
  , order :: String -> String -> String
  , takeOrderAway :: String -> String
  , deposit :: String -> String -> String
  , withdraw :: String -> String -> String
  , collect :: String -> String -> String
  , donate :: String -> String
  , open :: String -> String -> String
  , byOffer :: String -> String
  , forRequest :: String -> String
  , lastDay :: String -> String
  , arrives :: String -> String
  , closeOn :: String -> String -> String
  , arriveOn :: String -> String -> String
  , arrivesUnknown :: String -> String
  , stopOrders :: String -> String
  , takeOrders :: String -> String
  , accept :: String -> String -> String -> String
  , refuse :: String -> String -> String -> String
  , askVote :: String -> String
  , thePurchase :: String -> String
  , theSharing :: String
  , voteYes :: String -> String
  , voteNo :: String -> String
  , approve :: String -> String
  , request :: String -> String -> String
  , joinRequest :: String -> String
  , leaveRequest :: String -> String
  , takeBackRequest :: String -> String
  , sayGroup :: String
  , say :: String -> String
  , wouldBuy :: String -> String
  , wouldNotBuy :: String -> String
  }

en :: Words
en =
  { title: "Let an assistant prepare it"
  , toSign: \n -> if n == 1 then "To sign: one thing" else "To sign: " <> show n <> " things"
  , toSignWhy: "your assistant prepared it"
  , how: "Copy the group and paste it in the chat you already use: ChatGPT, Claude, Gemini or another. Tell it what you want, in your own words. When you agree, copy its answer and paste it here: you read each thing in plain words, and nothing happens until you sign it."
  , sees: "What you copy has the purchases, the prices, the accounts and the requests. The members are numbers in it, without names, and messages and contacts are not in it. The company that runs the chat can read what you paste."
  , copyWithNames: "Copy it with the names too"
  , onlyYou: "Without the names the assistant can still prepare things about somebody: call them in the chat as you call them here, and this page finds them."
  , copy: "Copy the group for the assistant"
  , copied: "You copied the group. Paste it in your chat and say what you want. Then bring the answer back here."
  , answer: "The answer of the assistant"
  , read: "Show me what to sign"
  , nothingPasted: "Paste the answer of the assistant first."
  , ready: \n -> if n == 1 then "Nothing is signed yet. Read it, and sign it if it is what you want." else "Nothing is signed yet. Read them one at a time, and sign the ones you want."
  , first: \n -> if n == 0 then "This is the only one." else if n == 1 then "After this there is one more." else "After this there are " <> show n <> " more."
  , sign: "Sign"
  , signed: \what -> "Signed. " <> what
  , signedLast: \what -> "Signed. " <> what <> " There is nothing else to sign."
  , change: "Change it first"
  , leaveOut: "Leave it out"
  , leftOut: "You left it out. Nothing was signed for it."
  , leaveAll: "Leave all of them out"
  , cannot: "This cannot be signed now"
  , changedMeanwhile: "Something changed in the group meanwhile, and nothing was signed. Read it again: it says what it would do now."
  , unreadable: "There is nothing to sign that can be read in this. Ask the assistant to answer again as the instructions say, and paste its new answer."
  , nothingThere: "The assistant proposes nothing in this answer."
  , unsaid: "The page cannot show in words what this would do, so it does not let you sign it. Do it from its own page."
  , noMember: \who -> "Nobody in the group is called “" <> who <> "”. Tell the assistant who it is, and ask again."
  , twoMembers: \who -> "More than one member is called “" <> who <> "”. Tell the assistant which, and ask again."
  , noDay: \day -> "“" <> day <> "” is not a day. Ask the assistant to answer again."
  , notOpen: \p -> "No purchase called “" <> p <> "” is open."
  , noRequest: \q -> "There is no request called “" <> q <> "”."
  , noOffer: \o -> "There is no offer “" <> o <> "” here."
  , noVote: "This vote is not open any more."
  , noProposal: "This proposal is not open any more."
  , noOrderWaits: \who p -> "No order of " <> who <> " waits in “" <> p <> "”."
  , ordersNothing: "There is nothing to order in this purchase this way."
  , unpriced: "The page is working out what it comes to."
  , order: \p cost -> "You order in “" <> p <> "”, for " <> cost <> "."
  , takeOrderAway: \p -> "You take your whole order away from “" <> p <> "”, and its money comes back to your account."
  , deposit: \who much -> "You record " <> much <> " in cash that you received from " <> who <> ": they go on that account."
  , withdraw: \who much -> "You record " <> much <> " in cash that you gave back to " <> who <> ": they leave that account."
  , collect: \who much -> "You record " <> much <> " of the group's cash that you received from " <> who <> "."
  , donate: \much -> "You give " <> much <> " from your account to the common fund."
  , open: \p producer -> "You open the purchase “" <> p <> "” from " <> producer <> "."
  , byOffer: \what -> "People choose from the offer: " <> what
  , forRequest: \q -> "It answers the request “" <> q <> "”."
  , lastDay: \day -> "Last day to order: " <> day
  , arrives: \day -> "Expected to arrive: " <> day
  , closeOn: \p day -> "You make " <> day <> " the last day to order in “" <> p <> "”."
  , arriveOn: \p day -> "You write that “" <> p <> "” is expected on " <> day <> "."
  , arrivesUnknown: \p -> "You write that the day “" <> p <> "” arrives is not known."
  , stopOrders: \p -> "You close the orders of “" <> p <> "”."
  , takeOrders: \p -> "You open the orders of “" <> p <> "” again."
  , accept: \who p much -> "You accept the order of " <> who <> " in “" <> p <> "”, for " <> much <> "."
  , refuse: \who p much -> "You refuse the order of " <> who <> " in “" <> p <> "”: " <> much <> " go back to that account."
  , askVote: \p -> "You ask the admins to vote on the purchase “" <> p <> "”."
  , thePurchase: \p -> "the purchase “" <> p <> "”"
  , theSharing: "sharing out the common fund"
  , voteYes: \what -> "You vote yes to " <> what <> "."
  , voteNo: \what -> "You vote no to " <> what <> "."
  , approve: \who -> "You say yes to a proposal of " <> who <> ":"
  , request: \q producer -> "You ask the group for “" <> q <> "” from " <> producer <> "."
  , joinRequest: \q -> "You join the request “" <> q <> "”."
  , leaveRequest: \q -> "You leave the request “" <> q <> "”."
  , takeBackRequest: \q -> "You take your request “" <> q <> "” back."
  , sayGroup: "You write to the whole group:"
  , say: \about -> "You write about “" <> about <> "”:"
  , wouldBuy: \producer -> "You say that you would buy from " <> producer <> "."
  , wouldNotBuy: \producer -> "You say that you would not buy from " <> producer <> "."
  }

it :: Words
it =
  { title: "Fai preparare a un assistente"
  , toSign: \n -> if n == 1 then "Da firmare: una cosa" else "Da firmare: " <> show n <> " cose"
  , toSignWhy: "l'ha preparata il tuo assistente"
  , how: "Copia il gruppo e incollalo nella chat che usi già: ChatGPT, Claude, Gemini o un'altra. Dille cosa vuoi, con parole tue. Quando siete d'accordo, copia la risposta e incollala qui: leggi ogni cosa in parole semplici, e non succede niente finché non firmi."
  , sees: "Quello che copi contiene gli acquisti, i prezzi, i conti e le richieste. I membri sono dei numeri, senza nomi, e i messaggi e i contatti non ci sono. L'azienda che gestisce la chat può leggere quello che incolli."
  , copyWithNames: "Copialo anche con i nomi"
  , onlyYou: "Anche senza i nomi l'assistente può preparare cose che riguardano qualcuno: nella chat chiamalo come lo chiami qui, e questa pagina lo trova."
  , copy: "Copia il gruppo per l'assistente"
  , copied: "Hai copiato il gruppo. Incollalo nella tua chat e di' cosa vuoi. Poi riporta qui la risposta."
  , answer: "La risposta dell'assistente"
  , read: "Mostrami cosa firmare"
  , nothingPasted: "Prima incolla la risposta dell'assistente."
  , ready: \n -> if n == 1 then "Non hai ancora firmato niente. Leggi, e firma se è quello che vuoi." else "Non hai ancora firmato niente. Leggile una alla volta, e firma quelle che vuoi."
  , first: \n -> if n == 0 then "È l'unica." else if n == 1 then "Dopo questa ce n'è un'altra." else "Dopo questa ce ne sono altre " <> show n <> "."
  , sign: "Firma"
  , signed: \what -> "Firmato. " <> what
  , signedLast: \what -> "Firmato. " <> what <> " Non c'è altro da firmare."
  , change: "Prima cambialo"
  , leaveOut: "Lascia perdere"
  , leftOut: "Hai lasciato perdere. Non hai firmato niente."
  , leaveAll: "Lasciale perdere tutte"
  , cannot: "Questa adesso non si può firmare"
  , changedMeanwhile: "Nel frattempo nel gruppo è cambiato qualcosa, e non hai firmato niente. Rileggi: dice cosa farebbe adesso."
  , unreadable: "Qui non c'è niente da firmare che si possa leggere. Chiedi all'assistente di rispondere di nuovo come dicono le istruzioni, e incolla la nuova risposta."
  , nothingThere: "In questa risposta l'assistente non propone niente."
  , unsaid: "La pagina non sa dire a parole cosa farebbe questa cosa, quindi non te la fa firmare. Falla dalla sua pagina."
  , noMember: \who -> "Nel gruppo nessuno si chiama “" <> who <> "”. Di' all'assistente chi è, e chiedi di nuovo."
  , twoMembers: \who -> "Più di un membro si chiama “" <> who <> "”. Di' all'assistente quale, e chiedi di nuovo."
  , noDay: \day -> "“" <> day <> "” non è un giorno. Chiedi all'assistente di rispondere di nuovo."
  , notOpen: \p -> "Nessun acquisto aperto si chiama “" <> p <> "”."
  , noRequest: \q -> "Nessuna richiesta si chiama “" <> q <> "”."
  , noOffer: \o -> "L'offerta “" <> o <> "” qui non c'è."
  , noVote: "Questo voto non è più aperto."
  , noProposal: "Questa proposta non è più aperta."
  , noOrderWaits: \who p -> "Nessun ordine di " <> who <> " aspetta in “" <> p <> "”."
  , ordersNothing: "In questo acquisto non c'è niente da ordinare così."
  , unpriced: "La pagina sta calcolando quanto costa."
  , order: \p cost -> "Ordini in “" <> p <> "”, per " <> cost <> "."
  , takeOrderAway: \p -> "Togli tutto il tuo ordine da “" <> p <> "”, e i soldi tornano sul tuo conto."
  , deposit: \who much -> "Registri " <> much <> " in contanti ricevuti da " <> who <> ": vanno su quel conto."
  , withdraw: \who much -> "Registri " <> much <> " in contanti restituiti a " <> who <> ": escono da quel conto."
  , collect: \who much -> "Registri " <> much <> " dei contanti del gruppo ricevuti da " <> who <> "."
  , donate: \much -> "Dai " <> much <> " del tuo conto alla cassa comune."
  , open: \p producer -> "Apri l'acquisto “" <> p <> "” da " <> producer <> "."
  , byOffer: \what -> "Si sceglie dall'offerta: " <> what
  , forRequest: \q -> "Risponde alla richiesta “" <> q <> "”."
  , lastDay: \day -> "Ultimo giorno per ordinare: " <> day
  , arrives: \day -> "Arrivo previsto: " <> day
  , closeOn: \p day -> "In “" <> p <> "” l'ultimo giorno per ordinare diventa " <> day <> "."
  , arriveOn: \p day -> "Scrivi che “" <> p <> "” è previsto per " <> day <> "."
  , arrivesUnknown: \p -> "Scrivi che non si sa quando arriva “" <> p <> "”."
  , stopOrders: \p -> "Chiudi gli ordini di “" <> p <> "”."
  , takeOrders: \p -> "Riapri gli ordini di “" <> p <> "”."
  , accept: \who p much -> "Accetti l'ordine di " <> who <> " in “" <> p <> "”, per " <> much <> "."
  , refuse: \who p much -> "Rifiuti l'ordine di " <> who <> " in “" <> p <> "”: " <> much <> " tornano su quel conto."
  , askVote: \p -> "Chiedi ai responsabili di votare l'acquisto “" <> p <> "”."
  , thePurchase: \p -> "all'acquisto “" <> p <> "”"
  , theSharing: "alla divisione della cassa comune"
  , voteYes: \what -> "Voti sì " <> what <> "."
  , voteNo: \what -> "Voti no " <> what <> "."
  , approve: \who -> "Dici sì a una proposta di " <> who <> ":"
  , request: \q producer -> "Chiedi al gruppo “" <> q <> "” da " <> producer <> "."
  , joinRequest: \q -> "Ti unisci alla richiesta “" <> q <> "”."
  , leaveRequest: \q -> "Esci dalla richiesta “" <> q <> "”."
  , takeBackRequest: \q -> "Ritiri la tua richiesta “" <> q <> "”."
  , sayGroup: "Scrivi a tutto il gruppo:"
  , say: \about -> "Scrivi a proposito di “" <> about <> "”:"
  , wouldBuy: \producer -> "Dici che compreresti da " <> producer <> "."
  , wouldNotBuy: \producer -> "Dici che non compreresti da " <> producer <> "."
  }

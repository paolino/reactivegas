-- | What the page says of an assistant and of what it prepares. It is part of
-- | 'Reactivegas.Words': a language that lacks one of these does not compile.
module Reactivegas.Assistant.Words
  ( Words
  , en
  , it
  ) where

import Prelude

import Data.String as String

type Words =
  { title :: String
  , toSign :: Int -> String
  -- giving it the group, and taking its answer
  , how :: String
  , sees :: String
  , copyWithNames :: String
  , onlyYou :: String
  , copy :: String
  , copied :: String
  , savedForIt :: String
  , answer :: String
  , read :: String
  , nothingPasted :: String
  , goThere :: String
  , again :: String
  , filled :: String
  , onlyMembers :: String
  -- one step
  , first :: Int -> String
  , leaveOut :: String
  , leftOut :: String
  , leaveAll :: String
  , cannot :: String
  -- why one cannot be read, or be done
  , unreadable :: String
  , nothingThere :: String
  , unsaid :: String
  , newestAlone :: String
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
  , noPart :: String -> String -> String
  , wholeOnly :: String
  , noProducer :: String -> String
  , noSharing :: String
  , notForYou :: String
  , onlyAdmins :: String
  , ownCash :: String
  , notYourYes :: String
  , olderRules :: String
  , notYourProposal :: String
  , changesNothing :: String
  , proposedAlready :: String
  , propose :: String
  , withdrawProposal :: String
  , present :: String
  , takeOut :: String -> String -> String -> String
  , writeOffer :: String -> String -> String
  , callMe :: String -> String
  , callGroup :: String -> String
  , reachMe :: String
  , withdrawRecord :: String -> String
  , look :: String
  , permit :: String -> String
  , pay :: String -> String -> String
  , part :: String -> String -> String
  , comesBack :: String -> String
  , cancelPurchase :: String -> String -> String
  , askSharing :: String
  , payOutFund :: String
  , takeBackVote :: String -> String
  , writeProducer :: String -> String
  , proposeProducer :: String -> String
  , changeProducer :: String -> String
  , removeProducer :: String -> String
  , theRecord :: String -> String
  , theListing :: String -> String
  , theDelisting :: String -> String
  -- the assistant a member brings with their own key
  , own ::
      { title :: String
      , how :: String
      , kept :: String
      , choose :: String
      , getKey :: String
      , noKey :: String
      , popular :: String
      , other :: String
      , allModels :: String
      , free :: String
      , nearlyFree :: String
      , costs :: String -> String
      , another :: String
      , key :: String
      , check :: String
      , model :: String
      , noModel :: String
      , begin :: String
      , beginWithNames :: String
      , begun :: String
      , ask :: String
      , more :: String
      , send :: String
      , nothingAsked :: String
      , anew :: String
      , you :: String
      , it :: String
      , prepared :: String
      , sees :: String
      , seesNames :: String
      , which :: String
      , using :: String -> String
      , forget :: String
      , forgotten :: String
      , byCopying :: String
      , refused :: String -> String
      , itSaid :: String -> String
      }
  }

en :: Words
en =
  { title: "Let an assistant prepare it"
  , toSign: \n -> if n == 1 then "To sign: one thing" else "To sign: " <> show n <> " things"
  , how: "Copy the group and paste it in the chat you already use: ChatGPT, Claude, Gemini or another. Ask it how things stand, what you can do, what it would cost. When you have decided, copy its answer and paste it here: you find the right form, already filled."
  , sees: "What you copy has the purchases, the prices, the accounts and the requests. The members are numbers in it, without names, and messages and contacts are not in it. The company that runs the chat can read what you paste."
  , copyWithNames: "Copy it with the names too"
  , onlyYou: "Without the names the assistant can still prepare things about somebody: call them in the chat as you call them here, and this page finds them."
  , copy: "Copy the group for the assistant"
  , copied: "You copied the group. Paste it in your chat and say what you want. Then bring the answer back here."
  , savedForIt: "The group is long, so you saved it in a file, reactivegas-assistant.txt. Attach it in your chat and say what you want. Then bring the answer back here."
  , answer: "The answer of the assistant"
  , read: "Fill the form for me"
  , nothingPasted: "Paste the answer of the assistant first."
  , goThere: "Take me to the form"
  , again: "Fill it in again"
  , filled: "The form is filled. Read it, change what you want, and press its button: nothing is signed before."
  , onlyMembers: "An assistant helps whoever is in the group and can sign here."
  , first: \n -> if n == 0 then "This is the only one." else if n == 1 then "After this there is one more." else "After this there are " <> show n <> " more."
  , leaveOut: "Leave it out"
  , leftOut: "You left it out. Nothing was signed for it."
  , leaveAll: "Leave all of them out"
  , cannot: "This cannot be done now"
  , unreadable: "There is nothing to sign that can be read in this. Ask the assistant to answer again as the instructions say, and paste its new answer."
  , nothingThere: "The assistant proposes nothing in this answer."
  , unsaid: "The page cannot show in words what this would do, so it does not let you sign it. Do it from its own page."
  , newestAlone: "The newest rules are proposed alone, without changing the others in the same proposal. Tell the assistant to do one at a time."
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
  , noPart: \who p -> "No accepted order of " <> who <> " is in “" <> p <> "”."
  , wholeOnly: "With the rules this group has now, a purchase is paid for exactly what was ordered. Tell the assistant to pay it without other amounts."
  , noProducer: \p -> "There is no producer “" <> p <> "” here."
  , noSharing: "The common fund cannot be shared out now: the admins have to vote for it first, and the group needs the rules that allow it."
  , notForYou: "This is not for you to do, or not yet: it takes the one who opened the purchase, or the vote of the admins."
  , onlyAdmins: "Only an admin can do this: ask one of them."
  , ownCash: "An admin does not record their own cash: another admin does it."
  , notYourYes: "This proposal does not wait for your yes: you gave it already, or it is not for you to decide."
  , olderRules: "The rules this group has now do not have this yet. The admins can vote for the newest ones: in Group, under Rules."
  , notYourProposal: "Only who made a proposal can take it back."
  , changesNothing: "This would change nothing: it is so already."
  , proposedAlready: "Somebody has proposed this already, and it is still open. Say yes to that proposal instead."
  , propose: "You propose to the group:"
  , withdrawProposal: "You take your proposal back:"
  , present: "You sign that you are taking part."
  , takeOut: \who p much -> "You take the order of " <> who <> " out of “" <> p <> "”: " <> much <> " go back to that account."
  , writeOffer: \offer producer -> "You write down the offer “" <> offer <> "” of " <> producer <> "."
  , callMe: \who -> "You tell the group that you are called " <> who <> "."
  , callGroup: \what -> "You give the group the name “" <> what <> "” for everybody."
  , reachMe: "You change how the group can reach you."
  , withdrawRecord: \p -> "You take back the change you proposed of “" <> p <> "”."
  , look: "This one is done by hand, on its own page."
  , permit: \p -> "You record that the admins said yes to the purchase “" <> p <> "”: now it can be paid."
  , pay: \p much -> "You record that you paid “" <> p <> "”: " <> much <> " in all."
  , part: \who much -> who <> ": " <> much
  , comesBack: \much -> " (" <> much <> " go back to the account)"
  , cancelPurchase: \p much -> "You cancel the purchase “" <> p <> "”: " <> much <> " go back to the accounts of who ordered."
  , askSharing: "You ask the admins to vote on sharing out the common fund. Now it would be:"
  , payOutFund: "You share out the common fund, as the admins voted:"
  , takeBackVote: \what -> "You take back the vote you asked for, on " <> what <> "."
  , writeProducer: \p -> "You write down the producer “" <> p <> "” for the group."
  , proposeProducer: \p -> "You propose “" <> p <> "” as a producer, and the group votes."
  , changeProducer: \p -> "You propose that what is written of “" <> p <> "” becomes:"
  , removeProducer: \p -> "You remove the producer “" <> p <> "”."
  , theRecord: \p -> "changing what is written of “" <> p <> "” to this"
  , theListing: \p -> "buying from “" <> p <> "”"
  , theDelisting: \p -> "buying no more from “" <> p <> "”"
  , own:
      { title: "Talk with it here, with your own key"
      , how: "With a key of your own you talk with an assistant in this page, without copying and pasting. The key is of OpenRouter: with that one key you can use the models of every company, and you pay OpenRouter for what you use."
      , kept: "The key stays on this device, and goes only to OpenRouter. The group's server never sees it, nor what you say. Whoever uses this browser can use it: give it a spending limit when you make it."
      , choose: "choose"
      , getKey: "Get a key from OpenRouter"
      , noKey: "Write your key first."
      , popular: "These are the ones people use most now, one from each company. What an answer costs is more or less: it depends on how long it is."
      , other: "Or another one: paste its name or its address"
      , allModels: "See all the models of OpenRouter"
      , free: "free"
      , nearlyFree: "less than 0.1 cents an answer"
      , costs: \cents -> "about " <> cents <> " US cents an answer"
      , another: "Use another model"
      , key: "Your key"
      , check: "Check the key"
      , model: "Which model"
      , noModel: "Choose a model."
      , begin: "Begin"
      , beginWithNames: "Begin, and tell it the names too"
      , begun: "Your assistant is ready. Say what you want."
      , ask: "What do you want to do?"
      , more: "Your answer"
      , send: "Send"
      , nothingAsked: "Write what you want first."
      , anew: "Start over"
      , you: "You"
      , it: "Assistant"
      , prepared: "I filled the form for you. Read it there, and sign it if it is what you want."
      , sees: "It reads the purchases, the prices, the accounts and the requests. The members are numbers for it, without names, and it does not get messages and contacts. Nothing happens in the group until you sign."
      , seesNames: "It reads the purchases, the prices, the accounts, the requests and the names of the members. It does not get messages and contacts. Nothing happens in the group until you sign."
      , which: "Which assistant this is"
      , using: \model -> "It is " <> model <> "."
      , forget: "Take the key off this device"
      , forgotten: "The key is not on this device any more."
      , byCopying: "With another chat, by copying and pasting"
      , refused: \why -> case why of
          "key" -> "OpenRouter does not accept this key. Check that you copied all of it."
          "limit" -> "OpenRouter says that this key reached its limit, or that its credit is over."
          "model" -> "OpenRouter has no model with this name. Copy it from the page of the model there."
          "unreached" -> "OpenRouter cannot be reached from here. Check the line, and try again."
          "late" -> "The assistant did not answer in time. Try again."
          "cut" -> "The answer was too long and was cut. Ask for less at a time."
          "unwilling" -> "The assistant did not want to answer this. Say it in another way."
          _ -> "The assistant did not answer as it should. Try again."
      , itSaid: \what -> "OpenRouter says: " <> what
      }
  }

it :: Words
it =
  { title: "Fai preparare a un assistente"
  , toSign: \n -> if n == 1 then "Da firmare: una cosa" else "Da firmare: " <> show n <> " cose"
  , how: "Copia il gruppo e incollalo nella chat che usi già: ChatGPT, Claude, Gemini o un'altra. Chiedile come stanno le cose, cosa puoi fare, quanto costerebbe. Quando hai deciso, copia la risposta e incollala qui: trovi il modulo giusto, già compilato."
  , sees: "Quello che copi contiene gli acquisti, i prezzi, i conti e le richieste. I membri sono dei numeri, senza nomi, e i messaggi e i contatti non ci sono. L'azienda che gestisce la chat può leggere quello che incolli."
  , copyWithNames: "Copialo anche con i nomi"
  , onlyYou: "Anche senza i nomi l'assistente può preparare cose che riguardano qualcuno: nella chat chiamalo come lo chiami qui, e questa pagina lo trova."
  , copy: "Copia il gruppo per l'assistente"
  , copied: "Hai copiato il gruppo. Incollalo nella tua chat e di' cosa vuoi. Poi riporta qui la risposta."
  , savedForIt: "Il gruppo è lungo, e l'hai salvato in un file, reactivegas-assistant.txt. Allegalo nella tua chat e di' cosa vuoi. Poi riporta qui la risposta."
  , answer: "La risposta dell'assistente"
  , read: "Compila il modulo"
  , nothingPasted: "Prima incolla la risposta dell'assistente."
  , goThere: "Portami al modulo"
  , again: "Compilalo di nuovo"
  , filled: "Il modulo è compilato. Leggilo, cambia quello che vuoi e premi il suo pulsante: prima di allora non firmi niente."
  , onlyMembers: "Un assistente aiuta chi è nel gruppo e può firmare qui."
  , first: \n -> if n == 0 then "È l'unica." else if n == 1 then "Dopo questa ce n'è un'altra." else "Dopo questa ce ne sono altre " <> show n <> "."
  , leaveOut: "Lascia perdere"
  , leftOut: "Hai lasciato perdere. Non hai firmato niente."
  , leaveAll: "Lasciale perdere tutte"
  , cannot: "Questo adesso non si può fare"
  , unreadable: "Qui non c'è niente da firmare che si possa leggere. Chiedi all'assistente di rispondere di nuovo come dicono le istruzioni, e incolla la nuova risposta."
  , nothingThere: "In questa risposta l'assistente non propone niente."
  , unsaid: "La pagina non sa dire a parole cosa farebbe questa cosa, quindi non te la fa firmare. Falla dalla sua pagina."
  , newestAlone: "Le regole più nuove si propongono da sole, senza cambiare le altre nella stessa proposta. Di' all'assistente di fare una cosa alla volta."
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
  , noPart: \who p -> "In “" <> p <> "” non c'è un ordine accettato di " <> who <> "."
  , wholeOnly: "Con le regole che questo gruppo ha adesso, un acquisto si paga esattamente per quanto è stato ordinato. Di' all'assistente di pagarlo senza altre cifre."
  , noProducer: \p -> "Il produttore “" <> p <> "” qui non c'è."
  , noSharing: "Adesso la cassa comune non si può dividere: prima i responsabili devono votarlo, e il gruppo deve avere le regole che lo permettono."
  , notForYou: "Questo non spetta a te, o non ancora: serve chi ha aperto l'acquisto, o il voto dei responsabili."
  , onlyAdmins: "Questo può farlo solo un responsabile: chiedi a uno di loro."
  , ownCash: "Un responsabile non registra i propri contanti: lo fa un altro responsabile."
  , notYourYes: "Questa proposta non aspetta il tuo sì: l'hai già dato, o non spetta a te decidere."
  , olderRules: "Le regole che il gruppo ha adesso non lo prevedono ancora. I responsabili possono votare quelle più nuove: in Gruppo, sotto Regole."
  , notYourProposal: "Una proposta la ritira solo chi l'ha fatta."
  , changesNothing: "Questo non cambierebbe niente: è già così."
  , proposedAlready: "Qualcuno l'ha già proposto, e la proposta è ancora aperta. Piuttosto, di' sì a quella."
  , propose: "Proponi al gruppo:"
  , withdrawProposal: "Ritiri la tua proposta:"
  , present: "Firmi che partecipi."
  , takeOut: \who p much -> "Togli l'ordine di " <> who <> " da “" <> p <> "”: " <> much <> " tornano su quel conto."
  , writeOffer: \offer producer -> "Scrivi l'offerta “" <> offer <> "” di " <> producer <> "."
  , callMe: \who -> "Dici al gruppo che ti chiami " <> who <> "."
  , callGroup: \what -> "Dai al gruppo il nome “" <> what <> "” per tutti."
  , reachMe: "Cambi come il gruppo può raggiungerti."
  , withdrawRecord: \p -> "Ritiri il cambiamento che hai proposto per “" <> p <> "”."
  , look: "Questo si fa a mano, sulla sua pagina."
  , permit: \p -> "Registri che i responsabili hanno detto sì all'acquisto “" <> p <> "”: ora si può pagare."
  , pay: \p much -> "Registri che hai pagato “" <> p <> "”: " <> much <> " in tutto."
  , part: \who much -> who <> ": " <> much
  , comesBack: \much -> " (" <> much <> " tornano sul conto)"
  , cancelPurchase: \p much -> "Annulli l'acquisto “" <> p <> "”: " <> much <> " tornano sui conti di chi ha ordinato."
  , askSharing: "Chiedi ai responsabili di votare la divisione della cassa comune. Adesso sarebbe:"
  , payOutFund: "Dividi la cassa comune, come hanno votato i responsabili:"
  , takeBackVote: \what -> "Ritiri la votazione che hai chiesto, quella relativa " <> what <> "."
  , writeProducer: \p -> "Scrivi per il gruppo il produttore “" <> p <> "”."
  , proposeProducer: \p -> "Proponi “" <> p <> "” come produttore, e il gruppo vota."
  , changeProducer: \p -> "Proponi che quello che c'è scritto di “" <> p <> "” diventi:"
  , removeProducer: \p -> "Togli il produttore “" <> p <> "”."
  , theRecord: \p -> "a cambiare così quello che c'è scritto di “" <> p <> "”"
  , theListing: \p -> "a comprare da “" <> p <> "”"
  , theDelisting: \p -> "a non comprare più da “" <> p <> "”"
  , own:
      { title: "Parlaci qui, con una tua chiave"
      , how: "Con una tua chiave parli con un assistente in questa pagina, senza copiare e incollare. La chiave è di OpenRouter: con quella sola chiave usi i modelli di tutte le aziende, e paghi a OpenRouter quello che consumi."
      , kept: "La chiave resta su questo dispositivo e va solo a OpenRouter. Il server del gruppo non vede né la chiave né quello che dici. Chi usa questo browser può usarla: quando la crei, dalle un limite di spesa."
      , choose: "scegli"
      , getKey: "Prendi una chiave da OpenRouter"
      , noKey: "Prima scrivi la chiave."
      , popular: "Sono i più usati adesso, uno per azienda. Il costo di una risposta è indicativo: dipende da quanto è lunga."
      , other: "Oppure un altro: incolla il suo nome o il suo indirizzo"
      , allModels: "Guarda tutti i modelli di OpenRouter"
      , free: "gratis"
      , nearlyFree: "meno di 0,1 centesimi a risposta"
      , costs: \cents -> "circa " <> String.replace (String.Pattern ".") (String.Replacement ",") cents <> " centesimi di dollaro a risposta"
      , another: "Usa un altro modello"
      , key: "La tua chiave"
      , check: "Controlla la chiave"
      , model: "Quale modello"
      , noModel: "Scegli un modello."
      , begin: "Comincia"
      , beginWithNames: "Comincia, e digli anche i nomi"
      , begun: "Il tuo assistente è pronto. Di' che cosa vuoi."
      , ask: "Che cosa vuoi fare?"
      , more: "La tua risposta"
      , send: "Invia"
      , nothingAsked: "Prima scrivi che cosa vuoi."
      , anew: "Ricomincia"
      , you: "Tu"
      , it: "Assistente"
      , prepared: "Ti ho compilato il modulo. Leggilo là, e firma se è quello che vuoi."
      , sees: "Legge gli acquisti, i prezzi, i conti e le richieste. Per lui i membri sono dei numeri, senza nomi, e non riceve i messaggi e i contatti. Nel gruppo non succede niente finché non firmi."
      , seesNames: "Legge gli acquisti, i prezzi, i conti, le richieste e i nomi dei membri. Non riceve i messaggi e i contatti. Nel gruppo non succede niente finché non firmi."
      , which: "Quale assistente è"
      , using: \model -> "È " <> model <> "."
      , forget: "Togli la chiave da questo dispositivo"
      , forgotten: "La chiave non è più su questo dispositivo."
      , byCopying: "Con un'altra chat, copiando e incollando"
      , refused: \why -> case why of
          "key" -> "OpenRouter non accetta questa chiave. Controlla di averla copiata tutta."
          "limit" -> "OpenRouter dice che questa chiave è arrivata al limite, o che il credito è finito."
          "model" -> "OpenRouter non ha un modello con questo nome. Copialo dalla pagina del modello."
          "unreached" -> "Da qui OpenRouter non si raggiunge. Controlla la linea e riprova."
          "late" -> "L'assistente non ha risposto in tempo. Riprova."
          "cut" -> "La risposta era troppo lunga ed è stata tagliata. Chiedi meno cose per volta."
          "unwilling" -> "L'assistente non ha voluto rispondere. Dillo in un altro modo."
          _ -> "L'assistente non ha risposto come doveva. Riprova."
      , itSaid: \what -> "OpenRouter dice: " <> what
      }
  }

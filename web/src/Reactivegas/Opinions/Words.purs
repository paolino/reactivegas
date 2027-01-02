-- | What the page says of the producers where members say what they think of
-- | them. It is part of 'Reactivegas.Words': a language that lacks one of these
-- | does not compile.
module Reactivegas.Opinions.Words
  ( Words
  , en
  , it
  ) where

import Prelude

type Words =
  { explain :: String
  , none :: String
  , nobodyYet :: String
  , wouldBuy :: Int -> String
  , wouldNot :: Int -> String
  , changing :: String
  -- write one down
  , write :: String
  , writeWhy :: String
  , writeExample :: String
  -- above the producers already written down with the name being typed
  , alreadyThere :: String
  , about :: String
  , lines :: String
  , linesWhy :: String
  , heading :: String
  , under :: String
  , writeIt :: String
  , written :: String
  -- what one thinks
  , think :: String
  , thinkWhy :: String
  , why :: String
  , yes :: String
  , no :: String
  , thought :: Boolean -> String
  , yours :: String
  , unsay :: String
  , unsaid :: String
  , opinions :: String
  , isYes :: String
  , isNo :: String
  , youYes :: String
  , youNo :: String
  , before :: String
  -- change what is written
  , change :: String
  , changeWhy :: String
  , propose :: String
  , proposed :: String
  , changeOf :: String -> String
  , adminsVote :: String
  , toRead :: String
  , calledSo :: String -> String
  , noText :: String
  , adminsOnly :: String
  , youVote :: String
  , changed :: String -> String -> String -> String
  , notChanged :: String -> String -> String -> String
  -- take off
  , remove :: String
  , removeWhy :: String
  , removeThink :: String
  , removeIt :: String
  , removed :: String
  , inUse :: String
  , goWrite :: String
  , needed :: String
  , rule :: String
  , problem ::
      { half :: String
      , same :: String
      }
  }

en :: Words
en =
  { explain: "The producers the group knows. Everybody can write one down and say what they think of it: it helps the admins decide on the purchases, and forbids nothing."
  , none: "No producer yet. Write down the first one."
  , nobodyYet: "nobody has said what they think yet"
  , wouldBuy: \n -> show n <> " would buy"
  , wouldNot: \n -> show n <> " would rather not"
  , changing: "a change is being voted"
  , write: "Write down a producer"
  , writeWhy: "The group knows it from then on: you can add its offers, ask for its goods, and an admin can open a purchase from it."
  , writeExample: "For example: Mill by the river, stone-ground flour, twenty minutes away."
  , alreadyThere: "There is one with this name already. If it is the same, open it instead of writing it twice:"
  , about: "Who they are and what they sell"
  , lines: "Anything worth a line of its own"
  , linesWhy: "Such as quality, delivery or payment: a heading, and what you know of it."
  , heading: "Heading"
  , under: "What there is to know"
  , writeIt: "Write it down"
  , written: "You wrote the producer down. Now you can say what you think of it."
  , think: "What do you think of it?"
  , thinkWhy: "The others read it with your name. You can change it any time."
  , why: "Why"
  , yes: "Say you would buy"
  , no: "Say you would rather not"
  , thought: \yes -> if yes then "You said that you would buy from this producer." else "You said that you would not buy from this producer."
  , yours: "Change or take back what you said"
  , unsay: "Take it back"
  , unsaid: "You took back what you had said."
  , opinions: "What members think"
  , isYes: "would buy"
  , isNo: "would rather not"
  , youYes: "You: would buy"
  , youNo: "You: would rather not"
  , before: "before the last change"
  , change: "Propose a change"
  , changeWhy: "Change what is no longer right, the name too. The admins vote on it. Leave a line empty to take it away."
  , propose: "Propose it to the admins"
  , proposed: "You proposed the change. The admins vote on it."
  , changeOf: \name -> "Proposed by " <> name <> "."
  , adminsVote: "The admins vote on whether to write this instead:"
  , toRead: "What is written now"
  , calledSo: \name -> "Name: " <> name
  , noText: "Nothing is written about it."
  , adminsOnly: "Only the admins vote on it."
  , youVote: "You are an admin: vote on it."
  , changed: \name yes no -> "What is written of " <> name <> " has changed: " <> yes <> " yes, " <> no <> " no."
  , notChanged: \name yes no -> "What is written of " <> name <> " stays as it was: " <> yes <> " yes, " <> no <> " no."
  , remove: "Take it off"
  , removeWhy: "For one that is gone, written by mistake, or junk. An admin does it alone, without a vote."
  , removeThink: "Its offers, the requests for it and all that was said about it go too, and do not come back. Purchases already closed stay in the history."
  , removeIt: "Take it off for everybody"
  , removed: "You took the producer off."
  , inUse: "A purchase from it is open: it can be taken off once that is closed."
  , goWrite: "Write down a producer"
  , needed: "A purchase is from a producer the group knows, and there is none yet."
  , rule: "Members say what they think of a producer, and that forbids nothing. The admins vote on what is written of it, and an admin can take it off."
  , problem:
      { half: "A line needs a heading and something under it."
      , same: "That is what is written already. Change something first."
      }
  }

it :: Words
it =
  { explain: "I produttori che il gruppo conosce. Chiunque può scriverne uno e dire cosa ne pensa: aiuta i responsabili a decidere sugli acquisti, e non vieta nulla."
  , none: "Ancora nessun produttore. Scrivi il primo."
  , nobodyYet: "nessuno ha ancora detto cosa ne pensa"
  , wouldBuy: \n -> if n == 1 then "1 comprerebbe" else show n <> " comprerebbero"
  , wouldNot: \n -> if n == 1 then "1 preferirebbe di no" else show n <> " preferirebbero di no"
  , changing: "si vota una modifica"
  , write: "Scrivi un produttore"
  , writeWhy: "Da quel momento il gruppo lo conosce: puoi aggiungere le sue offerte, chiedere le sue cose, e un responsabile può aprire un acquisto da lui."
  , writeExample: "Per esempio: Mulino sul fiume, farina macinata a pietra, a venti minuti da qui."
  , alreadyThere: "Con questo nome ce n'è già uno. Se è lo stesso, aprilo invece di scriverlo due volte:"
  , about: "Chi è e cosa vende"
  , lines: "Quello che merita una riga a parte"
  , linesWhy: "Per esempio qualità, consegna o pagamento: un titolo, e quello che ne sai."
  , heading: "Titolo"
  , under: "Cosa c'è da sapere"
  , writeIt: "Scrivilo"
  , written: "Hai scritto il produttore. Ora puoi dire cosa ne pensi."
  , think: "Cosa ne pensi?"
  , thinkWhy: "Gli altri lo leggono con il tuo nome. Puoi cambiarlo quando vuoi."
  , why: "Perché"
  , yes: "Di' che compreresti"
  , no: "Di' che preferiresti di no"
  , thought: \yes -> if yes then "Hai detto che compreresti da questo produttore." else "Hai detto che non compreresti da questo produttore."
  , yours: "Cambia o ritira quello che hai detto"
  , unsay: "Ritira quello che hai detto"
  , unsaid: "Hai ritirato quello che avevi detto."
  , opinions: "Cosa ne pensano i membri"
  , isYes: "comprerebbe"
  , isNo: "preferirebbe di no"
  , youYes: "Tu: compreresti"
  , youNo: "Tu: preferiresti di no"
  , before: "prima dell'ultima modifica"
  , change: "Proponi una modifica"
  , changeWhy: "Cambia quello che non è più giusto, anche il nome. Votano i responsabili. Lascia vuota una riga per toglierla."
  , propose: "Proponila ai responsabili"
  , proposed: "Hai proposto la modifica. Votano i responsabili."
  , changeOf: \name -> "Proposta da " <> name <> "."
  , adminsVote: "I responsabili votano se scrivere invece così:"
  , toRead: "Cosa c'è scritto ora"
  , calledSo: \name -> "Nome: " <> name
  , noText: "Non c'è scritto nulla."
  , adminsOnly: "Votano solo i responsabili."
  , youVote: "Sei responsabile: vota."
  , changed: \name yes no -> "Quello che c'è scritto di " <> name <> " è cambiato: " <> yes <> " sì, " <> no <> " no."
  , notChanged: \name yes no -> "Quello che c'è scritto di " <> name <> " resta com'era: " <> yes <> " sì, " <> no <> " no."
  , remove: "Toglilo"
  , removeWhy: "Per uno che non c'è più, scritto per sbaglio, o messo per disturbare. Lo fa un responsabile da solo, senza voto."
  , removeThink: "Vanno via anche le sue offerte, le richieste che lo riguardano e tutto quello che se ne è detto, e non tornano. Gli acquisti già chiusi restano nella storia."
  , removeIt: "Toglilo per tutti"
  , removed: "Hai tolto il produttore."
  , inUse: "C'è un acquisto aperto da questo produttore: lo puoi togliere quando è chiuso."
  , goWrite: "Scrivi un produttore"
  , needed: "Un acquisto si fa da un produttore che il gruppo conosce, e non ce n'è ancora nessuno."
  , rule: "I membri dicono cosa pensano di un produttore, e questo non vieta nulla. I responsabili votano quello che c'è scritto di lui, e un responsabile può toglierlo."
  , problem:
      { half: "A una riga servono un titolo e qualcosa sotto."
      , same: "È quello che c'è già scritto. Cambia prima qualcosa."
      }
  }

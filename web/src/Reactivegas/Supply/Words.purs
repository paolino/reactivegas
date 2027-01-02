-- | What the page says of producers, offers, requests and orders. It is part of
-- | 'Reactivegas.Words': a language that lacks one of these does not compile.
module Reactivegas.Supply.Words
  ( Words
  , en
  , it
  ) where

import Prelude

import Data.String as String
import Reactivegas.Past.Words (toDay)

type Words =
  -- the producers
  { decimal :: String -> String
  , producers :: String
  , producersExplain :: String
  , noProducers :: String
  , listed :: String
  , notListed :: String
  , propose :: String
  , producerName :: String
  , producerAbout :: String
  , proposeIt :: String
  , proposed :: String
  , askToRemove :: String
  , askToList :: String
  , voteToList :: String
  , voteToRemove :: String
  , missing :: Int -> String
  , toVote :: String -> String
  , yes :: String
  , no :: String
  , changeMind :: String
  , withdraw :: String
  , withdrawn :: String
  , voted :: String
  -- what members say
  , said :: String
  , saidGroup :: String
  , say :: String
  , sayWhat :: String
  , sayIt :: String
  , sayNote :: String
  , sayDone :: String
  -- the offers
  , offers :: String
  , offerBy :: String -> String
  , valid :: String -> String -> String
  , validFrom :: String -> String
  , validUntil :: String -> String
  , daysOver :: String
  , goods :: Int -> String
  , at :: String -> String
  , offeredAt :: String -> String
  , notWritten :: String
  , boxOf :: String -> String
  , terms ::
      { minBoxes :: String -> String
      , minAmount :: String -> String
      , transport :: String -> String
      , freeFrom :: String -> String
      }
  , addOffer :: String
  , addExplain :: String
  , withAi :: String
  , copyForAi :: String
  , copiedForAi :: String
  , forAi :: String
  , paste :: String
  , readPaste :: String
  , notRead :: String
  , cut :: String
  , goodTaxIn :: String
  , withTax :: String
  , withoutTax :: String
  , taxUnsure :: String
  , byHandTerms :: String
  , offerFrom :: String
  , offerUntil :: String
  , offerTransport :: String
  , offerFree :: String
  , offerLeast :: String
  , offerBoxes :: String
  , termsUntaxed :: String
  , beforeVat :: String
  , byHand :: String
  -- | Before the first thing is written: where the rest goes
  , byHandFirst :: String
  , goodTitle :: String
  , goodPrice :: String
  , goodPer :: String
  , piece :: String
  , kilo :: String
  , litre :: String
  , goodTax :: String
  , goodBox :: String
  , boxShared :: String
  , goodBoxKilos :: String
  , goodBoxLitres :: String
  , addGood :: String
  , understood :: String
  , checkIt :: String
  , removeGood :: String
  , startAgain :: String
  , offerName :: String
  , offerNote :: String
  , signOffer :: String
  , offerAdded :: String
  -- the requests
  , requests :: String
  , requestsExplain :: String
  , noRequests :: String
  , requestOf :: String -> String -> String
  , askerGone :: String
  , alsoWant :: Int -> String
  , requestTaken :: String -> String -> String
  , askFor :: String
  , askWhat :: String
  , askDetails :: String
  , purchaseCalled :: String
  , asked :: String
  , askIt :: String
  , fromWhom :: String
  , choose :: String
  , whichOffer :: String
  , noOffer :: String
  , myWish :: String
  , joinIt :: String
  , joinFree :: String
  , joined :: String
  , changeWish :: String
  , leaveIt :: String
  , left :: String
  , takeBack :: String
  , takeBackOthers :: String -> String
  , takenBack :: String
  , openForIt :: String
  , needsListed :: String
  -- the purchases
  , needsProducer :: String
  , goPropose :: String
  , from :: String -> String
  , fromBy :: String -> String -> String
  , answers :: String -> String
  , ordersClosed :: String -> String
  , ordersClosedByYou :: String
  , yourOrder :: String
  , votedNo :: String
  , chooseGoods :: String
  , find :: String
  , more :: Int -> String
  , howMany :: Int -> String
  , quantity :: String
  , total :: String -> String
  , besides :: String -> String
  , besidesPaid :: String
  , canPledge :: String -> String
  , canPledgeMore :: String -> String -> String -> String
  , orderAndPledge :: String -> String
  , orderAndChange :: String -> String
  , orderOnly :: String
  -- where ordering is pledging
  , orderPledges :: String
  -- of a purchase about to be opened, from a producer with no offer
  , withoutOffer :: String
  , askWithoutOffer :: String
  , cannotOrder :: String -> String -> String
  , moreCash :: String
  , moreCashAdmin :: String
  , moreCashOnlyAdmin :: String
  , comesTo :: String -> String
  , orderAgain :: String
  , openAgain :: String
  , lastTime :: String -> String -> String
  , sameAgain :: String
  , replaces :: String -> String
  , withAssistant :: String
  , assistantDoes :: String
  , assistantSees :: String
  , copyForAssistant :: String
  , copiedForAssistant :: String
  , assistantAnswer :: String
  , fillOrder :: String
  , filled :: String
  , emptied :: String
  , notADraft :: String
  , noOrderThere :: String
  , otherPurchase :: String -> String
  , unknownCodes :: String -> String
  , notOffered :: String -> String
  , waitsFor :: String -> String
  , waitsForYou :: String
  , acceptedBy :: String -> String
  , acceptedAsItIs :: String -> String
  , acceptedByYou :: String
  , takenOutBy :: String -> String
  , refusedBy :: String -> String
  , takeOut :: String -> String
  , tookOut :: String -> String -> String
  , tookOutYours :: String -> String
  , orderBack :: String
  , otherAmount :: String
  , wanted :: String
  , wantedHow :: String
  , beingVoted :: String
  , waitsVote :: String
  , voteGone :: String
  , ended ::
      { listed :: String -> String -> String -> String
      , refused :: String -> String -> String -> String
      , removed :: String -> String -> String -> String
      , kept :: String -> String -> String -> String
      }
  , writeAll :: String
  , oldOffer :: String
  , ofBox :: String -> String
  , against ::
      { ordered :: String -> String -> String
      , notCovered :: String -> String
      , halfBoxes :: String -> String
      , orderedInAll :: String -> String
      , toAsk :: String
      , free :: String
      , least :: String -> String
      , short :: String -> String
      , boxes :: String -> String -> String
      , freeFrom :: String -> String
      , delivery :: String -> String
      , share :: String
      , reached :: String
      , notReached :: String
      }
  , order :: String
  , removeOrder :: String
  , notPledged :: String -> String
  , ordered :: String
  , orderedPledged :: String -> String
  , noOrder :: String
  , short :: String -> String -> String
  , acceptedAlready :: String -> String -> String
  , acceptedYourOwn :: String -> String
  , pledgeApart :: String -> String
  , pledgeIs :: String -> String
  , overview :: String
  -- beside it, for who opened the purchase
  , overviewWhy :: String
  , overviewClosed :: String
  , dearer :: String
  , buying :: String -> String
  , alreadyFrom :: String -> String
  , notBuying :: String
  , notBuyingYet :: String
  , buyFrom :: String
  , saidGroupWhy :: String
  , nobodyOrdered :: String
  , whoOrdered :: String -> String -> String
  , pledgedInstead :: String -> String
  , boxes :: String -> String
  , firstBox :: String -> String
  , andMore :: String -> String -> String -> String
  , leftOut :: String -> String
  , copyList :: String
  , listCopied :: String
  , copyShares :: String
  , sharesCopied :: String
  , sharesAsOrdered :: String
  , sayArrived :: String
  -- an accepted pledge that is not what the order comes to
  , orderGone :: String -> String -> String
  , orderGoneYours :: String -> String
  , orderChanged :: String -> String -> String -> String
  , orderChangedYours :: String -> String -> String
  , giveBack :: String -> String
  , pledgeNow :: String -> String
  , keepIt :: String -> String
  , keptIt :: String -> String
  , leaveOut :: String
  , leftOutSo :: String
  , settleFirst :: String
  , accountShort :: String
  , noOrderPledged :: String -> String -> String
  , noOrderPledgedOwn :: String -> String
  , orderedPledgeStays :: String -> String -> String
  , orderedPledgeStaysOwn :: String -> String
  , notAsked :: String -> String
  , notAskedOwn :: String
  , stop :: String
  , stopped :: String
  , take :: String
  , taking :: String
  -- what is missing
  , problem ::
      { name :: String
      , producer :: String
      , something :: String
      , price :: String
      , tax :: String
      , box :: String
      , tooLarge :: String
      , quantity :: String -> String
      , nothingChosen :: String
      , paste :: String
      , noGoods :: String
      , offerName :: String
      , title :: String
      , sameTitle :: String
      }
  }

en :: Words
en =
  { decimal: identity
  , producers: "Producers"
  , producersExplain: "The group buys from the producers on this list. You can propose one: then the members vote."
  , noProducers: "No producer yet. Propose the first one."
  , listed: "on the list"
  , notListed: "not on the list"
  , propose: "Propose a producer"
  , producerName: "Name of the producer"
  , producerAbout: "Who they are, what they sell, why you trust them"
  , proposeIt: "Propose it"
  , proposed: "You proposed the producer. Your yes is counted already."
  , askToRemove: "Propose to take it off the list"
  , askToList: "Propose to put it on the list"
  , voteToList: "The members vote on whether to buy from them."
  , voteToRemove: "The members vote on whether to stop buying from them."
  , missing: \n -> if n == 1 then "One more yes decides it." else show n <> " more yes votes are needed."
  , toVote: \names -> "Still to vote: " <> names <> "."
  , yes: "Vote yes"
  , no: "Vote no"
  , changeMind: "You have voted. You can still change your vote."
  , withdraw: "Withdraw the proposal"
  , withdrawn: "You withdrew the proposal."
  , voted: "You have voted."
  , said: "What members say"
  , saidGroup: "Notice board"
  , say: "Say something about it"
  , sayWhat: "What you want the others to know"
  , sayIt: "Say it"
  , sayNote: "It stays in the group with your name. It decides nothing."
  , sayDone: "You said it to the group."
  , offers: "Offers"
  , offerBy: \name -> "Written down by " <> name <> "."
  , valid: \from until -> "Valid from " <> from <> " to " <> until <> "."
  , validFrom: \from -> "Valid from " <> from <> "."
  , validUntil: \until -> "Valid until " <> until <> "."
  , daysOver: "Its days are over: ask the producer if these prices still hold."
  , goods: \n -> if n == 1 then "One thing to buy" else show n <> " things to buy"
  , at: \price -> ", at " <> price
  , offeredAt: \price -> " (" <> price <> " in the offer)"
  , notWritten: "What to ask for is from a producer written down already, even with no offer yet. If yours is not there, write it down first."
  , boxOf: \n -> "a box holds " <> n
  , terms:
      { minBoxes: \n -> if n == "1" then "At least 1 box." else "At least " <> n <> " boxes."
      , minAmount: \a -> "At least " <> a <> " without tax."
      , transport: \a -> "Transport costs " <> a <> " without tax."
      , freeFrom: \a -> "Transport is free from " <> a <> " without tax."
      }
  , addOffer: "Add an offer"
  , addExplain: "With an offer everybody chooses from a list and the page does the sums. It can be used again and again. It binds nobody. Once written it cannot be changed: if the prices change, add another."
  , withAi: "From the producer's price list, with an AI"
  , copyForAi: "Copy the instructions for the AI"
  , copiedForAi: "You copied them. Paste them into the AI you use, together with the price list, and bring the answer back here."
  , forAi: "Give these instructions to an AI together with the producer's price list. Then paste its answer here."
  , paste: "The answer of the AI"
  , readPaste: "Read it"
  , notRead: "This cannot be read as an offer. Ask the AI to answer again as the instructions say, and paste its new answer."
  , cut: "The answer is cut: copy all of it, down to the last }."
  , goodTaxIn: "The price you wrote"
  , withTax: "has the tax in it"
  , withoutTax: "is without tax: add it"
  , taxUnsure: "If the price list does not say, choose that it is already in: prices written for families have it. Then ask the producer, because what everybody pays depends on it."
  , byHandTerms: "Days, delivery and least order"
  , offerFrom: "Holds from"
  , offerUntil: "Holds until"
  , offerTransport: "Delivery, without tax"
  , offerFree: "Free delivery from, without tax"
  , offerLeast: "Least order, without tax"
  , offerBoxes: "Least number of boxes"
  , beforeVat: " without tax"
  , termsUntaxed: "If you don't know what it is without VAT, write the figure you have: these tell who buys how much is missing, and stop no order."
  , byHand: "Write it by hand"
  , byHandFirst: "Name the offer, and start with one thing. Then you can write the others, the days, the delivery and the least order."
  , goodTitle: "What it is"
  , goodPrice: "Price"
  , goodPer: "The price is for"
  , piece: "one piece"
  , kilo: "a kilo"
  , litre: "a litre"
  , goodTax: "Tax, in percent. If it is in the price, you can leave it empty"
  , boxShared: "Members can share a box: the page says what is missing to fill it."
  , goodBox: "How many in a box, only if it is sold by whole boxes: for example 12"
  , goodBoxKilos: "How many kilos in a box, only if it is sold by whole boxes: for example 10"
  , goodBoxLitres: "How many litres in a box, only if it is sold by whole boxes: for example 6"
  , addGood: "Add this"
  , understood: "The offer, to check"
  , checkIt: "Check it against the price list before you sign. Prices here have the tax in them."
  , removeGood: "Take away"
  , startAgain: "Start again"
  , offerName: "Name of the offer"
  , offerNote: "Anything else worth knowing"
  , signOffer: "Publish the offer"
  , offerAdded: "You added the offer: everybody can use it."
  , requests: "What members ask for"
  , requestsExplain: "Need something? Ask for it. Others join, and an admin can open the purchase. Asking takes nothing from your account."
  , noRequests: "Nobody is asking for anything now."
  , askerGone: "They have left the group since: what the others ask for is below."
  , requestOf: \name producer -> "Asked for by " <> name <> ", from " <> producer <> "."
  , alsoWant: \n -> if n == 1 then "One member wants it." else show n <> " members want it."
  , requestTaken: \name purchase -> name <> " opened the purchase " <> purchase <> " for it."
  , askFor: "Ask for something"
  , askWhat: "What you need, in a few words"
  , askDetails: "By when, and anything else worth knowing"
  , purchaseCalled: "What the purchase is called"
  , asked: "You asked for it. The others see it now."
  , askIt: "Ask the group"
  , fromWhom: "From which producer"
  , choose: "Choose"
  , whichOffer: "By which offer"
  , noOffer: "No offer: everybody writes an amount"
  , myWish: "How much you want"
  , joinIt: "Ask for it too"
  , joinFree: "Asking pledges no money: it only says that you want it."
  , joined: "You asked for it. It is not an order yet: when an admin opens the purchase, order it in Purchases."
  , changeWish: "Change how much you want"
  , leaveIt: "Leave the request"
  , left: "You left the request."
  , takeBack: "Take the request back"
  , takeBackOthers: \others -> "If you take the request back, what these people asked for goes with it: " <> others <> ". Tell them first."
  , takenBack: "You took the request back."
  , openForIt: "Open the purchase"
  , needsListed: "The producer is not on the list: the members have to vote it in before a purchase can be opened."
  , needsProducer: "A purchase is from a producer the members have on their list, and there is none yet."
  , goPropose: "Propose a producer"
  , from: \producer -> "From " <> producer <> "."
  , fromBy: \producer offer -> "From " <> producer <> ", by the offer " <> offer <> "."
  , answers: \request -> "For the request " <> request <> "."
  , ordersClosedByYou: "You closed the orders. In All the orders you can take them again, until you have paid."
  , ordersClosed: \buyer -> buyer <> " closed the orders. If you still want to order, ask " <> buyer <> " to take them again: one can until it is paid."
  , yourOrder: "Your order"
  , votedNo: "The vote said no. It is paid only if a new vote says yes. If it is cancelled, what you pledged is back on your account."
  , chooseGoods: "Choose what you want"
  , find: "Find by name"
  , more: \n -> show n <> " more: write part of a name to find them."
  , howMany: \n -> if n == 1 then "One thing on the list." else show n <> " things on the list."
  , quantity: "Quantity"
  , total: \amount -> "It comes to " <> amount <> "."
  , besides: \amount -> "These amounts leave out the delivery: " <> amount <> " without tax for the whole purchase. Agree among those who order how to share it, and pay it by hand: no account pays it."
  , besidesPaid: "What you pay here does not count it: whoever ordered gives you their share of the delivery by hand."
  , canPledgeMore: \here left most -> "You have " <> here <> " pledged here and " <> left <> " still on your account: this order can come to " <> most <> " in all."
  , canPledge: \amount -> "With the money you have, this order can come to " <> amount <> " in all."
  , orderAndPledge: \amount -> "Order and pledge " <> amount
  , orderAndChange: \amount -> "Change the order: pledge " <> amount <> " in all"
  , orderOnly: "Order without pledging"
  , orderPledges: "When you order you pledge the money at once: you cannot order more than your account holds."
  , askWithoutOffer: "There is no offer from this producer here yet: say in your own words what you want and how much. With an offer, the things to choose from show here with their prices."
  , withoutOffer: "This producer has no offer here: each one will write how much money to put in, not what they want. To order from a list, add the offer first: it cannot be added to a purchase that is open."
  , cannotOrder: \has needs -> "You have " <> has <> " for this purchase, and the order comes to " <> needs <> "."
  , moreCash: "Order less, or first give an admin more cash for your account. Given already? Wait until they record it: what you wrote here stays."
  , moreCashAdmin: "Order less, or first give more cash to another admin, who records it on your account."
  , moreCashOnlyAdmin: "Order less. To put in more cash you need another admin, because nobody records their own: propose a member as admin in Group, under Members."
  , comesTo: \amount -> "This order comes to " <> amount <> ". You signed nothing: look at it, then order."
  , orderAgain: "You can order again."
  , openAgain: "Open it again"
  , lastTime: \purchase took -> "Last time, in “" <> purchase <> "”, you ordered: " <> took <> "."
  , sameAgain: "Write the same again"
  , replaces: \what -> "It takes the place of what you have now: " <> what <> "."
  , withAssistant: "Order with an AI assistant"
  , assistantDoes: "Copy this purchase, paste it to your assistant and say what you want. Then paste its answer here: it fills the order above, and you check it and press."
  , assistantSees: "What you copy has the goods, the prices, your order and how much you can spend. The names of the members are not in it."
  , copyForAssistant: "Copy the purchase"
  , copiedForAssistant: "You copied it. Paste it to your assistant, tell it what you want, and bring its answer back here."
  , assistantAnswer: "The answer of the assistant"
  , fillOrder: "Put it in the order"
  , filled: "The order is filled in. Nothing is ordered yet: check it and press the button."
  , emptied: "The assistant proposes to take your whole order away. Nothing has changed yet: press the button if you want that."
  , notADraft: "There is no order in this that can be read. Ask the assistant to answer again as the instructions say, and paste its new answer."
  , noOrderThere: "There is no order for a purchase in this answer. Ask the assistant for one."
  , otherPurchase: \name -> "This order is for “" <> name <> "”, not for this purchase. Copy this purchase to the assistant and ask again."
  , unknownCodes: \what -> "This purchase does not have: " <> what <> ". Ask the assistant to answer again with what is in the list."
  , notOffered: \what -> "Not in this offer: " <> what <> "."
  , waitsFor: \buyer -> "Your order waits for " <> buyer <> " to accept it."
  , waitsForYou: "Your order waits for you to accept it, above."
  , acceptedBy: \buyer -> buyer <> " accepted your order. If you change it, it has to be accepted again."
  , acceptedAsItIs: \buyer -> buyer <> " accepted your order."
  , acceptedByYou: "You opened this purchase, and your order is accepted."
  , takenOutBy: \buyer -> buyer <> " took your order out and gave your money back."
  , refusedBy: \buyer -> buyer <> " refused your order: your money is back on your account."
  , takeOut: \amount -> "Take the order out, and give back " <> amount
  , tookOut: \name amount -> "You took out the order of " <> name <> ": the " <> amount <> " are not in the purchase any more."
  , tookOutYours: \amount -> "You took out your order, and " <> amount <> " are on your account again."
  , orderBack: "You took your order away, and its money is on your account again."
  , otherAmount: "Pledge another amount"
  , wanted: "What was asked for"
  , wantedHow: "This request has become this purchase. Asking was not ordering: if you want it too, write your order."
  , beingVoted: "being voted"
  , waitsVote: "The members are voting on the producer: a purchase can be opened once it is on the list."
  , voteGone: "That vote ended while you were reading it, by another yes or because the rules or the admins changed: you signed nothing."
  , ended:
      { listed: \p yes no -> p <> " is on the list. Yes: " <> yes <> ", no: " <> no <> "."
      , refused: \p yes no -> p <> " is not on the list: the group said no. Yes: " <> yes <> ", no: " <> no <> "."
      , removed: \p yes no -> p <> " is off the list. Yes: " <> yes <> ", no: " <> no <> "."
      , kept: \p yes no -> p <> " stays on the list. Yes: " <> yes <> ", no: " <> no <> "."
      }
  , writeAll: "Write to everybody"
  , oldOffer: "its days are over"
  , ofBox: \part -> part <> " of a box"
  , against:
      { ordered: \with net -> "Ordered now: " <> with <> " with tax, " <> net <> " without."
      , notCovered: \a -> "Not all of it is covered by an accepted pledge: the producer is asked only for what is, " <> a <> " without tax."
      , free: "Delivery is free."
      , halfBoxes: \some -> "Boxes not full yet: " <> some <> ". Orders can be closed all the same: whoever looks after the purchase asks the producer whether they send them like that."
      , orderedInAll: \all -> "Ordered now: " <> all <> "."
      , toAsk: "What goes to the producer:"
      , least: \a -> "Least order " <> a <> " without tax:"
      , short: \a -> a <> " short."
      , boxes: \least now -> "At least " <> least <> " boxes: " <> now <> " full now."
      , freeFrom: \a -> "Free delivery from " <> a <> " without tax."
      , delivery: \a -> "Delivery costs " <> a <> " without tax, and is not in what each one pays."
      , share: "Agree among you on how to share the delivery: the page does not do it."
      , reached: "Reached."
      , notReached: "Not reached."
      }
  , order: "Order"
  , removeOrder: "Take your order away"
  , notPledged: \why -> "You ordered, but pledged nothing. " <> why
  , ordered: "You ordered."
  , orderedPledged: \amount -> "You ordered, and pledged " <> amount <> "."
  , noOrder: "You took your order away."
  , short: \has needs -> "Your account has " <> has <> ", and this comes to " <> needs <> ". You can order now, and pledge when there is enough."
  , acceptedYourOwn: \amount -> "Your own pledge of " <> amount <> " is accepted already. Once you have ordered, a button here makes it what the order comes to."
  , pledgeApart: \amount -> "Your pledge is " <> amount <> ". It does not follow the order: you can change it below."
  , pledgeIs: \amount -> "Your pledge is " <> amount <> "."
  , acceptedAlready: \buyer amount -> buyer <> " accepted your pledge of " <> amount <> " already: only they can change it."
  , overview: "All the orders"
  , overviewWhy: "copy them for the producer, or close them"
  , overviewClosed: "closed, copy them for the producer"
  , dearer: "A part cannot come to more than was pledged for it, and an order pledges the prices of its offer. If prices went up, write here what was pledged and settle the difference by hand with who ordered; or cancel, and open the purchase again with an offer at the new prices."
  , buying: \names -> "Open purchases: " <> names <> "."
  , alreadyFrom: \names -> "Already open from this producer: " <> names <> "."
  , notBuying: "No purchase from this producer is open. An admin opens one, in Purchases."
  , notBuyingYet: "No purchase from this producer is open."
  , buyFrom: "Open a purchase from this producer"
  , saidGroupWhy: "messages for the whole group"
  , nobodyOrdered: "Nobody has ordered yet."
  , whoOrdered: \name amount -> name <> ": " <> amount
  , pledgedInstead: \amount -> "pledged " <> amount
  , boxes: \n -> if n == "1" then "1 box" else n <> " boxes"
  , firstBox: \lack -> lack <> " short of a box"
  , andMore: \boxes rest lack -> boxes <> " and " <> rest <> ", " <> lack <> " short of the next box"
  , leftOut: \names -> "Not in the order for the producer, because no accepted pledge covers it: " <> names <> "."
  , copyList: "Copy the order for the producer"
  , listCopied: "You copied the order. Paste it into your message to the producer."
  , copyShares: "Copy who takes what"
  , sharesCopied: "You copied who takes what."
  , sharesAsOrdered: "It lists what was ordered, also what did not arrive: say in the questions of the purchase what is missing."
  , sayArrived: "When the goods arrive, write in Questions and answers where and when to collect them: whoever ordered reads it."
  , orderGone: \name pledged -> name <> " orders nothing, and has " <> pledged <> " pledged."
  , orderGoneYours: \pledged -> "You order nothing, and have " <> pledged <> " pledged."
  , orderChanged: \name cost pledged -> name <> ": the order comes to " <> cost <> ", and " <> pledged <> " are pledged."
  , orderChangedYours: \cost pledged -> "Your order comes to " <> cost <> ", and " <> pledged <> " are pledged."
  , giveBack: \pledged -> "Give back " <> pledged
  , pledgeNow: \cost -> "Make the pledge " <> cost
  , keepIt: \pledged -> "Keep " <> pledged <> " for the purchase"
  , keptIt: \pledged -> pledged <> " stays, and is spent when you pay."
  , leaveOut: "Leave the order out"
  , leftOutSo: "You left the order out: the producer is not asked for it."
  , settleFirst: "Before paying, settle every pledge that is not what its order comes to."
  , accountShort: "The account does not hold the rest: money has to be put in it first, or the order made smaller, or left out: then what is pledged goes back to the account."
  , noOrderPledged: \buyer pledged -> "You took your order away, but the " <> pledged <> " you pledged are still there: " <> buyer <> " has to give them back."
  , noOrderPledgedOwn: \pledged -> "You took your order away, but the " <> pledged <> " you pledged are still there: give them back to yourself in this purchase."
  , orderedPledgeStays: \buyer pledged -> "You ordered. Your pledge is still " <> pledged <> ": " <> buyer <> " has to change it."
  , orderedPledgeStaysOwn: \pledged -> "You ordered. Your pledge is still " <> pledged <> ": change it in this purchase."
  , notAsked: \buyer -> "The producer is asked for it once your pledge covers it and " <> buyer <> " accepts it."
  , notAskedOwn: "The producer is asked for it once your pledge covers it and you accept it."
  , stop: "Take no more orders"
  , stopped: "You closed the orders."
  , take: "Take orders again"
  , taking: "You opened the orders again."
  , problem:
      { name: "Write a name first."
      , producer: "Choose the producer first."
      , something: "Write something first."
      , price: "Write the price like 12.50."
      , tax: "Write the tax as a percentage, like 4 or 10. If there is none, write 0."
      , box: "Write how many are in a box as a whole number, or leave it empty."
      , tooLarge: "That price is too large: without its tax it has to be written for many at once, and that passes the most the group takes in one amount. Write it without the tax."
      , quantity: \what -> "Write the quantity of " <> what <> " as a number."
      , nothingChosen: "Write how much you want of at least one thing."
      , paste: "Paste the answer of the AI first."
      , noGoods: "Add at least one thing to buy."
      , offerName: "Give the offer a name, like the producer and the season."
      , title: "Write what it is."
      , sameTitle: "This is in the offer already. Take it away first, or give it another name."
      }
  }

it :: Words
it =
  { decimal: String.replace (String.Pattern ".") (String.Replacement ",")
  , producers: "Produttori"
  , producersExplain: "Il gruppo compra dai produttori di questa lista. Puoi proporne uno: poi i membri votano."
  , noProducers: "Ancora nessun produttore. Proponi il primo."
  , listed: "nella lista"
  , notListed: "fuori dalla lista"
  , propose: "Proponi un produttore"
  , producerName: "Nome del produttore"
  , producerAbout: "Chi è, cosa vende, perché ti fidi"
  , proposeIt: "Proponi"
  , proposed: "Hai proposto il produttore. Il tuo sì è già contato."
  , askToRemove: "Proponi di toglierlo dalla lista"
  , askToList: "Proponi di metterlo nella lista"
  , voteToList: "I membri votano se comprare da loro."
  , voteToRemove: "I membri votano se smettere di comprare da loro."
  , missing: \n -> if n == 1 then "Manca un sì per decidere." else "Mancano " <> show n <> " sì per decidere."
  , toVote: \names -> "Devono ancora votare: " <> names <> "."
  , yes: "Vota sì"
  , no: "Vota no"
  , changeMind: "Hai votato. Puoi ancora cambiare il tuo voto."
  , withdraw: "Ritira la proposta"
  , withdrawn: "Hai ritirato la proposta."
  , voted: "Hai votato."
  , said: "Cosa dicono i membri"
  , saidGroup: "Bacheca"
  , say: "Di' qualcosa in proposito"
  , sayWhat: "Cosa vuoi far sapere agli altri"
  , sayIt: "Dillo"
  , sayNote: "Resta nel gruppo con il tuo nome. Non decide nulla."
  , sayDone: "L'hai detto al gruppo."
  , offers: "Offerte"
  , offerBy: \name -> "Scritta da " <> name <> "."
  , valid: \from until -> "Vale " <> toDay "dal" from <> " " <> toDay "al" until <> "."
  , validFrom: \from -> "Vale " <> toDay "dal" from <> "."
  , validUntil: \until -> "Vale fino " <> toDay "al" until <> "."
  , daysOver: "I suoi giorni sono passati: chiedi al produttore se questi prezzi valgono ancora."
  , goods: \n -> if n == 1 then "Un articolo" else show n <> " articoli"
  , at: \price -> ", a " <> price
  , offeredAt: \price -> " (nell'offerta " <> price <> ")"
  , notWritten: "Si chiede qualcosa di un produttore già scritto, anche se non ha ancora un'offerta. Se il tuo non c'è, scrivilo prima."
  , boxOf: \n -> "un cartone è da " <> n
  , terms:
      { minBoxes: \n -> if n == "1" then "Almeno 1 cartone." else "Almeno " <> n <> " cartoni."
      , minAmount: \a -> "Almeno " <> a <> " senza IVA."
      , transport: \a -> "Il trasporto costa " <> a <> " senza IVA."
      , freeFrom: \a -> "Trasporto gratis da " <> a <> " senza IVA."
      }
  , addOffer: "Aggiungi un'offerta"
  , addExplain: "Con un'offerta ognuno sceglie da un elenco e i conti li fa la pagina. Puoi usarla tutte le volte che serve. Non obbliga nessuno. Una volta scritta non si può cambiare: se i prezzi cambiano, aggiungine un'altra."
  , withAi: "Dal listino del produttore, con un'intelligenza artificiale"
  , copyForAi: "Copia le istruzioni per l'intelligenza artificiale"
  , copiedForAi: "Le hai copiate. Incollale nell'intelligenza artificiale che usi, insieme al listino, e riporta qui la risposta."
  , forAi: "Dai queste istruzioni a un'intelligenza artificiale insieme al listino del produttore. Poi incolla qui la risposta."
  , paste: "La risposta dell'intelligenza artificiale"
  , readPaste: "Leggila"
  , notRead: "Non si riesce a leggerla come un'offerta. Chiedi all'intelligenza artificiale di rispondere di nuovo come dicono le istruzioni, e incolla la nuova risposta."
  , cut: "La risposta è tagliata a metà: copiala tutta, fino all'ultima }."
  , goodTaxIn: "Il prezzo che hai scritto"
  , withTax: "ha già l'IVA dentro"
  , withoutTax: "è senza IVA: va aggiunta"
  , taxUnsure: "Se il listino non lo dice, scegli che c'è già: i prezzi scritti per le famiglie ce l'hanno. Poi chiedilo al produttore, perché da questo dipende quanto paga ognuno."
  , byHandTerms: "Giorni, trasporto e ordine minimo"
  , offerFrom: "Vale dal"
  , offerUntil: "Vale fino al"
  , offerTransport: "Trasporto, senza IVA"
  , offerFree: "Trasporto gratis da, senza IVA"
  , offerLeast: "Ordine minimo, senza IVA"
  , offerBoxes: "Numero minimo di cartoni"
  , beforeVat: " senza IVA"
  , termsUntaxed: "Se non sai quanto è senza IVA, scrivi la cifra che hai: queste cifre servono a chi compra per sapere quanto manca, e non fermano nessun ordine."
  , byHand: "Scrivila a mano"
  , byHandFirst: "Dai un nome all'offerta e comincia da una cosa. Poi puoi scrivere le altre, i giorni, il trasporto e l'ordine minimo."
  , goodTitle: "Che cos'è"
  , goodPrice: "Prezzo"
  , goodPer: "Il prezzo è per"
  , piece: "un pezzo"
  , kilo: "un chilo"
  , litre: "un litro"
  , goodTax: "IVA, in percentuale. Se è già nel prezzo, puoi lasciarla vuota"
  , boxShared: "Un cartone si può dividere fra più membri: la pagina dice quanto manca per riempirlo."
  , goodBox: "Quanti in un cartone, solo se si compra a cartoni interi: per esempio 12"
  , goodBoxKilos: "Quanti chili in un cartone, solo se si compra a cartoni interi: per esempio 10"
  , goodBoxLitres: "Quanti litri in un cartone, solo se si compra a cartoni interi: per esempio 6"
  , addGood: "Aggiungi questo articolo"
  , understood: "L'offerta, da controllare"
  , checkIt: "Confrontala con il listino prima di firmare. Qui i prezzi hanno già l'IVA."
  , removeGood: "Togli"
  , startAgain: "Ricomincia"
  , offerName: "Nome dell'offerta"
  , offerNote: "Altro che è utile sapere"
  , signOffer: "Pubblica l'offerta"
  , offerAdded: "Hai aggiunto l'offerta: la possono usare tutti."
  , requests: "Cosa chiedono i membri"
  , requestsExplain: "Ti serve qualcosa? Chiedilo. Gli altri si uniscono, e un responsabile può aprire l'acquisto. Chiedere non toglie niente dal tuo conto."
  , noRequests: "Adesso nessuno chiede niente."
  , askerGone: "Ha poi lasciato il gruppo: quello che chiedono gli altri è qui sotto."
  , requestOf: \name producer -> "Richiesta fatta da " <> name <> ", a " <> producer <> "."
  , alsoWant: \n -> if n == 1 then "Lo vuole una persona." else "Lo vogliono in " <> show n <> "."
  , requestTaken: \name purchase -> name <> " ha aperto l'acquisto " <> purchase <> "."
  , askFor: "Chiedi qualcosa"
  , askWhat: "Cosa ti serve, in poche parole"
  , askDetails: "Per quando, e altro da sapere"
  , purchaseCalled: "Come si chiama l'acquisto"
  , asked: "L'hai chiesto. Adesso lo vedono tutti."
  , askIt: "Chiedi al gruppo"
  , fromWhom: "Da quale produttore"
  , choose: "Scegli"
  , whichOffer: "Con quale offerta"
  , noOffer: "Nessuna offerta: ognuno scrive una cifra"
  , myWish: "Quanto ne vuoi"
  , joinIt: "Chiedilo anche tu"
  , joinFree: "Chiederlo non impegna soldi: dice solo che lo vuoi."
  , joined: "L'hai chiesto. Non è ancora un ordine: quando un responsabile apre l'acquisto, ordinalo in Acquisti."
  , changeWish: "Cambia quanto ne vuoi"
  , leaveIt: "Esci dalla richiesta"
  , left: "Non sei più nella richiesta."
  , takeBack: "Ritira la richiesta"
  , takeBackOthers: \others -> "Se ritiri la richiesta, sparisce anche quello che hanno chiesto: " <> others <> ". Avvisali prima."
  , takenBack: "Hai ritirato la richiesta."
  , openForIt: "Apri l'acquisto"
  , needsListed: "Il produttore non è nella lista: prima di aprire un acquisto i membri devono votarlo."
  , needsProducer: "Si compra da un produttore della lista dei membri, e ancora non ce n'è nessuno."
  , goPropose: "Proponi un produttore"
  , from: \producer -> "Da " <> producer <> "."
  , fromBy: \producer offer -> "Da " <> producer <> ", con l'offerta " <> offer <> "."
  , answers: \request -> "Per la richiesta " <> request <> "."
  , ordersClosedByYou: "Hai chiuso gli ordini. In Tutti gli ordini puoi riaprirli, finché non hai pagato."
  , ordersClosed: \buyer -> buyer <> " ha chiuso gli ordini. Se vuoi ancora ordinare, chiedi a " <> buyer <> " di riaprirli: si può finché non è pagato."
  , yourOrder: "Il tuo ordine"
  , votedNo: "Il voto ha detto no. Si paga solo se un nuovo voto dice sì. Se viene annullato, quello che hai impegnato torna sul tuo conto."
  , chooseGoods: "Scegli cosa vuoi"
  , find: "Cerca per nome"
  , more: \n -> "Altri " <> show n <> ": scrivi una parte del nome per trovarli."
  , howMany: \n -> if n == 1 then "Una voce nel listino." else show n <> " voci nel listino."
  , quantity: "Quantità"
  , total: \amount -> "Fanno " <> amount <> "."
  , besides: \amount -> "Queste cifre non comprendono il trasporto: " <> amount <> " senza IVA per tutto l'acquisto. Chi ordina si accorda su come dividerlo e lo paga a mano: non esce da nessun conto."
  , besidesPaid: "Quello che paghi qui non lo conta: chi ha ordinato ti dà a mano la sua parte di trasporto."
  , canPledgeMore: \here left most -> "Hai già impegnato qui " <> here <> " e sul conto ti restano " <> left <> ": questo ordine può arrivare a " <> most <> " in tutto."
  , canPledge: \amount -> "Con i soldi che hai questo ordine può arrivare a " <> amount <> " in tutto."
  , orderAndPledge: \amount -> "Ordina e impegna " <> amount
  , orderAndChange: \amount -> "Cambia l'ordine: impegni " <> amount <> " in tutto"
  , orderOnly: "Ordina senza impegnare"
  , orderPledges: "Quando ordini impegni subito i soldi: non puoi ordinare più di quello che hai sul conto."
  , askWithoutOffer: "Di questo produttore non c'è ancora un'offerta: scrivi con parole tue che cosa vuoi e quanto. Quando l'offerta c'è, qui compaiono le cose da scegliere con il prezzo."
  , withoutOffer: "Questo produttore non ha un'offerta qui: ognuno scriverà quanti soldi mettere, non che cosa vuole. Per ordinare da un elenco, aggiungi prima l'offerta: a un acquisto già aperto non si può aggiungere."
  , cannotOrder: \has needs -> "Per questo acquisto hai " <> has <> ", e l'ordine fa " <> needs <> "."
  , moreCash: "Ordina di meno, o dai prima altri contanti a un responsabile, che li registra sul tuo conto. Li hai già dati? Aspetta che li registri: quello che hai scritto qui resta."
  , moreCashAdmin: "Ordina di meno, o dai prima altri contanti a un altro responsabile, che li registra sul tuo conto."
  , moreCashOnlyAdmin: "Ordina di meno. Per mettere altri contanti serve un altro responsabile, perché nessuno registra i propri: proponi un membro come responsabile in Gruppo, sotto Membri."
  , comesTo: \amount -> "Questo ordine fa " <> amount <> ". Non hai firmato nulla: guardalo, poi ordina."
  , orderAgain: "Puoi ordinare di nuovo."
  , openAgain: "Aprilo di nuovo"
  , lastTime: \purchase took -> "L'ultima volta, in «" <> purchase <> "», avevi ordinato: " <> took <> "."
  , sameAgain: "Riscrivi lo stesso"
  , replaces: \what -> "Prende il posto di quello che hai adesso: " <> what <> "."
  , withAssistant: "Ordina con un assistente AI"
  , assistantDoes: "Copia questo acquisto, incollalo al tuo assistente e digli cosa vuoi. Poi incolla qui la sua risposta: riempie l'ordine qui sopra, e tu controlli e premi."
  , assistantSees: "In quello che copi ci sono le merci, i prezzi, il tuo ordine e quanto puoi spendere. I nomi dei membri non ci sono."
  , copyForAssistant: "Copia l'acquisto"
  , copiedForAssistant: "L'hai copiato. Incollalo al tuo assistente, digli cosa vuoi e riporta qui la sua risposta."
  , assistantAnswer: "La risposta dell'assistente"
  , fillOrder: "Mettila nell'ordine"
  , filled: "L'ordine è riempito. Non hai ancora ordinato niente: controlla e premi il bottone."
  , emptied: "L'assistente propone di togliere tutto il tuo ordine. Non è ancora cambiato niente: premi il bottone se vuoi questo."
  , notADraft: "Qui non c'è un ordine che si possa leggere. Chiedi all'assistente di rispondere di nuovo come dicono le istruzioni, e incolla la nuova risposta."
  , noOrderThere: "In questa risposta non c'è un ordine per un acquisto. Chiedilo all'assistente."
  , otherPurchase: \name -> "Questo ordine è per «" <> name <> "», non per questo acquisto. Copia questo acquisto all'assistente e chiedi di nuovo."
  , unknownCodes: \what -> "In questo acquisto non c'è: " <> what <> ". Chiedi all'assistente di rispondere di nuovo con quello che c'è nella lista."
  , notOffered: \what -> "In questa offerta non c'è: " <> what <> "."
  , waitsFor: \buyer -> "Il tuo ordine aspetta che " <> buyer <> " lo accetti."
  , waitsForYou: "Il tuo ordine aspetta che tu lo accetti, qui sopra."
  , acceptedBy: \buyer -> buyer <> " ha accettato il tuo ordine. Se lo cambi, va accettato di nuovo."
  , acceptedAsItIs: \buyer -> buyer <> " ha accettato il tuo ordine."
  , acceptedByYou: "L'acquisto l'hai aperto tu, e il tuo ordine è accettato."
  , takenOutBy: \buyer -> buyer <> " ha tolto il tuo ordine e ti ha restituito i soldi."
  , refusedBy: \buyer -> buyer <> " ha rifiutato il tuo ordine: i soldi sono di nuovo sul tuo conto."
  , takeOut: \amount -> "Togli l'ordine e restituisci " <> amount
  , tookOut: \name amount -> "Hai tolto l'ordine di " <> name <> ": i " <> amount <> " non sono più nell'acquisto."
  , tookOutYours: \amount -> "Hai tolto il tuo ordine, e " <> amount <> " sono di nuovo sul tuo conto."
  , orderBack: "Hai tolto il tuo ordine, e i suoi soldi sono di nuovo sul tuo conto."
  , otherAmount: "Impegna un'altra cifra"
  , wanted: "Cosa era stato chiesto"
  , wantedHow: "Questa richiesta è diventata questo acquisto. Chiedere non era ordinare: se lo vuoi anche tu, scrivi il tuo ordine."
  , beingVoted: "si sta votando"
  , waitsVote: "I membri stanno votando sul produttore: un acquisto si può aprire quando è nella lista."
  , voteGone: "Quella votazione è finita mentre la leggevi, per un altro sì o perché sono cambiate le regole o i responsabili: non hai firmato nulla."
  , ended:
      { listed: \p yes no -> p <> " è nella lista. Sì: " <> yes <> ", no: " <> no <> "."
      , refused: \p yes no -> p <> " non è nella lista: il gruppo ha detto no. Sì: " <> yes <> ", no: " <> no <> "."
      , removed: \p yes no -> p <> " è uscito dalla lista. Sì: " <> yes <> ", no: " <> no <> "."
      , kept: \p yes no -> p <> " resta nella lista. Sì: " <> yes <> ", no: " <> no <> "."
      }
  , writeAll: "Scrivi a tutti"
  , oldOffer: "i suoi giorni sono passati"
  , ofBox: \part -> part <> " di un cartone"
  , against:
      { ordered: \with net -> "Ordinato finora: " <> with <> " con IVA, " <> net <> " senza."
      , notCovered: \a -> "Non tutto è coperto da un impegno accettato: al produttore si chiede solo la parte coperta, " <> a <> " senza IVA."
      , free: "Il trasporto è gratis."
      , halfBoxes: \some -> "Cartoni non ancora pieni: " <> some <> ". Gli ordini si possono chiudere lo stesso: chi tiene l'acquisto chiede al produttore se li manda così."
      , orderedInAll: \all -> "Ordinato finora: " <> all <> "."
      , toAsk: "Al produttore si chiede:"
      , least: \a -> "Ordine minimo " <> a <> " senza IVA:"
      , short: \a -> "mancano " <> a <> "."
      , boxes: \least now -> "Almeno " <> least <> " cartoni: adesso ne sono pieni " <> now <> "."
      , freeFrom: \a -> "Trasporto gratis da " <> a <> " senza IVA."
      , delivery: \a -> "Il trasporto costa " <> a <> " senza IVA, e non è in quello che paga ciascuno."
      , share: "Accordatevi su come dividere il trasporto: la pagina non lo fa."
      , reached: "Raggiunto."
      , notReached: "Non raggiunto."
      }
  , order: "Ordina"
  , removeOrder: "Togli il tuo ordine"
  , notPledged: \why -> "Hai ordinato, ma non hai impegnato nulla. " <> why
  , ordered: "Hai ordinato."
  , orderedPledged: \amount -> "Hai ordinato, e impegnato " <> amount <> "."
  , noOrder: "Hai tolto il tuo ordine."
  , short: \has needs -> "Sul tuo conto ci sono " <> has <> ", e questo fa " <> needs <> ". Puoi ordinare adesso e impegnare quando bastano."
  , acceptedYourOwn: \amount -> "Il tuo impegno di " <> amount <> " è già accettato. Quando hai ordinato, qui sotto c'è un pulsante che lo porta a quanto fa l'ordine."
  , pledgeApart: \amount -> "Il tuo impegno è " <> amount <> ". Non segue l'ordine: puoi cambiarlo qui sotto."
  , pledgeIs: \amount -> "Il tuo impegno è " <> amount <> "."
  , acceptedAlready: \buyer amount -> buyer <> " ha già accettato il tuo impegno di " <> amount <> ": ora può cambiarlo solo " <> buyer <> "."
  , overview: "Tutti gli ordini"
  , overviewWhy: "copiali per il produttore, o chiudili"
  , overviewClosed: "chiusi, copiali per il produttore"
  , dearer: "Una parte non può costare più di quanto impegnato, e un ordine impegna i prezzi della sua offerta. Se i prezzi sono saliti, scrivi qui quanto era impegnato e regola a mano la differenza con chi ha ordinato; oppure annulla, e riapri l'acquisto con un'offerta ai prezzi nuovi."
  , buying: \names -> "Acquisti aperti: " <> names <> "."
  , alreadyFrom: \names -> "Da questo produttore è già aperto: " <> names <> "."
  , notBuying: "Nessun acquisto aperto da questo produttore. Lo apre un responsabile, in Acquisti."
  , notBuyingYet: "Nessun acquisto aperto da questo produttore."
  , buyFrom: "Apri un acquisto da questo produttore"
  , saidGroupWhy: "messaggi per tutto il gruppo"
  , nobodyOrdered: "Ancora nessuno ha ordinato."
  , whoOrdered: \name amount -> name <> ": " <> amount
  , pledgedInstead: \amount -> "impegnati " <> amount
  , boxes: \n -> if n == "1" then "1 cartone" else n <> " cartoni"
  , firstBox: \lack -> "ne mancano " <> lack <> " per fare un cartone"
  , andMore: \boxes rest lack -> boxes <> " e " <> rest <> ", per il prossimo cartone manca ancora " <> lack
  , leftOut: \names -> "Fuori dall'ordine per il produttore, perché nessun impegno accettato lo copre: " <> names <> "."
  , copyList: "Copia l'ordine per il produttore"
  , listCopied: "Hai copiato l'ordine. Incollalo nel messaggio al produttore."
  , copyShares: "Copia chi prende cosa"
  , sharesCopied: "Hai copiato chi prende cosa."
  , sharesAsOrdered: "Elenca quello che è stato ordinato, anche se non è arrivato: scrivi nelle domande dell'acquisto che cosa manca."
  , sayArrived: "Quando la merce arriva, scrivi in Domande e risposte dove e quando ritirarla: lo legge chi ha ordinato."
  , orderGone: \name pledged -> name <> " non ordina niente, e ha " <> pledged <> " impegnati."
  , orderGoneYours: \pledged -> "Non ordini niente, e hai " <> pledged <> " impegnati."
  , orderChanged: \name cost pledged -> name <> ": l'ordine fa " <> cost <> ", e gli impegnati sono " <> pledged <> "."
  , orderChangedYours: \cost pledged -> "Il tuo ordine fa " <> cost <> ", e gli impegnati sono " <> pledged <> "."
  , giveBack: \pledged -> "Restituisci " <> pledged
  , pledgeNow: \cost -> "Porta l'impegno a " <> cost
  , keepIt: \pledged -> "Tieni " <> pledged <> " per l'acquisto"
  , keptIt: \pledged -> "Restano impegnati " <> pledged <> ", e si spendono quando paghi."
  , leaveOut: "Lascia fuori l'ordine"
  , leftOutSo: "Hai lasciato fuori l'ordine: non si chiede al produttore."
  , settleFirst: "Prima di pagare, sistema ogni impegno che non è quanto fa il suo ordine."
  , accountShort: "Il conto non basta per il resto: prima va versato qualcosa sul conto, o si riduce l'ordine, o si lascia fuori: allora quello che è impegnato torna sul conto."
  , noOrderPledged: \buyer pledged -> "Hai tolto il tuo ordine, ma i " <> pledged <> " che hai impegnato ci sono ancora: " <> buyer <> " deve restituirteli."
  , noOrderPledgedOwn: \pledged -> "Hai tolto il tuo ordine, ma i " <> pledged <> " che hai impegnato ci sono ancora: restituisciteli in questo acquisto."
  , orderedPledgeStays: \buyer pledged -> "Hai ordinato. Il tuo impegno è ancora " <> pledged <> ": " <> buyer <> " deve cambiarlo."
  , orderedPledgeStaysOwn: \pledged -> "Hai ordinato. Il tuo impegno è ancora " <> pledged <> ": cambialo in questo acquisto."
  , notAsked: \buyer -> "Al produttore si chiede solo quando il tuo impegno lo copre e " <> buyer <> " lo accetta."
  , notAskedOwn: "Al produttore si chiede solo quando il tuo impegno lo copre e tu lo accetti."
  , stop: "Chiudi gli ordini"
  , stopped: "Hai chiuso gli ordini."
  , take: "Riapri gli ordini"
  , taking: "Hai riaperto gli ordini."
  , problem:
      { name: "Scrivi prima un nome."
      , producer: "Scegli prima il produttore."
      , something: "Scrivi prima qualcosa."
      , price: "Scrivi il prezzo come 12,50."
      , tax: "Scrivi l'IVA in percentuale, come 4 o 10. Se non c'è, scrivi 0."
      , box: "Scrivi quanti ce ne sono in un cartone con un numero intero, o lascia vuoto."
      , tooLarge: "Prezzo troppo grande: senza IVA va scritto per molti pezzi insieme, e si supera il massimo che il gruppo accetta in un importo. Scrivilo senza IVA."
      , quantity: \what -> "Scrivi con un numero quanto vuoi di " <> what <> "."
      , nothingChosen: "Scrivi quanto vuoi di almeno un articolo."
      , paste: "Incolla prima la risposta dell'intelligenza artificiale."
      , noGoods: "Aggiungi almeno un articolo."
      , offerName: "Dai un nome all'offerta, come il produttore e la stagione."
      , title: "Scrivi che cos'è."
      , sameTitle: "C'è già nell'offerta. Prima toglilo, o dagli un altro nome."
      }
  }

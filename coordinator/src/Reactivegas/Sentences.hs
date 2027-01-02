{- |
Module      : Reactivegas.Sentences
Description : What each refusal means, and what can be done
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A refusal is sent with a name. The command line says these sentences for it;
the web page has its own, in each of its languages.
-}
module Reactivegas.Sentences (
    Own (..),
    ownName,
    sentences,
    sentenceFor,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

{- | The refusals that are Reactivegas's own, not those of the group server or
of the money rules.
-}
data Own
    = NoCopy
    | NotAChange
    | NoList
    | TooManyLists
    | TooManyOwnLists
    | NoSecret
    | NotARequest
    | NotAnIdentifier
    | NotACopy
    | NotAnAddress
    | NotAServerKey
    | DamagedRequest
    | NotYours
    | WrongTime
    | NameTaken
    | OlderChange
    | TooManyCopies
    | TooManyTries
    | NotAllowed
    | NotTheOwner
    | WrongPin
    | NoPinTaken
    | NotStarted
    | TooLarge
    | WroteTooMuch
    | NotAnEvent
    | NotAQuestion
    | GroupNotBelievable
    | HistoryNotBelievable
    | WrongKeys
    | WrongPassword
    | GroupOfBefore
    | TrialRules
    | NewerRules
    | NewerRecipe
    | NoKeyYet
    | NoKeyFor
    | NotAnOffer
    | NotADraft
    | OlderProgram
    | NoLink
    | NotALink
    | TooManyLinks
    deriving stock (Show, Eq, Enum, Bounded)

-- | The name it is sent with.
ownName :: Own -> Text
ownName own = case T.pack (show own) of
    name -> T.toLower (T.take 1 name) <> T.drop 1 name

-- | The sentence for a name, or what came with it when the name is unknown.
sentenceFor :: Text -> Text -> Text
sentenceFor name came = Map.findWithDefault came name sentences

-- | By the name a refusal is sent with.
sentences :: Map Text Text
sentences = Map.fromList (group <> identity <> money <> server <> map own [minBound .. maxBound])
  where
    own o = (ownName o, ofOwn o)
    group =
        [ ("notAGroupAction", "The server did not understand this action. Check that your program is as new as the server.")
        , ("noSuchGroup", "This server has no such group. Check the group identifier.")
        , ("notAMember", "This needs a member of the group. Ask an admin to add you, or name a member.")
        , ("prevNotHead", "Somebody else signed something in the meantime. Look with: reactivegas group show, and repeat it.")
        , ("groupExists", "This group exists already. Use it with: reactivegas group use GROUP")
        , ("timeBeforeLast", "The clock of this computer is behind the group's last action. Set it right and try again.")
        , ("timeAhead", "The clock of this computer is ahead. Set it right and try again.")
        , ("timeTooOld", "The clock of this computer is more than five minutes behind. Set it right and try again.")
        , ("invalidConfig", "These rules are not possible: each time must be more than five minutes, and a purchase must need at least one admin and at most all of them.")
        , ("notAnAdmin", "Only an admin can do this. Ask one.")
        , ("memberNotHosted", "This server does not know this identifier. Ask the person to join this server, and check what you copied.")
        , ("alreadyMember", "This person is already a member.")
        , ("targetNotMember", "This person is no longer a member. Look with: reactivegas group show")
        , ("alreadyAdmin", "This person is already an admin.")
        , ("targetNotAdmin", "This person is not an admin.")
        , ("lastAdmin", "The group needs an admin while it has members. Make another member an admin first.")
        , ("noSuchProposal", "This proposal is no longer open. Look with: reactivegas group show")
        , ("alreadyApproved", "You have approved this already. It waits for the others.")
        , ("ownProposal", "You cannot approve your own proposal while others can. Ask another to approve it.")
        , ("notProposer", "Only whoever made this proposal can withdraw it.")
        , ("adminPresent", "An admin is active: a new one is chosen only when all are silent. Ask that admin.")
        , ("candidateSilent", "This member has been silent. Ask them to run: reactivegas group present, or choose another.")
        , ("madeForAnotherGroup", "This request was made for another group. Ask the person to ask again, for this one.")
        , ("requestTooLarge", "This request has more keys than a server takes. Ask the person to ask again with one key.")
        , ("notAFounder", "An identity made to join a group cannot create one. Create a group as a new one.")
        , ("alreadyThere", "The group was moved to this address already.")
        , ("movedAway", "This group has moved to another address. Ask an admin for it.")
        , ("keyOfAnotherServer", "This was signed for a server with another key. Try again.")
        , ("alreadyAccepted", "The group accepts this key of its server already.")
        , ("olderRules", "The group already has newer rules for the money. Look with: reactivegas group show")
        , ("rulesNotHere", "This asks for rules for the money that are not here. With them nobody could read the group any more. Get the newer version of the program, or wait for it.")
        , ("inClear", "This group keeps locked what its members write, and this was not. Check that your program is as new as the server.")
        , ("notLocked", "This group was made by an older version, and has no key to lock with.")
        , ("keyNeeded", "Who reads this group changed in the meantime. Try again.")
        , ("keyNotForThem", "Who reads this group changed in the meantime. Try again.")
        , ("unknownRecipe", "The key of the group was locked in a way the server does not know. Check that your program is as new as the server.")
        ]
    identity =
        [ ("unexpectedEventKind", "The server did not accept this signature. Check that your program is as new as the server.")
        , ("saidMismatch", "What was sent does not match its signature. Try again.")
        , ("prefixNotSaid", "This identity is not well formed. Create it again.")
        , ("inceptionNotFirst", "This identity is not well formed. Create it again.")
        , ("missingNextCommitment", "This identity has no next key. Create it again.")
        , ("thresholdOutOfRange", "This identity asks for an impossible number of keys. Create it again.")
        , ("witnessesPresent", "This server takes no witnesses. Create the identity with: reactivegas join")
        , ("foreignPrefix", "This belongs to another identity. Check which --home you use.")
        , ("notTipSuccessor", "Your history changed in the meantime. Try again.")
        , ("commitmentNotRevealed", "This is not the key that was announced as next. Bring the newest keys here with: reactivegas identity download")
        , ("invalidSignatures", "The signature is not yours, or your key was replaced elsewhere. Bring the newest keys here with: reactivegas identity download")
        , ("alreadyHosted", "This identity is already on the server.")
        , ("unhosted", "This server does not know this identity. Join it with: reactivegas join --server URL")
        , ("noGroupNamed", "This identity does not say which group it is for. Create it again.")
        , ("noQuantumKey", "This identity lacks the second key that protects what the group writes. Check that your program is as new as the server.")
        , ("notAsKeriWrites", "The server does not read this identity. Check that your program is as new as the server.")
        , ("tooManyWaiting", "This server holds too many identities that are in no group yet. Try again another day, or ask an admin of the group for its link.")
        , ("tooManyAfterRemoval", "You were removed from this group, and your history there takes no more changes. Ask an admin to add you again.")
        ]
    money =
        [ ("signerNotAdmin", "Only an admin can do this. Ask one.")
        , ("signerNotReferente", "Only the admin who opened the purchase can do this. Ask them.")
        , ("signerNotOwner", "Only the member who made the pledge can do this.")
        , ("signerIsSubject", "You cannot do this on yourself: ask another admin. If you are the only one, make a member an admin first: reactivegas group make-admin NAME")
        , ("purchaseExists", "A purchase with this name is already open: go on there. If yours is for something else, give it another name.")
        , ("noSuchPurchase", "There is no open purchase with this name. Look with: reactivegas group show")
        , ("noSuchPledge", "This member has no such pledge in the purchase. Look with: reactivegas group show")
        , ("alreadyPledged", "You have already pledged to this purchase. Change that pledge instead.")
        , ("amountNotPositive", "The amount must be greater than zero.")
        , ("amountNegative", "The amount cannot be less than zero.")
        , ("memberBalanceTooLow", "That member's account does not hold enough. Use a smaller amount, or first record more of their cash on it, with reactivegas money deposit NAME AMOUNT")
        , ("balanceTooLow", "The account does not hold enough. Use a smaller amount, or first have an admin other than yourself record more cash on it. A group's only admin first makes a second one, with reactivegas group make-admin NAME")
        , ("commonFundTooLow", "The common fund does not hold enough for this. Wait for a donation, or ask the admins again.")
        , ("commonFundNegative", "The common fund is negative: money moves again after a donation.")
        , ("purchaseNotPermitted", "The admins have not said yes to paying this purchase. Ask them with: reactivegas purchase ask NAME")
        , ("pledgesPending", "Some pledges are still waiting. Accept or refuse them first.")
        , ("noAuthorization", "No vote of the group allows this. Ask the admins to vote first.")
        , ("questionIdUsed", "This vote exists already. Look with: reactivegas group show")
        , ("voterNotAdmin", "Only an admin can vote.")
        , ("noSuchQuestion", "This vote is over. Look with: reactivegas group show")
        , ("voterNotDesignee", "This vote is for somebody else.")
        , ("signerNotProposer", "Only the admin who asked for the vote can withdraw it.")
        ]
            <> supply
    supply =
        [ ("noProducerNamed", "A purchase is from a producer the members have on their list. Say which one.")
        , ("orderInstead", "In this purchase ordering pledges the money: change the order, and the pledge changes with it.")
        , ("sameOrder", "The order is that already.")
        , ("onlyTheirOwn", "Only whoever pledged changes their pledge. What was not spent goes back to them when the purchase is closed.")
        , ("samePledge", "The pledge is that already.")
        , ("figuresMissing", "Closing the purchase takes what the part of each member came to: a figure for everybody whose pledge is accepted, and for nobody else.")
        , ("moreThanPledged", "A part cannot come to more than was pledged for it. Whoever pledged can raise their pledge first.")
        , ("nothingToShare", "There is nothing to share out: the common fund is empty, or nobody has bought anything since it was last shared out.")
        , ("sharingAsked", "The admins are already voting on sharing out the common fund.")
        , ("noSharingYet", "The rules of this group do not share out the common fund by what each member spent, until the admins adopt the newer rules.")
        , ("sharedSince", "The common fund was shared out after this was asked. Ask the admins again.")
        , ("answeredSince", "The admins answered a newer question about the common fund, and only the last answer counts.")
        , ("noFiguresYet", "In this group a purchase is closed without figures, until the admins adopt the newer rules.")
        , ("noMoreTaken", "This is written as earlier programs did, and the rules of this group do not take it any more. Update the program.")
        , ("nameMissing", "Give it a name first.")
        , ("nameUsed", "This name is taken already. Choose another.")
        , ("noSuchProducer", "The group knows no producer with this name. Any member can write one down.")
        , ("producerNotListed", "This producer is not on the group's list. Any member can propose it, and the members vote.")
        , ("voteAlreadyOpen", "There is an open vote on this producer already. Vote there.")
        , ("noVoteOpen", "There is no open vote on this producer.")
        , ("notYourProposal", "Only the member who proposed this can withdraw it.")
        , ("numberUsed", "Somebody wrote another producer down at the same time. Try again.")
        , ("entryEmpty", "Each line about a producer needs a heading and something under it.")
        , ("sameRecord", "This is what the group says of this producer already. Change something first.")
        , ("noOpinionYet", "You had not said what you think of this producer.")
        , ("stillBuying", "The group has an open purchase from this producer. Close it first, then take the producer off.")
        , ("noListAnyMore", "In this group producers are not voted onto a list any more: say what you think of them instead.")
        , ("noRecordsYet", "In this group the members still vote on which producers are on the list, until the admins adopt the newer rules.")
        , ("nothingSaid", "Write something first.")
        , ("nothingToTalkAbout", "What this is about is not in the group. Look again.")
        , ("contactEmpty", "Say what kind of contact it is, and write it.")
        , ("noGoods", "An offer needs at least one thing to buy.")
        , ("badGood", "Something in this offer has no code, or a price or a quantity that cannot be.")
        , ("codeTwice", "The same code is there twice.")
        , ("noSuchOffer", "There is no offer with this name.")
        , ("offerOfAnother", "This offer is of another producer.")
        , ("noSuchRequest", "This request is not open any more.")
        , ("requestTaken", "An admin has opened a purchase for this request already. Go on there.")
        , ("requestOfAnother", "This request is for another producer.")
        , ("notYourRequest", "Only the member who made this request can take it back.")
        , ("askerCannotLeave", "This request is yours: take it back instead.")
        , ("notJoined", "You had not joined this request.")
        , ("notInOffer", "Something here is not in the offer.")
        , ("noQuantity", "A quantity must be greater than zero.")
        , ("noOffer", "This is not by an offer, so there is no list to choose from.")
        , ("noOrder", "You have no order here.")
        , ("ordersStopped", "The buyer takes no more changes to the orders. Ask them.")
        , ("ordersOpen", "Orders are open already.")
        , ("ordersClosed", "The last day to order has passed. Whoever opened the purchase can move it later.")
        , ("dayPassed", "That day has passed already. Choose one that is still to come.")
        , ("dayNotLater", "The last day can only move later. Choose a later one.")
        , ("sameArrival", "The goods arrive on that day already.")
        ]
    -- Sent by the group server itself
    server =
        [ ("notDecodable", "The server could not read what was sent. Check that your program is as new as the server.")
        , ("badRequest", "The server does not do this. Check the address, and that the server is as new as your program.")
        , ("badQuery", "The server did not understand the question. Check that your program is as new as the server.")
        , ("notProven", "The server does not take this key: it was replaced elsewhere. Bring the new one here.")
        , ("notSignedIn", "The server wants a new sign-in. Try again.")
        , ("wrongServerName", "The server does not answer to this address. Use the one its members use, or ask whoever runs it to add this name.")
        , ("notYourHistory", "The server shows this history only to the person it belongs to.")
        , ("notInThisGroup", "This identifier was never in this group. Check what you copied.")
        , ("stillServed", "This server has the group already.")
        , ("waitingForAdmins", "The group is not here yet: only its admins' word that it goes on here is taken. If you are one of them, sign it with: reactivegas group come")
        , ("groupIsHere", "This group is served here already: there is nothing to sign for it to go on here.")
        , ("alreadySaid", "You have signed this already. It waits for the other admins.")
        , ("signedToComeHere", "An admin has signed here already, so no other copy is taken. If the copy here is not the right one, use a server that does not have the group.")
        , ("lacksRecorded", "The group was here before, and this copy lacks some of what it did here. Get the copy from where the group went on.")
        , ("newerKind", "This was signed with a newer kind of key than this program knows. Get the newer one.")
        , ("badHistory", "This copy does not hold together: the history of a member was changed. Get the file again.")
        , ("newerKind", "This history holds a kind of key this program does not know, so it cannot say whether it is right; a newer version may.")
        , ("notOfThisGroup", "This copy does not hold together: it has the history of somebody who is not of this group. Get the file again.")
        , ("diverges", "This copy tells another story than the one this server keeps. Compare it with yours. If the one here is not the right one, use a server that does not have the group.")
        , ("badLine", "This copy does not hold together: an action is missing, or breaks the rules. Get the file again.")
        , ("copyAhead", "The last action of this copy is later than the clock here. Set the clock right.")
        , ("notMovedHere", "The admins did not move this group to this server.")
        ]
    ofOwn = \case
        NoCopy -> "There is no copy for this name and password. Check both."
        NotAChange -> "The server could not read the copy sent to it. Check that your program is as new as the server."
        NoList -> "The server has no list of your groups yet."
        TooManyOwnLists -> "This server already keeps fifty lists of groups written by this identity, and takes no more."
        TooManyLists -> "This server keeps no more lists of groups for people who have not signed anything in a group yet. Sign something in a group of yours first."
        NoSecret -> "There is no secret here yet. Create your identity, or bring it here."
        NotARequest -> "This is not a request to join: copy the whole of it."
        NotACopy -> "This is not a copy of a group."
        NotAServerKey -> "This is not the key of a server: 44 letters and signs, the first a D. Whoever runs the server reads it at its address, followed by /server"
        NotAnAddress -> "This is not the address of a server. Write it as people open it, for example https://gas.example.org"
        NotAnIdentifier -> "An identifier has 44 letters and numbers, as it was written for you: this one is cut or mistyped. Ask for it again."
        DamagedRequest -> "This request is damaged. Ask for it again."
        NotYours -> "This is not signed with the present key of that identity. Bring the newest keys here."
        WrongTime -> "The clock here and the clock of the server differ by more than five minutes. Set the clock right."
        NameTaken -> "Choose another name or another password."
        OlderChange -> "The copy was changed from another device meanwhile. Try again."
        TooManyCopies -> "This server keeps no more copies for people who have not signed anything in a group yet. Sign something in yours first, or keep your identity in a file."
        TooManyTries -> "Too many wrong names or passwords came from where you are, so the server opens no copy there now. Wait an hour and try again. An identity kept in a file opens at once."
        NotAllowed -> "On this server a new group is asked for by email. Create it when you are told that you can."
        NotTheOwner -> "This is not signed with the key that speaks for the owner of this server. Check the password. If another browser took over since, start the server with a new PIN and take over from this one."
        WrongPin -> "This is not the PIN the server was started with."
        NoPinTaken -> "This server takes no PIN now: it was not started with one, or it was used already, or too many wrong ones were tried. Start it again with a new PIN: reactivegas serve --owner-pin"
        NotStarted -> "This file does not start a group here. Check that it is a whole one: get it again from the old server, or from another member."
        TooLarge -> "This is too large for the server. Use shorter names."
        WroteTooMuch -> "You have written as much today as this server records of one person in a day. Go on tomorrow."
        NotAnEvent -> "The server did not understand this action. Check that your program is as new as the server."
        NotAQuestion -> "The page asked something that cannot be answered. Reload it."
        GroupNotBelievable -> "What the server shows does not hold together: do not trust it, and tell whoever runs the server."
        HistoryNotBelievable -> "The server shows a history that does not hold together: do not trust it, and tell whoever runs the server."
        WrongKeys -> "The keys kept here are not the ones in use: you replaced them elsewhere. Bring the new ones here, from a file or from the copy on the server."
        WrongPassword -> "This does not open: the password is another one, or the content is damaged."
        GroupOfBefore -> "This group was made by an older version, which this one does not read."
        TrialRules -> "This group was made with an earlier trial version, and has to be started again."
        NewerRules -> "The admins chose newer rules for the money, which are not in this program. Get the newer one."
        NewerRecipe -> "This group locks its key in a newer way than this program knows. Get the newer one."
        NoKeyYet -> "You are in the group, and the key you were given does not open what is written in it. You will read it when any other member has signed something."
        NoKeyFor -> "What the group writes cannot be locked for one of its members, so nothing was signed. Look at the group again, and tell the others."
        NotAnOffer -> "This is not an offer as this program reads it."
        NotADraft -> "This is not a draft as this program reads it."
        OlderProgram -> "This program is older than the server. Get the one that goes with it, then do this again."
        NoLink -> "This link is too old, or a letter of it is missing. Ask for it again."
        NotALink -> "The server could not read what this link stands for. Check that your program is as new as the server."
        TooManyLinks -> "This server keeps no more short links now. Send the whole request instead."

{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Movements
Description : What moved the money, and the purchases that are over
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Nothing here is recorded anywhere: it is worked out from the history a
member reads, while it is replayed. The page and the command line both use
it, so they cannot tell two stories.
-}
module Reactivegas.Movements (
    Ended (..),
    Decided (..),
    History (..),
    Movement (..),
    Line (..),
    Cause (..),
    Over (..),
    Outcome (..),
    CancelledBy (..),
    Lost (..),
    history,
    historyFrom,
    noHistory,
    historyOn,
    oldestFirst,
    received,
) where

import Data.List (find, foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import KelGroups.App (Change (..), Happening (Happening, change))
import KelGroups.Group (Roster (members), groupRoster)
import KelGroups.GroupView (isMember)
import KelGroups.Vote.Types (Ballot (..))
import Reactivegas.Asked (askedOf, covered)
import Reactivegas.Money (
    Event (..),
    Money (accounts, cashBoxes, purchases),
    Pledge (..),
    Purchase (..),
    PurchaseId,
    balance,
    consequences,
    noMoney,
 )
import Reactivegas.Money qualified as Money
import Reactivegas.Producers (Known (..), Notebook (..))
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading (Seen)
import Reactivegas.Supply (Buy (buyOrders), Poll (..), Producer (..), Supply (producers), buyOf, producerNamed)
import Reactivegas.Supply qualified as Supply
import Reactivegas.Walk

-- | How somebody stopped being what they were.
data Lost = LeftGroup | RemovedFromGroup | NotAdminAnyMore
    deriving stock (Eq, Show)

-- | Why a purchase was cancelled.
data CancelledBy
    = ByBuyer
    | ByVote
    | -- | Whoever had opened it is gone, or no admin any more
      BuyerGone Lost
    deriving stock (Eq, Show)

-- | What happened to the money.
data Cause
    = Deposited
    | Withdrawn
    | Donated
    | -- | Cash, through an admin: only earlier programs wrote it
      DonatedCash
    | -- | A share of the common fund to every member
      Shared
    | Pledged PurchaseId
    | PledgeChanged PurchaseId
    | PledgeRefused PurchaseId
    | -- | Cash of the group passed on by this admin to whoever signed
      Handed Text
    | {- | The purchase was paid out of the buyer's cash, and what was pledged
      and not spent came back
      -}
      RestBack PurchaseId
    | PurchaseCancelled PurchaseId CancelledBy
    | -- | The cash box of an admin who is gone comes out of the common fund
      CashTaken Text Lost
    | -- | The account of a member who is gone goes to the common fund
      AccountToFund Text Lost
    deriving stock (Eq, Show)

-- | One account, or the common fund, in a movement.
data Line = Line
    { account :: Text
    , amount :: Integer
    , balanceAfter :: Integer
    }
    deriving stock (Eq, Show)

-- | One thing that moved money.
data Movement = Movement
    { movedAt :: Integer
    , movedBy :: Maybe Text
    -- ^ Who signed; nobody when a decision that was waiting took effect
    , cause :: Cause
    , entries :: [Line]
    , boxes :: [Line]
    -- ^ The cash admins hold that it moved, each by who holds it
    , strangers :: [Text]
    {- ^ Whose pledges came back to the common fund because they are members no
    more
    -}
    }
    deriving stock (Eq, Show)

data Outcome = Paid | Cancelled CancelledBy
    deriving stock (Eq, Show)

-- | A purchase that is not open any more.
data Over = Over
    { overPurchase :: PurchaseId
    , boughtBy :: Text
    , shares :: [Pledge]
    -- ^ What each one paid, or got back when it was cancelled
    , hadPledged :: [Pledge]
    -- ^ What each one had pledged
    , overAt :: Integer
    , overBy :: Maybe Text
    , outcome :: Outcome
    , toFund :: [Text]
    -- ^ Who got nothing back, being a member no more: it went to the common fund
    , wasOf :: Maybe Buy
    -- ^ The producer, the offer and the orders, as they were
    , wasFixed :: [Text]
    -- ^ Whose amount the buyer had set themselves
    , overNth :: Int
    -- ^ Which it was of those of its name, the first being 1
    }
    deriving stock (Eq, Show)

{- | How the latest vote on a producer ended: the members who voted are told,
and it stays said until another vote on it is asked for.
-}
data Ended = Ended
    { endedOn :: Text
    -- ^ The producer
    , endedListed :: Bool
    -- ^ Whether it is on the list since
    , endedCarried :: Bool
    -- ^ Whether what was asked was done
    , endedYes :: Int
    , endedNo :: Int
    }
    deriving stock (Eq, Show)

-- | How the admins' latest vote on the record of a producer ended.
data Decided = Decided
    { decidedOn :: Text
    -- ^ The identifier of the producer
    , decidedCarried :: Bool
    -- ^ Whether the record changed
    , decidedYes :: Int
    , decidedNo :: Int
    }
    deriving stock (Eq, Show)

-- | Both oldest first.
data History = History
    { movements :: [Movement]
    , over :: [Over]
    , fixed :: [(PurchaseId, Text)]
    {- ^ Whose accepted pledge is an amount the buyer set themselves, with the
    order as it still is
    -}
    , replayed :: Money
    -- ^ The money the replay ends with: the same as the group as seen
    , endings :: [Ended]
    -- ^ The latest ended vote of each producer, with none open since
    , decidedRecords :: [Decided]
    -- ^ The same of the admins' votes on what is said of each
    , timesOver :: Map PurchaseId Int
    -- ^ How many purchases of each name are over
    }
    deriving stock (Eq, Show)

-- | The history of the money of a group as a member reads it.
history :: Seen -> History
history = historyFrom . walk

-- | The same, from steps already walked.
historyFrom :: [Step] -> History
historyFrom = oldestFirst . historyOn noHistory

noHistory :: History
noHistory = History [] [] [] noMoney [] [] Map.empty

-- | As it is to be shown: 'historyOn' has the newest first.
oldestFirst :: History -> History
oldestFirst final =
    final
        { movements = reverse (movements final)
        , over = reverse (over final)
        , fixed = reverse (fixed final)
        }

{- | A history that goes on with these steps, each list with the newest first.
What moved and what is over is only ever added to, and nothing here looks back
at it, so a reader may have put both away.
-}
historyOn :: History -> [Step] -> History
historyOn = foldl' record
  where
    -- what ends now takes with it what was known of it
    record sofar step@Step{known, knownAfter, noted, notedAfter, what} =
        let next =
                (follow sofar step)
                    { endings = judged what known knownAfter (endings sofar)
                    , decidedRecords = decidedOf what noted notedAfter (decidedRecords sofar)
                    }
            (new, old) = splitAt (length (over next) - length (over sofar)) (over next)
         in next
                { over =
                    [ o
                        { wasOf = buyOf (overPurchase o) known
                        , wasFixed = [who | (c, who) <- fixed sofar, c == overPurchase o]
                        , overNth = 1 + Map.findWithDefault 0 (overPurchase o) (timesOver sofar)
                        }
                    | o <- new
                    ]
                        <> old
                , timesOver = foldl' (\n o -> Map.insertWith (+) (overPurchase o) 1 n) (timesOver sofar) new
                , -- a purchase opened later by the same name starts anew
                  fixed = filter (\(c, _) -> any ((== c) . purchaseId) (purchases (replayed next))) (fixed next)
                }
    follow sofar Step{at, by, group, before = earlier, after, known, what} =
        case what of
            Told happening ->
                (changed RemovedFromGroup at by happening earlier sofar){replayed = after}
            Quit happening ->
                (changed LeftGroup at by happening earlier sofar){replayed = after}
            Did who event ->
                settled earlier event (signedEvent (members (groupRoster group)) who at event earlier after sofar){replayed = after}
            Arranged who (Supply.PlaceOrder c _)
                | maybe False Supply.buyBound (buyOf c known) ->
                    let why = if any (pledgedIn c who) (purchases earlier) then PledgeChanged c else Pledged c
                     in (moves at (Just who) why [] earlier after sofar){replayed = after}
            Arranged who (Supply.PlaceOrder c ls)
                | Just ls /= (lookup who . buyOrders =<< buyOf c known) -> loose c who sofar
            Arranged _ _ -> sofar
            Wrote _ _ -> sofar
            Dated{} -> sofar
            Signed _ -> sofar
            SharedOut who _ -> (moves at (Just who) Shared [] earlier after sofar){replayed = after}
            Closed who c spent ->
                let was = find ((== c) . purchaseId) (purchases earlier)
                    gone = filter (`notElem` members (groupRoster group)) (maybe [] pledgers was)
                    back = moves at (Just who) (RestBack c) gone earlier after sofar
                 in (maybe id (paid at who gone spent) was back){replayed = after}

    pledgedIn c who p = purchaseId p == c && who `elem` pledgers p
    holds c who p = purchaseId p == c && any ((== who) . pledgeMember) (accepted p)
    loose c who h = h{fixed = filter (/= (c, who)) (fixed h)}
    settled before event h = case event of
        AcceptPledge u c -> loose c u h
        -- only the buyer changes an accepted one
        CorrectPledge u c _ | any (holds c u) (purchases before) -> (loose c u h){fixed = (c, u) : fixed (loose c u h)}
        _ -> h

{- | The ended votes after a step. A vote that closed by being decided is
kept, a lone proposal that decided at once too; another vote asked for on the
same producer forgets the one before, and a withdrawn one says nothing.
-}
judged :: What -> Supply -> Supply -> [Ended] -> [Ended]
judged what was now endings' = foldl' judge endings' (producers now)
  where
    -- who is removed takes their ballot with them, before the votes are judged
    -- again: what is left is what decided
    left = case what of
        Told Happening{change = Removed k} -> Supply.without k was
        Quit Happening{change = Removed k} -> Supply.without k was
        _ -> was
    judge sofar p =
        let name = producerName p
            old = producerNamed name left
            others = filter ((/= name) . endedOn) sofar
            listedBefore = maybe False producerListed old
            said yes no =
                Ended
                    { endedOn = name
                    , endedListed = producerListed p
                    , endedCarried = producerListed p /= listedBefore
                    , endedYes = yes
                    , endedNo = no
                    }
                    : others
         in case (old >>= producerPoll, producerPoll p) of
                (_, Just _) -> others
                (Just _, Nothing) | withdrew name -> others
                (Just poll, Nothing) ->
                    let (yes, no) = lastBallot name poll
                     in said (length yes) (length no)
                (Nothing, Nothing) | proposed name -> said 1 0
                _ -> sofar
    -- the ballot that closed it is not in the vote as it was
    lastBallot name Poll{pollYes, pollNo} = case what of
        Arranged who (Supply.VoteProducer n ballot)
            | n == name ->
                let other = filter (/= who)
                 in case ballot of
                        Assent -> (who : other pollYes, other pollNo)
                        Dissent -> (other pollYes, who : other pollNo)
        _ -> (pollYes, pollNo)
    withdrew name = case what of
        Arranged _ (Supply.WithdrawProposal n) -> n == name
        _ -> False
    proposed name = case what of
        Arranged _ (Supply.ProposeProducer n _) -> n == name
        Arranged _ (Supply.ProposeChange n) -> n == name
        _ -> False

{- | The ended votes of the admins on what is said of the producers, after a step:
as 'judged' for those of the older rules.
-}
decidedOf :: What -> Notebook -> Notebook -> [Decided] -> [Decided]
decidedOf what was now sofar0
    | was == now = sofar0
    | otherwise = foldl' one [d | d <- sofar0, decidedOn d `elem` map knownId (written now)] (written now)
  where
    one sofar k =
        let others = filter ((/= knownId k) . decidedOn) sofar
            old = find ((== knownId k) . knownId) (written was)
         in case (old >>= knownChange, knownChange k) of
                (_, Just _) -> others
                (Just c, Nothing)
                    | withdrew k || gone (Producers.changeProposer c) -> others
                    | otherwise ->
                        let (yes, no) = ballots (knownId k) c
                         in Decided
                                { decidedOn = knownId k
                                , decidedCarried = fmap knownEdition old /= Just (knownEdition k)
                                , decidedYes = length yes
                                , decidedNo = length no
                                }
                                : others
                _ -> sofar
    -- the ballot that closed it is not in the vote as it was
    ballots i Producers.Change{Producers.changeYes = yes, Producers.changeNo = no} = case what of
        Wrote who (Producers.VoteRecord i' ballot)
            | i' == i -> case ballot of
                Assent -> (who : filter (/= who) yes, filter (/= who) no)
                Dissent -> (filter (/= who) yes, who : filter (/= who) no)
        _ -> (filter (not . gone) yes, filter (not . gone) no)
    withdrew k = case what of
        Wrote _ (Producers.WithdrawRecord i) -> i == knownId k
        _ -> False
    gone who = case what of
        Told Happening{change = Removed k} -> k == who
        Quit Happening{change = Removed k} -> k == who
        _ -> False

{- | What one change to the members did to the money. The first argument says
how a member who is gone went.
-}
changed ::
    Lost -> Integer -> Maybe Text -> Happening -> Money -> History -> History
changed went at who happening@(Happening _ view _ _) earlier sofar =
    fst $ foldl' one (sofar, earlier) $ consequences happening earlier
  where
    one (h, money) (consequence, apply) =
        let money' = apply money
            lost = case change happening of
                Removed _ -> went
                _ -> NotAdminAnyMore
            movedFor orphans c = moves at who c orphans money money' h
            moved = movedFor []
         in case consequence of
                Money.PurchaseDropped purchase ->
                    let why = BuyerGone lost
                        orphans = [u | u <- pledgers purchase, not (isMember u view)]
                     in ( ended at who (Cancelled why) orphans purchase $
                            movedFor orphans (PurchaseCancelled (purchaseId purchase) why)
                        , money'
                        )
                Money.CashWrittenOff k -> (moved (CashTaken k lost), money')
                Money.AccountClosed k -> (moved (AccountToFund k lost), money')

-- | What one event a member signed, and that counted, did to it.
signedEvent ::
    [Text] -> Text -> Integer -> Event -> Money -> Money -> History -> History
signedEvent present who at event earlier after sofar =
    let movedFor orphans c = moves at (Just who) c orphans earlier after sofar
        moved = movedFor []
        found c = find ((== c) . purchaseId) (purchases earlier)
        gone c how orphans =
            maybe id (ended at (Just who) how orphans) (found c)
        cancelled c why =
            let orphans = stranger (maybe [] pledgers (found c))
             in gone c (Cancelled why) orphans (movedFor orphans (PurchaseCancelled c why))
        stranger = filter (`notElem` present)
     in case event of
            Deposit _ _ -> moved Deposited
            Withdraw _ _ -> moved Withdrawn
            Donate _ -> moved Donated
            DonateCash _ -> moved DonatedCash
            ShareOut _ -> moved Shared
            MakePledge _ c _ -> moved (Pledged c)
            CorrectPledge u c _ -> movedFor (stranger [u]) (PledgeChanged c)
            RefusePledge u c -> movedFor (stranger [u]) (PledgeRefused c)
            FailPurchase c -> cancelled c ByBuyer
            DenyPermission c -> cancelled c ByVote
            TransferCash from _ -> moved (Handed from)
            ClosePurchase c -> gone c Paid [] (moved (RestBack c))
            _ -> sofar

-- | Who has money in a purchase.
pledgers :: Purchase -> [Text]
pledgers Purchase{accepted, pending} = map pledgeMember (accepted <> pending)

-- | Record what differs in the accounts and in the cash, newest first, if anything does.
moves :: Integer -> Maybe Text -> Cause -> [Text] -> Money -> Money -> History -> History
moves at who why orphans earlier after sofar
    | null lines', null held = sofar
    | otherwise =
        sofar{movements = Movement at who why lines' held orphans : movements sofar}
  where
    lines' = differing accounts
    held = differing cashBoxes
    differing of' =
        [ Line k (now - was) now
        | k <- Map.keys (Map.union (of' earlier) (of' after))
        , let was = balance k (of' earlier)
        , let now = balance k (of' after)
        , now /= was
        ]

ended :: Integer -> Maybe Text -> Outcome -> [Text] -> Purchase -> History -> History
ended at who how orphans Purchase{purchaseId, referente, accepted, pending} sofar =
    sofar
        { over =
            Over purchaseId referente all' all' at who how orphans Nothing [] 1
                : over sofar
        }
  where
    all' = reverse accepted <> reverse pending

{- | Whose order of an offer was asked of the producer and came: their pledge
covered it, whatever was spent of it, and their part did not come to nothing.
-}
received :: Supply -> Over -> [Text]
received supply Over{shares, hadPledged, wasOf, wasFixed} =
    [who | who <- maybe [] askedFor wasOf, who `notElem` nothingCame]
  where
    askedFor b = maybe [] (\offer -> covered (askedOf wasFixed offer b hadPledged)) ((`Supply.offerNamed` supply) =<< Supply.buyOffer b)
    nothingCame =
        [ who
        | Pledge who most <- hadPledged
        , most > 0
        , Pledge u 0 <- shares
        , u == who
        ]

-- | A purchase closed with what the part of each came to.
paid :: Integer -> Text -> [Text] -> [(Text, Integer)] -> Purchase -> History -> History
paid at who orphans spent purchase sofar =
    done{over = [o{shares = [Pledge u (fromMaybe v (lookup u spent)) | Pledge u v <- shares o]} | o <- take 1 (over done)] <> drop 1 (over done)}
  where
    done = ended at (Just who) Paid orphans purchase sofar

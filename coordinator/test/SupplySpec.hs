{- |
Module      : SupplySpec
Description : Producers, offers, requests and orders
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What the Lean module @Reactivegas.SupplyLaws@ proves of the model, asked of
the program, and the wire form.
-}
module SupplySpec (spec) where

import Data.Aeson (Value (Object), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LB
import Data.Either (fromRight, isLeft, isRight)
import Data.Foldable (for_)
import Data.List (find, foldl', partition)
import Data.Maybe (fromJust, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import KelGroups.App (Change (..), Happening (..))
import KelGroups.Group (Payload (App))
import KelGroups.GroupView (GroupView, groupView)
import KelGroups.Vote.Types (Ballot (..), Threshold)
import Reactivegas.Buying (Buying (..), Event (..), Refusal (..), Spending (spent), applyChange, applyEvent, applyWithRest, judgeOf, nothingYet, toShare)
import Reactivegas.Draft (Draft (..), encodeDraft, readDraft)
import Reactivegas.Money (Sharing (sharingSpent))
import Reactivegas.Money qualified as Money
import Reactivegas.Producers qualified as Producers
import Reactivegas.Supply (Event (..))
import Reactivegas.Supply hiding (Event (..), Refusal (..))
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson (decodeBuyingEvent, encodeBuyingEvent)
import Test.Hspec hiding (after, before)
import Test.QuickCheck

people :: [Text]
people = ["anna", "bruno", "carla", "dora"]

-- | Anna is the only admin; everybody is heard from.
everyone :: GroupView
everyone = groupView people ["anna"] people

heard :: [Text] -> GroupView
heard = groupView people ["anna"]

signs :: GroupView -> Text -> Reactivegas.Supply.Event -> Buying -> Either Refusal Buying
signs view who = applyEvent 1000 half view who . OfSupply

opens :: Text -> Text -> Maybe Name -> Maybe Name -> Buying -> Either Refusal Buying
opens who c offer request = applyEvent 1000 half everyone who (OpenFrom c "mill" offer request (Just 2000) Nothing)

half :: Threshold
half n = n `div` 2 + 1

run :: [Buying -> Either Refusal Buying] -> Buying
run steps = either (error . show) id (foldl' (>>=) (Right nothingYet) steps)

-- | The mill, put on the list by three of the four.
listed :: [Buying -> Either Refusal Buying]
listed =
    [ signs everyone "carla" (ProposeProducer "mill" "Down the road")
    , signs everyone "bruno" (VoteProducer "mill" Assent)
    , signs everyone "dora" (VoteProducer "mill" Assent)
    ]

flour :: Good
flour = Good "f1" "Flour" Gram 180 1000 400 (Just 5000)

offered :: Buying -> Either Refusal Buying
offered =
    signs everyone "bruno" $
        AddOffer "spring" "mill" (Just "2026-03-01") Nothing "" noTerms [flour, Good "p" "Pasta" Piece 95 1 400 Nothing]

onTheList :: Buying -> Bool
onTheList = isListed "mill" . supply

spec :: Spec
spec = describe "what the group buys, and from whom" $ do
    describe "the list of producers" $ do
        it "takes one in with more than half of the members, admins or not" $ do
            onTheList (run (take 2 listed)) `shouldBe` False
            onTheList (run listed) `shouldBe` True

        it "gives an admin one vote like everybody" $
            onTheList (run (take 2 listed <> [signs everyone "anna" (VoteProducer "mill" Assent)])) `shouldBe` True

        it "counts the last vote of each, once" $
            onTheList (run (take 2 listed <> replicate 2 (signs everyone "bruno" (VoteProducer "mill" Assent)))) `shouldBe` False

        it "does not wait for who is silent, unless they voted" $ do
            onTheList (run [signs (heard ["bruno", "carla"]) "carla" (ProposeProducer "mill" ""), signs (heard ["bruno", "carla"]) "bruno" (VoteProducer "mill" Assent)])
                `shouldBe` True
            -- dora said no and went silent: three count, and one yes is short
            let split = [signs everyone "dora" (ProposeProducer "mill" ""), signs everyone "dora" (VoteProducer "mill" Dissent)]
            onTheList (run (split <> [signs (heard ["bruno", "carla"]) "carla" (VoteProducer "mill" Assent)])) `shouldBe` False

        it "ends without a change once half of those who count say no" $ do
            let split =
                    take 1 listed
                        <> [signs everyone "bruno" (VoteProducer "mill" Dissent), signs everyone "dora" (VoteProducer "mill" Dissent)]
                polls = map producerPoll . producers . supply . run
            polls (take 2 split) `shouldSatisfy` all isJust
            onTheList (run split) `shouldBe` False
            polls split `shouldBe` [Nothing]

        it "judges the vote again when somebody leaves" $ do
            let two = run [signs everyone "carla" (ProposeProducer "mill" ""), signs everyone "bruno" (VoteProducer "mill" Assent)]
                three = ["anna", "bruno", "carla"]
                left = Happening{threshold = half, change = Removed "dora", before = everyone, after = groupView three ["anna"] three}
            onTheList (applyChange left two) `shouldBe` True

        it "takes one off the same way, and purchases already open go on" $ do
            let off =
                    listed
                        <> [ opens "anna" "bread" Nothing Nothing
                           , signs everyone "bruno" (ProposeChange "mill")
                           , signs everyone "carla" (VoteProducer "mill" Assent)
                           , signs everyone "dora" (VoteProducer "mill" Assent)
                           ]
            onTheList (run off) `shouldBe` False
            map buyPurchase (buys (supply (run off))) `shouldBe` ["bread"]
            opens "anna" "more" Nothing Nothing (run off) `shouldBe` Left (SupplyRefused Supply.ProducerNotListed)

    describe "opening a purchase" $ do
        it "is refused from a producer that is not on the list" $
            opens "anna" "bread" Nothing Nothing (run (take 1 listed)) `shouldBe` Left (SupplyRefused Supply.ProducerNotListed)

        it "is refused when it does not say from whom" $
            applyEvent 1000 half everyone "anna" (OfMoney (Money.OpenPurchase "bread")) (run listed) `shouldBe` Left NoProducerNamed

        it "is still for admins only" $
            opens "bruno" "bread" Nothing Nothing (run listed) `shouldBe` Left (MoneyRefused Money.SignerNotAdmin)

        it "takes a request, which is free again when the purchase is cancelled" $ do
            let asked = listed <> [signs everyone "dora" (AskFor "bread" "mill" Nothing "Who joins?" (Wish "3 kg" []))]
                taken = asked <> [opens "anna" "b1" Nothing (Just "bread")]
                free b = isNothing (requestNamed "bread" (supply b) >>= requestTaken)
            free (run taken) `shouldBe` False
            opens "anna" "b2" Nothing (Just "bread") (run taken) `shouldBe` Left (SupplyRefused Supply.RequestTaken)
            let cancelled = run (taken <> [applyEvent 1000 half everyone "anna" (OfMoney (Money.FailPurchase "b1"))])
            isJust (requestNamed "bread" (supply cancelled)) `shouldBe` True
            free cancelled `shouldBe` True
            buys (supply cancelled) `shouldBe` []

    describe "an order and its pledge" $ do
        let deposits who v = applyEvent 1000 half everyone "anna" (OfMoney (Money.Deposit who v))
            withMoney = listed <> [offered, deposits "dora" 1000, deposits "bruno" 100, opens "anna" "bread" (Just "spring") Nothing]
            order who ls = signs everyone who (PlaceOrder "bread" ls)
            money' who e = applyEvent 1000 half everyone who (OfMoney e)
            accepts who = money' "anna" (Money.AcceptPledge who "bread")
            row who b =
                [ (kind, Money.pledgeAmount p)
                | c <- Money.purchases (money b)
                , (kind, ps) <- [("accepted" :: Text, Money.accepted c), ("waits", Money.pending c)]
                , p <- ps
                , Money.pledgeMember p == who
                ]
            has who = Money.balance who . Money.accounts . money
            orderOf who b = lookup who . buyOrders =<< buyOf "bread" (supply b)
            pieces n = [Line "p" n]

        it "are one thing: ordering pledges what it comes to" $ do
            let b = run (withMoney <> [order "dora" (pieces 2)])
            row "dora" b `shouldBe` [("waits", 198)]
            has "dora" b `shouldBe` 802

        it "change together, and what was accepted is accepted again" $ do
            let more = run (withMoney <> [order "dora" (pieces 2), accepts "dora", order "dora" (pieces 3)])
                less = run (withMoney <> [order "dora" (pieces 2), accepts "dora", order "dora" (pieces 1)])
            row "dora" more `shouldBe` [("waits", 296)]
            has "dora" more `shouldBe` 704
            row "dora" less `shouldBe` [("waits", 99)]
            has "dora" less `shouldBe` 901

        it "go together" $ do
            let none = run (withMoney <> [order "dora" (pieces 2), order "dora" []])
                refused = run (withMoney <> [order "dora" (pieces 2), money' "anna" (Money.RefusePledge "dora" "bread")])
                out = run (withMoney <> [order "dora" (pieces 2), accepts "dora", money' "anna" (Money.CorrectPledge "dora" "bread" 0)])
            for_ [none, refused, out] $ \b -> do
                orderOf "dora" b `shouldBe` Nothing
                has "dora" b `shouldBe` 1000
                sum (map snd (row "dora" b)) `shouldBe` 0

        it "are refused together when the money is not there" $ do
            order "bruno" (pieces 2) (run withMoney) `shouldBe` Left (MoneyRefused Money.BalanceTooLow)
            -- what is pledged already counts towards the order that replaces it
            let one = run (withMoney <> [order "bruno" (pieces 1)])
            has "bruno" one `shouldBe` 1
            order "bruno" (pieces 2) one `shouldBe` Left (MoneyRefused Money.BalanceTooLow)
            order "bruno" (pieces 1) one `shouldBe` Left SameOrder

        it "cannot be signed apart" $ do
            let b = run (withMoney <> [order "dora" (pieces 2), accepts "dora", order "bruno" (pieces 1)])
            money' "carla" (Money.MakePledge "carla" "bread" 5) b `shouldBe` Left OrderInstead
            money' "bruno" (Money.CorrectPledge "bruno" "bread" 50) b `shouldBe` Left OrderInstead
            money' "bruno" (Money.CorrectPledge "bruno" "bread" 0) b `shouldBe` Left OrderInstead
            money' "anna" (Money.CorrectPledge "dora" "bread" 150) b `shouldBe` Left OrderInstead
            -- one's own accepted order is taken out by whoever opened the purchase
            money' "dora" (Money.CorrectPledge "dora" "bread" 0) b `shouldBe` Left (MoneyRefused Money.SignerNotAdmin)

        it "are apart where nothing is ordered from an offer" $ do
            let plain = run (listed <> [deposits "dora" 1000, opens "anna" "bread" Nothing Nothing])
            fmap (row "dora") (money' "dora" (Money.MakePledge "dora" "bread" 5) plain) `shouldBe` Right [("waits", 5)]

        it "are always the same amount, whatever is signed" $
            withMaxSuccess 300 $
                forAllBlind (listOf (oneof [(\who n -> order who [Line "p" n | n > 0]) <$> elements people <*> choose (0, 12), accepts <$> elements people, money' "anna" . (`Money.RefusePledge` "bread") <$> elements people, (\who v -> money' "anna" (Money.CorrectPledge who "bread" v)) <$> elements people <*> choose (0, 300)])) $
                    \steps ->
                        let b = foldl' (\s step -> fromRight s (step s)) (run withMoney) steps
                         in conjoin
                                [ sum (map snd (row who b)) === maybe 0 (\ls -> maybe 0 (`orderCost` ls) (offerNamed "spring" (supply b))) (orderOf who b)
                                    .&&. counterexample "nobody goes below nothing" (has who b >= 0)
                                | who <- people
                                ]

    describe "orders" $ do
        let open = listed <> [offered, applyEvent 1000 half everyone "anna" (OpenBefore "bread" "mill" (Just "spring") Nothing False)]
            order who ls = signs everyone who (PlaceOrder "bread" ls)
            costOf who b = do
                buy <- find ((== "bread") . buyPurchase) (buys (supply b))
                offer <- buyOffer buy >>= (`offerNamed` supply b)
                orderCost offer <$> lookup who (buyOrders buy)

        it "are worked out from the offer, with tax" $
            -- 3 kg at 1.80 and 2 pieces at 0.95, with 4%
            costOf "dora" (run (open <> [order "dora" [Line "f1" 3000, Line "p" 2]])) `shouldBe` Just (562 + 198)

        it "are each member's own, and the last one counts" $ do
            let b = run (open <> [order "dora" [Line "p" 2], order "bruno" [Line "p" 1], order "dora" [Line "p" 5]])
            fmap buyOrders (buyOf "bread" (supply b)) `shouldBe` Just [("bruno", [Line "p" 1]), ("dora", [Line "p" 5])]

        it "are of what is in the offer"
            $ for_
                [ ([Line "x" 1], Supply.NotInOffer)
                , ([Line "p" 0], Supply.NoQuantity)
                , ([Line "p" 1, Line "p" 2], Supply.CodeTwice)
                , ([], Supply.NoOrder)
                ]
            $ \(ls, why) -> order "dora" ls (run open) `shouldBe` Left (SupplyRefused why)

        it "stop when the buyer says so" $ do
            let stopped = open <> [signs everyone "anna" (StopOrders "bread")]
            order "dora" [Line "p" 1] (run stopped) `shouldBe` Left (SupplyRefused Supply.OrdersStopped)
            signs everyone "dora" (StopOrders "bread") (run open) `shouldBe` Left (SupplyRefused Supply.SignerNotBuyer)

    describe "the last day to order" $ do
        let at t who = applyEvent t half everyone who
            money' who e = at 1000 who (OfMoney e)
            cash = [money' "anna" (Money.Deposit "bruno" 5000), money' "anna" (Money.Deposit "dora" 5000)]
            -- orders until the instant 2000, by an offer; pledges until then
            bread = listed <> [offered] <> cash <> [at 1000 "anna" (OpenFrom "bread" "mill" (Just "spring") Nothing (Just 2000) Nothing)]
            jars = listed <> cash <> [at 1000 "anna" (OpenFrom "jars" "mill" Nothing Nothing (Just 2000) Nothing)]
            order t who n = at t who (OfSupply (PlaceOrder "bread" [Line "p" n | n > 0]))
            pledge t who = at t who (OfMoney (Money.MakePledge who "jars" 300))
            accept t who c = at t "anna" (OfMoney (Money.AcceptPledge who c))
            closesAt c b = buyOf c (supply b) >>= buyCloses

        it "closes the orders for everybody, the buyer too, and not a second before" $ do
            order 1999 "dora" 2 (run bread) `shouldSatisfy` isRight
            for_ ["dora", "anna"] $ \who ->
                order 2000 who 2 (run bread) `shouldBe` Left OrdersClosed
            -- an order is neither changed nor taken away
            let ordered = run (bread <> [order 1999 "dora" 2])
            for_ [0, 1, 3] $ \n -> order 2000 "dora" n ordered `shouldBe` Left OrdersClosed

        it "closes the pledges where there is no offer" $ do
            pledge 1999 "dora" (run jars) `shouldSatisfy` isRight
            pledge 2000 "dora" (run jars) `shouldBe` Left OrdersClosed
            let pledged = run (jars <> [pledge 1999 "dora"])
                change t who v = at t who (OfMoney (Money.CorrectPledge "dora" "jars" v)) pledged
            change 1999 "dora" 200 `shouldSatisfy` isRight
            change 2000 "dora" 200 `shouldBe` Left OrdersClosed

        it "keeps the buyer from changing their own too, until the day is moved" $ do
            let own t c v = at t "anna" (OfMoney (Money.CorrectPledge "anna" c v))
                -- nobody records their own cash: another admin does
                buyers = [applyEvent 1000 half (groupView people ["anna", "bruno"] people) "bruno" (OfMoney (Money.Deposit "anna" 5000))]
                ordered = run (buyers <> bread <> [order 1999 "anna" 2])
                pledged = run (buyers <> jars <> [pledge 1999 "anna"])
            own 1999 "bread" 0 ordered `shouldSatisfy` isRight
            own 2000 "bread" 0 ordered `shouldBe` Left OrdersClosed
            own 1999 "jars" 400 pledged `shouldSatisfy` isRight
            for_ [0, 200, 400] $ \v -> own 2000 "jars" v pledged `shouldBe` Left OrdersClosed
            -- nor by refusing it to themselves
            let refuse t c = at t "anna" (OfMoney (Money.RefusePledge "anna" c))
            refuse 1999 "bread" ordered `shouldSatisfy` isRight
            refuse 2000 "bread" ordered `shouldBe` Left OrdersClosed
            refuse 2000 "jars" pledged `shouldBe` Left OrdersClosed
            (at 2000 "anna" (CloseOn "jars" 3000) pledged >>= own 2000 "jars" 400) `shouldSatisfy` isRight

        it "lets the buyer go on with what the others have there" $ do
            let ordered = run (bread <> [order 1999 "dora" 2])
            accept 5000 "dora" "bread" ordered `shouldSatisfy` isRight
            (accept 5000 "dora" "bread" ordered >>= at 5000 "anna" (OfMoney (Money.CorrectPledge "dora" "bread" 0))) `shouldSatisfy` isRight
            at 5000 "anna" (OfMoney (Money.RefusePledge "dora" "bread")) ordered `shouldSatisfy` isRight

        it "moves later only, by the buyer, also once it is over" $ do
            closesAt "bread" (run (bread <> [at 1000 "anna" (CloseOn "bread" 3000)])) `shouldBe` Just 3000
            let again = run (bread <> [at 2500 "anna" (CloseOn "bread" 3000)])
            order 2600 "dora" 2 again `shouldSatisfy` isRight
            order 3000 "dora" 2 again `shouldBe` Left OrdersClosed
            for_ [2000, 1999] $ \sooner -> at 1000 "anna" (CloseOn "bread" sooner) (run bread) `shouldBe` Left DayNotLater
            at 3500 "anna" (CloseOn "bread" 3000) (run bread) `shouldBe` Left DayPassed
            at 1000 "dora" (CloseOn "bread" 3000) (run bread) `shouldSatisfy` isLeft

        it "is still to come when a purchase is opened" $
            at 2000 "anna" (OpenFrom "bread" "mill" Nothing Nothing (Just 2000) Nothing) (run listed) `shouldBe` Left DayPassed

        it "can be said of a purchase opened before there were any" $ do
            let before' = listed <> [offered] <> cash <> [at 1000 "anna" (OpenBefore "bread" "mill" (Just "spring") Nothing True)]
            order 900000 "dora" 2 (run before') `shouldSatisfy` isRight
            let said = run (before' <> [at 1000 "anna" (CloseOn "bread" 2000)])
            order 2000 "dora" 2 said `shouldBe` Left OrdersClosed

        it "is beside the day the goods arrive, which the buyer says, changes and takes back" $ do
            let arrive who day = at 5000 who (OfSupply (ArriveOn "bread" day))
                arrives b = buyOf "bread" (supply b) >>= buyArrives
            arrives (run bread) `shouldBe` Nothing
            arrives (run (bread <> [arrive "anna" (Just "2027-01-31")])) `shouldBe` Just "2027-01-31"
            arrives (run (bread <> [arrive "anna" (Just "2027-01-31"), arrive "anna" Nothing])) `shouldBe` Nothing
            arrive "anna" Nothing (run bread) `shouldBe` Left (SupplyRefused Supply.SameArrival)
            arrive "dora" (Just "2027-01-31") (run bread) `shouldBe` Left (SupplyRefused Supply.SignerNotBuyer)

    describe "the common fund shared out by what each member spent" $ do
        let rules n = fromJust (judgeOf n)
            with n t who e = rules n t half everyone who e
            new = with 4 1000
            money' who = new who . OfMoney
            has who b = Money.balance who (Money.accounts (money b))
            fund = Money.commonFund . money
            buys n c spent =
                [with n 1000 "anna" (OfMoney (Money.Deposit u v)) | (u, v) <- spent]
                    <> [with n 1000 "anna" (OpenFrom c "mill" Nothing Nothing (Just 2000) Nothing)]
                    <> [with n 1000 u (OfMoney (Money.MakePledge u c v)) | (u, v) <- spent]
                    <> [with n 1000 "anna" (OfMoney (Money.AcceptPledge u c)) | (u, _) <- spent]
                    <> [ with n 1000 "anna" (OfMoney (Money.AskBound c (Money.ClosePermission c)))
                       , with n 1000 "anna" (OfMoney (Money.CastBallot c Assent))
                       , with n 1000 "anna" (OfMoney (Money.GrantPermission c))
                       ]
            pays n c spent = buys n c spent <> [with n 5000 "anna" (if n == 2 then OfMoney (Money.ClosePurchase c) else Settle c spent)]
            gives who v = [money' "anna" (Money.Deposit who v), money' who (Money.Donate v)]
            asks q = [new "anna" (AskSharing q), money' "anna" (Money.CastBallot q Assent)]
            -- made under the second version, and paid under the one after
            bought = listed <> pays 2 "oil" [("dora", 30000), ("bruno", 10000)] <> pays 3 "wine" [("bruno", 10000), ("carla", 10000)]
            ready = run (bought <> gives "bruno" 6000 <> asks "q")

        it "pays the whole of it, to each in proportion, counting what older rules paid" $ do
            Money.parts (toShare (run (bought <> gives "bruno" 6000))) `shouldBe` [("bruno", 2000), ("carla", 1000), ("dora", 3000)]
            let after = new "anna" (PaySharing "q") ready
            fmap (\b -> (has "dora" b, has "bruno" b, has "carla" b, has "anna" b, fund b)) after `shouldBe` Right (3000, 2000, 1000, 0, 0)
            fmap (Money.conserved . money) after `shouldBe` Right True
            fmap (spent . spending) after `shouldBe` Right mempty
            (after >>= new "anna" (PaySharing "q")) `shouldBe` Left (MoneyRefused Money.NoAuthorization)

        it "leaves in the fund what came after the question, and the cents nobody gets" $ do
            let later = new "anna" (PaySharing "q") (run (bought <> gives "bruno" 6000 <> asks "q" <> gives "carla" 500))
            fmap fund later `shouldBe` Right 500
            let uneven' = run (listed <> pays 4 "oil" [("dora", 100), ("bruno", 100), ("carla", 100)] <> gives "bruno" 100 <> asks "q")
            fmap (\b -> (has "dora" b, fund b)) (new "anna" (PaySharing "q") uneven') `shouldBe` Right (33, 1)

        it "counts again from the question, not from the payment" $ do
            let between' = run (bought <> gives "bruno" 6000 <> asks "q" <> pays 4 "salt" [("carla", 700)])
            fmap (sharingSpent . toShare) (new "anna" (PaySharing "q") between') `shouldBe` Right [("carla", 700)]

        it "pays nothing on a question asked before the last time" $ do
            let two = run (bought <> gives "bruno" 6000 <> asks "q" <> [new "anna" (AskSharing "r"), new "anna" (PaySharing "q"), money' "anna" (Money.CastBallot "r" Assent)])
            new "anna" (PaySharing "r") two `shouldBe` Left SharedSince

        it "counts only the last answer of the admins, a no as well as a yes" $ do
            let more = gives "carla" 500 <> [new "anna" (AskSharing "r")]
                answered b = run (bought <> gives "bruno" 6000 <> asks "q" <> more <> [money' "anna" (Money.CastBallot "r" b)])
            for_ ["q", "r"] $ \q -> new "anna" (PaySharing q) (answered Dissent) `shouldSatisfy` isLeft
            new "anna" (PaySharing "q") (answered Dissent) `shouldBe` Left AnsweredSince
            new "anna" (PaySharing "q") (answered Assent) `shouldBe` Left AnsweredSince
            fmap fund (new "anna" (PaySharing "r") (answered Assent)) `shouldBe` Right 1
            -- one still open, or taken back, decides nothing
            let open = run (bought <> gives "bruno" 6000 <> asks "q" <> more)
            fmap fund (new "anna" (PaySharing "q") open) `shouldBe` Right 500
            fmap fund (new "anna" (PaySharing "q") =<< money' "anna" (Money.RenounceQuestion "r") open) `shouldBe` Right 500

        it "is asked about one thing at a time" $ do
            let voting = run (bought <> gives "bruno" 6000 <> [new "anna" (AskSharing "q")])
            new "anna" (AskSharing "r") voting `shouldBe` Left (MoneyRefused Money.AskedAlready)
            (new "anna" (AskSharing "r") =<< money' "anna" (Money.RenounceQuestion "q") voting) `shouldSatisfy` isRight

        it "does not pay who left and came back, and takes nothing off what they spent since" $ do
            let gone = applyChange (Happening{threshold = half, change = Removed "carla", before = everyone, after = groupView (filter (/= "carla") people) ["anna"] people})
                again = run (bought <> gives "bruno" 6000 <> asks "q" <> [Right . gone] <> pays 4 "salt" [("carla", 700)])
                after = new "anna" (PaySharing "q") again
            fmap (\b -> (has "dora" b, has "bruno" b, has "carla" b, fund b)) after `shouldBe` Right (3000, 2000, 0, 1000)
            fmap (sharingSpent . toShare) after `shouldBe` Right [("carla", 700)]

        it "does not pay who has left, whose part stays in the fund" $ do
            let without' = groupView (filter (/= "bruno") people) ["anna"] people
                after = rules 4 5000 half without' "anna" (PaySharing "q") ready
            fmap (\b -> (has "bruno" b, fund b)) after `shouldBe` Right (0, 2000)

        it "is asked and paid by an admin, when there is something to share" $ do
            new "bruno" (AskSharing "q") (run (bought <> gives "bruno" 6000)) `shouldBe` Left (MoneyRefused Money.SignerNotAdmin)
            new "bruno" (PaySharing "q") ready `shouldBe` Left (MoneyRefused Money.SignerNotAdmin)
            new "anna" (AskSharing "q") (run bought) `shouldBe` Left (MoneyRefused Money.NothingToShare)
            new "anna" (AskSharing "q") (run (listed <> gives "bruno" 6000)) `shouldBe` Left (MoneyRefused Money.NothingToShare)
            new "anna" (AskSharing "q") ready `shouldBe` Left (MoneyRefused Money.QuestionIdUsed)

        it "takes the place of the equal shares, which older rules keep" $ do
            let given = run (bought <> gives "bruno" 6000)
            for_ [2, 3] $ \n -> with n 1000 "anna" (AskSharing "q") given `shouldBe` Left NoSharingYet
            money' "anna" (Money.AskBound "q" (Money.EqualShare 10)) given `shouldBe` Left NoMoreTaken
            money' "anna" (Money.ShareOut 10) given `shouldBe` Left NoMoreTaken

    describe "a pledge that is the most a member pays" $ do
        let by judge t who e = judge t half everyone who e
            new = by applyWithRest 1000
            money' who = new who . OfMoney
            has who b = Money.balance who (Money.accounts (money b))
            held who b = Money.balance who (Money.cashBoxes (money b))
            pledged =
                listed
                    <> [ money' "anna" (Money.Deposit "bruno" 5000)
                       , money' "anna" (Money.Deposit "carla" 5000)
                       , new "anna" (OpenFrom "cheese" "mill" Nothing Nothing (Just 2000) Nothing)
                       , money' "bruno" (Money.MakePledge "bruno" "cheese" 1500)
                       , money' "carla" (Money.MakePledge "carla" "cheese" 2000)
                       , money' "anna" (Money.AcceptPledge "bruno" "cheese")
                       , money' "anna" (Money.AcceptPledge "carla" "cheese")
                       ]
            voted =
                [ money' "anna" (Money.AskBound "q" (Money.ClosePermission "cheese"))
                , money' "anna" (Money.CastBallot "q" Assent)
                , money' "anna" (Money.GrantPermission "cheese")
                ]
            ready = run (pledged <> voted)
            close spent = by applyWithRest 5000 "anna" (Settle "cheese" spent)
            change t who v = by applyWithRest t who (OfMoney (Money.CorrectPledge "bruno" "cheese" v))

        it "gives back what was not spent when the purchase is closed" $ do
            let after = close [("bruno", 1340), ("carla", 2000)] ready
            fmap (\b -> (has "bruno" b, has "carla" b, held "anna" b)) after `shouldBe` Right (3660, 3000, 6660)
            fmap (Money.purchases . money) after `shouldBe` Right []
            fmap (Money.conserved . money) after `shouldBe` Right True
            -- nothing came for carla
            fmap (\b -> (has "carla" b, held "anna" b)) (close [("carla", 0), ("bruno", 1500)] ready) `shouldBe` Right (5000, 8500)

        it "takes a figure for each, none above the pledge and none below zero" $ do
            close [("bruno", 1501), ("carla", 2000)] ready `shouldBe` Left MoreThanPledged
            close [("bruno", -1), ("carla", 2000)] ready `shouldBe` Left (MoneyRefused Money.AmountNegative)
            for_ [[], [("bruno", 1340)], [("bruno", 1340), ("bruno", 1340)], [("bruno", 1), ("carla", 1), ("anna", 0)]] $ \spent ->
                close spent ready `shouldBe` Left FiguresMissing
            new "anna" (OfMoney (Money.ClosePurchase "cheese")) ready `shouldBe` Left FiguresMissing
            close [("bruno", 1), ("carla", 1)] (run pledged) `shouldBe` Left (MoneyRefused Money.PurchaseNotPermitted)

        it "gives to the common fund the rest of who has left" $ do
            let without' = groupView (filter (/= "bruno") people) ["anna"] people
                after = applyWithRest 5000 half without' "anna" (Settle "cheese" [("bruno", 1340), ("carla", 2000)]) ready
            fmap (\b -> Money.commonFund (money b)) after `shouldBe` Right 160

        it "is changed only by the member, and waits for the buyer again" $ do
            for_ [1400, 1600, 0] $ \v -> change 1000 "anna" v ready `shouldBe` Left OnlyTheirOwn
            change 1000 "bruno" 1500 ready `shouldBe` Left SamePledge
            change 1000 "bruno" 6000 ready `shouldBe` Left (MoneyRefused Money.BalanceTooLow)
            change 2000 "bruno" 1600 ready `shouldBe` Left OrdersClosed
            let raised = change 1000 "bruno" 1600 ready
            fmap (has "bruno") raised `shouldBe` Right 3400
            (raised >>= close [("bruno", 1600), ("carla", 2000)]) `shouldBe` Left (MoneyRefused Money.PledgesPending)
            -- the vote stays as it was
            (raised >>= money' "anna" (Money.AcceptPledge "bruno" "cheese") >>= close [("bruno", 1590), ("carla", 2000)])
                `shouldSatisfy` isRight
            fmap (has "bruno") (change 1000 "bruno" 0 ready) `shouldBe` Right 5000

        it "takes no more what earlier programs wrote and the model never had" $ do
            for_
                [ OpenBefore "old" "mill" Nothing Nothing True
                , OpenFrom "old" "mill" Nothing Nothing Nothing Nothing
                , OfMoney (Money.DonateCash 500)
                ]
                $ \e -> do
                    new "anna" e ready `shouldBe` Left NoMoreTaken
                    by applyEvent 1000 "anna" e ready `shouldSatisfy` isRight

        it "is not there under the rules of before" $ do
            by applyEvent 1000 "anna" (Settle "cheese" [("bruno", 1340), ("carla", 2000)]) ready `shouldBe` Left NoFiguresYet
            by applyEvent 1000 "anna" (OfMoney (Money.ClosePurchase "cheese")) ready `shouldSatisfy` isRight

    describe "a price" $
        it "is to the nearest cent, a half up" $
            property $ \(NonNegative p) (Positive per) (NonNegative tax) (NonNegative q) ->
                let c = cost (Good "g" "" Gram p per tax Nothing) q
                    under = per * 10_000
                    over = q * p * (10_000 + tax)
                 in (2 * over - under < 2 * c * under) && (2 * c * under <= 2 * over + under)

    describe "what people are called" $ do
        it "is what each said last, and only of themselves" $ do
            let s = supply (run [signs everyone "anna" (CallMe "Anna"), signs everyone "bruno" (CallMe "Bruno"), signs everyone "anna" (CallMe "Annina")])
            memberNames s `shouldBe` [("bruno", "Bruno"), ("anna", "Annina")]

        it "is, for the group, what an admin said" $ do
            signs everyone "bruno" (CallGroup "Gas") (run []) `shouldBe` Left (SupplyRefused Supply.NamerNotAdmin)
            fmap (groupName . supply) (signs everyone "anna" (CallGroup "Gas") (run [])) `shouldBe` Right (Just "Gas")

    describe "how people are reached" $ do
        let phone = Contact "phone" "1"
            mail = Contact "email" "a@example.org"
            asked = [signs everyone "bruno" (ReachMe [phone]), signs everyone "dora" (ReachMe [phone, mail])]
        it "is what each said last, and only of themselves" $ do
            contactsOf "dora" (supply (run asked)) `shouldBe` [phone, mail]
            memberContacts (supply (run (asked <> [signs everyone "dora" (ReachMe [mail])]))) `shouldBe` [("bruno", [phone]), ("dora", [mail])]
        it "can be taken away, and goes with who leaves" $ do
            memberContacts (supply (run (asked <> [signs everyone "dora" (ReachMe [])]))) `shouldBe` [("bruno", [phone])]
            memberContacts (without "bruno" (supply (run asked))) `shouldBe` [("dora", [phone, mail])]
        it "says what it is, and something" $
            for_ [Contact "" "1", Contact "phone" ""] $ \c ->
                signs everyone "bruno" (ReachMe [mail, c]) (run []) `shouldBe` Left (SupplyRefused Supply.ContactEmpty)

    describe "what is said of a purchase" $ do
        let once = opened "anna" "bread" "mill" Nothing Nothing False Nothing Nothing noSupply
            over' = settle (const False) (Just "bread") once
            again = opened "anna" "bread" "mill" Nothing Nothing False Nothing Nothing over'
            says n = Supply.step everyone "bruno" (Say (AboutPurchase "bread" n) "Hello")
        it "is said while it is open and when it is over" $
            for_ [once, over', again] $ \s ->
                (map statementAbout . statements <$> says 1 s) `shouldBe` Right [AboutPurchase "bread" 1]
        it "stays with that one when the name is used again" $ do
            says 2 over' `shouldBe` Left Supply.NothingToTalkAbout
            (map statementAbout . statements <$> says 2 again) `shouldBe` Right [AboutPurchase "bread" 2]
        it "is of a purchase that was opened" $
            for_ [(0, once), (1, noSupply), (3, again)] $ \(n, s) ->
                says n s `shouldBe` Left Supply.NothingToTalkAbout

    describe "the wire form" $ do
        it "takes a list of six hundred goods, and none too large for a server once locked" $ do
            let written size = encodeBuyingEvent (OfSupply (AddOffer "o" "mill" Nothing Nothing (T.replicate 2000 "\1") noTerms (listOf600 size)))
                -- locked it is written in base64, with what else is signed
                locked v = LB.length (encode v) * 4 `div` 3 + 2048
                (taken, refused) = partition (isRight . decodeBuyingEvent) (map written [0 .. 200])
            length (listOf600 100) `shouldBe` 600
            decodeBuyingEvent (written 100) `shouldSatisfy` isRight
            refused `shouldSatisfy` (not . null)
            maximum (map locked taken) `shouldSatisfy` (< 262_144)
        it "is read back as it was written" $
            withMaxSuccess 500 $
                forAll genEvent $
                    \e -> decodeBuyingEvent (encodeBuyingEvent e) === Right e

        it "has no field nobody reads" $
            forAll genEvent $ \e -> case encodeBuyingEvent e of
                Object o -> isLeft (decodeBuyingEvent (Object (KeyMap.insert "more" "x" o)))
                _ -> False

        describe "as a draft for somebody to sign" $ do
            let inWords v = decodeUtf8 (LB.toStrict (encode v))
            it "is read back as it was written" $
                forAll (listOf genEvent) $ \es ->
                    let draft = Draft (Just "group") (Just "bruno") (map (App . encodeBuyingEvent) es)
                     in readDraft (inWords (encodeDraft draft)) === Right draft
            it "is found among the words of who wrote it, alone or with its steps" $
                forAll genEvent $ \e ->
                    let action = encodeBuyingEvent e
                     in readDraft ("Here it is:\n```json\n" <> inWords action <> "\n```\nLook at it first.") === Right (Draft Nothing Nothing [App action])
            it "takes no field it does not know, and nothing that is not an action"
                $ for_
                    [ object ["steps" .= ([] :: [Value]), "signature" .= ("x" :: Text)]
                    , object ["steps" .= [object ["t" .= ("nonsense" :: Text)]]]
                    , object ["t" .= ("nonsense" :: Text)]
                    ]
                $ \v -> readDraft (inWords v) `shouldSatisfy` isLeft
            it "takes no words without one" $
                for_ ["", "Two packs, then.", "}{"] $
                    \t -> readDraft t `shouldSatisfy` isLeft

        it "takes no name with spaces around it, no name of two lines and no text without end" $
            for_ [" mill", "mill ", "mi\nll", T.replicate 81 "a"] $ \n ->
                decodeBuyingEvent (object ["t" .= ("proposeProducer" :: Text), "producer" .= n, "about" .= ("" :: Text)])
                    `shouldSatisfy` isLeft

        it "takes no last day before the first" $
            for_ [("2027-01-10", "2027-01-10", True), ("2027-01-10", "2027-01-09", False)] $ \(a, b, ok) ->
                isLeft (decodeBuyingEvent (encodeBuyingEvent (OfSupply (AddOffer "o" "mill" (Just a) (Just b) "" noTerms [flour]))))
                    `shouldBe` not ok

        it "takes days only" $
            for_ [("2026-12-31", True), ("2026-13-01", False), ("2027-02-31", False), ("2028-02-29", True), ("31/12/2026", False), ("tomorrow", False)] $ \(d, ok) ->
                isLeft (decodeBuyingEvent (encodeBuyingEvent (OfSupply (AddOffer "o" "mill" (Just d) Nothing "" noTerms [flour]))))
                    `shouldBe` not ok

genEvent :: Gen Reactivegas.Buying.Event
genEvent =
    oneof
        [ do
            -- only a purchase opened by an earlier program has no last day, and
            -- it says nothing of the arrival either
            closes <- perhaps amount
            OpenFrom <$> word <*> word <*> perhaps word <*> perhaps word <*> pure closes <*> maybe (pure Nothing) (const (perhaps (pure "2026-02-03"))) closes
        , CloseOn <$> word <*> amount
        , Settle <$> word <*> listOf ((,) <$> word <*> amount)
        , do
            offer <- perhaps word
            -- orders pledge only where there is an offer
            OpenBefore <$> word <*> word <*> pure offer <*> perhaps word <*> elements (False : [True | isJust offer])
        , OfProducer
            <$> oneof
                [ Producers.Introduce <$> amount <*> record
                , Producers.Think <$> word <*> perhaps ((,) <$> elements [True, False] <*> word)
                , Producers.ProposeRecord <$> word <*> record
                , Producers.VoteRecord <$> word <*> elements [Assent, Dissent]
                , Producers.WithdrawRecord <$> word
                , Producers.TakeOff <$> word
                ]
        , pure (OfMoney (Money.Donate 5))
        , pure (OfMoney (Money.DonateCash 5))
        , OfSupply
            <$> oneof
                [ ProposeProducer <$> word <*> word
                , ProposeChange <$> word
                , VoteProducer <$> word <*> elements [Assent, Dissent]
                , WithdrawProposal <$> word
                , Say <$> oneof [pure AboutGroup, AboutProducer <$> word, AboutOffer <$> word, AboutRequest <$> word, AboutPurchase <$> word <*> amount] <*> word
                , ReachMe <$> (choose (0, 20) >>= \n -> vectorOf n (Contact <$> word <*> word))
                , AddOffer <$> word <*> word <*> perhaps (pure "2026-01-02") <*> perhaps (pure "2026-02-03") <*> word <*> terms <*> listOf good
                , AskFor <$> word <*> word <*> perhaps word <*> word <*> wish
                , JoinRequest <$> word <*> wish
                , LeaveRequest <$> word
                , TakeBackRequest <$> word
                , ArriveOn <$> word <*> perhaps (pure "2026-02-03")
                , PlaceOrder <$> word <*> listOf line
                , StopOrders <$> word
                , TakeOrders <$> word
                , CallMe <$> word
                , CallGroup <$> word
                ]
        ]
  where
    record = Producers.Record <$> word <*> word <*> (choose (0, 20) >>= \n -> vectorOf n (Producers.Entry <$> word <*> word))
    word = elements ["mill", "olio d'oliva", "però", "a b"]
    perhaps g = oneof [pure Nothing, Just <$> g]
    amount = choose (0, 1_000_000)
    terms = Terms <$> perhaps amount <*> perhaps amount <*> perhaps amount <*> perhaps amount
    good = Good <$> word <*> word <*> elements [minBound .. maxBound] <*> amount <*> amount <*> amount <*> perhaps amount
    line = Line <$> word <*> amount
    wish = Wish <$> word <*> listOf line

-- | Six hundred goods, each with a title so long.
listOf600 :: Int -> [Good]
listOf600 size =
    [ flour{goodCode = "good-" <> T.pack (show n), goodTitle = T.replicate size "à"}
    | n <- [1 .. 600 :: Int]
    ]

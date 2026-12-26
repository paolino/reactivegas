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
import Data.Either (isLeft, isRight)
import Data.Foldable (for_)
import Data.List (find, foldl', partition)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (Change (..), Happening (..))
import KelGroups.GroupView (GroupView, groupView)
import KelGroups.Vote.Types (Ballot (..), Threshold)
import Reactivegas.Buying (Buying (..), Event (..), Refusal (..), applyChange, applyEvent, nothingYet)
import Reactivegas.Money qualified as Money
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
signs view who = applyEvent half view who . OfSupply

opens :: Text -> Text -> Maybe Name -> Maybe Name -> Buying -> Either Refusal Buying
opens who c offer request = applyEvent half everyone who (OpenFrom c "mill" offer request)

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
            applyEvent half everyone "anna" (OfMoney (Money.OpenPurchase "bread")) (run listed) `shouldBe` Left NoProducerNamed

        it "is still for admins only" $
            opens "bruno" "bread" Nothing Nothing (run listed) `shouldBe` Left (MoneyRefused Money.SignerNotAdmin)

        it "takes a request, which is free again when the purchase is cancelled" $ do
            let asked = listed <> [signs everyone "dora" (AskFor "bread" "mill" Nothing "Who joins?" (Wish "3 kg" []))]
                taken = asked <> [opens "anna" "b1" Nothing (Just "bread")]
                free b = isNothing (requestNamed "bread" (supply b) >>= requestTaken)
            free (run taken) `shouldBe` False
            opens "anna" "b2" Nothing (Just "bread") (run taken) `shouldBe` Left (SupplyRefused Supply.RequestTaken)
            let cancelled = run (taken <> [applyEvent half everyone "anna" (OfMoney (Money.FailPurchase "b1"))])
            isJust (requestNamed "bread" (supply cancelled)) `shouldBe` True
            free cancelled `shouldBe` True
            buys (supply cancelled) `shouldBe` []

    describe "orders" $ do
        let open = listed <> [offered, opens "anna" "bread" (Just "spring") Nothing]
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
        [ OpenFrom <$> word <*> word <*> perhaps word <*> perhaps word
        , pure (OfMoney (Money.Donate 5))
        , OfSupply
            <$> oneof
                [ ProposeProducer <$> word <*> word
                , ProposeChange <$> word
                , VoteProducer <$> word <*> elements [Assent, Dissent]
                , WithdrawProposal <$> word
                , Say <$> oneof [pure AboutGroup, AboutProducer <$> word, AboutOffer <$> word, AboutRequest <$> word] <*> word
                , AddOffer <$> word <*> word <*> perhaps (pure "2026-01-02") <*> perhaps (pure "2026-02-03") <*> word <*> terms <*> listOf good
                , AskFor <$> word <*> word <*> perhaps word <*> word <*> wish
                , JoinRequest <$> word <*> wish
                , LeaveRequest <$> word
                , TakeBackRequest <$> word
                , PlaceOrder <$> word <*> listOf line
                , StopOrders <$> word
                , TakeOrders <$> word
                , CallMe <$> word
                , CallGroup <$> word
                ]
        ]
  where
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

{-# LANGUAGE NamedFieldPuns #-}

module MovementsSpec (spec) where

import Data.List (sortOn)
import Data.Maybe (fromJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRules (..))
import KelGroups.Group (Group (..), Mutation (..), Payload (Add, App, Approve, Leave, Propose), Proposal (..), Roster (..))
import KelGroups.Reading (Program (..))
import KelGroups.Vote.State (ClosureRecord (..), VoteState (..))
import KelGroups.Vote.Types (Ballot (..), Verdict (..))
import Reactivegas.Asked (Asked (..), Uneven (..), asked)
import Reactivegas.Buying (Event (OpenBefore, OpenFrom))
import Reactivegas.Buying qualified as Buying
import Reactivegas.Money
import Reactivegas.Movements
import Reactivegas.Reading
import Reactivegas.Supply (Buy (buyOrders))
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson (encodeBuyingEvent)
import ReadingSpec hiding (spec)
import Test.Hspec hiding (pending)
import Test.QuickCheck hiding (Positive)

spec :: Spec
spec = describe "what moved the money" $ do
    it "lists a season: paid, cancelled, a withdrawal, a donation and a departure" $ do
        let w = season
            h = historyOf anna w
        lines' (idOf bruno) h
            `shouldBe` [ (Deposited, 3000, 3000)
                       , (Pledged "oil", -2500, 500)
                       , (Withdrawn, -100, 400)
                       , (Pledged "flour", -200, 200)
                       , (PurchaseCancelled "flour" ByBuyer, 200, 400)
                       ]
        lines' (idOf carla) h
            `shouldBe` [ (Deposited, 1000, 1000)
                       , (Deposited, 700, 1700)
                       , (Donated, -700, 1000)
                       , (AccountToFund (idOf carla) RemovedFromGroup, -1000, 0)
                       ]
        lines' commonFundKey h
            `shouldBe` [ (Donated, 700, 700)
                       , (AccountToFund (idOf carla) RemovedFromGroup, 1000, 1700)
                       ]
        [(overPurchase o, boughtBy o, shares o, outcome o) | o <- over h]
            `shouldBe` [ ("oil", idOf anna, [Pledge (idOf bruno) 2500], Paid)
                       , ("flour", idOf anna, [Pledge (idOf bruno) 200], Cancelled ByBuyer)
                       ]

    it "lists what moved the cash each admin holds, a handover too" $ do
        let two = decided anna (Grant (idOf bruno)) four
            h = historyOf anna (signs bruno (TransferCash (idOf anna) 400) (signs anna (Deposit (idOf carla) 1000) two))
        held (idOf anna) h `shouldBe` [(Deposited, 1000, 1000), (Handed (idOf anna), -400, 600)]
        held (idOf bruno) h `shouldBe` [(Handed (idOf anna), 400, 400)]
        map (\(c, _, _) -> c) (lines' (idOf anna) h) `shouldBe` []
        [c | (c, _, _) <- held (idOf anna) (historyOf anna season), c == RestBack "oil"] `shouldBe` [RestBack "oil"]

    it "gives each consequence of an admin leaving its own cause" $ do
        let h = historyOf anna departed
            gone = idOf bruno
        lines' (idOf carla) h
            `shouldBe` [ (Deposited, 1000, 1000)
                       , (Pledged "salt", -300, 700)
                       , (PurchaseCancelled "salt" (BuyerGone LeftGroup), 300, 1000)
                       ]
        lines' commonFundKey h
            `shouldBe` [ (CashTaken gone LeftGroup, -1000, -1000)
                       , (AccountToFund gone LeftGroup, 50, -950)
                       ]
        [(overPurchase o, outcome o) | o <- over h]
            `shouldBe` [("salt", Cancelled (BuyerGone LeftGroup))]

    it "dates what took effect with nobody signing at the instant it did" $ do
        -- with a second admin who is not heard from, a removal waits
        let two = decided anna (Grant (idOf bruno)) four
            silent = later 90000 (signs anna (Deposit (idOf carla) 1000) two)
            waitingOne = decided anna (Remove (idOf carla)) silent
            due' = [d | Proposal{due = Just d} <- proposals (latest (right (sees anna waitingOne)))]
            past = later 100000 waitingOne
            gone w =
                [ (movedAt m, movedBy m)
                | m <- movements (historyOf anna w)
                , cause m == AccountToFund (idOf carla) RemovedFromGroup
                ]
        length due' `shouldBe` 1
        gone waitingOne `shouldBe` []
        gone past `shouldBe` map (,Nothing) due'
        -- and the same once somebody has signed after it
        gone (signs anna (Deposit (idOf bruno) 1) past) `shouldBe` gone past

    it "knows which accepted pledges are not what the order comes to" $ do
        let bread = [Supply.Line "bread" 2]
            orders ls = arranges bruno (Supply.PlaceOrder "oil" ls)
            changed' w =
                let seen = right (sees anna w)
                 in [ (purchaseId p, unevenMember u, unevenCost u, unevenPledged u)
                    | p <- purchases (money seen)
                    , Just a <- [asked (fixed (history seen)) (supply seen) p]
                    , u <- uneven a
                    ]
            covers w = let seen = right (sees anna w) in [covered a | p <- purchases (money seen), Just a <- [asked (fixed (history seen)) (supply seen) p]]
            pledged = signs bruno (MakePledge (idOf bruno) "oil" 200) (orders bread offered)
            taken = signs anna (AcceptPledge (idOf bruno) "oil") pledged
            fewer = orders [Supply.Line "bread" 1] taken
            nothing = orders [] fewer
            is cost pledge = [("oil", idOf bruno, cost, pledge)]
            correct v = signs anna (CorrectPledge (idOf bruno) "oil" v)
            again = put anna (App (encodeBuyingEvent (OpenBefore "oil" "mill" (Just "loaves") Nothing False)))
        changed' (orders [Supply.Line "bread" 3] pledged) `shouldBe` []
        covers pledged `shouldBe` [[]]
        changed' taken `shouldBe` []
        covers taken `shouldBe` [[idOf bruno]]
        changed' (orders bread taken) `shouldBe` []
        changed' fewer `shouldBe` is 100 200
        covers fewer `shouldBe` [[idOf bruno]]
        changed' nothing `shouldBe` is 0 200
        covers nothing `shouldBe` [[]]
        -- also when the order changed before the pledge was accepted, or the
        -- pledge never was what it comes to
        let accepts = signs anna (AcceptPledge (idOf bruno) "oil")
            less = accepts (signs bruno (MakePledge (idOf bruno) "oil" 150) (orders bread offered))
        changed' (accepts (orders [] pledged)) `shouldBe` is 0 200
        changed' less `shouldBe` is 200 150
        covers less `shouldBe` [[]]
        -- the buyer puts it right, or sets the amount for that order
        changed' (correct 0 nothing) `shouldBe` []
        changed' (correct 150 fewer) `shouldBe` []
        changed' (correct 0 less) `shouldBe` []
        covers (correct 0 less) `shouldBe` [[]]
        -- but not to less than the order: that is never asked for
        changed' (correct 150 less) `shouldBe` is 200 150
        covers (correct 150 less) `shouldBe` [[]]
        -- until the order is another one
        changed' (orders [Supply.Line "bread" 3] (correct 250 less)) `shouldBe` is 300 250
        changed' (orders bread (correct 250 less)) `shouldBe` []
        -- and nothing of it is left for another purchase by the same name
        fixed (historyOf anna (again (signs anna (FailPurchase "oil") (correct 150 less)))) `shouldBe` []
        [wasFixed o | o <- over (historyOf anna (signs anna (FailPurchase "oil") (correct 150 less)))] `shouldBe` [[idOf bruno]]
        -- what each one took stays readable
        [(buyOrders b, outcome o) | o <- over (historyOf bruno (signs anna (FailPurchase "oil") fewer)), Just b <- [wasOf o]]
            `shouldBe` [([(idOf bruno, [Supply.Line "bread" 1])], Cancelled ByBuyer)]

    it "says who takes what by what was pledged, not by what it came to" $ do
        let past spent =
                Over
                    { overPurchase = "oil"
                    , boughtBy = idOf anna
                    , shares = [Pledge (idOf bruno) spent]
                    , hadPledged = [Pledge (idOf bruno) 200]
                    , overAt = 0
                    , overBy = Nothing
                    , outcome = Paid
                    , toFund = []
                    , wasOf = listToMaybe (Supply.buys (supply ordered))
                    , wasFixed = []
                    , overNth = 1
                    }
            ordered = right (sees anna (arranges bruno (Supply.PlaceOrder "oil" [Supply.Line "bread" 2]) offered))
        map (received (supply ordered) . past) [200, 130, 1] `shouldBe` replicate 3 [idOf bruno]
        -- nothing came for him
        received (supply ordered) (past 0) `shouldBe` []

    it "tells an order as the pledge it is" $ do
        let orders n = arranges bruno (Supply.PlaceOrder "oil" [Supply.Line "bread" n | n > 0])
            took w = [(cause m, a, b) | m <- movements (historyOf anna w), a : _ <- [[amount l | l <- entries m]], b <- [movedBy m]]
            accepts = signs anna (AcceptPledge (idOf bruno) "oil")
            out = signs anna (CorrectPledge (idOf bruno) "oil" 0)
            two = orders 2 ordering
            by = Just (idOf bruno)
            paid = (Deposited, 3000, Just (idOf anna))
        took two `shouldBe` [paid, (Pledged "oil", -200, by)]
        took (orders 3 (accepts two)) `shouldBe` [paid, (Pledged "oil", -200, by), (PledgeChanged "oil", -100, by)]
        took (orders 0 two) `shouldBe` [paid, (Pledged "oil", -200, by), (PledgeChanged "oil", 200, by)]
        took (out (accepts two)) `shouldBe` [paid, (Pledged "oil", -200, by), (PledgeChanged "oil", 200, Just (idOf anna))]
        -- nothing is ever to put right
        let seen = right (sees anna (accepts (orders 3 (accepts two))))
        [a | p <- purchases (money seen), Just a <- [asked (fixed (history seen)) (supply seen) p]] `shouldBe` [Asked{covered = [idOf bruno], uneven = []}]

    it "says how the latest vote on each producer ended" $ do
        let says p b = arranges p (Supply.VoteProducer "oven" b)
            ended name w =
                [ (endedListed e, endedCarried e, endedYes e, endedNo e)
                | e <- endings (historyOf anna w)
                , endedOn e == name
                ]
            oven = ended "oven"
        -- proposed while Anna was alone, proposing decided
        ended "mill" together `shouldBe` [(True, True, 1, 0)]
        let open = arranges anna (Supply.ProposeProducer "oven" "") together
            listed = says bruno Assent open
        oven open `shouldBe` []
        oven listed `shouldBe` [(True, True, 2, 0)]
        oven (says bruno Dissent open) `shouldBe` [(False, False, 1, 1)]
        -- another vote on it forgets the last one
        let again = arranges bruno (Supply.ProposeChange "oven") listed
        oven again `shouldBe` []
        oven (says anna Dissent again) `shouldBe` [(True, False, 1, 1)]
        oven (says anna Assent again) `shouldBe` [(False, True, 2, 0)]
        -- a withdrawn one says nothing
        oven (arranges bruno (Supply.WithdrawProposal "oven") again) `shouldBe` []
        -- who is left decides, when the other is removed
        oven (decided anna (Remove (idOf bruno)) open)
            `shouldBe` [(True, True, 1, 0)]

    it "counts a vote a departure closed as the rules did, without who left" $ do
        let says p b = arranges p (Supply.VoteProducer "oven" b)
            open = arranges anna (Supply.ProposeProducer "oven" "") four
            split = says carla Dissent (says bruno Assent open)
            ended w =
                [ (endedCarried e, endedYes e, endedNo e)
                | e <- endings (historyOf anna w)
                , endedOn e == "oven"
                ]
        ended split `shouldBe` []
        ended (decided anna (Remove (idOf carla)) split) `shouldBe` [(True, 2, 0)]

    it "has nothing for what did not count" $ do
        let honest = signs anna (Deposit (idOf bruno) 700) together
            anything = (fromJust (version buyingProgram 2)){appJudge = \_ _ _ _ _ money' -> Right money'}
            altered = cheats bruno buyingProgram{version = const (Just anything)} honest
        length (notCounted (right (sees anna altered))) `shouldBe` 1
        movements (historyOf anna altered) `shouldBe` movements (historyOf anna honest)

    it "is the same to who reads a long history in pieces" $
        withMaxSuccess 12 $
            forAllBlind genWorld $ \w ->
                forAllBlind (elements everybody) $ \p ->
                    forAll (chooseInt (1, 30)) $ \size ->
                        either (const ()) (const ()) (seesCutAt (const []) (const [size]) False Set.empty p w) === ()

    it "adds up to the balances, for every account and whoever reads" $
        withMaxSuccess 40 $
            forAllBlind genWorld $ \w ->
                let seen = right (sees anna w)
                    h = history seen
                    m = money seen
                    keys = commonFundKey : map idOf everybody
                    causes = map cause (movements h)
                 in cover 40 (any isPledge causes) "a pledge" $
                        cover 10 (any ((== Paid) . outcome) (over h)) "a purchase paid" $
                            cover 10 (any ((/= Paid) . outcome) (over h)) "a purchase cancelled" $
                                cover 5 (any isDeparture causes) "a departure" $
                                    conjoin
                                        [ replayed h === m
                                        , conjoin
                                            [ counterexample (T.unpack k) $
                                                sum [a | (_, a, _) <- lines' k h] === balance k (accounts m)
                                                    .&&. running (lines' k h)
                                            | k <- keys
                                            ]
                                        , conjoin
                                            [ counterexample ("the cash of " <> T.unpack k) $
                                                sum [a | (_, a, _) <- held k h] === balance k (cashBoxes m)
                                                    .&&. running (held k h)
                                            | k <- keys
                                            ]
                                        , conjoin
                                            [ history (right (sees p w)) === h
                                            | p <- everybody
                                            , idOf p `elem` members (groupRoster (latest seen))
                                            ]
                                        ]
  where
    running ls =
        [left | (_, _, left) <- ls] === drop 1 (scanl (+) 0 [a | (_, a, _) <- ls])
    isPledge = \case Pledged _ -> True; _ -> False
    isDeparture = \case
        AccountToFund _ _ -> True
        CashTaken _ _ -> True
        _ -> False

lines' :: Text -> History -> [(Cause, Integer, Integer)]
lines' = linesIn entries

-- | What moved the cash this admin holds.
held :: Text -> History -> [(Cause, Integer, Integer)]
held = linesIn boxes

linesIn :: (Movement -> [Line]) -> Text -> History -> [(Cause, Integer, Integer)]
linesIn of' k h =
    [ (cause m, amount l, balanceAfter l)
    | m <- movements h
    , l <- of' m
    , account l == k
    ]

historyOf :: Person -> World -> History
historyOf p = history . right . sees p

carla, dora :: Person
carla = person 3 "cc" (joining anna)
dora = person 4 "dd" (joining anna)

everybody :: [Person]
everybody = [anna, bruno, carla, dora]

-- | Anna's group with all four in it.
four :: World
four = foldl (\w p -> put anna (Add (idOf p)) w) (with [carla, dora] together) [carla, dora]

-- | A purchase paid, one cancelled, a withdrawal, a donation and a departure.
season :: World
season =
    decided anna (Remove (idOf carla))
        . signs anna (FailPurchase "flour")
        . signs anna (AcceptPledge (idOf bruno) "flour")
        . signs bruno (MakePledge (idOf bruno) "flour" 200)
        . signs anna (OpenPurchase "flour")
        . signs anna (Withdraw (idOf bruno) 100)
        . signs carla (Donate 700)
        . signs anna (Deposit (idOf carla) 700)
        . signs anna (ClosePurchase "oil")
        . signs anna (GrantPermission "oil")
        . signs anna (CastBallot "q1" Assent)
        . signs anna (AskBound "q1" (ClosePermission "oil"))
        . signs anna (AcceptPledge (idOf bruno) "oil")
        . signs bruno (MakePledge (idOf bruno) "oil" 2500)
        . signs anna (OpenPurchase "oil")
        . signs anna (Deposit (idOf carla) 1000)
        $ signs anna (Deposit (idOf bruno) 3000) four

{- | A purchase by an offer as earlier programs opened it, with Bruno able to
pay for it.
-}
offered :: World
offered = byOffer (OpenBefore "oil" "mill" (Just "loaves") Nothing False)

-- | The same, where ordering is pledging.
ordering :: World
ordering = byOffer (OpenFrom "oil" "mill" (Just "loaves") Nothing Nothing Nothing)

byOffer :: Buying.Event -> World
byOffer opening =
    signs anna (Deposit (idOf bruno) 3000)
        . put anna (App (encodeBuyingEvent opening))
        $ arranges
            anna
            (Supply.AddOffer "loaves" "mill" Nothing Nothing "" Supply.noTerms [Supply.Good "bread" "Bread" Supply.Piece 100 1 0 Nothing])
            four

{- | Bruno, an admin who holds cash and has a purchase open, leaves; what was
on their own account goes to the common fund.
-}
departed :: World
departed =
    put bruno Leave
        . signs carla (MakePledge (idOf carla) "salt" 300)
        . signs bruno (OpenPurchase "salt")
        . signs anna (Deposit (idOf bruno) 50)
        . signs bruno (Deposit (idOf carla) 1000)
        $ decided anna (Grant (idOf bruno)) four

-- | Proposed and approved by the only admin.
decided :: Person -> Mutation -> World -> World
decided p mutation w = put p (Approve (proposalId q)) proposed
  where
    proposed = put p (Propose mutation) w
    q = last (proposals (latest (right (sees p proposed))))

{- | Histories with all that can move money, among members who come and go.
What an honest program refuses, or a server would, is left out.
-}
genWorld :: Gen World
genWorld = do
    n <- chooseInt (15, 45)
    go n (decided anna (Grant (idOf bruno)) four)
  where
    go 0 w = pure w
    go n w = step w >>= go (n - 1 :: Int)

step :: World -> Gen World
step w =
    frequency
        [ (30, (`tried` w) <$> elements (plausible seen))
        , (4, (`tried` w) <$> elements (membership seen))
        , (10, (`tried` w) <$> elements (opening <> pledges seen))
        , (6, paying <$> elements (Nothing : map Just (purchases (money seen))))
        , (1, pure (later 90000 w))
        ]
  where
    seen = right (seesOnce Set.empty anna w)
    opening = [(anna, signed (OpenPurchase c)) | c <- ["oil", "flour"]]
    pledges Seen{money = m} =
        [ (p, signed (MakePledge (idOf p) c 120))
        | p <- everybody
        , Purchase{purchaseId = c} <- purchases m
        ]
    paying = maybe w settle
    -- its buyer accepts what waits and asks, everybody votes yes, and it is paid
    settle Purchase{purchaseId = c, referente, pending} =
        case [p | p <- everybody, idOf p == referente] of
            buyer : _ ->
                foldl (flip tried) w $
                    [(buyer, signed (AcceptPledge u c)) | Pledge u _ <- pending]
                        <> [(buyer, signed (AskBound q (ClosePermission c)))]
                        <> [(p, signed (CastBallot q Assent)) | p <- everybody]
                        <> [(buyer, signed (GrantPermission c)), (buyer, signed (ClosePurchase c))]
            [] -> w
      where
        q = "pay-" <> T.pack (show (length (movements (history seen))))
    signed = App . written

-- | The world after this is signed, unless it is refused.
tried :: (Person, Payload) -> World -> World
tried (who, payload) w = case anchorOf' who payload w of
    Left _ -> w
    Right anchor ->
        let w' = record who anchor w
         in if either (const False) (const True) (seesOnce Set.empty anna w') then w' else w

plausible :: Seen -> [(Person, Payload)]
plausible Seen{money = m, latest = g} =
    [ (p, App (written e))
    | p <- everybody
    , idOf p `elem` members (groupRoster g)
    , e <- events p
    ]
  where
    ids = sortOn id (members (groupRoster g))
    events p
        | idOf p `elem` admins (groupRoster g) =
            [Deposit u 500 | u <- ids, u /= idOf p]
                <> [Withdraw u 100 | u <- ids, u /= idOf p]
                <> [ShareOut 10, AskBound (free "s") (EqualShare 10)]
                <> [OpenPurchase c | c <- ["oil", "flour"]]
                <> concatMap (buying p) (purchases m)
                <> [CastBallot q b | (q, _) <- openQuestions (votes m), b <- [Assent, Assent, Dissent]]
                <> pledging p
        | otherwise = pledging p
    pledging p =
        Donate 90
            : [MakePledge (idOf p) c 120 | Purchase{purchaseId = c} <- purchases m]
                <> [CorrectPledge (idOf p) c v | Purchase{purchaseId = c} <- purchases m, v <- [0, 70]]
    buying p Purchase{purchaseId = c, referente, permitted, accepted, pending}
        | referente /= idOf p = []
        | otherwise =
            [AcceptPledge u c | Pledge u _ <- pending]
                <> [AcceptPledge u c | Pledge u _ <- pending]
                <> [RefusePledge u c | Pledge u _ <- pending]
                <> [CorrectPledge u c 60 | Pledge u _ <- accepted]
                <> [AskBound (free c) (ClosePermission c), FailPurchase c]
                <> [ spending v
                   | Authorization _ (ClosePermission c') v <- authorizations m
                   , c' == c
                   ]
                <> [ClosePurchase c | permitted]
      where
        spending = \case
            Positive -> GrantPermission c
            _ -> DenyPermission c
    free stem =
        case [ q
             | n <- [1 :: Int ..]
             , let q = stem <> T.pack (show n)
             , q `notElem` map fst (openQuestions (votes m))
             , q `notElem` map closureQuestionId (closed (votes m))
             ] of
            q : _ -> q
            [] -> stem

membership :: Seen -> [(Person, Payload)]
membership Seen{latest = g} =
    [(p, Leave) | p <- others, idOf p `elem` members roster]
        <> [ (p, Propose change)
           | p <- everybody
           , idOf p `elem` admins roster
           , q <- others
           , change <- [Remove (idOf q), Grant (idOf q), Revoke (idOf q)]
           ]
        <> [ (p, Approve (proposalId q))
           | p <- everybody
           , idOf p `elem` admins roster
           , q <- proposals g
           ]
        <> [(anna, Add (idOf p)) | p <- others, idOf p `notElem` members roster]
  where
    roster = groupRoster g
    others = drop 1 everybody

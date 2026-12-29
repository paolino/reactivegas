module MoneySpec (spec) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Either (fromRight, isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Text (Text, pack)
import KelGroups.App (
    AppRefusal (..),
    AppRules (..),
    Change (..),
    Happening (..),
 )
import KelGroups.GroupView (GroupView, groupView)
import KelGroups.Vote.State (ClosureRecord (..), VoteState (..))
import KelGroups.Vote.Types (Ballot (..), QuestionKind (..), Threshold, Verdict (..))
import Reactivegas.Json (decodeEvent, encodeEvent, largestAmount)
import Reactivegas.Money
import Reactivegas.Rules (moneyRules)
import Test.Hspec hiding (pending)
import Test.QuickCheck hiding (Positive)

-- | More than half of the admins.
moreThanHalf :: Threshold
moreThanHalf n = n `div` 2 + 1

-- | At least half of the admins; nobody at all is enough of none.
half :: Threshold
half n = (n + 1) `div` 2

anna, bruno, carla, dora, elio :: Text
anna = "anna"
bruno = "bruno"
carla = "carla"
dora = "dora"
elio = "elio"

everyone :: [Text]
everyone = [anna, bruno, carla, dora, elio]

-- | Anna, Bruno and Carla are admins; the given ones are silent.
withSilent :: [Text] -> GroupView
withSilent = viewOf everyone [anna, bruno, carla]

allPresent :: GroupView
allPresent = withSilent []

-- | Run events in order and stop at the first refusal.
run :: GroupView -> [(Text, Event)] -> Money -> Either Refusal Money
run view evs s = foldl (\r (who, e) -> r >>= applyEvent moreThanHalf view who e) (Right s) evs

orDie :: Either Refusal Money -> Money
orDie = either (error . show) id

-- | Dora has 100, Elio 50, both paid to Anna; Bruno runs an oil purchase.
started :: Money
started =
    orDie $
        run
            allPresent
            [ (anna, Deposit dora 100)
            , (anna, Deposit elio 50)
            , (bruno, OpenPurchase "oil")
            , (dora, MakePledge dora "oil" 60)
            ]
            noMoney

asked :: Money
asked = orDie $ run allPresent [(bruno, AskBound "q" (ClosePermission "oil"))] started

-- | What the server says to an event Anna signs, on no money.
recorded :: Value -> Either AppRefusal Money
recorded event =
    appJudge moneyRules 1000 moreThanHalf allPresent anna event noMoney

spec :: Spec
spec = do
    describe "a purchase from collection to payment" $ do
        it "spends the pledged money from the cash box of who opened it" $ do
            let s =
                    orDie $
                        run
                            allPresent
                            [ (bruno, AcceptPledge dora "oil")
                            , (anna, CastBallot "q" Assent)
                            , (carla, CastBallot "q" Assent)
                            , (bruno, GrantPermission "oil")
                            , (bruno, ClosePurchase "oil")
                            ]
                            asked
            purchases s `shouldBe` []
            balance dora (accounts s) `shouldBe` 40
            balance bruno (cashBoxes s) `shouldBe` (-60)
            s `shouldSatisfy` conserved
        it "refunds everybody when the vote is no" $ do
            let s =
                    orDie $
                        run
                            allPresent
                            [ (anna, CastBallot "q" Dissent)
                            , (carla, CastBallot "q" Dissent)
                            , (anna, DenyPermission "oil")
                            ]
                            asked
            purchases s `shouldBe` []
            balance dora (accounts s) `shouldBe` 100
        it "cannot be closed without the vote" $
            run
                allPresent
                [(bruno, AcceptPledge dora "oil"), (bruno, ClosePurchase "oil")]
                asked
                `shouldBe` Left PurchaseNotPermitted

    describe "one admin alone" $ do
        it "cannot permit a purchase after a single vote of three" $
            run
                allPresent
                [(bruno, CastBallot "q" Assent), (bruno, GrantPermission "oil")]
                asked
                `shouldBe` Left NoAuthorization
        it "cannot use a question addressed to themselves" $
            run
                allPresent
                [ (bruno, AskQuestion "mine" (Permission bruno))
                , (bruno, CastBallot "mine" Assent)
                , (bruno, GrantPermission "oil")
                ]
                started
                `shouldBe` Left NoAuthorization
        it "cannot cancel somebody's purchase by asking for a vote and taking it back" $
            run
                allPresent
                [ (anna, AskBound "mine" (ClosePermission "oil"))
                , (anna, RenounceQuestion "mine")
                , (anna, DenyPermission "oil")
                ]
                started
                `shouldBe` Left NoAuthorization
        it "takes back the vote it asked for, which changes nothing else" $ do
            let taken = orDie $ run allPresent [(anna, CastBallot "q" Dissent), (bruno, RenounceQuestion "q")] asked
            purchases taken `shouldBe` purchases started
            accounts taken `shouldBe` accounts started
            answers taken `shouldBe` []
            run allPresent [(anna, RenounceQuestion "q")] asked `shouldSatisfy` isLeft
            -- the admins are asked again, and their no is one
            let refused =
                    orDie $
                        run
                            allPresent
                            [ (bruno, AskBound "again" (ClosePermission "oil"))
                            , (anna, CastBallot "again" Dissent)
                            , (carla, CastBallot "again" Dissent)
                            , (anna, DenyPermission "oil")
                            ]
                            taken
            purchases refused `shouldBe` []
            balance dora (accounts refused) `shouldBe` 100
        it "leaves an earlier no of the group as it was" $ do
            let refused = orDie $ run allPresent [(anna, CastBallot "q" Dissent), (carla, CastBallot "q" Dissent)] asked
            run
                allPresent
                [ (anna, AskBound "mine" (ClosePermission "oil"))
                , (anna, RenounceQuestion "mine")
                , (anna, DenyPermission "oil")
                ]
                refused
                `shouldSatisfy` isRight
        it "cannot cancel it because who asked for the vote has left the group" $ do
            let without = viewOf [bruno, carla, dora, elio] [bruno, carla] []
                s =
                    applyChange (Happening (Removed anna) allPresent without moreThanHalf)
                        . orDie
                        $ run allPresent [(anna, AskBound "mine" (ClosePermission "oil"))] started
            run without [(carla, DenyPermission "oil")] s `shouldBe` Left NoAuthorization
        it "cannot reuse the name of a decided question" $ do
            let decided =
                    orDie $
                        run
                            allPresent
                            [(anna, CastBallot "q" Dissent), (carla, CastBallot "q" Dissent)]
                            asked
            run allPresent [(bruno, AskBound "q" (ClosePermission "oil"))] decided
                `shouldBe` Left QuestionIdUsed

    describe "silent admins" $ do
        it "stop counting for a purchase, which passes without a new vote" $ do
            let s = orDie $ run allPresent [(bruno, CastBallot "q" Assent)] asked
                onlyBruno = withSilent [anna, carla]
            authorizations s `shouldBe` []
            map (\a -> (authorizationTarget a, authorizationVerdict a)) (authorizations (silent onlyBruno s))
                `shouldBe` [(ClosePermission "oil", Positive)]
        it "do not decide with an old vote" $ do
            let s = orDie $ run allPresent [(carla, CastBallot "q" Assent)] asked
            authorizations (silent (withSilent [anna, carla]) s)
                `shouldBe` []
        it "decide nothing when nobody is present, even if the rule asks for no votes" $
            applyChange
                (Happening (WentSilent [anna, bruno, carla]) allPresent (withSilent [anna, bruno, carla]) half)
                asked
                `shouldBe` asked
        it "do not get an old vote back by losing the role" $ do
            let quiet = withSilent [anna]
                demoted = viewOf everyone [bruno, carla] []
                s =
                    applyChange (Happening (Revoked anna) quiet demoted moreThanHalf)
                        . applyChange (Happening (WentSilent [anna]) allPresent quiet moreThanHalf)
                        . orDie
                        $ run allPresent [(anna, CastBallot "q" Assent)] asked
            authorizations (orDie (run demoted [(bruno, CastBallot "q" Assent)] s))
                `shouldBe` []
        it "can still have their cash collected" $
            run (withSilent [anna]) [(bruno, TransferCash anna 150)] started
                `shouldSatisfy` isRight

    describe "amounts" $ do
        it "move more than nothing" $
            sequence_
                [ run allPresent [(anna, moved amount)] noMoney
                    `shouldBe` Left AmountNotPositive
                | amount <- [-5, 0]
                , moved <- [Withdraw bruno, Deposit bruno, Donate]
                ]
        it "given to the common fund leave the account of who gives, and no cash box" $ do
            let given = orDie $ run allPresent [(dora, Donate 30)] started
            Map.lookup dora (accounts given) `shouldBe` Just 10
            commonFund given `shouldBe` commonFund started + 30
            cashBoxes given `shouldBe` cashBoxes started
            run allPresent [(dora, Donate 11)] given `shouldBe` Left BalanceTooLow
            -- an admin gives as everybody does: out of what they have
            run allPresent [(anna, Donate 1)] started `shouldBe` Left BalanceTooLow
        it "are not optional" $ do
            let lacking = case encodeEvent (Withdraw bruno 10) of
                    Object o -> Object (KeyMap.delete "amount" o)
                    other -> other
            either refusalClass (const "recorded") (recorded lacking)
                `shouldBe` "notAnEvent"
        it "too large to be read the same everywhere are not events" $ do
            decodeEvent (encodeEvent (Donate largestAmount)) `shouldSatisfy` isRight
            decodeEvent (encodeEvent (Donate (largestAmount + 1)))
                `shouldSatisfy` isLeft
        it "returned to the members are the ones voted" $ do
            let voted =
                    orDie $
                        run
                            allPresent
                            [ (anna, Deposit bruno 100)
                            , (bruno, Donate 100)
                            , (bruno, AskBound "s" (EqualShare 2))
                            , (anna, CastBallot "s" Assent)
                            , (carla, CastBallot "s" Assent)
                            ]
                            noMoney
            run allPresent [(bruno, ShareOut 9)] voted
                `shouldBe` Left NoAuthorization
            commonFund (orDie (run allPresent [(bruno, ShareOut 2)] voted))
                `shouldBe` 90

    describe "removing an admin" $ do
        let without who = viewOf (filter (/= who) everyone) (filter (/= who) [anna, bruno, carla])
        it "cancels their purchases and refunds the pledges" $ do
            let s =
                    applyChange (Happening (Removed bruno) allPresent (without bruno []) moreThanHalf) started
            purchases s `shouldBe` []
            balance dora (accounts s) `shouldBe` 100
        it "charges a silent admin's cash box to the common fund" $ do
            let s =
                    applyChange (Happening (Removed anna) (withSilent [anna]) (without anna []) moreThanHalf) started
            commonFund s `shouldBe` (-150)
            balance anna (cashBoxes s) `shouldBe` 0
            s `shouldSatisfy` conserved
            run (without anna []) [(carla, Withdraw dora 10)] s
                `shouldBe` Left CommonFundNegative
        it "lets a member leave while the common fund is negative" $ do
            let short =
                    applyChange (Happening (Removed anna) allPresent (without anna []) moreThanHalf) started
                s =
                    applyChange (Happening (Removed elio) (without anna []) (viewOf [bruno, carla, dora] [bruno, carla] []) moreThanHalf) short
            commonFund s `shouldBe` (-100)
            balance elio (accounts s) `shouldBe` 0

    describe "in every history" $ do
        it "the books balance and no member owes the group" $
            withMaxSuccess 2000 $
                forAll genHistory $ \moves ->
                    let states = scanl move world moves
                     in conjoin
                            [ counterexample (show s) $
                                conserved s
                                    && all (>= 0) (Map.elems (Map.delete commonFundKey (accounts s)))
                            | World _ _ _ s <- states
                            ]
        it "leaves nothing on the account of who is not a member" $
            checkCoverage $
                forAll genHistory $ \moves ->
                    let states = scanl move world moves
                        held ms s =
                            [ v
                            | p <- purchases s
                            , Pledge u v <- accepted p <> pending p
                            , u `notElem` ms
                            ]
                     in cover 5 (any (\(World ms _ _ s) -> not (null (held ms s))) states) "pledge of who is gone" $
                            conjoin
                                [ counterexample (show s) $
                                    all
                                        (\(k, v) -> k == commonFundKey || k `elem` ms || v == 0)
                                        (Map.toList (accounts s))
                                | World ms _ _ s <- states
                                ]
        it "reaches accepted pledges, votes and closed purchases" $
            checkCoverage $
                forAll genHistory $ \moves ->
                    let accepted' = [e | (e, True) <- outcomes moves]
                     in cover 80 (any isPledge accepted') "pledge" $
                            cover 25 (any isGrant accepted') "permission" $
                                cover 3 (any isClose accepted') "paid" $
                                    cover 15 (any isShare accepted') "share" True

    describe "the wire form" $
        it "reads back every event" $
            property $
                forAll genEvent $
                    \e -> decodeEvent (encodeEvent e) === Right e

-- | A signed event, a change of who is silent, or somebody leaving.
data Move = Signed Text Event | Silent [Text] | Gone Text | Demoted Text
    deriving stock (Show)

-- | Members, admins, who is silent, and the money.
data World = World [Text] [Text] [Text] Money

world :: World
world = World everyone [anna, bruno, carla] [] noMoney

viewed :: World -> GroupView
viewed (World ms as qs _) = viewOf ms as qs

move :: World -> Move -> World
move w@(World ms as qs s) = \case
    Signed who e -> World ms as qs (fromRight s (judged w who e))
    Silent quiet -> changed (WentSilent quiet) (World ms as quiet)
    Gone who
        | as /= [who] -> changed (Removed who) (World (without who ms) (without who as) (without who qs))
    Demoted who
        | who `elem` as, as /= [who] -> changed (Revoked who) (World ms (without who as) qs)
    _ -> w
  where
    without who = filter (/= who)
    changed c make =
        make (applyChange (Happening c (viewed w) (viewed (make s)) moreThanHalf) s)

judged :: World -> Text -> Event -> Either Refusal Money
judged w@(World _ _ _ s) who e = applyEvent moreThanHalf (viewed w) who e s

outcomes :: [Move] -> [(Event, Bool)]
outcomes = go world
  where
    go _ [] = []
    go st (m : ms) =
        [(e, isRight (judged st who e)) | Signed who e <- [m]]
            <> go (move st m) ms

isPledge, isGrant, isClose, isShare :: Event -> Bool
isPledge = \case MakePledge{} -> True; _ -> False
isGrant = \case GrantPermission{} -> True; _ -> False
isClose = \case ClosePurchase{} -> True; _ -> False
isShare = \case ShareOut{} -> True; _ -> False

{- | Histories that go somewhere: each step is mostly one the rules could
accept in the state reached so far, and sometimes anything at all.
-}
genHistory :: Gen [Move]
genHistory = do
    n <- chooseInt (20, 100)
    go n world
  where
    go 0 _ = pure []
    go n st = do
        m <- genMove st
        (m :) <$> go (n - 1 :: Int) (move st m)

genMove :: World -> Gen Move
genMove (World ms as _ s) =
    frequency
        [ (3, Signed <$> elements everyone <*> genEvent)
        , (1, Silent <$> sublistOf as)
        , (1, elements [Gone, Demoted] <*> elements ms)
        , (2, pure (Silent []))
        , (40, elements plausible)
        ]
  where
    voters = as
    plausible =
        [Signed a (Deposit u 50) | a <- voters, u <- ms, a /= u]
            <> [Signed u (Donate 20) | u <- ms]
            <> [ Signed a (OpenPurchase c)
               | a <- voters
               , c <- ["oil", "flour"]
               , c `notElem` map purchaseId (purchases s)
               ]
            <> concatMap onPurchase (purchases s)
            <> [ Signed a (CastBallot q b)
               | a <- voters
               , q <- map fst (openQuestions (votes s))
               , b <- [Assent, Assent, Dissent]
               ]
            <> [Signed a (AskBound (free "s") (EqualShare 1)) | a <- take 1 voters]
            <> [ Signed a (spending t v)
               | a <- voters
               , Authorization _ t v <- authorizations s
               ]
    onPurchase c =
        let name = purchaseId c
         in [Signed u (MakePledge u name 10) | u <- ms]
                <> [Signed (referente c) (AcceptPledge u name) | Pledge u _ <- pending c]
                <> [Signed (referente c) (AskBound (free name) (ClosePermission name))]
                <> [Signed (referente c) (FailPurchase name) | null (pending c)]
                <> [Signed (referente c) (RefusePledge u name) | Pledge u _ <- take 1 (pending c)]
                <> [Signed (referente c) (ClosePurchase name) | permitted c, _ <- voters]
    free stem =
        case [ q
             | n <- [1 :: Int ..]
             , let q = stem <> pack (show n)
             , q `notElem` map fst (openQuestions (votes s))
             , q `notElem` map closureQuestionId (closed (votes s))
             ] of
            q : _ -> q
            [] -> stem
    spending (ClosePermission c) Positive = GrantPermission c
    spending (ClosePermission c) _ = DenyPermission c
    spending (EqualShare w) _ = ShareOut w

genPurchase :: Gen Text
genPurchase = elements ["oil", "flour"]

genQuestion :: Gen Text
genQuestion = elements ["q1", "q2", "q3", "q4"]

genEvent :: Gen Event
genEvent =
    oneof
        [ OpenPurchase <$> genPurchase
        , GrantPermission <$> genPurchase
        , DenyPermission <$> genPurchase
        , Deposit <$> who <*> amount
        , Deposit <$> who <*> amount
        , Withdraw <$> who <*> amount
        , TransferCash <$> who <*> amount
        , Donate <$> amount
        , DonateCash <$> amount
        , ShareOut <$> chooseInteger (1, 5)
        , MakePledge <$> who <*> genPurchase <*> amount
        , AcceptPledge <$> who <*> genPurchase
        , AcceptPledge <$> who <*> genPurchase
        , RefusePledge <$> who <*> genPurchase
        , CorrectPledge <$> who <*> genPurchase <*> amount
        , ClosePurchase <$> genPurchase
        , FailPurchase <$> genPurchase
        , AskQuestion <$> genQuestion <*> kind
        , CastBallot <$> genQuestion <*> ballot
        , CastBallot <$> genQuestion <*> ballot
        , RenounceQuestion <$> genQuestion
        , AskBound <$> genQuestion <*> target
        , AskBound <$> genQuestion <*> target
        ]
  where
    who = elements everyone
    amount = chooseInteger (-5, 60)
    kind = oneof [pure Collective, Permission <$> who]
    ballot = frequency [(3, pure Assent), (1, pure Dissent)]
    target =
        frequency
            [(4, ClosePermission <$> genPurchase), (1, EqualShare <$> chooseInteger (1, 5))]

-- | Judge the open questions under a view with other silent admins.
silent :: GroupView -> Money -> Money
silent view = applyChange (Happening (WentSilent [anna]) allPresent view moreThanHalf)

-- | A view from the members, the admins and who is silent.
viewOf :: [Text] -> [Text] -> [Text] -> GroupView
viewOf ms as gone = groupView ms as (filter (`notElem` gone) ms)

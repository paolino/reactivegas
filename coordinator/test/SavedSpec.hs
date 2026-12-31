{- | What a checkpoint keeps of the application: everything, written in one way
by every program.

@test/saved/state.json@ is what the first program with checkpoints wrote of a
state that has one of everything. It is never written again: a program that
reads or writes it otherwise makes other checkpoints than the admins beside it.
-}
module SavedSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as B
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Checkpoint (canonicalJson)
import KelGroups.Vote.State (ClosureRecord (..), Question (..), VoteState (..))
import KelGroups.Vote.Types (ClosureCause (..), QuestionKind (..), Verdict (..))
import Reactivegas.Buying (Buying (..), Spending (..), nothingYet)
import Reactivegas.Money (Authorization (..), Money (..), Pledge (..), Purchase (..), Sharing (..), Target (..))
import Reactivegas.Producers (Change (..), Entry (..), Known (..), Notebook (..), Opinion (..), Record (..))
import Reactivegas.Saved (loadBuying, saveBuying)
import Reactivegas.Supply
import Test.Hspec
import Test.QuickCheck hiding (Negative, Positive)

spec :: Spec
spec = describe "what a checkpoint keeps" $ do
    it "is read back whole" $
        forAllBlind genBuying $ \s ->
            counterexample (show s) $
                loadBuying (saveBuying s) === Just s

    it "is read back whole from the bytes" $
        forAllBlind genBuying $ \s ->
            fmap loadBuying (eitherDecodeStrict (canonicalJson (saveBuying s))) === Right (Just s)

    it "is another for another state" $
        forAllBlind ((,) <$> genBuying <*> genBuying) $ \(a, b) ->
            (saveBuying a == saveBuying b) === (a == b)

    it "reads nothing that a later program added" $
        forAllBlind genBuying $ \s ->
            conjoin [isNothing (loadBuying v) | v <- withMore (saveBuying s)]

    it "is what the first program wrote" $ do
        kept <- B.readFile "test/saved/state.json"
        canonicalJson (saveBuying oneOfEach) `shouldBe` B.dropWhileEnd (== 10) kept
        either (const Nothing) loadBuying (eitherDecodeStrict kept) `shouldBe` Just oneOfEach
        loadBuying (saveBuying nothingYet) `shouldBe` Just nothingYet
        [k | (k, Nothing) <- everything oneOfEach] `shouldBe` []
        saveBuying oneOfEach `shouldSatisfy` full

-- | The same with one field more, in each object that has fields of its own.
withMore :: Value -> [Value]
withMore = \case
    v@(Object o)
        | any (`KeyMap.member` o) ["money", "producers", "last"] ->
            Object (KeyMap.insert "later" Null o)
                : [Object (KeyMap.insert k x o) | (k, y) <- KeyMap.toList o, x <- withMore y]
        | otherwise -> []
    _ -> []

-- | No list, map or text of it is empty.
full :: Value -> Bool
full = \case
    Object o -> not (KeyMap.null o) && all full o
    Array a -> all full a
    _ -> True

-- | What the kept state has to have for each type to be in it.
everything :: Buying -> [(Text, Maybe ())]
everything Buying{money, supply, notebook} =
    [ ("purchase", some (purchases money))
    , ("closed vote", some (closed (votes money)))
    , ("open vote", some (openQuestions (votes money)))
    , ("authorization", some (authorizations money))
    , ("offer", some (offers supply))
    , ("request", some (requests supply))
    , ("buy", some (buys supply))
    , ("message", some (statements supply))
    , ("contacts", some (memberContacts supply))
    , ("producer", some (written notebook))
    , ("change", some [c | Known{knownChange = Just c} <- written notebook])
    ]
  where
    some xs = if null xs then Nothing else Just ()

-- | A state that has one of everything. What is written of it is kept.
oneOfEach :: Buying
oneOfEach =
    Buying
        { money =
            Money
                (Map.fromList [("anna", 1250), ("bruno", -300)])
                (Map.fromList [("anna", 950)])
                [ Purchase "formaggio" "anna" True [Pledge "anna" 400] [Pledge "bruno" 250] False
                ]
                ( VoteState
                    [ ("permission", Question (Permission "anna") "anna" ["anna"] ["bruno"])
                    , ("fund", Question Collective "bruno" ["bruno"] ["anna"])
                    ]
                    [ ClosureRecord "over" (Question Collective "anna" ["anna"] ["bruno"]) cause how
                    | (cause, how) <-
                        [ (Positive, Tally)
                        , (Negative, FranchiseChange)
                        , (Open, ProposerDeparted)
                        , (Open, Renounced)
                        ]
                    ]
                )
                [ ("permission", ClosePermission "formaggio")
                , ("fund", EqualShare 500)
                , ("share", BySpending (Sharing 1 500 [("anna", 300), ("bruno", 200)] 1))
                ]
                [Authorization "over" (EqualShare 100) Positive]
        , supply =
            Supply
                [Producer "caseificio" "anna" True (Just (Poll "bruno" ["bruno"] ["anna"]))]
                [ Offer
                    "offerta"
                    "caseificio"
                    "anna"
                    (Just "Formaggi")
                    (Just "di montagna")
                    "ritiro sabato"
                    (Terms (Just 1000) (Just 2) (Just 500) (Just 1800000000))
                    [ Good ("g" <> T.pack (show measure)) "toma" measure 1 1200 1 (Just 20)
                    | measure <- [minBound .. maxBound]
                    ]
                ]
                [ Request
                    "richiesta"
                    "bruno"
                    "Pane"
                    (Just "integrale")
                    "ogni venerdì"
                    [("bruno", Wish "due pani" [Line "pane" 2])]
                    (Just "formaggio")
                ]
                [ Buy
                    "formaggio"
                    "caseificio"
                    "anna"
                    (Just "offerta")
                    (Just "richiesta")
                    [("anna", [Line "g" 3])]
                    True
                    False
                    (Just 1800000000)
                    (Just "sabato")
                ]
                [ Statement "anna" about "buono \"davvero\""
                | about <-
                    [ AboutGroup
                    , AboutProducer "caseificio"
                    , AboutOffer "offerta"
                    , AboutRequest "richiesta"
                    , AboutPurchase "formaggio" 1
                    ]
                ]
                ["formaggio"]
                [("anna", "Anna")]
                (Just "anna")
                ["richiesta"]
                [("anna", [Contact "telefono" "123"])]
        , spending = Spending 1700000000 (Map.fromList [("anna", 400)]) ["bruno"]
        , notebook =
            Notebook
                2
                [ Known
                    "p1"
                    (Record "Caseificio" "Toma" [Entry "Indirizzo" "via Roma"])
                    1
                    ( Just
                        ( Change
                            "c1"
                            (Record "Caseificio nuovo" "Toma" [Entry "Indirizzo" "via Milano"])
                            ["anna"]
                            ["bruno"]
                        )
                    )
                    [Opinion "bruno" True "lo conosco" 1700000000]
                ]
        }

-- ----------------------------------------------------------
-- Any state, possible or not
-- ----------------------------------------------------------

genBuying :: Gen Buying
genBuying = scale (`div` 8) $ Buying <$> genMoney <*> genSupply <*> genSpending <*> genNotebook

word :: Gen Text
word = elements ["anna", "bruno", "pane", "pere & mele", "caffè", "", "\"a\\b\"", "1"]

whole :: Gen Integer
whole = oneof [choose (-3, 300), elements [2 ^ (60 :: Int), -(2 ^ (70 :: Int))]]

mapOf :: Gen a -> Gen (Map Text a)
mapOf g = Map.fromList <$> listOf ((,) <$> word <*> g)

perhaps :: Gen a -> Gen (Maybe a)
perhaps g = oneof [pure Nothing, Just <$> g]

genSpending :: Gen Spending
genSpending = Spending <$> whole <*> mapOf whole <*> listOf word

genMoney :: Gen Money
genMoney =
    Money
        <$> mapOf whole
        <*> mapOf whole
        <*> listOf genPurchase
        <*> (VoteState <$> listOf ((,) <$> word <*> genQuestion) <*> listOf genClosure)
        <*> listOf ((,) <$> word <*> genTarget)
        <*> listOf (Authorization <$> word <*> genTarget <*> genVerdict)

genPurchase :: Gen Purchase
genPurchase = Purchase <$> word <*> word <*> arbitrary <*> pledges <*> pledges <*> arbitrary
  where
    pledges = listOf (Pledge <$> word <*> whole)

genTarget :: Gen Target
genTarget =
    oneof
        [ ClosePermission <$> word
        , EqualShare <$> whole
        , BySpending <$> (Sharing <$> whole <*> whole <*> listOf ((,) <$> word <*> whole) <*> arbitrary)
        ]

genVerdict :: Gen Verdict
genVerdict = elements [Positive, Negative, Open]

genQuestion :: Gen Question
genQuestion = Question <$> oneof [pure Collective, Permission <$> word] <*> word <*> listOf word <*> listOf word

genClosure :: Gen ClosureRecord
genClosure = ClosureRecord <$> word <*> genQuestion <*> genVerdict <*> elements [Tally, FranchiseChange, ProposerDeparted, Renounced]

genSupply :: Gen Supply
genSupply =
    Supply
        <$> listOf (Producer <$> word <*> word <*> arbitrary <*> perhaps (Poll <$> word <*> listOf word <*> listOf word))
        <*> listOf genOffer
        <*> listOf genRequest
        <*> listOf genBuy
        <*> listOf (Statement <$> word <*> genAbout <*> word)
        <*> listOf word
        <*> listOf ((,) <$> word <*> word)
        <*> perhaps word
        <*> listOf word
        <*> listOf ((,) <$> word <*> listOf (Contact <$> word <*> word))

genOffer :: Gen Offer
genOffer = Offer <$> word <*> word <*> word <*> perhaps word <*> perhaps word <*> word <*> terms <*> listOf good
  where
    terms = Terms <$> perhaps whole <*> perhaps whole <*> perhaps whole <*> perhaps whole
    good = Good <$> word <*> word <*> elements [minBound .. maxBound] <*> whole <*> whole <*> whole <*> perhaps whole

genLines :: Gen [Line]
genLines = listOf (Line <$> word <*> whole)

genRequest :: Gen Request
genRequest = Request <$> word <*> word <*> word <*> perhaps word <*> word <*> listOf ((,) <$> word <*> (Wish <$> word <*> genLines)) <*> perhaps word

genBuy :: Gen Buy
genBuy =
    Buy
        <$> word
        <*> word
        <*> word
        <*> perhaps word
        <*> perhaps word
        <*> listOf ((,) <$> word <*> genLines)
        <*> arbitrary
        <*> arbitrary
        <*> perhaps whole
        <*> perhaps word

genAbout :: Gen About
genAbout = oneof [pure AboutGroup, AboutProducer <$> word, AboutOffer <$> word, AboutRequest <$> word, AboutPurchase <$> word <*> whole]

genNotebook :: Gen Notebook
genNotebook = Notebook <$> whole <*> listOf known
  where
    known = Known <$> word <*> noted <*> whole <*> perhaps (Change <$> word <*> noted <*> listOf word <*> listOf word) <*> listOf (Opinion <$> word <*> arbitrary <*> word <*> whole)
    noted = Record <$> word <*> word <*> listOf (Entry <$> word <*> word)

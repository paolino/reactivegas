{- |
Module      : ProducersSpec
Description : What members think of a producer, and what the group writes of it
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What the Lean modules @Reactivegas.ProducersLaws@ and @Reactivegas.Opinions@
prove of the model, asked of the program on the example the model works through.
-}
module ProducersSpec (spec) where

import Data.Either (fromRight, isLeft, isRight)
import Data.List (foldl')
import Data.Maybe (fromJust, isJust)
import Data.Text (Text)
import KelGroups.App (Change (..), Happening (..))
import KelGroups.GroupView (GroupView, groupView)
import KelGroups.Vote.Types (Ballot (..), Threshold)
import Reactivegas.Buying (Buying (..), Event (..), Refusal (..), applyChange, judgeOf, nothingYet)
import Reactivegas.Buying qualified as Buying
import Reactivegas.Money qualified as Money
import Reactivegas.Producers (Entry (..), Known (..), Opinion (..), Record (..))
import Reactivegas.Producers qualified as Producers
import Reactivegas.Supply (About (..), Wish (..))
import Reactivegas.Supply qualified as Supply
import Test.Hspec hiding (after, before)
import Test.QuickCheck

people :: [Text]
people = ["anna", "bruno", "carla", "dora"]

-- | Anna and Bruno are the admins; everybody is heard from.
everyone :: GroupView
everyone = groupView people ["anna", "bruno"] people

-- | Both of two admins, as many as two thirds.
both :: Threshold
both n = (2 * n + 2) `div` 3

type Step = Buying -> Either Refusal Buying

under :: Int -> GroupView -> Text -> Buying.Event -> Step
under version view who = fromJust (judgeOf (fromIntegral version)) 1000 both view who

new, old :: Text -> Buying.Event -> Step
new = under 5 everyone
old = under 4 everyone

run :: [Step] -> Buying
run = either (error . show) id . foldl' (>>=) (Right nothingYet)

seen :: Text -> Buying -> Maybe Known
seen i b = Producers.find i (supply b) (notebook b)

-- | The older rules left the dairy on the list and the oil off it.
adopted :: [Step]
adopted =
    [ old "anna" (OfSupply (Supply.ProposeProducer "dairy" "cheese"))
    , old "bruno" (OfSupply (Supply.VoteProducer "dairy" Assent))
    , old "carla" (OfSupply (Supply.VoteProducer "dairy" Assent))
    , old "carla" (OfSupply (Supply.ProposeProducer "oil" "oil"))
    ]

baker, joke, better :: Record
baker = Record "Baker" "bread" [Entry "quality" "good"]
joke = Record "Junk" "" []
better = Record "New dairy" "cheese" [Entry "quality" "very good"]

introduce :: Integer -> Record -> Buying.Event
introduce n = OfProducer . Producers.Introduce n

think :: Text -> Bool -> Text -> Buying.Event
think i yes why = OfProducer (Producers.Think i (Just (yes, why)))

takeOff, unsay, withdraw :: Text -> Buying.Event
takeOff = OfProducer . Producers.TakeOff
unsay i = OfProducer (Producers.Think i Nothing)
withdraw = OfProducer . Producers.WithdrawRecord

vote :: Text -> Ballot -> Buying.Event
vote i = OfProducer . Producers.VoteRecord i

open :: Text -> Buying.Event
open i = OpenFrom "cheese" i Nothing Nothing (Just 2000) Nothing

refusedAs :: Supply.Refusal -> Either Refusal Buying -> Expectation
refusedAs r got = either Just (const Nothing) got `shouldBe` Just (SupplyRefused r)

gone :: Text -> [Text] -> Buying -> Buying
gone who admins' =
    applyChange Happening{threshold = both, change = Removed who, before = everyone, after = groupView left admins' left}
  where
    left = filter (/= who) people

spec :: Spec
spec = describe "what the group knows of a producer" $ do
    describe "after the older rules" $ do
        it "knows those on the list and those off it, by the name they had" $ do
            fmap knownRecord (seen "dairy" (run adopted)) `shouldBe` Just (Record "dairy" "cheese" [])
            fmap knownRecord (seen "oil" (run adopted)) `shouldBe` Just (Record "oil" "oil" [])

        it "opens a purchase from any of them, whatever is thought of it" $ do
            refusedAs Supply.ProducerNotListed (old "anna" (open "oil") (run adopted))
            new "anna" (open "oil") (run (adopted <> [new p (think "oil" False "no") | p <- people])) `shouldSatisfy` isRight

        it "votes on no list any more, and wrote no record before" $ do
            refusedAs Supply.NoListAnyMore (new "anna" (OfSupply (Supply.VoteProducer "oil" Assent)) (run adopted))
            refusedAs Supply.NoRecordsYet (old "carla" (introduce 1 baker) (run adopted))
            refusedAs Supply.NoRecordsYet (old "carla" (think "dairy" True "") (run adopted))

    describe "written down and taken off" $ do
        let written = adopted <> [new "carla" (introduce 1 baker), new "dora" (introduce 2 joke)]
            joked =
                written
                    <> [ new "dora" (OfSupply (Supply.Say (AboutProducer "2") "ha"))
                       , new "dora" (OfSupply (Supply.AskFor "r" "2" Nothing "some" (Wish "" [])))
                       ]
            cleaned = joked <> [new "bruno" (takeOff "2")]
        it "is written down by any member, under a number used once" $ do
            fmap knownRecord (seen "1" (run written)) `shouldBe` Just baker
            refusedAs Supply.NumberUsed (new "carla" (introduce 1 baker) (run written))
            refusedAs Supply.NameMissing (new "carla" (introduce 4 (Record "" "nobody" [])) (run written))
            refusedAs Supply.EntryEmpty (new "carla" (introduce 4 baker{recordEntries = [Entry "quality" ""]}) (run written))
            refusedAs Supply.NoSuchProducer (new "carla" (think "9" True "") (run written))
            refusedAs Supply.SignerNotMember (new "zeno" (introduce 4 baker) (run written))

        it "is taken off by one admin and by nobody else" $ do
            refusedAs Supply.SignerNotAdmin (new "carla" (takeOff "2") (run joked))
            refusedAs Supply.SignerNotAdmin (new "dora" (takeOff "2") (run joked))
            seen "2" (run cleaned) `shouldBe` Nothing

        it "goes with what was said of it and asked from it, and leaves the others" $ do
            let left b = (length (Supply.statements (supply b)), length (Supply.requests (supply b)))
            (left (run joked), left (run cleaned)) `shouldBe` ((1, 1), (0, 0))
            fmap knownRecord (seen "1" (run cleaned)) `shouldBe` Just baker

        it "gives its number to nobody else" $ do
            refusedAs Supply.NumberUsed (new "dora" (introduce 2 joke) (run cleaned))
            Producers.nextNumber (supply (run cleaned)) (notebook (run cleaned)) `shouldBe` 3
            -- an older producer that is called like a number keeps its name
            let named = [old "anna" (OfSupply (Supply.ProposeProducer "1" ""))]
            Producers.nextNumber (supply (run named)) (notebook (run named)) `shouldBe` 2
            refusedAs Supply.NumberUsed (new "anna" (introduce 1 baker) (run named))

        it "stays while a purchase from it is open" $ do
            let buying = adopted <> [new "anna" (open "oil")]
            refusedAs Supply.StillBuying (new "bruno" (takeOff "oil") (run buying))
            new "bruno" (takeOff "oil") (run (buying <> [new "anna" (OfMoney (Money.FailPurchase "cheese"))])) `shouldSatisfy` isRight

    describe "what members think" $ do
        let thought = adopted <> [new "carla" (think "dairy" False "too salty"), new "dora" (think "dairy" True "good now")]
            opinions = fmap knownOpinions . seen "dairy"
        it "is one opinion for each, the last" $ do
            opinions (run thought) `shouldBe` Just [Opinion "carla" False "too salty" 0, Opinion "dora" True "good now" 0]
            opinions (run (thought <> [new "carla" (think "dairy" True "better")])) `shouldBe` Just [Opinion "dora" True "good now" 0, Opinion "carla" True "better" 0]

        it "is taken back by whoever said it, and goes when they leave" $ do
            opinions (run (thought <> [new "carla" (unsay "dairy")])) `shouldBe` Just [Opinion "dora" True "good now" 0]
            refusedAs Supply.NoOpinionYet (new "anna" (unsay "dairy") (run thought))
            opinions (gone "carla" ["anna", "bruno"] (run thought)) `shouldBe` Just [Opinion "dora" True "good now" 0]

    describe "changing what is written" $ do
        let propose = OfProducer (Producers.ProposeRecord "dairy" better)
            asked = adopted <> [new "carla" (think "dairy" False "too salty"), new "carla" propose]
            state b = fmap (\k -> (recordName (knownRecord k), knownEdition k, isJust (knownChange k))) (seen "dairy" b)
        it "is proposed by any member, and voted by the admins alone" $ do
            state (run asked) `shouldBe` Just ("dairy", 0, True)
            refusedAs Supply.SignerNotAdmin (new "dora" (vote "dairy" Assent) (run asked))
            refusedAs Supply.SignerNotAdmin (new "carla" (vote "dairy" Assent) (run asked))
            state (run (asked <> [new "anna" (vote "dairy" Assent)])) `shouldBe` Just ("dairy", 0, True)

        it "changes the name too once enough admins say yes, and what points to it goes on" $ do
            let changed = run (asked <> [new "anna" (vote "dairy" Assent), new "bruno" (vote "dairy" Assent)])
            fmap knownRecord (seen "dairy" changed) `shouldBe` Just better
            state changed `shouldBe` Just ("New dairy", 1, False)
            new "anna" (open "dairy") changed `shouldSatisfy` isRight
            -- what was thought before was thought of what was written then
            fmap (map opinionEdition . knownOpinions) (seen "dairy" changed) `shouldBe` Just [0]

        it "stays as it was once it cannot pass, and can be proposed again" $ do
            let no = run (asked <> [new "anna" (vote "dairy" Dissent)])
            state no `shouldBe` Just ("dairy", 0, False)
            new "carla" propose no `shouldSatisfy` isRight

        it "is one change at a time, taken back by whoever proposed it" $ do
            refusedAs Supply.VoteAlreadyOpen (new "dora" propose (run asked))
            refusedAs Supply.NotYourProposal (new "dora" (withdraw "dairy") (run asked))
            state (run (asked <> [new "carla" (withdraw "dairy")])) `shouldBe` Just ("dairy", 0, False)
            state (gone "carla" ["anna", "bruno"] (run asked)) `shouldBe` Just ("dairy", 0, False)
            refusedAs Supply.SameRecord (new "dora" (OfProducer (Producers.ProposeRecord "dairy" (Record "dairy" "cheese" []))) (run adopted))

        it "is judged again when an admin goes" $
            state (gone "bruno" ["anna"] (run (asked <> [new "anna" (vote "dairy" Assent)]))) `shouldBe` Just ("New dairy", 1, False)

        it "does not wait for an admin who is silent, unless they voted" $ do
            let quiet = groupView people ["anna", "bruno"] (filter (/= "bruno") people)
            state (run (asked <> [under 5 quiet "anna" (vote "dairy" Assent)])) `shouldBe` Just ("New dairy", 1, False)
            state (run (asked <> [new "bruno" (vote "dairy" Assent), under 5 quiet "anna" (vote "dairy" Dissent)])) `shouldBe` Just ("dairy", 0, False)

    it "never moves money, whatever is signed about producers" . property $
        forAll (listOf ((,) <$> elements people <*> anything)) $ \events ->
            let start = run (adopted <> [new "anna" (open "dairy")])
                end = foldl' (\b (who, e) -> fromRight b (new who e b)) start events
             in (money end, Supply.buys (supply end)) === (money start, Supply.buys (supply start))
                    .&&. all isLeft [new who (takeOff "dairy") end | who <- people]
  where
    anything =
        OfProducer
            <$> oneof
                [ Producers.Introduce <$> choose (0, 5) <*> record
                , Producers.Think <$> which <*> elements [Nothing, Just (True, "a"), Just (False, "")]
                , Producers.ProposeRecord <$> which <*> record
                , Producers.VoteRecord <$> which <*> elements [Assent, Dissent]
                , Producers.WithdrawRecord <$> which
                , Producers.TakeOff <$> which
                ]
    which = elements ["dairy", "oil", "1", "2", "3"]
    record = elements [baker, joke, better]

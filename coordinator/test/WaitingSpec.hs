module WaitingSpec (spec) where

import Data.List (subsequences)
import Data.Maybe (isJust)
import Data.Text (Text)
import KelGroups.GroupView (GroupView, groupView, silentAdmins)
import KelGroups.Vote.State (Question (..), verdictOf)
import KelGroups.Vote.Types (QuestionKind (..), Threshold, Verdict (..))
import Reactivegas.Waiting
import Test.Hspec
import Test.QuickCheck hiding (Positive)

moreThanHalf, twoThirds, everyOne :: Threshold
moreThanHalf n = n `div` 2 + 1
twoThirds n = (2 * n + 2) `div` 3
everyOne n = n

-- | A view of admins only, the given ones silent.
quiet :: [Text] -> [Text] -> GroupView
quiet all' silent = groupView all' all' (filter (`notElem` silent) all')

ballots :: [Text] -> [Text] -> Question
ballots = Question Collective "anna"

{- | A group of admins, some silent, a rule, and what each one said; some who
said it may be no admin any more.
-}
data Vote = Vote [Text] [Text] [Text] Int Int Question

instance Show Vote where
    show (Vote people as silent num den q) =
        unwords [show people, "admins", show as, "silent", show silent, "rule", show num <> "/" <> show den, show q]

instance Arbitrary Vote where
    arbitrary = do
        let people = ["a", "b", "c", "d", "e", "f"]
        as <- sublistOf people `suchThat` (not . null)
        silent <- sublistOf as
        den <- chooseInt (1, 5)
        num <- chooseInt (1, den)
        said <- mapM (const (elements [Just True, Just False, Nothing])) people
        let by v = [p | (p, s) <- zip people said, s == Just v]
        pure (Vote people as silent num den (ballots (by True) (by False)))

ruleOf :: Int -> Int -> Threshold
ruleOf num den n = (fromIntegral num * n + fromIntegral den - 1) `div` fromIntegral den

viewOfVote :: Vote -> [Text] -> GroupView
viewOfVote (Vote people as silent _ _ _) back =
    groupView people as (filter (\p -> p `notElem` silent || p `elem` back) people)

theLacking :: Vote -> Lacking
theLacking v@(Vote _ _ _ num den q) = lackingIn (ruleOf num den) (viewOfVote v []) q

-- | The verdict after these silent admins came back and these said yes.
verdictAfter :: Vote -> [Text] -> [Text] -> Verdict
verdictAfter v@(Vote _ _ _ num den q) back yes =
    verdictOf (ruleOf num den) (viewOfVote v back) q{questionAssents = questionAssents q <> yes}

-- | Whether it can close with a yes while nobody who said no says otherwise.
canPass :: Vote -> Bool
canPass v@(Vote _ as silent _ _ q) =
    or
        [ verdictAfter v back yes == Positive
        | back <- subsequences silent
        , let present = [a | a <- as, a `notElem` silent || a `elem` back]
              yes = [a | a <- present, a `notElem` questionDissents q, a `notElem` questionAssents q]
        ]

spec :: Spec
spec = describe "what an open vote lacks" $ do
    let three = ["anna", "bruno", "carla"]
        four = ["anna", "bruno", "carla", "dora"]
        short rule view q = shortfall (lackingIn rule view q)

    it "waits for a silent admin who can still come back and say yes" $
        short moreThanHalf (quiet three ["carla"]) (ballots ["anna"] ["bruno"])
            `shouldBe` Just (SilentCanReturn ["carla"])

    it "is held by a no when every silent admin back would not be enough" $
        short everyOne (quiet three ["carla"]) (ballots ["anna"] ["bruno"])
            `shouldBe` Just (NoHolds ["bruno"])

    it "counts a silent admin who voted, in the number needed and in the ballots" $
        lackingIn everyOne (quiet three ["carla"]) (ballots ["anna", "bruno"] ["carla"])
            `shouldBe` Lacking (Just 1) [] [] ["carla"] (Just (NoHolds ["carla"]))

    it "leaves out of the number needed a silent admin who has not voted" $
        lackingIn everyOne (quiet three ["carla"]) (ballots ["anna"] [])
            `shouldBe` Lacking (Just 1) ["bruno"] ["carla"] [] Nothing

    it "is held by the no of a silent admin, whoever else comes back" $
        -- carla's no keeps her among the three needed of four, and only anna
        -- and dora can say yes
        short twoThirds (quiet four ["carla", "dora"]) (ballots ["anna"] ["bruno", "carla"])
            `shouldBe` Just (NoHolds ["bruno", "carla"])

    it "counts the yes of who is no admin any more, as the verdict does" $
        missing (lackingIn moreThanHalf (quiet three []) (ballots ["zeno"] []))
            `shouldBe` Just 1

    it "never says a no holds a vote that can still pass" $
        withMaxSuccess 5000 $ \v -> case shortfall (theLacking v) of
            Just (NoHolds _) -> not (canPass v)
            _ -> True

    it "says a silent admin can return only when the vote can then pass" $
        withMaxSuccess 5000 $ \v -> case shortfall (theLacking v) of
            Just (SilentCanReturn back) ->
                not (null back) && all (`elem` silentAdmins (viewOfVote v [])) back && canPass v
            _ -> True

    it "asks for exactly as many yes as the verdict does" $
        withMaxSuccess 5000 $ \v ->
            let Lacking{missing, toVote} = theLacking v
             in case missing of
                    Just n
                        | n >= 1 && fromIntegral n <= length toVote ->
                            verdictAfter v [] (take (fromIntegral n) toVote) == Positive
                                && verdictAfter v [] (take (fromIntegral n - 1) toVote) /= Positive
                    _ -> True

    it "says why whenever those who have not voted are not enough" $
        withMaxSuccess 5000 $ \v ->
            let Lacking{missing, toVote, shortfall = why} = theLacking v
                stuck = maybe False (> fromIntegral (length toVote)) missing
             in stuck == isJust why

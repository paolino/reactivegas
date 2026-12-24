{- | The histories in @test/lean/money.jsonl@ were judged by the Lean model
(@lean/MoneyTraces.lean@). The program repeats them and has to agree at
every step: accepted or refused, and with the same state after it.
-}
module LeanSpec (spec) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as BS
import Data.List (delete)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import KelGroups.App (Change (..), Happening (..))
import KelGroups.GroupView (GroupView, groupView)
import KelGroups.Vote.Types (Threshold)
import Reactivegas.Json (decodeEvent, encodeMoney)
import Reactivegas.Money (Event, Money, applyChange, applyEvent, noMoney)
import Test.Hspec hiding (after)

data Move
    = Signed Text Value Event
    | Joined Text
    | Gone Text
    | Promoted Text
    | Demoted Text

-- | What was done, and the state after it unless it was refused.
data Step = Step Move (Maybe Value)

instance FromJSON Step where
    parseJSON = withObject "step" $ \o -> do
        after <- o .:? "state"
        signer <- o .:? "signer"
        move <- case signer of
            Just who -> do
                event <- o .: "event"
                Signed who event <$> either fail pure (decodeEvent event)
            Nothing
                | has "added" o -> Joined <$> o .: "added"
                | has "removed" o -> Gone <$> o .: "removed"
                | has "granted" o -> Promoted <$> o .: "granted"
                | otherwise -> Demoted <$> o .: "revoked"
        pure (Step move after)
      where
        has = KeyMap.member

-- | Members, admins and money. Everybody is present.
data World = World [Text] [Text] Money

-- | The model's threshold: half of the admins, rounded up.
half :: Threshold
half n = (n + 1) `div` 2

view :: World -> GroupView
view (World ms as _) = groupView ms as ms

-- | The world after a move, unless the program refuses it.
play :: World -> Move -> Maybe World
play w@(World ms as s) = \case
    Signed who _ event ->
        either (const Nothing) (Just . World ms as) $
            applyEvent half (view w) who event s
    Joined k -> settle (Added k) (World (ms <> [k]) as s)
    Gone k -> settle (Removed k) (World (delete k ms) (delete k as) s)
    Promoted k -> settle (Granted k) (World ms (as <> [k]) s)
    Demoted k -> settle (Revoked k) (World ms (delete k as) s)
  where
    settle change after@(World ms' as' _) =
        Just . World ms' as' $
            applyChange (Happening change (view w) (view after) half) s

-- | The state as the model writes it: an account that holds nothing is absent.
shown :: Money -> Value
shown s = case encodeMoney s of
    Object o -> Object (KeyMap.mapWithKey tidy o)
    other -> other
  where
    tidy k v
        | k `elem` ["accounts", "cashBoxes"], Object m <- v = Object (KeyMap.filter (/= Number 0) m)
        | otherwise = v

-- | The first step on which the two disagree, with both answers.
disagreement :: [Step] -> Maybe (Int, Maybe Value, Maybe Value)
disagreement = go 0 (World ["anna", "bruno", "carla", "dora"] ["anna", "bruno", "carla"] noMoney)
  where
    go _ _ [] = Nothing
    go n w (Step move expected : rest) =
        let next = play w move
            answer = (\(World _ _ s) -> shown s) <$> next
         in if answer == expected
                then go (n + 1 :: Int) (fromMaybe w next) rest
                else Just (n, expected, answer)

spec :: Spec
spec = describe "the histories judged by the Lean model" $ do
    histories <- runIO $ do
        ls <- BS.lines <$> BS.readFile "test/lean/money.jsonl"
        either fail pure (traverse eitherDecodeStrict ls)
    it "have the same answer at every step" $
        mapM_ ((`shouldBe` Nothing) . disagreement) (histories :: [[Step]])
    it "accept and refuse every kind of event" $ do
        let kinds =
                Map.fromListWith
                    (\(a, b) (c, d) -> (a + c, b + d))
                    [ (kind, if isJust after then (1, 0) else (0, 1))
                    | Step (Signed _ (Object e) _) after <- concat histories
                    , Just (String kind) <- [KeyMap.lookup "t" e]
                    ]
        Map.size kinds `shouldBe` 18
        Map.filter (\(yes, no) -> yes < 5 || no < (5 :: Int)) kinds
            `shouldBe` (Map.empty :: Map.Map Text (Int, Int))

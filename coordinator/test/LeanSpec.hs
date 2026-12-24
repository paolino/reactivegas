{- | The histories in @test/lean/money.jsonl@ were judged by the Lean model
(@lean/MoneyTraces.lean@). The program repeats them, giving every signed
action to the group library and to its money rules, and has to agree at
every step: recorded or refused, and with the same group and money after
it.
-}
module LeanSpec (spec) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, toJSON, withObject, (.:))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as BS
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Group qualified as Group
import KelGroups.Replay (applyStep)
import Reactivegas.Json (encodeMoney)
import Reactivegas.Money (Money, noMoney)
import Reactivegas.Rules (moneyRules)
import Test.Hspec hiding (after)

{- | A signed action, the state after it unless it was refused, and what
the model says the step shows.
-}
data Step = Step
    { signer :: Text
    , time :: Integer
    , move :: Value
    , after :: Maybe Value
    , saw :: [Text]
    }

instance FromJSON Step where
    parseJSON = withObject "step" $ \o ->
        Step
            <$> o .: "signer"
            <*> o .: "time"
            <*> o .: "move"
            <*> o .: "state"
            <*> o .: "saw"

data World = World Group.Group Money

-- | The world after an action, unless the program refuses it.
play :: World -> Group.Move -> Maybe World
play (World g s) m = do
    stepped <-
        keep $
            Group.groupOk
                Group.clockSkew
                (const True)
                (Just (Group.moveTime m))
                g
                m
    money <- keep $ applyStep moneyRules m stepped s
    pure (World (Group.stepGroup stepped) money)
  where
    keep = either (const Nothing) Just

{- | The state as the model writes it: the money, where an account that
holds nothing is absent, and who is in the group.
-}
shown :: World -> Value
shown (World g s) = case encodeMoney s of
    Object o ->
        Object $
            KeyMap.union (KeyMap.mapWithKey tidy o) $
                KeyMap.fromList
                    [ ("members", names Group.members)
                    , ("admins", names Group.admins)
                    , ("present", toJSON (sort (Group.presentAdmins g)))
                    ]
    other -> other
  where
    names part = toJSON (sort (part (Group.groupRoster g)))
    tidy k v
        | k `elem` ["accounts", "cashBoxes"], Object m <- v = Object (KeyMap.filter (/= Number 0) m)
        | otherwise = v

-- | The first step on which the two disagree, with both answers.
disagreement :: [Step] -> Maybe (Int, Maybe Value, Maybe Value)
disagreement = go 0 (World Group.emptyGroup noMoney)
  where
    go _ _ [] = Nothing
    go n w (Step{signer, time, move, after} : rest) =
        case Group.decodePayload move of
            Left err -> Just (n, after, Just (String (T.pack err)))
            Right payload ->
                let next =
                        play w $
                            Group.Move (T.pack ("m" <> show n)) signer time payload
                    answer = shown <$> next
                 in if answer == after
                        then go (n + 1 :: Int) (maybe w id next) rest
                        else Just (n, after, answer)

-- | The kind of the event a step signs, if it signs one.
eventKind :: Step -> Maybe Text
eventKind Step{move = Object m}
    | Just (Object e) <- KeyMap.lookup "data" m
    , Just (String kind) <- KeyMap.lookup "t" e =
        Just kind
eventKind _ = Nothing

spec :: Spec
spec = describe "the histories judged by the Lean model" $ do
    histories <- runIO $ do
        ls <- BS.lines <$> BS.readFile "test/lean/money.jsonl"
        either fail pure (traverse eitherDecodeStrict ls)
    let steps = concat (histories :: [[Step]])
    it "have the same answer at every step" $
        mapM_ ((`shouldBe` Nothing) . disagreement) histories
    it "accept and refuse every kind of event" $ do
        let kinds =
                Map.fromListWith
                    (\(a, b) (c, d) -> (a + c, b + d))
                    [ (kind, if isJust (after s) then (1, 0) else (0, 1))
                    | s <- steps
                    , Just kind <- [eventKind s]
                    ]
        Map.size kinds `shouldBe` 18
        Map.filter (\(yes, no) -> yes < 5 || no < (5 :: Int)) kinds
            `shouldBe` (Map.empty :: Map.Map Text (Int, Int))
    it "meet each situation the group's rules bring" $ do
        let seen =
                Map.fromListWith
                    (+)
                    [(situation, 1 :: Int) | s <- steps, situation <- saw s]
            wanted =
                [ "silenced"
                , "returned"
                , "returnDecided"
                , "cameDue"
                , "departureUnderNegativeFund"
                , "thresholdChanged"
                , "proposerLeft"
                , "amountRefused"
                ]
        [ (situation, Map.findWithDefault 0 situation seen)
          | situation <- wanted
          , Map.findWithDefault 0 situation seen < 5
          ]
            `shouldBe` []

{- | The histories in @test/lean/money.jsonl@ were judged by the Lean model
(@lean/MoneyTraces.lean@). The program repeats them, giving every signed
action to the group library and to its money rules, from the state its
server starts in, and has to agree at every step: recorded or refused,
and with the same group and money after it.
-}
module LeanSpec (spec) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, toJSON, withObject, (.:), (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString.Char8 qualified as BS
import Data.Either (fromRight)
import Data.List (find, sort, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRefusal (..), AppRules (..))
import KelGroups.Group qualified as Group
import KelGroups.Replay (applyStep)
import Reactivegas.Json (encodeMoney)
import Reactivegas.Money (Money)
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
    , shows' :: Maybe Text
    -- ^ On the first step of a directed history, what it is there for
    }

instance FromJSON Step where
    parseJSON = withObject "step" $ \o ->
        Step
            <$> o .: "signer"
            <*> o .: "time"
            <*> o .: "move"
            <*> o .: "state"
            <*> o .: "saw"
            <*> o .:? "shows"

data World = World Group.Group Money

-- | Where the server starts: no group, and the money rules' own start.
start :: World
start = World Group.emptyGroup (appStart moneyRules)

-- | Who refuses an action: the group, or the money rules with a reason.
data Refused = ByGroup | ByMoney Text | NotAnAction String

-- | The world after an action, unless the program refuses it.
play :: World -> Group.Move -> Either Refused World
play (World g s) m = do
    stepped <-
        first (const ByGroup) $
            Group.groupOk
                Group.clockSkew
                (const (Right ()))
                (Just (Group.moveTime m))
                g
                m
    money <-
        first (ByMoney . ruleRefused . refusalClass) $ applyStep moneyRules m stepped s
    pure (World (Group.stepGroup stepped) money)
  where
    -- The program says one of the rules' reasons in two ways, by whose
    -- account is short
    ruleRefused = \case
        "memberBalanceTooLow" -> "balanceTooLow"
        name -> name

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

-- | A step, and what the program does with it.
data Replayed = Replayed
    { said :: Step
    , did :: Either Refused Value
    }

replay :: [Step] -> [Replayed]
replay = go (0 :: Int) start
  where
    go _ _ [] = []
    go n w (s@Step{signer, time, move} : rest) =
        let next = case Group.decodePayload move of
                Left err -> Left (NotAnAction err)
                Right payload ->
                    play w $
                        Group.Move (T.pack ("m" <> show n)) signer time payload
         in Replayed s (shown <$> next)
                : go (n + 1) (fromRight w next) rest

{- | The first step on which the two disagree, with the model's state and
the program's.
-}
disagreement :: [Step] -> Maybe (Int, Maybe Value, Maybe Value)
disagreement history =
    difference <$> find differs (zip [0 ..] (replay history))
  where
    differs (_, Replayed s answer) = case answer of
        Left (NotAnAction _) -> True
        _ -> either (const Nothing) Just answer /= after s
    difference (n, Replayed s answer) =
        (n, after s, either (const Nothing) Just answer)

{- | Every reason the money rules have to refuse, apart from data that is
no event: a history holds only events.
-}
reasons :: [Text]
reasons =
    [ "signerNotAdmin"
    , "signerNotReferente"
    , "signerNotOwner"
    , "signerIsSubject"
    , "notAMember"
    , "notAnAdmin"
    , "purchaseExists"
    , "noSuchPurchase"
    , "noSuchPledge"
    , "alreadyPledged"
    , "amountNotPositive"
    , "amountNegative"
    , "balanceTooLow"
    , "commonFundTooLow"
    , "commonFundNegative"
    , "purchaseNotPermitted"
    , "pledgesPending"
    , "noAuthorization"
    , "questionIdUsed"
    , "voterNotAdmin"
    , "noSuchQuestion"
    , "voterNotDesignee"
    , "signerNotProposer"
    ]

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
        replayed = concatMap replay histories
    it "have the same answer at every step" $
        sequence_
            [ (name, disagreement history) `shouldBe` (name, Nothing)
            | (n, history) <- zip [0 :: Int ..] histories
            , let name =
                    fromMaybe (T.pack ("history " <> show n)) $
                        shows' =<< find (const True) history
            ]
    it "accept and refuse by the money rules every kind of event" $ do
        let kinds =
                Map.fromListWith
                    (\(a, b) (c, d) -> (a + c, b + d))
                    [ (kind, count)
                    | Replayed s answer <- replayed
                    , Just kind <- [eventKind s]
                    , Just count <- [counted answer]
                    ]
            counted = \case
                Right _ -> Just (1, 0)
                Left (ByMoney _) -> Just (0, 1)
                Left _ -> Nothing
        Map.size kinds `shouldBe` 18
        Map.filter (\(yes, no) -> yes < 5 || no < (5 :: Int)) kinds
            `shouldBe` (Map.empty :: Map.Map Text (Int, Int))
    it "meet every reason the money rules have to refuse" $ do
        let seen =
                Set.fromList
                    [why | Replayed _ (Left (ByMoney why)) <- replayed]
        reasons \\ Set.toList seen `shouldBe` []
        Set.toList seen \\ reasons `shouldBe` []
    it "hold a directed history for each case they name" $
        length [() | Step{shows' = Just _} <- steps] `shouldBe` 26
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

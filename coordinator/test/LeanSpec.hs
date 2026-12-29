{- | The histories in @test/lean/money.jsonl@ were judged by the Lean model
(@lean/MoneyTraces.lean@). The program repeats them, giving every signed
action to the group library and to its money rules, from the state its
server starts in, and has to agree at every step: recorded or refused,
and with the same group and money after it.

@test/lean/money-recorded.jsonl@ (@lean/MoneyRecorded.lean@) holds actions
signed although the money rules refuse them. Those are signed on a real
group, and the program has to read it as the model says: who signed each
action, when and what is in it, what it shows of the action, and the group
and money. The histories are checked as they are written, not that no line
was taken out or repeated: the hosted checks hold the file, comparing it
byte for byte with what the model writes.
-}
module LeanSpec (spec) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, toJSON, withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString.Char8 qualified as BS
import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.List (find, sort, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRefusal (..), AppRules (..))
import KelGroups.Group qualified as Group
import KelGroups.Reading qualified as Reading
import KelGroups.Replay (applyStep)
import Reactivegas.Buying (Buying (money))
import Reactivegas.Json (encodeMoney)
import Reactivegas.Money (Money)
import Reactivegas.Reading (NotCounted (..), Seen (notCounted, reading), reasonName)
import Reactivegas.Rules (moneyRules)
import ReadingSpec qualified as Signing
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
    , mark :: Maybe Text
    -- ^ In a recorded history, what a member is shown of the action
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
            <*> o .:? "shown"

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
        let next = case Group.decodePayload (renamed ofAServer move) of
                Left err -> Left (NotAnAction err)
                Right payload ->
                    play w $
                        Group.Move (T.pack ("m" <> show n)) signer time payload
         in Replayed s (shown <$> next)
                : go (n + 1) (fromRight w next) rest

-- | Who the recorded histories name.
people :: [(Text, Signing.Person)]
people =
    [ ("anna", Signing.anna)
    , ("bruno", Signing.bruno)
    , ("carla", Signing.person 3 "cc" (Signing.joining Signing.anna))
    , ("dora", Signing.person 4 "dd" (Signing.joining Signing.anna))
    ]

-- | Every text of a value, keys included, put through this.
renamed :: (Text -> Text) -> Value -> Value
renamed f = \case
    Object o ->
        Object $
            KeyMap.fromList
                [ (Key.fromText (f (Key.toText k)), renamed f v)
                | (k, v) <- KeyMap.toList o
                ]
    Array a -> Array (fmap (renamed f) a)
    String s -> String (f s)
    v -> v

{- | The model's server has a name of As, which as a key is one that anybody can
sign for: here it has a key as servers do.
-}
ofAServer :: Text -> Text
ofAServer t
    | "DAAAAAAAAAAAAAAA" `T.isPrefixOf` t = "DIqI4910CfGV_VLbLTy6XXLKZwm_HZQSG_N0iAG0D29c"
    | otherwise = t

{- | A name of the model as the program writes it: a member's identifier, and
for a proposal, which the model names by the number of the action that
opened it, the digest of that action.
-}
written :: [Text] -> Text -> Text
written digests t = fromMaybe (ofAServer t) (lookup t theirs)
  where
    theirs =
        [(n, Signing.idOf q) | (n, q) <- people]
            <> zip [T.pack ("m" <> show n) | n <- [0 :: Int ..]] digests

{- | An event of the money as the program signs it now: a purchase is opened from
a producer, and its buyer's own pledges wait for nobody.
-}
asSignedNow :: Value -> Value
asSignedNow given = case Signing.fromTheMill given of
    Object o | KeyMap.member "producer" o -> Object (KeyMap.insert "own" "accepted" o)
    v -> v

-- | The group after each step, every action signed by its signer.
signed :: [Step] -> [Signing.World]
signed = go [] (Signing.with (map snd people) Signing.withTheMill)
  where
    go _ _ [] = []
    go digests w (Step{signer, time, move} : rest) =
        let p = fromMaybe (error (T.unpack signer)) (lookup signer people)
            named = renamed (written digests) move
            here = Signing.signingAt time w
            next = case Group.decodePayload named of
                Left err -> error err
                Right (Group.App given) -> Signing.forces p (asSignedNow given) here
                Right payload -> Signing.put p payload here
         in next : go (digests <> [Signing.lastAction next]) next rest

-- | A group as this member reads it.
readBy :: Text -> Signing.World -> Seen
readBy who w =
    either (error . T.unpack) id $
        Signing.sees (fromMaybe (error (T.unpack who)) (lookup who people)) w

-- | A member as the model names them.
nameOf :: Text -> Text
nameOf i = fromMaybe i (lookup i [(Signing.idOf p, n) | (n, p) <- people])

-- | Who signed an action, when, its payload, and what its reader opens in it.
type Signed = (Text, Integer, Group.Payload, Maybe Value)

-- | What was signed, as a member reads it, at the model's clock.
signedIn :: Seen -> [Signed]
signedIn seen =
    [ (nameOf (Group.signer a), Group.time a - 1000, Group.payload a, given)
    | (a, given, _) <- Reading.readShown (reading seen)
    ]

{- | What the model says was signed. A move of the money is opened from an
action that says to the group only that its signer is there.
-}
toSign :: Seen -> [Step] -> [Signed]
toSign seen history =
    [ case Group.decodePayload (renamed (written digests) move) of
        Left err -> error err
        Right (Group.App given) -> (signer, time, Group.Present, Just (asSignedNow given))
        Right payload -> (signer, time, payload, Nothing)
    | Step{signer, time, move} <- history
    ]
  where
    digests = [Group.actionDigest a | (a, _, _) <- Reading.readShown (reading seen)]

-- | What the program shows of each action, in the model's words.
marks :: Seen -> [Text]
marks seen = [word s | (_, _, s) <- Reading.readShown (reading seen)]
  where
    word = \case
        Reading.Plain -> "plain"
        Reading.Counted -> "counted"
        Reading.NotValid w
            | reasonName w == "againstTheRules" -> "notValid"
            | otherwise -> reasonName w

-- | The state after the last action read, as the model writes it.
stateOf :: Seen -> Value
stateOf seen =
    case renamed nameOf (shown (World (Reading.readGroup r) (money (Reading.readState r)))) of
        Object o -> Object (KeyMap.mapWithKey inOrder o)
        other -> other
  where
    r = reading seen
    inOrder k = \case
        Array a
            | k `elem` ["members", "admins", "present"] ->
                toJSON (sort (foldr (:) [] a))
        v -> v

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

-- | The histories of one file, one on each line.
historiesOf :: FilePath -> IO [[Step]]
historiesOf file = do
    ls <- BS.lines <$> BS.readFile file
    either fail pure (traverse eitherDecodeStrict ls)

recordedSpec :: Spec
recordedSpec = describe "with what the money rules refuse signed all the same" $ do
    recorded <- runIO (historiesOf "test/lean/money-recorded.jsonl")
    it "has every kind of thing a member is shown" $
        Set.fromList [m | s <- concat recorded, Just m <- [mark s]]
            `shouldBe` Set.fromList ["plain", "counted", "notValid"]
    it "shows of every action, and comes to, what the model says" $
        for_ recorded $ \history -> do
            let worlds = signed history
                after' = [readBy "anna" w | w <- worlds]
            [(time s, last (marks r), Just (stateOf r)) | (s, r) <- zip history after']
                `shouldBe` [(time s, fromMaybe "" (mark s), after s) | s <- history]
            -- read again at the end, by everybody
            for_ people $ \(who, _) ->
                marks (readBy who (last worlds))
                    `shouldBe` map (fromMaybe "" . mark) history
    it "reads in every action who signed it, when, and what the model says" $
        for_ recorded $ \history -> do
            let final = last (signed history)
            for_ people $ \(who, _) -> do
                let seen = readBy who final
                signedIn seen `shouldBe` toSign seen history
    it "lists as not counted exactly what the model says is not valid" $
        for_ recorded $ \history ->
            [(nameOf by, at - 1000) | NotCounted{by, at} <- notCounted (readBy "anna" (last (signed history)))]
                `shouldBe` [(signer s, time s) | s <- history, mark s == Just "notValid"]

spec :: Spec
spec = describe "the histories judged by the Lean model" $ do
    recordedSpec
    histories <- runIO (historiesOf "test/lean/money.jsonl")
    let steps = concat histories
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
        length [() | Step{shows' = Just _} <- steps] `shouldBe` 41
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

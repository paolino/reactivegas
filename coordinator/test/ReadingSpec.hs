module ReadingSpec (
    spec,

    -- * A world to sign in
    World,
    Person,
    anna,
    bruno,
    person,
    joining,
    idOf,
    together,
    with,
    later,
    sees,
    anchorOf',
    record,
    put,
    signs,
    cheats,
    right,
) where

import Control.Monad (forM_)
import Data.Aeson (Value)
import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRules (..))
import KelGroups.Group (Config (..), Move (..), Payload (..), ThresholdRule (..), actionAnchor)
import KelGroups.Kel (MemberKel, appendInteraction, kelPrefix, replayKel, tip)
import KelGroups.Reading (Fresh, Program (..), write)
import Reactivegas.Identity
import Reactivegas.Json (encodeEvent)
import Reactivegas.Money
import Reactivegas.Reading
import Test.Hspec hiding (pending)

-- | Anna's group, with Bruno in it, as the histories a server has.
data World = World
    { kels :: Map.Map Text MemberKel
    , end :: Text
    , count :: Integer
    }

data Person = Person {secret :: Secret, tag :: Text, inception' :: MemberKel}

spec :: Spec
spec = describe "a group read by its members" $ do
    it "is the same money for everybody" $ do
        let w = busy
        moneyOf anna w `shouldBe` moneyOf bruno w
        fmap (balance (idOf bruno) . accounts) (moneyOf anna w) `shouldBe` Right 400
        fmap commonFund (moneyOf anna w) `shouldBe` Right 100

    it "does not sign what the rules of the money refuse" $
        anchorOf anna (Withdraw (idOf bruno) 1) together `shouldSatisfy` either (T.isInfixOf "Refused") (const False)

    it "counts for nothing, alike for everybody, what an altered program signs" $ do
        let honest = signs anna (Deposit (idOf bruno) 700) together
            greedy = cheats bruno moneyProgram{version = const (Just anything)} honest
            mistaken = cheats bruno moneyProgram{version = const (Just anything), print' = const "other accounts"} honest
        forM_ [(greedy, "it breaks the rules of the money"), (mistaken, "whoever signed it saw other accounts")] $ \(w, said) -> do
            forM_ [anna, bruno] $ \who -> do
                moneyOf who w `shouldBe` moneyOf anna honest
                fmap (map (\n -> (by n, reason (why n))) . notCounted) (sees who w) `shouldBe` Right [(idOf bruno, said)]
            -- and the others go on
            fmap (balance (idOf bruno) . accounts) (moneyOf bruno (signs anna (Deposit (idOf bruno) 1) w))
                `shouldBe` Right 701

    it "has the same fingerprint on every machine" $
        fmap fingerprint (moneyOf bruno busy) `shouldBe` Right "FNvgu0wAROl7Xz1JRx_5qzMN_GQE1_vw0YCPTt-FQdB3"
  where
    busy =
        signs bruno (MakePledge (idOf bruno) "oil" 300)
            . signs anna (OpenPurchase "oil")
            . signs anna (Donate 100)
            $ signs anna (Deposit (idOf bruno) 700) together
    moneyOf who = fmap money . sees who
    anything = (fromJust (version moneyProgram 1)){appJudge = \_ _ _ _ s -> Right s}

anna, bruno :: Person
anna = person 1 "aa" Found
bruno = person 2 "bb" (Join (idOf anna))

person :: Int -> Text -> Purpose -> Person
person n t purpose =
    Person s t (right (replayKel (fromJust (identityFor purpose Nothing [s] t)) []))
  where
    s = fromJust (secretFromBytes (B.replicate 32 (fromIntegral n)))

idOf :: Person -> Text
idOf = kelPrefix . inception'

seedsOf :: Person -> [Seed]
seedsOf p = keysFor [secret p] (tag p)

-- | Somebody who asked to join the group of this member.
joining :: Person -> Purpose
joining = Join . idOf

-- | The same world with the histories of these people too.
with :: [Person] -> World -> World
with people w@World{kels} =
    w{kels = Map.union kels (Map.fromList [(idOf p, inception' p) | p <- people])}

-- | This many seconds pass with nobody signing.
later :: Integer -> World -> World
later seconds w@World{count} = w{count = count + seconds}

right :: (Show e) => Either e a -> a
right = either (error . show) id

together :: World
together = put anna (Add (idOf bruno)) (put anna (Genesis settings) nobody)
  where
    nobody = World (Map.fromList [(idOf p, inception' p) | p <- [anna, bruno]]) "" 1
    settings = Config{silence = 86400, wait = 3600, threshold = MoreThan 1 2, rulesVersion = 1}

sees :: Person -> World -> Either Text Seen
sees p World{kels, end, count} =
    first unreadable (seeGroup (readerOf (idOf p) (seedsOf p)) (1000 + count) kels (idOf anna) end)

fresh :: World -> Fresh
fresh World{count} = fromJust (freshFrom (B.replicate 56 (fromIntegral count)))

-- | What an honest program signs, or why it does not.
anchorOf' :: Person -> Payload -> World -> Either Text Value
anchorOf' p payload w@World{kels, end, count} = do
    here <- if end == "" then pure Nothing else Just . (idOf anna,) <$> sees p w
    first (T.pack . show) $
        signedAnchor (readerOf (idOf p) (seedsOf p)) kels here (fresh w) (1000 + count) payload

anchorOf :: Person -> Event -> World -> Either Text Value
anchorOf p = anchorOf' p . App . encodeEvent

-- | Nothing here refuses it: the histories are taken as a server gives them.
record :: Person -> Value -> World -> World
record p anchor World{kels, count} =
    World{kels = Map.insert (idOf p) kel kels, end = tip kel, count = count + 1}
  where
    old = kels Map.! idOf p
    kel = right (appendInteraction old (fromJust (interaction (seedsOf p) anchor old)))

put :: Person -> Payload -> World -> World
put p payload w = record p (right (anchorOf' p payload w)) w

signs :: Person -> Event -> World -> World
signs p = put p . App . encodeEvent

-- | Bruno's program takes 90 from the group.
cheats :: Person -> Program Money -> World -> World
cheats p program w@World{kels, end, count} = record p (actionAnchor time (Just (idOf anna, end)) Present locking) w
  where
    time = 1000 + count
    Seen{chain, reading} = right (sees p w)
    locking =
        right $
            write
                program
                (readerOf (idOf p) (seedsOf p))
                kels
                chain
                reading
                (fresh w)
                (Move "" (idOf p) time Present)
                (Just (encodeEvent (Withdraw (idOf p) 9000)))

{- |
Module      : MemberSpec
Description : A member's keys and what the web page accepts as history
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Main (main) where

import Control.Monad (forM_)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LB
import Data.Foldable (foldlM)
import Data.Maybe (fromJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import KelGroups.Kel (MemberKel, currentKeys, replayKel, rotate)
import KelGroups.Kel.Codec (decodeSignedEvent)
import Reactivegas.Identity
import Reactivegas.Locked (Change (..), signedChange)
import Reactivegas.Page (answer)
import Test.Hspec
import Test.QuickCheck

main :: IO ()
main = hspec $ do
    describe "replacing a key" $ do
        it "works again and again, whatever was interrupted before" $
            property $ \interruptions -> do
                -- Before each rotation that is announced, some new keys were
                -- saved for one that never was.
                let steps = zip [10 ..] (take 6 interruptions)
                (_, final) <- foldlM step ([key 1, key 2], started) steps
                length (fst (currentKeys final)) `shouldBe` 1
        it "is refused with keys of somebody else" $
            isNothing (rotation [key 7, key 8] (key 9) started) `shouldBe` True

    describe "a locked identity" $ do
        it "opens with its password, and with no other" $ do
            let file = whole (asked "lock" ["password" .= pass, "kept" .= annaKept, "random" .= [hex 40, hex 41]])
                open p f = asked "unlock" ["password" .= (p :: Text), "file" .= f]
            open pass file `shouldBe` object ["ok" .= annaKept]
            field "error" (open "caffe con latte" file) `shouldBe` Just "wrongPassword"
            field "error" (open (pass <> " ") file) `shouldBe` Just "wrongPassword"
            T.isInfixOf (hex 1) (written file) `shouldBe` False
        it "is refused with any part of it changed" $ do
            let file = whole (asked "lock" ["password" .= pass, "kept" .= annaKept, "random" .= [hex 40, hex 41]])
            forM_ ["salt", "sealed"] $ \piece ->
                field "error" (asked "unlock" ["password" .= pass, "file" .= altered piece file])
                    `shouldBe` Just "wrongPassword"
    describe "a copy on the server" $ do
        let by = asked "opener" ["name" .= ("Anna" :: Text), "password" .= pass]
            sealed :: Maybe Value -> Value -> Int -> Value
            sealed kept secrets time =
                asked "seal" $
                    [ "opener" .= whole by
                    , "history" .= annaEvents
                    , "secrets" .= secrets
                    , "time" .= time
                    , "after" .= (6 :: Int)
                    , "random" .= [hex 42]
                    ]
                        <> ["kept" .= k | Just k <- [kept]]
            change = whole (sealed (Just annaKept) (ok "secrets" annaKeys) 7)
            annaNow = kelOf annaEvents
            valid kel v = maybe False (($ kel) . snd) (parseMaybe signedChange v)
        it "opens with the same name and password, however the name is written" $ do
            let by' = asked "opener" ["name" .= (" anna " :: Text), "password" .= pass]
            asked "open" ["opener" .= whole by', "copy" .= part "copy" change]
                `shouldBe` object ["ok" .= annaKept]
        it "is in another place, and closed, for another name or password" $
            forM_ [("anna", "caffe con latte"), ("bruno", pass)] $ \(n, p) -> do
                let other = asked "opener" ["name" .= (n :: Text), "password" .= (p :: Text)]
                ok "place" other `shouldNotBe` ok "place" by
                field "error" (asked "open" ["opener" .= whole other, "copy" .= part "copy" change])
                    `shouldBe` Just "wrongPassword"
        it "changes only by the key in use, and only as it was signed" $ do
            valid annaNow change `shouldBe` True
            valid (kelOf brunoEvents) change `shouldBe` False
            forM_ [("time", Number 8), ("after", Number 5), ("copy", Null), ("place", "elsewhere"), ("identity", "somebody")] $ \(k, v) ->
                valid annaNow (with k v change) `shouldBe` False
            field "error" (sealed (Just annaKept) (ok "secrets" brunoKeys) 7) `shouldBe` Just "wrongKeys"
        it "can be deleted by its owner" $ do
            let gone = whole (sealed Nothing (ok "secrets" annaKeys) 9)
            valid annaNow gone `shouldBe` True
            fst <$> parseMaybe signedChange gone
                `shouldBe` Just (Change (text (ok "identity" annaKeys)) 9 6 (text (ok "place" by)) Nothing)

    describe "a group shown by the web page" $ do
        it "is refused when a history is somebody else's" $ do
            let there = see [(anna, annaEvents), (bruno, brunoEvents)] 5
                swapped = see [(anna, annaEvents), (bruno, carlaEvents)] 5
                missing = see [(anna, annaEvents)] 5
            field "ok" there `shouldSatisfy` (/= Nothing)
            field "error" swapped `shouldBe` Just "historyNotBelievable"
            field "error" missing `shouldBe` Just "groupNotBelievable"
        it "is never dated before its last action" $ do
            let at n = field "ok" (see [(anna, annaEvents), (bruno, brunoEvents)] n) >>= field "time"
            at 5 `shouldBe` Just (Number 2000)
            at 3000 `shouldBe` Just (Number 3000)
        it "holds one of two attempts at the same action, never both" $ do
            let first = attempt [] annaEvents
                retry = attempt [text (ok "signed" first)]
                second = retry annaEvents
                shown new = field "ok" (see [(anna, annaEvents <> map (ok "event") new), (bruno, brunoEvents)] 5000)
            shown [first] `shouldNotBe` Nothing
            shown [second] `shouldNotBe` Nothing
            shown [first, second] `shouldBe` Nothing
            retry (annaEvents <> [ok "event" first])
                `shouldBe` object ["ok" .= object ["event" .= Null, "signed" .= ok "signed" first]]
        it "says whether a signed event is in it" $ do
            let recorded d =
                    field "ok" (seeAbout [("signed", String d)] [(anna, annaEvents), (bruno, brunoEvents)] 3000)
                        >>= field "recorded"
            recorded addDigest `shouldBe` Just (Bool True)
            recorded "EsomethingElse" `shouldBe` Just (Bool False)
  where
    started = replayed [inception (key 1) (key 2)]
    replayed (e : es) = either (error . show) id (replayKel e es)
    replayed [] = error "no events"

    step :: ([Seed], MemberKel) -> (Word8, Small Int) -> IO ([Seed], MemberKel)
    step (seeds, kel) (n, Small lost) = do
        let abandoned = [key2 n (fromIntegral i) | i <- [1 .. abs lost `mod` 3]]
            saved = seeds <> abandoned
            fresh = key n
        event <- maybe (fail "no key to go on with") pure (rotation saved fresh kel)
        kel' <- either (fail . show) pure (rotate kel event)
        pure (saved <> [fresh], kel')

    -- Three people; Anna creates a group and adds Bruno.
    joined n = ask [("ask", "join"), ("random", toJSON [hex n, hex (n + 1)])]
    (annaKeys, brunoKeys, carlaKeys) = (joined 1, joined 3, joined 5)
    who j = text (ok "identity" j)
    (anna, bruno) = (who annaKeys, who brunoKeys)
    brunoEvents = [ok "event" brunoKeys]
    carlaEvents = [ok "event" carlaKeys]
    genesis =
        signAs [ok "event" annaKeys] 1000 Null $
            object
                [ "t" .= ("genesis" :: Text)
                , "config" .= rules
                ]
    group = text (ok "signed" genesis)
    added =
        signAs [ok "event" annaKeys, ok "event" genesis] 2000 (object ["group" .= group, "head" .= group]) $
            object ["t" .= ("add" :: Text), "member" .= bruno]
    addDigest = text (ok "signed" added)
    annaEvents = [ok "event" annaKeys, ok "event" genesis, ok "event" added]
    signAs = signAgain []
    -- Two attempts differ by their time, as after a conflict
    attempt tried events =
        signAgain tried events (if null tried then 3000 else 3001) (object ["group" .= group, "head" .= addDigest]) $
            object ["t" .= ("present" :: Text)]
    signAgain :: [Text] -> [Value] -> Integer -> Value -> Value -> Value
    signAgain tried events time place payload =
        ask
            [ ("ask", "sign")
            , ("tried", toJSON tried)
            , ("history", toJSON events)
            , ("secrets", ok "secrets" annaKeys)
            , ("time", toJSON time)
            , ("place", place)
            , ("payload", payload)
            ]
    see = seeAbout []
    seeAbout more histories now =
        ask $
            [ ("ask", "see")
            , ("group", String group)
            , ("head", String addDigest)
            , ("histories", object [Key.fromText i .= es | (i, es) <- histories])
            , ("now", Number now)
            ]
                <> more
    rules =
        object
            [ "silence" .= (86400 :: Int)
            , "wait" .= (3600 :: Int)
            , "threshold" .= object ["t" .= ("moreThan" :: Text), "num" .= (1 :: Int), "den" .= (2 :: Int)]
            ]

    pass = "sei parole a caso" :: Text
    annaKept =
        object
            [ "identity" .= anna
            , "secrets" .= ok "secrets" annaKeys
            , "names" .= object [Key.fromText anna .= ("Anna" :: Text), Key.fromText bruno .= ("Bruno" :: Text)]
            ]
    kelOf = replayed . map (either error id . decodeSignedEvent)
    asked what fields = ask (("ask", String what) : fields)
    whole v = fromJust (field "ok" v)
    part name = fromJust . field name
    with name value = \case
        Object o -> Object (KeyMap.insert name value o)
        v -> v
    -- One digit of it is another
    altered name v = case field name v of
        Just (String t) -> with name (String (T.map (\c -> if c == '0' then '1' else c) (T.take 40 t) <> T.drop 40 t)) v
        _ -> error (show v)
    written = TE.decodeUtf8 . LB.toStrict . encode

    ask fields = fromJust (decode (answer (encode (KeyMap.fromList fields))))
    ok name v = maybe (error (show v)) id (field "ok" v >>= field name)
    text (String t) = t
    text v = error (show v)

field :: Key -> Value -> Maybe Value
field name = \case
    Object o -> KeyMap.lookup name o
    _ -> Nothing

key :: Word8 -> Seed
key n = key2 n 0

key2 :: Word8 -> Word8 -> Seed
key2 n i = fromJust (seedFromBytes (BS.pack (n : i : replicate 30 0)))

hex :: Word8 -> Text
hex = seedText . key

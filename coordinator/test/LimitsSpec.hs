{- |
Module      : LimitsSpec
Description : What a server records for one person in a day
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module LimitsSpec (spec) where

import Control.Monad (replicateM)
import Data.Aeson (Value (String))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Kel.Codec (encodeSignedEvent)
import Keri.Event (Event (..), InteractionData (..), eventPrefix)
import Keri.Kel (SignedEvent (..))
import Keri.Kel qualified
import Network.HTTP.Types (Status, status200, status403, status409, statusCode)
import Network.Wai
import Network.Wai.Internal (ResponseReceived (..))
import Reactivegas.Limits (aDay, fitsACopy, noneWritten)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
    describe "what can be the copy of a group" $ do
        it "is not refused for anything a member can write in a text" $ do
            fitsACopy (text (LB.replicate 262144 48)) `shouldBe` True
            fitsACopy (text (LB.replicate 262144 44)) `shouldBe` True
            fitsACopy ("[" <> LB.intercalate "," (replicate 200 (text (LB.replicate 100000 91))) <> "]") `shouldBe` True
            -- a quote inside a text does not end it
            fitsACopy (text ("\\\"" <> LB.replicate 10000 48)) `shouldBe` True
            fitsACopy (text "\\\\" <> LB.replicate 10000 48) `shouldBe` False

        it "has no more parts and no longer numbers than can be read" $ do
            fitsACopy (LB.replicate 4300 49) `shouldBe` True
            fitsACopy (LB.replicate 4301 49) `shouldBe` False
            fitsACopy (LB.replicate 1400000 91) `shouldBe` True
            fitsACopy (LB.replicate 1500000 91) `shouldBe` False
            fitsACopy (text (LB.replicate 262145 91)) `shouldBe` False

    describe "what a server records for one person in a day" $ do
        it "stops at the amount, for that person alone, and goes on the day after" . world $ \post at recorded -> do
            before <- replicateM 30 (post status200 ["actions"] "Anna" 100000)
            length (filter (== 200) before) `shouldBe` 20
            last before `shouldBe` 409
            post status200 ["kel"] "Anna" 100 `shouldReturn` 409
            post status200 ["actions"] "Bruno" 100 `shouldReturn` 200
            recorded `shouldReturn` 21
            at 86399999
            post status200 ["actions"] "Anna" 100 `shouldReturn` 409
            at 86400000
            post status200 ["actions"] "Anna" 100 `shouldReturn` 200

        it "counts nothing that was refused, whoever it is said to be of" . world $ \post _ _ -> do
            refused <- replicateM 30 (post status403 ["actions"] "Anna" 100000)
            refused `shouldBe` replicate 30 403
            post status200 ["actions"] "Anna" 100 `shouldReturn` 200

        it "counts changes of key too, and nothing of who has no amount" . world $ \post _ _ -> do
            members <- replicateM 30 (post status200 ["kel"] "Anna" 100000)
            last members `shouldBe` 409
            strangers <- replicateM 30 (post status200 ["kel"] "Stranger" 100000)
            last strangers `shouldBe` 200
  where
    text t = "\"" <> t <> "\""
    world act = do
        clock <- newIORef 0
        recorded <- newIORef (0 :: Int)
        written <- noneWritten
        let app answer req respond = do
                body <- strictRequestBody req
                -- the body reaches who judges it whole
                if LB.length body > 100 then pure () else fail "cut"
                modifyIORef' recorded (if answer == status200 then (+ 1) else id)
                respond (responseLBS answer [] "")
            post :: Status -> [Text] -> Text -> Int -> IO Int
            post answer path who size = do
                left <- newIORef [LB.toStrict (event who size)]
                got <- newIORef 0
                let next =
                        readIORef left >>= \case
                            [] -> pure B.empty
                            c : cs -> c <$ writeIORef left cs
                    req = setRequestBodyChunks next defaultRequest{requestMethod = "POST", pathInfo = path}
                _ <- aDay (readIORef clock) (\_ signed -> pure (if eventPrefix (Keri.Kel.event signed) == "Stranger" then Nothing else Just 2000000)) written (app answer) req $ \r ->
                    ResponseReceived <$ writeIORef got (statusCode (responseStatus r))
                readIORef got
        _ <- act post (writeIORef clock) (readIORef recorded)
        pure ()
    event who size =
        encodingToLazyByteString . encodeSignedEvent $
            SignedEvent{event = Interaction (InteractionData "KERI10JSON000000_" "E" who 1 "E" [String (T.replicate size "x")]), signatures = []}

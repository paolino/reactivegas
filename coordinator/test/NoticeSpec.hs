-- | A notice opens only in the browser it is for, and goes only to a service of
-- browsers.
module NoticeSpec (spec) where

import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Reactivegas.Notice
import Test.Hspec

spec :: Spec
spec = describe "a notice to a browser" $ do
    it "is locked as the example of RFC 8291 is" $ do
        let locked = do
                browser <- browserFrom "https://fcm.googleapis.com/fcm/send/one" key auth
                once <- onceFrom (bytes "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw") (bytes "DGv6ra1nlYgDCS1FRnbzlw")
                lockedFor browser once "When I grow up, I want to be a watermelon"
        fmap (convertToBase Base64URLUnpadded) locked
            `shouldBe` Just ("DGv6ra1nlYgDCS1FRnbzlwAAEABBBP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A_yl95bQpu6cVPTpK4Mqgkf1CXztLVBSt2Ks3oZwbuwXPXLWyouBWLVWGNWQexSgSxsj_Qulcy4a-fN" :: ByteString)
    it "goes to the services of the browsers" $
        map (isJust . service) ["https://fcm.googleapis.com/fcm/send/a", "https://web.push.apple.com/Qx", "https://updates.push.services.mozilla.com/wpush/v2/g", "https://wns2-par02p.notify.windows.com/w/?token=a"]
            `shouldBe` replicate 4 True
    it "goes nowhere else" $
        filter (isJust . service) ["http://fcm.googleapis.com/a", "https://127.0.0.1/a", "https://fcm.googleapis.com.example.org/a", "https://fcm.googleapis.com@example.org/a", "https://example.org/.push.apple.com", "https://a@b.push.apple.com/x", "https://example.org:1.push.apple.com/a", "https://fcm.googleapis.com:22/a", "https://fcm.googleapis.com", "https://fcm.googleapis.com/a\r\nb"]
            `shouldBe` []
    it "needs a key that is one" $ do
        isNothing (browserFrom "https://fcm.googleapis.com/a" (T.map (\c -> if c == 'x' then 'y' else c) key) auth) `shouldBe` True
        isNothing (browserFrom "https://fcm.googleapis.com/a" key "BTBZ") `shouldBe` True
    it "is signed for the service with three parts and the key of the server" $ do
        let Just secret = serverSecret (B.replicate 32 7)
        signed <- signedFor secret "https://web.push.apple.com" 1800000000 "https://gas.example.org"
        length (T.splitOn "." (T.takeWhile (/= ',') signed)) `shouldBe` 3
        ("k=" <> publicText secret) `T.isSuffixOf` signed `shouldBe` True
  where
    key = "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4" :: Text
    auth = "BTBZMqHH6r4Tts7J_aSIgg" :: Text

bytes :: Text -> ByteString
bytes = either error id . convertFromBase Base64URLUnpadded . TE.encodeUtf8

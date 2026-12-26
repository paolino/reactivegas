{- |
Module: CalledSpec
Description: Members are shown by the names the web page shows

@test/names.json@ holds small groups whose names and identifiers collide often,
with what the compiled page shows everybody as (@web/unit/names.mjs@ writes
them, and checks that no two are shown alike).
-}
module CalledSpec (spec) where

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict', withObject, (.:))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Reactivegas.Called (learned)
import Test.Hspec

data Case = Case
    { members :: [Text]
    , says :: [(Text, Text)]
    , mine :: Map Text Text
    , shown :: [Text]
    }

instance FromJSON Case where
    parseJSON = withObject "case" $ \o ->
        Case
            <$> o .: "members"
            <*> (mapM (withObject "said" (\s -> (,) <$> s .: "member" <*> s .: "name")) =<< o .: "says")
            <*> o .: "mine"
            <*> o .: "shown"

spec :: Spec
spec = describe "what members are called" $
    it "is what the web page calls them" $ do
        cases <- either fail pure =<< eitherDecodeFileStrict' "test/names.json"
        length cases `shouldSatisfy` (> 300)
        [ (members c, got)
          | c <- cases
          , let names = learned "group" (says c) Nothing (members c) (mine c)
                got = [Map.findWithDefault (T.take 10 m) m names | m <- members c]
          , got /= shown c
          ]
            `shouldBe` []

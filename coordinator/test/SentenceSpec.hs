{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- with optimisation the listings of these long types do not finish compiling
{-# OPTIONS_GHC -O0 #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : SentenceSpec
Description : Every refusal has a sentence
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The refusal types of the server and of the money rules are asked for their
constructors: one added without a sentence fails here.
-}
module SentenceSpec (spec) where

import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text qualified as T
import GHC.Generics
import KelGroups.Copy qualified as Copy
import KelGroups.Group qualified as Group
import KelGroups.Kel qualified as Kel
import KelGroups.Vote.Validate (VoteError (..))
import Reactivegas.Json qualified as Json
import Reactivegas.Money (Refusal (..))
import Reactivegas.Sentences (sentences)
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson qualified as SupplyJson
import Test.Hspec

deriving stock instance Generic Copy.StartRefusal
deriving stock instance Generic Group.GroupRefusal
deriving stock instance Generic Kel.KelRefusal
deriving stock instance Generic Refusal
deriving stock instance Generic VoteError

spec :: Spec
spec = describe "what is said of a refusal" $ do
    -- The server names these two kinds by their constructor, its first
    -- letter small; two of the group's carry another refusal and take its name
    it "has a sentence for every refusal of a group action" $ do
        let carriers = ["KelRefused", "ApplicationRefused"]
        -- and two are sent under other names
        let sentAs = \case
                "WaitingFor" -> "waitingForAdmins"
                "ServedHere" -> "groupIsHere"
                c -> byName c
        said [sentAs c | c <- constructors (Proxy :: Proxy Group.GroupRefusal), c `notElem` carriers]

    -- One of these is sent under the name of the group's refusal it stands for
    it "has a sentence for every refusal of an identity's history" $
        said
            [ if c == "GroupMovedAway" then "movedAway" else byName c
            | c <- constructors (Proxy :: Proxy Kel.KelRefusal)
            ]

    -- The server says these when somebody asks to read
    it "has a sentence for every refusal of signing in and reading" $
        said ["notProven", "wrongServerName", "notSignedIn", "notYourHistory", "notInThisGroup"]

    -- The server says these when it is given a group's copy
    it "has a sentence for every refusal of a copy" $
        said (map byName (constructors (Proxy :: Proxy Copy.StartRefusal)))

    it "has a sentence for every refusal of the money rules" $ do
        let votes = [NotResponsabile, QuestionNotFound, NotDesignee, NotProposer]
            samples =
                [ SignerNotAdmin
                , SignerNotReferente
                , SignerNotOwner
                , SignerIsSubject
                , NotAMember
                , NotAnAdmin
                , NothingToShare
                , AskedAlready
                , PurchaseExists
                , NoSuchPurchase
                , NoSuchPledge
                , AlreadyPledged
                , AmountNotPositive
                , AmountNegative
                , BalanceTooLow
                , CommonFundTooLow
                , CommonFundNegative
                , PurchaseNotPermitted
                , PledgesPending
                , NoAuthorization
                , QuestionIdUsed
                ]
                    <> map VoteRefused votes
        covers (Proxy :: Proxy Refusal) samples
        covers (Proxy :: Proxy VoteError) votes
        said (map Json.refusalName samples)

    it "has a sentence for every refusal about producers, offers, requests and orders" $
        said ("noProducerNamed" : "orderInstead" : "sameOrder" : "ordersClosed" : "dayPassed" : "dayNotLater" : "noSharingYet" : "sharedSince" : "answeredSince" : map SupplyJson.supplyRefusalName [minBound .. maxBound :: Supply.Refusal])

byName :: String -> T.Text
byName c = T.toLower (T.pack (take 1 c)) <> T.pack (drop 1 c)

said :: [T.Text] -> Expectation
said names = for_ names $ \name ->
    (name, maybe False ((> 15) . T.length) (Map.lookup name sentences)) `shouldBe` (name, True)

covers :: (Generic a, Named (Rep a)) => Proxy a -> [a] -> Expectation
covers kind samples = sort (unique (map (named . from) samples)) `shouldBe` sort (constructors kind)
  where
    unique = Map.keys . Map.fromList . map (,())

constructors :: forall a. (Generic a, Named (Rep a)) => Proxy a -> [String]
constructors _ = every (Proxy :: Proxy (Rep a))

class Named (f :: Type -> Type) where
    every :: Proxy f -> [String]
    named :: f p -> String

instance (Named f) => Named (D1 c f) where
    every _ = every (Proxy :: Proxy f)
    named (M1 x) = named x

instance (Named f, Named g) => Named (f :+: g) where
    every _ = every (Proxy :: Proxy f) <> every (Proxy :: Proxy g)
    named (L1 x) = named x
    named (R1 x) = named x

instance (Constructor c) => Named (C1 c f) where
    every _ = [conName (undefined :: C1 c f ())]
    named = conName

{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Json
Description : Wire form of the events and the state
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The application data of a signed group action is one object with the tag
@t@ and exactly the fields of its event; an unknown tag or an extra field
is an error. A key written twice cannot get this far: signatures are
checked over the canonical bytes, where every key appears once.

Amounts are JSON integers no larger than 'largestAmount', far below the
point where a reader using floating-point numbers would round them.
-}
module Reactivegas.Json (
    encodeEvent,
    decodeEvent,
    encodeMoney,
    largestAmount,
    refusalName,

    -- * For the rest of the wire form
    tagged,
    bounded,
    exactly,
    exactlyWith,
    ballotName,
    parseBallot,
) where

import Control.Monad (unless)
import Data.Aeson (
    Object,
    Value (..),
    object,
    withObject,
    (.:),
    (.=),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Vote.State (
    ClosureRecord (..),
    Question (..),
    VoteState (..),
 )
import KelGroups.Vote.Types (
    Ballot (..),
    ClosureCause (..),
    QuestionKind (..),
    Verdict (..),
 )
import KelGroups.Vote.Validate (VoteError (..))
import Reactivegas.Money

encodeEvent :: Event -> Value
encodeEvent = \case
    OpenPurchase c -> tagged "openPurchase" [purchase c]
    GrantPermission c -> tagged "grantPermission" [purchase c]
    DenyPermission c -> tagged "denyPermission" [purchase c]
    Deposit u v -> tagged "deposit" [member u, amount v]
    Withdraw u v -> tagged "withdraw" [member u, amount v]
    TransferCash u v -> tagged "transferCash" ["from" .= u, amount v]
    Donate v -> tagged "donate" [amount v, "from" .= ("account" :: Text)]
    DonateCash v -> tagged "donate" [amount v]
    ShareOut v -> tagged "shareOut" [amount v]
    MakePledge u c v -> tagged "pledge" [member u, purchase c, amount v]
    AcceptPledge u c -> tagged "acceptPledge" [member u, purchase c]
    RefusePledge u c -> tagged "refusePledge" [member u, purchase c]
    CorrectPledge u c v ->
        tagged "correctPledge" [member u, purchase c, amount v]
    ClosePurchase c -> tagged "closePurchase" [purchase c]
    FailPurchase c -> tagged "failPurchase" [purchase c]
    AskQuestion q kind -> tagged "ask" (question q : encodeKind kind)
    CastBallot q b -> tagged "vote" [question q, "ballot" .= ballotName b]
    RenounceQuestion q -> tagged "renounce" [question q]
    AskBound q target ->
        tagged "askMoney" [question q, "target" .= encodeTarget target]
  where
    member u = "member" .= u
    purchase c = "purchase" .= c
    amount v = "amount" .= v
    question q = "question" .= q

tagged :: Text -> [Pair] -> Value
tagged t fields = object ("t" .= t : fields)

encodeTarget :: Target -> Value
encodeTarget = \case
    ClosePermission c -> tagged "purchase" ["purchase" .= c]
    EqualShare w -> tagged "share" ["amount" .= w]
    -- not read back: nobody signs it, it follows from the actions before
    BySpending Sharing{sharingRound, sharingFund, sharingSpent, sharingLeft} ->
        tagged "sharing" ["round" .= sharingRound, "fund" .= sharingFund, "spent" .= sharingSpent, "left" .= sharingLeft]

encodeKind :: QuestionKind -> [Pair]
encodeKind = \case
    Collective -> []
    Permission d -> ["designee" .= d]

ballotName :: Ballot -> Text
ballotName = \case
    Assent -> "yes"
    Dissent -> "no"

parseBallot :: Text -> Parser Ballot
parseBallot = \case
    "yes" -> pure Assent
    "no" -> pure Dissent
    other -> fail ("unknown ballot " <> show other)

decodeEvent :: Value -> Either String Event
decodeEvent = parseEither parseEvent

parseEvent :: Value -> Parser Event
parseEvent = withObject "event" $ \o -> do
    t <- o .: "t"
    let only = exactly o
        purchase = o .: "purchase"
        member = o .: "member"
        amount = o .: "amount" >>= bounded
        question = o .: "question"
    case t :: Text of
        "openPurchase" -> only ["purchase"] *> (OpenPurchase <$> purchase)
        "grantPermission" ->
            only ["purchase"] *> (GrantPermission <$> purchase)
        "denyPermission" -> only ["purchase"] *> (DenyPermission <$> purchase)
        "deposit" ->
            only ["member", "amount"] *> (Deposit <$> member <*> amount)
        "withdraw" ->
            only ["member", "amount"] *> (Withdraw <$> member <*> amount)
        "transferCash" ->
            only ["from", "amount"] *> (TransferCash <$> o .: "from" <*> amount)
        "donate"
            | KeyMap.member "from" o -> do
                only ["amount", "from"]
                from <- o .: "from"
                unless (from == ("account" :: Text)) $ fail "a donation is from the account"
                Donate <$> amount
            | otherwise -> only ["amount"] *> (DonateCash <$> amount)
        "shareOut" -> only ["amount"] *> (ShareOut <$> amount)
        "pledge" ->
            only ["member", "purchase", "amount"]
                *> (MakePledge <$> member <*> purchase <*> amount)
        "acceptPledge" ->
            only ["member", "purchase"]
                *> (AcceptPledge <$> member <*> purchase)
        "refusePledge" ->
            only ["member", "purchase"]
                *> (RefusePledge <$> member <*> purchase)
        "correctPledge" ->
            only ["member", "purchase", "amount"]
                *> (CorrectPledge <$> member <*> purchase <*> amount)
        "closePurchase" -> only ["purchase"] *> (ClosePurchase <$> purchase)
        "failPurchase" -> only ["purchase"] *> (FailPurchase <$> purchase)
        "ask"
            | KeyMap.member "designee" o ->
                only ["question", "designee"]
                    *> ( AskQuestion
                            <$> question
                            <*> (Permission <$> o .: "designee")
                       )
            | otherwise ->
                only ["question"] *> (AskQuestion <$> question <*> pure Collective)
        "vote" -> do
            only ["question", "ballot"]
            CastBallot <$> question <*> (o .: "ballot" >>= parseBallot)
        "renounce" -> only ["question"] *> (RenounceQuestion <$> question)
        "askMoney" ->
            only ["question", "target"]
                *> (AskBound <$> question <*> (o .: "target" >>= parseTarget))
        other -> fail ("unknown event " <> show other)

parseTarget :: Value -> Parser Target
parseTarget = withObject "target" $ \o -> do
    t <- o .: "t"
    case t :: Text of
        "purchase" ->
            exactly o ["purchase"] *> (ClosePermission <$> o .: "purchase")
        "share" ->
            exactly o ["amount"]
                *> (EqualShare <$> (o .: "amount" >>= bounded))
        other -> fail ("unknown target " <> show other)

-- | Ten billion euros, in cents.
largestAmount :: Integer
largestAmount = 1_000_000_000_000

bounded :: Integer -> Parser Integer
bounded v
    | abs v <= largestAmount = pure v
    | otherwise = fail "an amount too large"

-- | The object has the tag, these fields and nothing else.
exactly :: Object -> [Text] -> Parser ()
exactly o fields = exactlyWith o fields []

-- | The same, with fields that may be left out.
exactlyWith :: Object -> [Text] -> [Text] -> Parser ()
exactlyWith o fields optional =
    unless (sort ("t" : fields) == required) $
        fail ("expected exactly the fields t, " <> T.unpack (T.intercalate ", " (fields <> map (<> " (if any)") optional)))
  where
    required = sort (filter (`notElem` optional) (map Key.toText (KeyMap.keys o)))

-- | The whole state, for reading by people and pages.
encodeMoney :: Money -> Value
encodeMoney s@Money{accounts, cashBoxes, purchases, votes, bindings} =
    object
        [ "commonFund" .= commonFund s
        , "stalled" .= stalled s
        , "accounts" .= Map.delete commonFundKey accounts
        , "cashBoxes" .= cashBoxes
        , "purchases" .= map encodePurchase purchases
        , "questions" .= map question (openQuestions votes)
        , "decisions" .= map decision (closed votes)
        , "authorizations" .= map authorization (authorizations s)
        ]
  where
    question (q, x) =
        object $
            [ "question" .= q
            , "proposer" .= questionProposer x
            , "yes" .= questionAssents x
            , "no" .= questionDissents x
            ]
                <> encodeKind (questionKind x)
                <> maybe [] (\t -> ["target" .= encodeTarget t]) (lookup q bindings)
    decision r =
        object
            [ "question" .= closureQuestionId r
            , "result" .= verdictName (closureVerdict r)
            , "reason" .= causeName (closureCause r)
            ]
    authorization a =
        object
            [ "question" .= authorizationQuestion a
            , "target" .= encodeTarget (authorizationTarget a)
            , "result" .= verdictName (authorizationVerdict a)
            ]
    encodePurchase c =
        object $
            [ "purchase" .= purchaseId c
            , "referente" .= referente c
            , "permitted" .= permitted c
            , "accepted" .= pledges (accepted c)
            , "pending" .= pledges (pending c)
            ]
                -- not said of the others: what was signed on them stays readable
                <> ["own" .= ("accepted" :: Text) | not (ownWaits c)]
    pledges = Map.fromList . map (\(Pledge u v) -> (u, v))

verdictName :: Verdict -> Text
verdictName = \case
    Positive -> "yes"
    Negative -> "no"
    Open -> "open"

causeName :: ClosureCause -> Text
causeName = \case
    Tally -> "votes"
    FranchiseChange -> "votersChanged"
    ProposerDeparted -> "proposerLeft"
    Renounced -> "renounced"

-- | Stable machine-readable name of a refusal.
refusalName :: Refusal -> Text
refusalName = \case
    SignerNotAdmin -> "signerNotAdmin"
    SignerNotReferente -> "signerNotReferente"
    SignerNotOwner -> "signerNotOwner"
    SignerIsSubject -> "signerIsSubject"
    NotAMember -> "notAMember"
    NotAnAdmin -> "notAnAdmin"
    PurchaseExists -> "purchaseExists"
    NoSuchPurchase -> "noSuchPurchase"
    NoSuchPledge -> "noSuchPledge"
    AlreadyPledged -> "alreadyPledged"
    AmountNotPositive -> "amountNotPositive"
    AmountNegative -> "amountNegative"
    BalanceTooLow -> "balanceTooLow"
    CommonFundTooLow -> "commonFundTooLow"
    CommonFundNegative -> "commonFundNegative"
    PurchaseNotPermitted -> "purchaseNotPermitted"
    PledgesPending -> "pledgesPending"
    NoAuthorization -> "noAuthorization"
    QuestionIdUsed -> "questionIdUsed"
    NothingToShare -> "nothingToShare"
    AskedAlready -> "sharingAsked"
    VoteRefused e -> case e of
        NotResponsabile -> "voterNotAdmin"
        QuestionNotFound -> "noSuchQuestion"
        NotDesignee -> "voterNotDesignee"
        NotProposer -> "signerNotProposer"

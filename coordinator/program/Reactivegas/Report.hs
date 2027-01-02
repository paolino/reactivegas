{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Report
Description : A group as a page of text
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Report (
    report,
    afterwards,
    describe,
    ago,
    rules,
    spans,
    accountHistory,
    cashHistory,
    purchaseHistory,
    AboutMember (..),
    aboutMember,
    noElection,
    notOpen,
    proposedBy,
    vouched,
) where

import Data.List (genericLength)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Address (addressText)
import KelGroups.Group (
    Config (..),
    Group (..),
    Mutation (..),
    Proposal (..),
    Roster (..),
    ThresholdRule (..),
    awaited,
    presentAdmins,
    silentMembers,
    viewOf,
 )
import KelGroups.ServerKey (serverKeyText)
import KelGroups.Vote.State (Question (..), VoteState (..))
import KelGroups.Vote.Types (Verdict (..))
import Reactivegas.Amount (showSum)
import Reactivegas.Buying (sharesBySpending)
import Reactivegas.Changes (Changes (..), Gone (..), PledgeChange (..), Why (..))
import Reactivegas.Listing qualified as Listing
import Reactivegas.Money
import Reactivegas.Movements (CancelledBy (..), Cause (..), History (..), Line (..), Lost (..), Movement (..), Outcome (..), Over (..))
import Reactivegas.Movements qualified as Movements
import Reactivegas.Reading (NotCounted (..), Seen (..), reason)
import Reactivegas.Reading qualified as Reading
import Reactivegas.Supply (Buy (buyArrives))
import Reactivegas.Waiting (Lacking (..), Moot (..), Shortfall (..), approvalsMissing, electionTime, electionsStall, lacking, moot, othersDecide)

{- | The whole group as seen, with the reader's names for its members, and
what changed for the reader without them. In a group that has moved from this
server nothing is approved any more. The first argument gives the day of an
instant, where the reader is. Before the group go the pledges that a buyer set.
-}
report :: (Integer -> Text) -> Text -> (Text -> Text) -> Changes -> Bool -> [(PurchaseId, Text)] -> Seen -> [Text]
report day reader name changes gone fixed seen@Seen{latest = g, money = whole, sharingNow, partsOf, time = now, notCounted} =
    concat
        [ section "Members" (map member (members (groupRoster g)))
        , section "Common fund" [money (commonFund m) <> negative]
        , section "Purchases" (map purchase (purchases m))
        , section "Shares of the common fund" shares
        , section "Proposals" (map proposal (proposals g) <> map ended (stopped changes) <> map elected (chosen changes))
        , concatMap (uncurry section) (Listing.news listed)
        , section "Recorded and not counted" (map wrong notCounted)
        , section "Rules" ([rulesAreNew | rulesChanged changes] <> rules (config g))
        ]
  where
    m = onlyThisRound (sharesBySpending (rulesVersion (config g))) (sharingRound sharingNow) whole
    listed = Listing.readBy reader name fixed seen
    them = spoken reader name
    elected x
        | x == reader = "You are an admin now."
        | otherwise = name x <> " is an admin now."
    rulesAreNew = "These rules are new: they have changed since you last read them, or with what you have just signed."
    section _ [] = []
    section title rows = title : map ("  " <>) rows <> [""]
    money = T.pack . showSum
    wrong NotCounted{by, at, why} =
        (if by == reader then "You" else name by) <> ", " <> ago (max 0 (now - at)) <> " ago: " <> because
      where
        because
            | by == reader, why == Reading.SawOther = "you saw other accounts"
            | otherwise = reason why
    negative
        | stalled m = "  (below zero: until it is above again nobody can order, pay or have money back)"
        | otherwise = ""
    member x =
        T.unwords . filter (not . T.null) $
            [ T.justifyLeft 14 ' ' (name x)
            , T.justifyRight 12 ' ' (money (balance x (accounts m)))
            , if x `elem` admins (groupRoster g) then "admin" else ""
            , if x `elem` admins (groupRoster g) || balance x (cashBoxes m) /= 0
                then "holds cash " <> money (balance x (cashBoxes m))
                else ""
            , if x `elem` silentMembers g then "(silent)" else ""
            ]
    purchase c =
        T.intercalate "\n    " $
            (purchaseId c <> ", opened by " <> them (referente c) <> ": " <> status c)
                : Listing.purchaseSource now day listed (purchaseId c)
                    <> stillWanted c
                    <> moved c
                    <> [name u <> " " <> money v | Pledge u v <- accepted c]
                    <> [ name u <> " " <> money v <> " (waiting to be accepted)"
                       | Pledge u v <- pending c
                       ]
                    <> Listing.unevenShown listed (purchaseId c)
                    <> Listing.saidOfOpen listed (purchaseId c)
    stillWanted c
        | permitted c || Positive `elem` answersOn c = []
        | otherwise = maybe [] (wanted (Just (referente c))) (open (ClosePermission (purchaseId c)))
    answersOn c =
        [ authorizationVerdict a
        | a <- answers m
        , authorizationTarget a == ClosePermission (purchaseId c)
        ]
    -- what a vote still waits for; whoever opened the purchase it is about
    wanted buyer q =
        let Lacking{missing, toVote, uncounted, silentCounted, shortfall} = lacking g q
            cancels = case buyer of
                Just who
                    | who == reader -> ["You can cancel the purchase."]
                    | otherwise -> [name who <> ", who opened it, can cancel the purchase."]
                Nothing -> []
            -- where a no holds it, how many yes are missing asks for what cannot come
            held = case shortfall of
                Just (NoHolds _) -> True
                _ -> False
         in [ if n == 1
                then "1 more yes is needed."
                else T.pack (show n) <> " more yes are needed."
            | not held
            , Just n <- [missing]
            ]
                <> ["Can still vote: " <> voters toVote <> "." | not (null toVote)]
                <> ["Silent, counted because they voted: " <> voters silentCounted <> "." | not (null silentCounted)]
                <> ["Silent, not counted: " <> voters uncounted <> "." | not (null uncounted)]
                <> case shortfall of
                    Just (NoHolds who) ->
                        ("With the admins there are now, it can pass only if a no is changed. Said no: " <> voters who <> ".")
                            : [ "An admin who is silent can be removed, and their no goes with them: " <> voters quietNoes <> "."
                              | let quietNoes = filter (`elem` silentCounted) who
                              , not (null quietNoes)
                              ]
                                <> cancels
                    Just (SilentCanReturn who) -> ["It can still pass if a silent admin comes back and says yes: " <> voters who <> "."]
                    Nothing -> []
    -- what the group as it is now does not say of this purchase
    moved c =
        [ "The vote passed without " <> voters silent <> ", silent for too long to count."
        | Just silent <- [Map.lookup (purchaseId c) (votedWithout changes)]
        ]
            <> [ if no
                    then name by <> " refused your pledge of " <> money from <> "."
                    else
                        (if by == reader then "You changed your pledge" else name by <> " changed your pledge")
                            <> (" from " <> money from <> " to " <> money to <> ".")
               | PledgeChange p by from to no <- pledgesChanged changes
               , p == purchaseId c
               ]
    status c
        | permitted c = "ready to be paid"
        -- a yes held stays until a question asked again closes, so show both
        | Positive `elem` answersOn c =
            verdict Positive
                <> maybe "" (\q -> ", asked again: voting, " <> tally q) asked
        | Just q <- asked = "voting, " <> tally q
        | Negative `elem` answersOn c = verdict Negative
        | otherwise = "collecting pledges"
      where
        asked = open (ClosePermission (purchaseId c))
    shares =
        [ T.intercalate "\n    " ((money w <> " to each member: voting, " <> tally q) : wanted Nothing q)
        | (i, q) <- openQuestions (votes m)
        , Just (EqualShare w) <- [lookup i (bindings m)]
        ]
            <> [ money w <> " to each member: " <> verdict (authorizationVerdict a)
               | a <- answers m
               , EqualShare w <- [authorizationTarget a]
               ]
            <> [ T.intercalate "\n    " (("all of it, by what each member spent: voting, " <> tally q) : partedOf what <> wanted Nothing q)
               | (i, q) <- openQuestions (votes m)
               , Just (BySpending what) <- [lookup i (bindings m)]
               ]
            <> [ T.intercalate "\n    " (("all of it, by what each member spent: " <> verdict (authorizationVerdict a)) : partedOf what)
               | a <- answers m
               , BySpending what <- [authorizationTarget a]
               ]
    partedOf what = [name u <> " " <> money v | (u, v) <- partsOf what]
    open t =
        lookup' ((== Just t) . (`lookup` bindings m) . fst) (openQuestions (votes m))
            >>= Just . snd
    lookup' f xs = case filter f xs of
        x : _ -> Just x
        [] -> Nothing
    verdict = \case
        Positive -> "the vote said yes"
        Negative -> "the vote said no"
        Open -> "voting"
    tally q =
        "yes: "
            <> voters (questionAssents q)
            <> ", no: "
            <> voters (questionDissents q)
    voters [] = "nobody"
    voters xs = T.intercalate ", " (map them xs)
    proposal p@Proposal{mutation} =
        T.intercalate "\n    " (heading p : said p mutation)
    said p mutation =
        ["This is about you: the others decide." | othersDecide reader g p]
            <> [ about x <> ": approving this changes nothing."
               | Just why' <- [moot g mutation]
               , let (about, x) = pointless why'
               ]
            <> [ "Another proposal here brings newer rules, and these are in it"
                    <> (if proposer p == reader then ". This one is not needed any more: you can withdraw it." else ": approving that one is enough.")
               | Configure these <- [mutation]
               , or [rulesVersion those > rulesVersion these && those{rulesVersion = rulesVersion these} == these | Proposal{mutation = Configure those} <- proposals g]
               ]
            <> fst (afterwards reader name g m mutation)
            -- who approves these periods reads what whoever proposed them read
            <> [noElection | Configure c <- [mutation], electionsStall c]
            <> [ "If every admin goes silent, members have " <> ago (timeOf c) <> " to choose a new one."
               | Configure c <- [mutation]
               , not (electionsStall c)
               , timeOf c /= timeOf (config g)
               ]
            <> waitsFor p
    timeOf c = electionTime (silence c) (wait c)
    -- whose approval it can still get, as the rules say; what takes effect
    -- with time waits for nobody's
    waitsFor p@Proposal{due}
        | gone || isJust due = []
        | otherwise = case awaited g p of
            -- it has those it needs, and its time starts with the next signature
            []
                | approvalsMissing g p == 0 -> ["It has the approvals it needs without those who are silent. The wait starts with the next thing anyone signs, for example reactivegas group present."]
                | otherwise -> []
            some
                | reader `elem` some -> ["Waits for your approval" <> andOf (filter (/= reader) some) <> ".", missing']
                | otherwise -> ["Waits for the approval of " <> voters some <> ".", missing']
      where
        missing' = case approvalsMissing g p of
            1 -> "Needs 1 more approval."
            n -> "Needs " <> T.pack (show n) <> " more approvals."
    andOf [] = ""
    andOf some = " and that of " <> voters some
    ended Gone{goneMutation, goneProposer, goneWhy} = case goneWhy of
        Pointless m' ->
            let (about, x) = pointless m'
             in "Nothing changed: " <> describe reader name goneMutation <> ". " <> about x <> "."
        ProposerGone x -> halted (notHere x)
        ProposerNotAdmin x -> halted (notAdmin x)
        AdminCounts x
            | x == reader -> halted "You are an admin and are not silent: the admins decide again"
            | otherwise -> halted (name x <> " is an admin and is not silent: the admins decide again")
        WithdrawnBy x
            | x == reader -> halted "You withdrew it"
            | otherwise -> halted (name x <> " withdrew it")
        NotDone -> halted "It could not be done"
      where
        halted because = "Stopped: " <> describe reader name goneMutation <> ", proposed by " <> them goneProposer <> ". " <> because <> "."
    pointless = \case
        NotAMemberAnyMore x -> (notHere, x)
        NotAnAdminAnyMore x -> (notAdmin, x)
        AnAdminAlready x -> (isAdmin', x)
    notHere x
        | x == reader = "You are not in the group any more"
        | otherwise = name x <> " is not in the group any more"
    notAdmin x
        | x == reader = "You are no admin any more"
        | otherwise = name x <> " is no admin any more"
    isAdmin' x
        | x == reader = "You are an admin already"
        | otherwise = name x <> " is an admin already"
    heading Proposal{proposalId, proposer, mutation, approvals, due} =
        T.take 10 proposalId
            <> "  "
            <> describe reader name mutation
            <> ", proposed by "
            <> them proposer
            <> ", approved by "
            <> voters approvals
            <> case due of
                Nothing -> ""
                Just t ->
                    ", takes effect in "
                        <> ago (max 0 (t - now))
                        <> " unless someone silent signs"

rules :: Config -> [Text]
rules Config{silence, wait, threshold, rulesVersion} =
    [ "a purchase needs " <> part threshold <> " of the admins who are active or have already voted on it"
    , "an admin is silent after " <> whole silence <> " without signing"
    , "a decision that passes only because someone is silent waits " <> whole wait <> " from the first signature after the silence"
    ]
        <> [ "a pledge is the most a member pays, and what is not spent goes back to them (money rules " <> T.pack (show rulesVersion) <> ")"
           | rulesVersion >= 3
           ]
        <> [ "the common fund is shared out whole, to each by what they spent on purchases since the last time (money rules " <> T.pack (show rulesVersion) <> ")"
           | sharesBySpending rulesVersion
           ]
  where
    part = \case
        MoreThan a b -> "more than " <> fraction a b
        AtLeast a b -> "at least " <> fraction a b
    fraction a b = T.pack (show a <> "/" <> show b)

{- | What a command says once it has done, or will not do, something about a
member.
-}
data AboutMember
    = -- | Their pledge is accepted, at this much
      TellsAccepted Integer
    | -- | Their pledge is refused and returned
      TellsRefused
    | -- | Their pledge was accepted before, at this much
      TellsAcceptedBefore Integer
    | -- | No pledge of theirs waits
      TellsNoneWaits
    | -- | They are a member
      TellsMember

{- | What is said about a member: whether they are the reader, and how they
are written otherwise.
-}
aboutMember :: Bool -> Text -> AboutMember -> Text
aboutMember yours who = \case
    TellsAccepted v -> pledge <> ", " <> money v <> ", is accepted."
    TellsRefused -> pledge <> " is refused and returned."
    TellsAcceptedBefore v -> pledge <> " is already accepted, at " <> money v <> "."
    TellsNoneWaits -> "No pledge of " <> (if yours then "yours" else who) <> " is waiting."
    TellsMember -> if yours then "You are a member." else who <> " is a member."
  where
    pledge = if yours then "Your pledge" else "The pledge of " <> who
    money = T.pack . showSum

{- | What is said of a request whose introduction was checked: who made it, as
the reader knows them in a group, or that it is the reader.
-}
vouched :: Bool -> Text -> Text -> Text
vouched yours who group = "This is " <> named <> " (checked)."
  where
    named
        | yours = "you, from the group " <> group
        | otherwise = who <> ", as you know them in the group " <> group

{- | Why a purchase that is not open any more takes nothing: it was paid or
closed, and by whom when somebody did it.
-}
notOpen :: Text -> (Text -> Text) -> Text -> Bool -> Maybe Text -> Text
notOpen reader name p paid by =
    p
        <> (if paid then " has already been paid" else " has already been closed")
        <> maybe "" ((" by " <>) . spoken reader name) by
        <> "."

{- | Somebody after a word such as "by", or in a list: the reader is spoken
to, and not named.
-}
spoken :: Text -> (Text -> Text) -> Text -> Text
spoken reader name x = if x == reader then "you" else name x

{- | What a removal, or the end of an admin's role, does to the money of whom
it is about, as the reader is told it, and whether anything of theirs is lost
or stays behind. A proposal says it, and so does the command that brings it
about.
-}
afterwards :: Text -> (Text -> Text) -> Group -> Money -> Mutation -> ([Text], Bool)
afterwards reader name g m = \case
    Remove x
        | x `elem` members (groupRoster g) ->
            let Departure account cash cancelled pledges = going x
             in (removal x, account > 0 || cash /= 0 || not (null cancelled) || not (null pledges))
    Revoke x
        | x `elem` admins (groupRoster g) ->
            let Departure _ cash cancelled _ = going x
             in (revocation x, cash /= 0 || not (null cancelled))
    _ -> ([], False)
  where
    money = T.pack . showSum
    -- what becomes of the money of whoever is removed
    removal x =
        accountOf x
            <> cashOf ("if you are removed", "removed") x
            <> purchasesOf x
            <> pledgesOf x
            <> votesOf x
            <> proposalsOf x
    -- with the role go the cash and the purchases: the account and the
    -- pledges stay theirs
    revocation x =
        cashOf ("if your admin role ends", "without the role") x <> purchasesOf x <> votesOf x <> proposalsOf x
    going x = departure (viewOf g) x m
    accountOf x =
        let account = departingAccount (going x)
         in [ case (account > 0, x == reader) of
                (True, True) -> "If you are removed, " <> money account <> " from your account go to the common fund."
                (True, False) -> "If " <> name x <> " is removed, " <> money account <> " from their account go to the common fund."
                (False, True) -> "If you are removed, nothing goes to the common fund: your account is empty."
                (False, False) -> "If " <> name x <> " is removed, nothing goes to the common fund: the account is empty."
            ]
    cashOf (ifYou, forThem) x =
        let cash = departingCash (going x)
            yours = x == reader
            lost = ", the common fund loses it. If that takes the fund below zero, nobody can order, pay or have money back until it is above again."
         in [ if yours
                then "You hold " <> money cash <> " of the group's cash: " <> ifYou <> lost <> " Give it to another admin first."
                else name x <> " holds " <> money cash <> " of the group's cash: " <> forThem <> lost <> " Another admin should take it over first."
            | cash > 0
            ]
                <> ["If the cash is handed back afterwards, an admin records it on a member's account, and that member gives it to the common fund." | cash > 0]
                <> [ if yours
                        then "You paid " <> money (negate cash) <> " from your own pocket for the group: " <> ifYou <> ", it stays in the common fund."
                        else name x <> " paid " <> money (negate cash) <> " from their own pocket for the group: " <> forThem <> ", it stays in the common fund."
                   | cash < 0
                   ]
    purchasesOf x =
        let cancelled = departingPurchases (going x)
         in [ (if x == reader then "The purchases you opened" else "The purchases " <> name x <> " opened")
                <> " are cancelled and their pledges returned: "
                <> T.intercalate ", " cancelled
                <> "."
            | not (null cancelled)
            ]
    -- a silent admin's answers go with them, any other stays
    votesOf x =
        [ (if x == reader then "You have already voted on " else name x <> " has already voted on ")
            <> T.intercalate ", " about
            <> (if x == reader then ": your vote stays, but the votes needed are counted on the admins who are left. So the result can come at once." else ": that vote stays, but the votes needed are counted on the admins who are left. So the result can come at once, and be another than expected.")
        | x `elem` presentAdmins g
        , let about =
                [ case lookup i (bindings m) of
                    Just (ClosePermission p) -> p
                    _ -> "Common fund"
                | (i, q) <- openQuestions (votes m)
                , x `elem` (questionAssents q <> questionDissents q)
                ]
        , not (null about)
        ]
    -- what they have proposed ends with them
    proposalsOf x =
        [ (if x == reader then "What you have proposed ends without effect: " else "What " <> name x <> " has proposed ends without effect: ")
            <> T.intercalate "; " some
            <> ". Another can propose it again."
        | let some = proposedBy reader name g x
        , not (null some)
        ]
    pledgesOf x =
        let pledges = departingPledges (going x)
         in [ (if x == reader then "Your pledges in others' purchases stay in them: " else name x <> " has pledges in others' purchases, which stay in them: ")
                <> T.intercalate ", " [c <> " " <> money v | (c, v) <- pledges]
                <> ". If one comes back while "
                <> (if x == reader then "you are" else name x <> " is")
                <> " not a member, it goes to the common fund."
            | not (null pledges)
            ]

{- | What somebody has proposed and ends with them, as phrases to the reader:
not what is about themselves, which is what makes them go.
-}
proposedBy :: Text -> (Text -> Text) -> Group -> Text -> [Text]
proposedBy reader name g x =
    [ describe reader name mutation
    | Proposal{proposer, mutation} <- proposals g
    , proposer == x
    , mutation `notElem` [Remove x, Revoke x]
    , isNothing (moot g mutation)
    ]

-- | Said of periods that leave no time to approve an election.
noElection :: Text
noElection = "With these periods, if one day every admin is silent, the members cannot choose a new one: whoever is proposed stops counting before the wait ends. Choose a silence more than five minutes longer than the wait."

-- | A proposed change as a phrase, to the reader.
describe :: Text -> (Text -> Text) -> Mutation -> Text
describe reader name = \case
    Remove x -> "remove " <> spoken reader name x
    Grant x -> "make " <> spoken reader name x <> " an admin"
    Revoke x
        | x == reader -> "end your admin role"
        | otherwise -> "end the admin role of " <> name x
    Elect x -> "choose " <> spoken reader name x <> " as the new admin"
    Configure c -> "change the rules (" <> T.intercalate "; " (rules c) <> ")"
    MoveTo there key -> "move the group to " <> addressText there <> ", whose server signs with the key " <> serverKeyText key
    Accept key -> "accept the key this server signs with, " <> serverKeyText key

-- | A number of seconds in the largest units that fit.
ago :: Integer -> Text
ago s = case spans s of
    [] -> "less than a minute"
    some -> T.unwords some

-- | A period of the rules, with nothing left out: what is read is what is signed.
whole :: Integer -> Text
whole s = case inUnits s <> [plural (s `mod` 60) "second" | s `mod` 60 /= 0] of
    [] -> "less than a minute"
    some -> T.unwords some

-- | The two largest units of a number of seconds, none under a minute.
spans :: Integer -> [Text]
spans = take 2 . inUnits

inUnits :: Integer -> [Text]
inUnits s = go s units
  where
    units = [(86400, "day"), (3600, "hour"), (60, "minute")]
    go _ [] = []
    go r ((k, u) : us)
        | r >= k = plural (r `div` k) u : go (r `mod` k) us
        | otherwise = go r us

plural :: Integer -> Text -> Text
plural n u = T.pack (show n) <> " " <> u <> if n == 1 then "" else "s"

{- | What moved one account, or the common fund, latest first: the day, the
amount, the account after it, and what happened.
-}
accountHistory ::
    -- | Who reads
    Text ->
    (Text -> Text) ->
    -- | The day of an instant
    (Integer -> Text) ->
    Text ->
    History ->
    [Text]
accountHistory reader name day k h = case rows of
    [] -> []
    _ -> movedHeading : rows
  where
    rows =
        [ movedLine day movedAt l (happened k m)
        | m@Movement{movedAt, entries} <- reverse (movements h)
        , l <- entries
        , account l == k
        ]
    happened who Movement{cause, movedBy, strangers} = case cause of
        PledgeChanged p
            | theirs -> pledgesGone <> " to " <> p <> " changed" <> by' " by " <> notHere
        PledgeRefused p
            | theirs -> pledgesGone <> " back: refused for " <> p <> by' " by " <> notHere
        RestBack p
            | theirs -> "not spent on " <> p <> notHere
        PurchaseCancelled p why
            | theirs -> pledgesGone <> " back: " <> p <> " was cancelled" <> cancelled why <> notHere
        Deposited -> "deposit" <> recorded
        Withdrawn -> "cash given back" <> recorded
        Donated -> "given to the common fund" <> by' " by "
        DonatedCash -> "donation" <> recorded
        Shared -> "share of the common fund" <> recorded
        Pledged p -> "pledge to " <> p
        PledgeChanged p -> "pledge to " <> p <> " changed" <> by' " by "
        PledgeRefused p -> "pledge back: refused for " <> p <> by' " by "
        RestBack p -> "not spent on " <> p
        Handed _ -> "cash handed over"
        PurchaseCancelled p why -> "pledge back: " <> p <> " was cancelled" <> cancelled why
        CashTaken x lost
            | x == reader -> "the group's cash you held, as you " <> goneYou lost
            | otherwise -> "the group's cash held by " <> name x <> ", who " <> gone lost
        AccountToFund x lost
            | x /= who, x == reader -> "your account, as you " <> goneYou lost
            | x /= who -> "the account of " <> name x <> ", who " <> gone lost
            | lost == RemovedFromGroup -> "to the common fund, on being removed from the group"
            | otherwise -> "to the common fund, on leaving the group"
      where
        -- what came to the common fund of those who are members no more
        theirs = who == commonFundKey && not (null strangers)
        those = T.intercalate " and " (map (spoken reader name) strangers)
        pledgesGone
            | strangers == [reader] = "your pledge"
            | otherwise = (if length strangers == 1 then "pledge of " else "pledges of ") <> those
        notHere = "; " <> those <> wasNot
        wasNot
            | strangers == [reader] = " were not a member then"
            | length strangers == 1 = " was not a member then"
            | otherwise = " were not members then"
        recorded = by' ", recorded by "
        by' words' = maybe "" ((words' <>) . spoken reader name) movedBy
        cancelled = \case
            ByBuyer -> by' " by "
            ByVote -> ", the vote said no"
            BuyerGone lost -> ", its buyer " <> gone lost
    gone = \case
        LeftGroup -> "left the group"
        RemovedFromGroup -> "was removed from the group"
        NotAdminAnyMore -> "is no admin any more"
    goneYou = \case
        LeftGroup -> "left the group"
        RemovedFromGroup -> "were removed from the group"
        NotAdminAnyMore -> "are no admin any more"

-- | What moved the cash of the group this admin holds, latest first.
cashHistory :: Text -> (Text -> Text) -> (Integer -> Text) -> Text -> History -> [Text]
cashHistory reader name day k h = case rows of
    [] -> []
    _ -> movedHeading : rows
  where
    rows =
        [ movedLine day movedAt l (happened l m)
        | m@Movement{movedAt, boxes} <- reverse (movements h)
        , l <- boxes
        , account l == k
        ]
    happened l Movement{cause, movedBy, entries} = case cause of
        Deposited -> "cash from " <> whose entries
        Withdrawn -> "cash given back to " <> whose entries
        DonatedCash -> "cash for the common fund"
        Handed from
            | amount l > 0 -> "cash handed over by " <> who from
            | otherwise -> "cash handed to " <> maybe "" who movedBy
        RestBack p -> "paid for " <> p
        CashTaken _ _ -> "taken out of the common fund, as you are no admin any more"
        _ -> ""
    whose entries = T.intercalate " and " [who (account e) | e <- entries]
    who = spoken reader name

movedHeading :: Text
movedHeading = movedRow "day" "amount" "after" "what happened"

movedLine :: (Integer -> Text) -> Integer -> Line -> Text -> Text
movedLine day at Line{amount, balanceAfter} = movedRow (day at) ((if amount > 0 then "+" else "") <> T.pack (showSum amount)) (T.pack (showSum balanceAfter))

movedRow :: Text -> Text -> Text -> Text -> Text
movedRow a b c d = T.justifyLeft 10 ' ' a <> " " <> T.justifyRight 11 ' ' b <> " " <> T.justifyRight 11 ' ' c <> "  " <> d

-- | The purchases that are over, latest first, with what each one paid.
purchaseHistory :: Text -> (Text -> Text) -> (Integer -> Text) -> (Text -> Integer -> [Text]) -> History -> [Text]
purchaseHistory reader name day said h = concatMap purchase (reverse (zip (over h) times))
  where
    -- a name can be used again once its purchase is over
    times = [1 + genericLength (filter ((== overPurchase o) . overPurchase) (take n (over h))) | (n, o) <- zip [0 ..] (over h)]
    purchase (Over{overPurchase, boughtBy, shares, hadPledged, overAt, overBy, outcome, toFund, wasOf}, time) =
        (overPurchase <> ", " <> ended <> " on " <> day overAt)
            : [ "  " <> name u <> " " <> money v <> returned u
              | Pledge u v <- shares
              ]
                <> ["  the day the goods arrive: " <> arrives | outcome == Movements.Paid, Just arrives <- [wasOf >>= buyArrives]]
                <> map ("  " <>) (said overPurchase time)
      where
        ended = case outcome of
            Movements.Paid -> "bought by " <> them boughtBy <> ": paid " <> money (sum (map pledgeAmount shares))
            Cancelled why -> "opened by " <> them boughtBy <> ": " <> cancelled why
        cancelled = \case
            ByBuyer -> "cancelled" <> maybe "" ((" by " <>) . them) overBy
            ByVote -> "cancelled after the vote said no"
            BuyerGone LeftGroup -> "cancelled when " <> them boughtBy <> " left the group,"
            BuyerGone RemovedFromGroup -> "cancelled when " <> them boughtBy <> was <> " removed from the group,"
            BuyerGone NotAdminAnyMore -> "cancelled when " <> them boughtBy <> " stopped being an admin,"
        was = if boughtBy == reader then " were" else " was"
        returned u
            | outcome == Movements.Paid =
                mconcat
                    [ " of " <> money most <> " pledged, " <> money (most - v) <> (if u `elem` toFund then " to the common fund" else " back")
                    | Pledge x most <- hadPledged
                    , x == u
                    , Pledge y v <- shares
                    , y == u
                    , v < most
                    ]
            | u `elem` toFund = ", to the common fund"
            | otherwise = ", returned"
    them = spoken reader name
    money = T.pack . showSum

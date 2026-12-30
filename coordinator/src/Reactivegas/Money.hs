{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Money
Description : The money rules of a buying group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Haskell form of the Lean modules @Reactivegas.State@ and
@Reactivegas.Step@: member accounts, admins' cash boxes, purchases with
the money pledged to them, and the votes that decide purchases.

Amounts are integers in the smallest unit of the group's currency.
Membership is never stored here: every rule reads it from the
'GroupView' of the action being judged.

The Lean step answers a refusal without a reason. Here each guard has
its own 'Refusal', so a person can be told why; a refusal changes
nothing in either.
-}
module Reactivegas.Money (
    -- * Vocabulary
    Purchase (..),
    PurchaseId,
    Pledge (..),
    Target (..),
    Sharing (..),
    parts,
    paidParts,
    Authorization (..),
    Event (..),
    Refusal (..),

    -- * State
    Money (..),
    noMoney,
    balance,
    commonFund,
    commonFundKey,
    stalled,
    escrow,
    conserved,
    answers,
    votesDecided,
    onlyAnswers,
    onlyThisRound,
    Departure (..),
    departure,
    Consequence (..),
    consequences,

    -- * Steps
    applyChange,
    applyEvent,
    askSharing,
    lastAnswer,
    agreedSharing,
    goneSince,
    paySharing,
    hold,
    comeBack,
    openedBefore,
) where

import Data.List (find, foldl', partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import KelGroups.App (Change (..), Happening (..))
import KelGroups.GroupView (
    GroupView,
    hasAdmin,
    isAdmin,
    isMember,
    members,
    silentAdmins,
 )
import KelGroups.Vote.Event (VoteEvent (..))
import KelGroups.Vote.Fold (
    applyVoteEventChecked,
    closeProposerQuestions,
    sweepClosures,
 )
import KelGroups.Vote.State (
    ClosureRecord (..),
    Question (..),
    VoteState (..),
    emptyVoteState,
    lookupQuestion,
 )
import KelGroups.Vote.Types (
    Ballot,
    ClosureCause (..),
    QuestionId,
    QuestionKind (Collective),
    Threshold,
    Verdict (..),
 )
import KelGroups.Vote.Validate (VoteError (..))

-- | Name of an open purchase (Lean @CollId@).
type PurchaseId = Text

-- | Money one member committed to one purchase.
data Pledge = Pledge
    { pledgeMember :: Text
    , pledgeAmount :: Integer
    }
    deriving stock (Eq, Ord, Show)

-- | An open purchase (Lean @Collection@).
data Purchase = Purchase
    { purchaseId :: PurchaseId
    , referente :: Text
    -- ^ The admin who opened it and will pay the supplier
    , permitted :: Bool
    -- ^ The group voted that it may be closed
    , accepted :: [Pledge]
    , pending :: [Pledge]
    , ownWaits :: Bool
    {- ^ The buyer accepts their own pledge as they do the others', as in every
    purchase an earlier program opened. Not in the model, where it never waits
    -}
    }
    deriving stock (Eq, Ord, Show)

-- | What one closed vote may be spent on, fixed when its question opens.
data Target
    = -- | Permission to close this purchase
      ClosePermission PurchaseId
    | -- | Pay every member this share out of the common fund
      EqualShare Integer
    | -- | Share out the whole common fund by what each member spent
      BySpending Sharing
    deriving stock (Eq, Ord, Show)

{- | Sharing out the common fund, as it was when the admins were asked: which
sharing out of the group it would be, what the fund held, what each member had
spent since the one before, and how many had left the group since then.
Everybody's part follows from it.
-}
data Sharing = Sharing
    { sharingRound :: Integer
    , sharingFund :: Integer
    , sharingSpent :: [(Text, Integer)]
    , sharingLeft :: Int
    }
    deriving stock (Eq, Ord, Show)

{- | Everybody's part: the fund, times what they spent, over what everybody
spent, in whole cents (Lean @parts@).
-}
parts :: Sharing -> [(Text, Integer)]
parts Sharing{sharingFund, sharingSpent} =
    [(u, if inAll == 0 then 0 else sharingFund * v `div` inAll) | (u, v) <- sharingSpent]
  where
    inAll = sum (map snd sharingSpent)

{- | Did this member leave the group after this was asked? Who came back later
did too. The first argument is who left since the fund was last shared out, the
last one first.
-}
goneSince :: [Text] -> Sharing -> Text -> Bool
goneSince left what = (`elem` take (length left - sharingLeft what) left)

{- | The parts of those who were members all the time since the question: what is
paid. Who left since the fund was last shared out is the first argument.
-}
paidParts :: [Text] -> GroupView -> Sharing -> [(Text, Integer)]
paidParts left view what = [x | x@(u, _) <- parts what, isMember u view, not (goneSince left what u)]

{- | An admin asks the admins, together, to share out the fund as it is now:
not while they are voting on it already (Lean @asked@).
-}
askSharing :: Threshold -> GroupView -> Text -> QuestionId -> Sharing -> Money -> Either Refusal Money
askSharing threshold view signer q what s = do
    unusedId q s
    demand SignerNotAdmin (isAdmin signer view)
    demand AskedAlready (null [() | (_, BySpending other) <- bindings s, sharingRound other == sharingRound what])
    demand NothingToShare (any ((> 0) . snd) (parts what))
    prune <$> askedAbout threshold view signer q (BySpending what) s

{- | The last answer of the admins about sharing out the fund as it is counted
now: a newer one takes the place of the older, a no as well as a yes. One from
before the fund was last shared out is not, nor a question that was taken back
(Lean @standing@).
-}
lastAnswer :: Integer -> Money -> Maybe Authorization
lastAnswer now s = listToMaybe (reverse [a | a@Authorization{authorizationTarget = BySpending what} <- answers s, sharingRound what == now])

{- | What the admins said yes to under this question, not paid yet, with no
answer after it (Lean @agreed@).
-}
agreedSharing :: Integer -> QuestionId -> Money -> Maybe Sharing
agreedSharing now q s = case lastAnswer now s of
    Just Authorization{authorizationQuestion, authorizationTarget = BySpending what, authorizationVerdict = Positive}
        | authorizationQuestion == q -> Just what
    _ -> Nothing

{- | An admin pays the parts out of the fund, when it still holds them. No
answer about sharing out is left to be used (Lean @handedOut@).
-}
paySharing :: [Text] -> GroupView -> Text -> Sharing -> Money -> Either Refusal Money
paySharing left view signer what s = do
    demand SignerNotAdmin (isAdmin signer view)
    demand CommonFundTooLow (commonFund s >= total)
    pure
        s
            { accounts = foldl' (\m (u, v) -> bump u v m) (bump commonFundKey (negate total) (accounts s)) rows
            , authorizations = filter (not . bySpending . authorizationTarget) (authorizations s)
            }
  where
    rows = paidParts left view what
    total = sum (map snd rows)
    bySpending = \case
        BySpending _ -> True
        _ -> False

-- | A closed vote not spent yet (Lean @LiveAuth@).
data Authorization = Authorization
    { authorizationQuestion :: QuestionId
    , authorizationTarget :: Target
    , authorizationVerdict :: Verdict
    }
    deriving stock (Eq, Ord, Show)

-- | What a member can sign (Lean @AppEvent@).
data Event
    = OpenPurchase PurchaseId
    | GrantPermission PurchaseId
    | DenyPermission PurchaseId
    | Deposit Text Integer
    | Withdraw Text Integer
    | TransferCash Text Integer
    | -- | Money of one's own account, for the common fund
      Donate Integer
    | {- | Cash for the common fund in the signer's box, as earlier programs
      wrote it. Read in groups that have it, never written, and not in the
      model
      -}
      DonateCash Integer
    | ShareOut Integer
    | MakePledge Text PurchaseId Integer
    | AcceptPledge Text PurchaseId
    | RefusePledge Text PurchaseId
    | CorrectPledge Text PurchaseId Integer
    | ClosePurchase PurchaseId
    | FailPurchase PurchaseId
    | AskQuestion QuestionId QuestionKind
    | CastBallot QuestionId Ballot
    | RenounceQuestion QuestionId
    | -- | A collective question; its closure authorizes exactly the target
      AskBound QuestionId Target
    deriving stock (Eq, Ord, Show)

-- | Why an event is refused.
data Refusal
    = SignerNotAdmin
    | SignerNotReferente
    | SignerNotOwner
    | SignerIsSubject
    | NotAMember
    | NotAnAdmin
    | PurchaseExists
    | NoSuchPurchase
    | NoSuchPledge
    | AlreadyPledged
    | AmountNotPositive
    | AmountNegative
    | BalanceTooLow
    | CommonFundTooLow
    | CommonFundNegative
    | PurchaseNotPermitted
    | PledgesPending
    | NoAuthorization
    | QuestionIdUsed
    | -- | The common fund, or what was spent, gives nobody a cent
      NothingToShare
    | -- | The admins are voting on sharing out the common fund
      AskedAlready
    | VoteRefused VoteError
    deriving stock (Eq, Ord, Show)

-- | Everything the money rules remember (Lean @State@).
data Money = Money
    { accounts :: Map Text Integer
    -- ^ What the group owes each member; the common fund has its own key
    , cashBoxes :: Map Text Integer
    -- ^ What each admin owes the group
    , purchases :: [Purchase]
    , votes :: VoteState
    , bindings :: [(QuestionId, Target)]
    -- ^ What the open questions decide
    , authorizations :: [Authorization]
    }
    deriving stock (Eq, Show)

-- | A group that has moved no money.
noMoney :: Money
noMoney =
    Money
        { accounts = Map.empty
        , cashBoxes = Map.empty
        , purchases = []
        , votes = emptyVoteState
        , bindings = []
        , authorizations = []
        }

{- | The key of the common fund among the accounts. A member's key is an
identifier derived from a digest, so none can be equal to it.
-}
commonFundKey :: Text
commonFundKey = "comune"

-- | An absent key holds zero.
balance :: Text -> Map Text Integer -> Integer
balance = Map.findWithDefault 0

commonFund :: Money -> Integer
commonFund = balance commonFundKey . accounts

-- | The common fund is negative: no money goes out until a donation.
stalled :: Money -> Bool
stalled s = commonFund s < 0

-- | Money pledged to open purchases.
escrow :: Money -> Integer
escrow s =
    sum [pledgeAmount pl | c <- purchases s, pl <- accepted c <> pending c]

{- | The books balance: the cash held by the admins is what the group owes
its members plus what is pledged.
-}
conserved :: Money -> Bool
conserved s = sum (cashBoxes s) == sum (accounts s) + escrow s

bump :: Text -> Integer -> Map Text Integer -> Map Text Integer
bump = Map.insertWith (+)

refundAll :: [Pledge] -> Map Text Integer -> Map Text Integer
refundAll pls m = foldr (\(Pledge u v) -> bump u v) m pls

{- | Who a pledge goes back to: whoever made it, and the common fund once they
are a member no more (Lean @payee@). The pledge stays in its purchase until
then.
-}
payee :: GroupView -> Text -> Text
payee view u
    | isMember u view = u
    | otherwise = commonFundKey

-- | The pledges as they are given back (Lean @toPayees@).
toPayees :: GroupView -> [Pledge] -> [Pledge]
toPayees view = map (\(Pledge u v) -> Pledge (payee view u) v)

-- | An open purchase and the others.
pull :: PurchaseId -> [Purchase] -> Either Refusal (Purchase, [Purchase])
pull c cs = case partition ((== c) . purchaseId) cs of
    (x : more, rest) -> Right (x, more <> rest)
    ([], _) -> Left NoSuchPurchase

-- | A member's pledge in a list and the others.
splitMember :: Text -> [Pledge] -> Maybe (Integer, [Pledge])
splitMember u pls = case break ((== u) . pledgeMember) pls of
    (before, Pledge _ v : after) -> Just (v, before <> after)
    (_, []) -> Nothing

demand :: Refusal -> Bool -> Either Refusal ()
demand r ok = if ok then Right () else Left r

-- --------------------------------------------------------
-- The economic core (Lean @step@)
-- --------------------------------------------------------

{- | One economic event by a signer, against the view of its action.
Permissions, denials and equal shares are decided by a vote and come in
through 'applyEvent' only.
-}
step :: GroupView -> Text -> Event -> Money -> Either Refusal Money
step view signer event s = case event of
    OpenPurchase c -> do
        admin
        demand PurchaseExists $ all ((/= c) . purchaseId) (purchases s)
        pure s{purchases = Purchase c signer False [] [] False : purchases s}
    GrantPermission c -> do
        (col, rest) <- pull c (purchases s)
        admin
        pure s{purchases = col{permitted = True} : rest}
    DenyPermission c -> do
        (col, rest) <- pull c (purchases s)
        admin
        pure (refund col rest)
    Deposit u v -> do
        admin
        member u
        demand SignerIsSubject (signer /= u)
        demand AmountNotPositive (v > 0)
        pure
            s
                { accounts = bump u v (accounts s)
                , cashBoxes = bump signer v (cashBoxes s)
                }
    Withdraw u v -> do
        admin
        member u
        demand SignerIsSubject (signer /= u)
        demand AmountNotPositive (v > 0)
        demand BalanceTooLow (balance u (accounts s) >= v)
        flowing
        pure
            s
                { accounts = bump u (negate v) (accounts s)
                , cashBoxes = bump signer (negate v) (cashBoxes s)
                }
    TransferCash from v -> do
        admin
        -- The status is enough: cash can be collected from a silent admin.
        demand NotAnAdmin (hasAdmin from view)
        demand SignerIsSubject (signer /= from)
        demand AmountNotPositive (v > 0)
        pure
            s
                { cashBoxes = bump signer v (bump from (negate v) (cashBoxes s))
                }
    -- Out of the account of whoever gives: no admin has a part in it, and it
    -- goes through while the common fund is negative, which it cures.
    Donate v -> do
        member signer
        demand AmountNotPositive (v > 0)
        demand BalanceTooLow (balance signer (accounts s) >= v)
        pure
            s
                { accounts = bump commonFundKey v (bump signer (negate v) (accounts s))
                }
    DonateCash v -> do
        admin
        demand AmountNotPositive (v > 0)
        pure
            s
                { accounts = bump commonFundKey v (accounts s)
                , cashBoxes = bump signer v (cashBoxes s)
                }
    ShareOut w -> do
        admin
        demand AmountNotPositive (w > 0)
        let everyone = members view
            total = fromIntegral (length everyone) * w
        demand CommonFundTooLow (commonFund s >= total)
        pure
            s
                { accounts =
                    foldr
                        (`bump` w)
                        (bump commonFundKey (negate total) (accounts s))
                        everyone
                }
    MakePledge u c v -> do
        (col, rest) <- pull c (purchases s)
        demand SignerNotOwner (signer == u)
        member u
        demand AlreadyPledged $
            all ((/= u) . pledgeMember) (accepted col <> pending col)
        demand AmountNotPositive (v > 0)
        demand BalanceTooLow (balance u (accounts s) >= v)
        flowing
        pure
            s
                { accounts = bump u (negate v) (accounts s)
                , purchases = placed (Pledge u v) col : rest
                }
    AcceptPledge u c -> do
        (col, rest) <- pull c (purchases s)
        (v, others) <- pledgeOf u (pending col)
        ownPurchase col
        flowing
        pure
            s
                { purchases =
                    col{pending = others, accepted = Pledge u v : accepted col}
                        : rest
                }
    RefusePledge u c -> do
        (col, rest) <- pull c (purchases s)
        (v, left) <- case splitMember u (pending col) of
            Just (v, others) -> pure (v, col{pending = others})
            Nothing -> do
                demand NoSuchPledge (u == referente col && not (ownWaits col))
                (v, others) <- pledgeOf u (accepted col)
                pure (v, col{accepted = others})
        ownPurchase col
        pure
            s
                { accounts = bump (payee view u) v (accounts s)
                , purchases = left : rest
                }
    CorrectPledge u c v' -> do
        (col, rest) <- pull c (purchases s)
        case splitMember u (accepted col) of
            Just (v, others) -> do
                ownPurchase col
                corrected u v v'
                pure
                    s
                        { accounts = bump (payee view u) (v - v') (accounts s)
                        , purchases =
                            col{accepted = Pledge u v' : others} : rest
                        }
            Nothing -> do
                (v, others) <- pledgeOf u (pending col)
                demand SignerNotOwner (signer == u)
                corrected u v v'
                pure
                    s
                        { accounts = bump u (v - v') (accounts s)
                        , purchases =
                            col{pending = [Pledge u v' | v' /= 0] <> others}
                                : rest
                        }
    ClosePurchase c -> do
        (col, rest) <- pull c (purchases s)
        ownPurchase col
        demand PurchaseNotPermitted (permitted col)
        demand PledgesPending (null (pending col))
        flowing
        let spent = sum (map pledgeAmount (accepted col))
        pure
            s
                { cashBoxes = bump (referente col) (negate spent) (cashBoxes s)
                , purchases = rest
                }
    FailPurchase c -> do
        (col, rest) <- pull c (purchases s)
        ownPurchase col
        demand PledgesPending (null (pending col))
        pure (refund col rest)
    AskQuestion{} -> Left NoAuthorization
    CastBallot{} -> Left NoAuthorization
    RenounceQuestion{} -> Left NoAuthorization
    AskBound{} -> Left NoAuthorization
  where
    admin = demand SignerNotAdmin (isAdmin signer view)
    member u = demand NotAMember (isMember u view)
    flowing = demand CommonFundNegative (not (stalled s))
    pledgeOf u = maybe (Left NoSuchPledge) Right . splitMember u
    ownPurchase col = do
        admin
        demand SignerNotReferente (referente col == signer)
    corrected u v v' = do
        demand AmountNegative (v' >= 0)
        demand BalanceTooLow (balance u (accounts s) + v - v' >= 0)
    refund col rest =
        s
            { accounts = refundAll (toPayees view (accepted col <> pending col)) (accounts s)
            , purchases = rest
            }

{- | Where a new pledge goes: it waits for the buyer, and the buyer's own waits
for nobody (Lean @placePledge@).
-}
placed :: Pledge -> Purchase -> Purchase
placed p col
    | referente col == pledgeMember p && not (ownWaits col) = col{accepted = p : accepted col}
    | otherwise = col{pending = p : pending col}

{- | A purchase just opened, as an earlier program opened it: its buyer's own
pledge waits to be accepted.
-}
openedBefore :: PurchaseId -> Money -> Money
openedBefore c s = s{purchases = [if purchaseId p == c then p{ownWaits = True} else p | p <- purchases s]}

{- | A member's order comes to this much: it is what they have pledged to the
purchase from now on, in place of what they had, and the buyer accepts it
again. Nothing is moved when their account does not hold the difference
(Lean @Buying.order@).
-}
hold :: GroupView -> Text -> PurchaseId -> Integer -> Money -> Either Refusal Money
hold view u c v s = do
    demand NotAMember (isMember u view)
    (col, rest) <- pull c (purchases s)
    let theirs = (== u) . pledgeMember
        before = sum [pledgeAmount p | p <- accepted col <> pending col, theirs p]
        others = filter (not . theirs)
    demand CommonFundNegative (v <= before || not (stalled s))
    demand BalanceTooLow (balance u (accounts s) + before - v >= 0)
    pure
        s
            { accounts = bump u (before - v) (accounts s)
            , purchases =
                (if v > 0 then placed (Pledge u v) else id)
                    col{accepted = others (accepted col), pending = others (pending col)}
                    : rest
            }

{- | What was pledged and not spent: it is in the buyer's cash still, and on the
members' accounts again (Lean @Buying.returned@).
-}
comeBack :: GroupView -> Text -> [Pledge] -> Money -> Money
comeBack view buyer left s =
    s
        { accounts = refundAll (toPayees view left) (accounts s)
        , cashBoxes = bump buyer (sum (map pledgeAmount left)) (cashBoxes s)
        }

-- --------------------------------------------------------
-- Votes that decide money
-- --------------------------------------------------------

{- | Install a new vote payload: every question it closed that was opened
with a target mints an authorization. One the votes decided replaces any unused
one for the same target; one nobody voted on is kept only when there is none
(Lean @syncAuth@).
-}
installVotes :: VoteState -> Money -> Money
installVotes vs s =
    s
        { votes = vs
        , bindings = filter (isJust . (`lookupQuestion` vs) . fst) (bindings s)
        , authorizations =
            foldl' supersede (authorizations s) (mapMaybe mint fresh)
        }
  where
    -- An answer the votes decided replaces the unused one about the same
    -- thing; one nobody voted on is held only when nothing is (Lean
    -- @supersede@)
    supersede held (a, decided)
        | decided || not (any (about a) held) =
            filter (not . about a) held <> [a]
        | otherwise = held
    about a = (== authorizationTarget a) . authorizationTarget
    before = map closureQuestionId (closed (votes s))
    fresh = filter ((`notElem` before) . closureQuestionId) (closed vs)
    mint r = do
        target <- lookup (closureQuestionId r) (bindings s)
        pure
            ( Authorization (closureQuestionId r) target (closureVerdict r)
            , votesDecided (closureCause r)
            )

{- | Whether a closure is the group's answer: the votes reached the threshold,
also where a silent admin stopped counting. A question withdrawn, or closed
because its asker left or was removed, is not one (Lean @votesDecided@).
-}
votesDecided :: ClosureCause -> Bool
votesDecided = \case
    Tally -> True
    FranchiseChange -> True
    Renounced -> False
    ProposerDeparted -> False

{- | The unused answers the group gave by voting. A question taken back, or whose
asker went, leaves a no that decides nothing: it is kept as earlier programs
kept it, and nobody can use it (Lean @votedNo@). What people read shows these
alone ('onlyAnswers'); the state a signer saw ("Reactivegas.Reading") has them all.
-}
answers :: Money -> [Authorization]
answers s = filter voted (authorizations s)
  where
    voted a = any (decides a) (closed (votes s))
    decides a r =
        closureQuestionId r == authorizationQuestion a && votesDecided (closureCause r)

-- | The money with only the answers the group gave, for people to read.
onlyAnswers :: Money -> Money
onlyAnswers s = s{authorizations = answers s}

{- | The money without the votes about sharing out the fund that decide nothing
any more, for people to read. Where the fund is shared out by what was spent,
the first argument, these are the ones asked before it was last shared out,
an answer with a newer one after it, and an equal share for each.
-}
onlyThisRound :: Bool -> Integer -> Money -> Money
onlyThisRound bySpending now s =
    s
        { votes = (votes s){openQuestions = filter (not . maybe False past . (`lookup` bindings s) . fst) (openQuestions (votes s))}
        , bindings = filter (not . past . snd) (bindings s)
        , authorizations = filter decides (authorizations s)
        }
  where
    decides a = case authorizationTarget a of
        BySpending _ -> Just a == lastAnswer now s
        target -> not (past target)
    past = \case
        BySpending what -> sharingRound what /= now
        EqualShare _ -> bySpending
        ClosePermission _ -> False

{- | Drop what concerns a purchase that has left, so a reused name never
inherits it (Lean @pruneAuth@).
-}
prune :: Money -> Money
prune s =
    s
        { bindings = filter (standing s . snd) (bindings s)
        , authorizations =
            filter (standing s . authorizationTarget) (authorizations s)
        }

standing :: Money -> Target -> Bool
standing s = \case
    ClosePermission c -> any ((== c) . purchaseId) (purchases s)
    EqualShare _ -> True
    BySpending _ -> True

-- | Spend one authorization for exactly this target and verdict.
spend :: Target -> Verdict -> Money -> Either Refusal Money
spend target verdict s =
    case break wanted (authorizations s) of
        (before, _ : after) -> Right s{authorizations = before <> after}
        (_, []) -> Left NoAuthorization
  where
    wanted a =
        authorizationTarget a == target && authorizationVerdict a == verdict

-- --------------------------------------------------------
-- Production steps
-- --------------------------------------------------------

{- | The consequences of one change to the members, from the views before
and after it (Lean @baseHook@). It cannot refuse the change.

Someone losing the admin status, silent or not, has their purchases
cancelled, the pledges refunded and their cash box charged to the common
fund. Someone leaving the group leaves their account to the common fund,
and the questions they proposed are closed as refused.

A silent admin's ballot goes on counting while they hold the role; losing
it, they take their ballots with them.

Every change can alter who votes, so the open questions are judged again:
one can close although nobody voted.
-}
applyChange :: Happening -> Money -> Money
applyChange happening@Happening{change, before, after, threshold} s =
    prune (installVotes swept settled)
  where
    settled = foldl' (\money (_, apply) -> apply money) s (consequences happening s)
    departed = case change of
        Removed k -> closeProposerQuestions k (quiet k)
        Revoked k -> quiet k
        _ -> votes s
    quiet k
        | k `elem` silentAdmins before = withoutBallots k (votes s)
        | otherwise = votes s
    swept = sweepClosures threshold after departed

-- | One thing a change to the members does to the money.
data Consequence
    = -- | A purchase of somebody who is no admin any more is cancelled
      PurchaseDropped Purchase
    | -- | Their cash box is taken out of the common fund
      CashWrittenOff Text
    | -- | The account of somebody who left goes to the common fund
      AccountClosed Text
    deriving stock (Eq, Show)

{- | What a change to the members does to the money, one thing at a time and
in the order 'applyChange' does them.
-}
consequences :: Happening -> Money -> [(Consequence, Money -> Money)]
consequences Happening{change, before, after} s = case change of
    Removed k ->
        (if hasAdmin k before then windUp before k s else [])
            <> [(AccountClosed k, absorb k)]
    Revoked k
        | hasAdmin k before && not (hasAdmin k after) -> windUp before k s
    _ -> []

withoutBallots :: Text -> VoteState -> VoteState
withoutBallots k vs = vs{openQuestions = map (fmap without) (openQuestions vs)}
  where
    without q =
        q
            { questionAssents = filter (/= k) (questionAssents q)
            , questionDissents = filter (/= k) (questionDissents q)
            }

-- | What leaving the group does to somebody's money.
data Departure = Departure
    { departingAccount :: Integer
    -- ^ Goes to the common fund, with the pledges that come back first
    , departingCash :: Integer
    {- ^ Taken out of the common fund with their cash box; below zero it is
    what the group owed them, which stays in the fund
    -}
    , departingPurchases :: [PurchaseId]
    -- ^ Opened by them: cancelled
    , departingPledges :: [(PurchaseId, Integer)]
    -- ^ Their pledges in the purchases that go on: they stay there
    }
    deriving stock (Eq, Show)

-- | As 'applyChange' would do it, on the group this view and money are of.
departure :: GroupView -> Text -> Money -> Departure
departure view k s
    | hasAdmin k view =
        Departure
            (balance k (accounts (foldl' (\money (_, apply) -> apply money) s (windUp view k s))))
            (balance k (cashBoxes s))
            [purchaseId c | c <- purchases s, referente c == k]
            (staying [c | c <- purchases s, referente c /= k])
    | otherwise =
        Departure (balance k (accounts s)) 0 [] (staying (purchases s))
  where
    staying going =
        [ (purchaseId c, v)
        | c <- going
        , Pledge u v <- accepted c <> pending c
        , u == k
        ]

absorb :: Text -> Money -> Money
absorb k s =
    s
        { accounts =
            bump commonFundKey own (bump k (negate own) (accounts s))
        }
  where
    own = balance k (accounts s)

-- | What ends the admin status of somebody, one thing at a time.
windUp :: GroupView -> Text -> Money -> [(Consequence, Money -> Money)]
windUp view k s =
    [ (PurchaseDropped c, cancel view (purchaseId c))
    | c <- purchases s
    , referente c == k
    ]
        <> [(CashWrittenOff k, takeCash k)]

cancel :: GroupView -> PurchaseId -> Money -> Money
cancel view c s =
    s
        { accounts = refundAll (toPayees view refunds) (accounts s)
        , purchases = kept
        }
  where
    (gone, kept) = partition ((== c) . purchaseId) (purchases s)
    refunds = concatMap (\p -> accepted p <> pending p) gone

takeCash :: Text -> Money -> Money
takeCash k s =
    s
        { accounts = bump commonFundKey (negate cash) (accounts s)
        , cashBoxes = bump k (negate cash) (cashBoxes s)
        }
  where
    cash = balance k (cashBoxes s)

voteOn :: Threshold -> GroupView -> Text -> VoteEvent -> Money -> Either Refusal Money
voteOn threshold view signer ev s = case applyVoteEventChecked threshold view (votes s) signer ev of
    Left err -> Left (VoteRefused err)
    Right vs -> Right (installVotes vs s)

-- | The admins are asked together about this.
askedAbout :: Threshold -> GroupView -> Text -> QuestionId -> Target -> Money -> Either Refusal Money
askedAbout threshold view signer q target s =
    voteOn threshold view signer (OpenQuestion q Collective) s{bindings = (q, target) : bindings s}

-- | A question is asked under a name that was never used for one.
unusedId :: QuestionId -> Money -> Either Refusal ()
unusedId q s =
    demand QuestionIdUsed $
        isNothing (lookupQuestion q (votes s))
            && isNothing (find ((== q) . closureQuestionId) (closed (votes s)))

{- | One event signed by a member, or the reason it is refused
(Lean @appFold@).
-}
applyEvent ::
    Threshold -> GroupView -> Text -> Event -> Money -> Either Refusal Money
applyEvent threshold view signer event s =
    prune <$> case event of
        AskQuestion q kind -> vote (OpenQuestion q kind) s
        CastBallot q ballot -> vote (Cast q ballot) s
        RenounceQuestion q -> vote (Renounce q) s
        AskBound q target -> do
            unusedId q s
            case target of
                ClosePermission _ -> demand NoSuchPurchase (standing s target)
                EqualShare w -> demand AmountNotPositive (w > 0)
                -- these rules do not know what was spent
                BySpending _ -> Left NothingToShare
            askedAbout threshold view signer q target s
        GrantPermission c -> spend (ClosePermission c) Positive s >>= economic
        DenyPermission c -> do
            demand SignerNotAdmin (isAdmin signer view)
            demand NoAuthorization $
                any
                    (\a -> authorizationTarget a == ClosePermission c && authorizationVerdict a == Negative)
                    (answers s)
            spend (ClosePermission c) Negative s >>= economic
        ShareOut w -> spend (EqualShare w) Positive s >>= economic
        _ -> economic s
  where
    economic = step view signer event
    vote = voteOn threshold view signer

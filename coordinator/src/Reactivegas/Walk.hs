{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Walk
Description : The history of a group's money, one step at a time
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The same walk as the reading's, over the same actions, told as the steps it
takes. Whatever is worked out from the history, and not recorded, is read off
these steps.
-}
module Reactivegas.Walk (
    Step (..),
    What (..),
    walk,
    walkOn,
) where

import Data.List (mapAccumL, nub, sort)
import Data.Text (Text)
import KelGroups.App (Change (Removed), Happening (Happening, change))
import KelGroups.App qualified as Happening (Happening (..))
import KelGroups.Group (
    Action (signer),
    Config (rulesVersion),
    Group (config, lastTime, proposals),
    Move (..),
    Payload (Leave, Withdraw),
    Proposal (..),
    Stepped (..),
    advance,
    clockSkew,
    moveOf,
    step,
 )
import KelGroups.GroupView (GroupView)
import KelGroups.Reading (Reading (..), Shown (..))
import Reactivegas.Buying (Buying (..), applyChange, judgeOf)
import Reactivegas.Buying qualified as Buying
import Reactivegas.Money (Event (AskBound, OpenPurchase), Money (bindings), PurchaseId, Sharing, agreedSharing)
import Reactivegas.Producers (Notebook)
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading (Seen (Seen, begun, reading, time))
import Reactivegas.Supply (Supply)
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson (decodeBuyingEvent)

data What
    = -- | The members changed
      Told Happening
    | -- | A member left: nobody removed them
      Quit Happening
    | -- | Somebody signed an action, whatever it was
      Signed Text
    | -- | An event about money that counted
      Did Text Event
    | -- | An event about producers, offers, requests or orders that counted
      Arranged Text Supply.Event
    | -- | An event about what the group knows of a producer that counted
      Wrote Text Producers.Event
    | -- | The buyer moved the last day of a purchase
      Dated Text PurchaseId Integer
    | -- | The buyer closed a purchase, with what the part of each came to
      Closed Text PurchaseId [(Text, Integer)]
    | -- | An admin shared out the common fund, by what each member spent
      SharedOut Text Sharing

data Step = Step
    { at :: Integer
    , by :: Maybe Text
    -- ^ Who signed; nobody when a decision that was waiting took effect
    , signedAs :: Maybe Text
    -- ^ The digest of the action that did it, where an event of one counted
    , withdrew :: Maybe Text
    -- ^ The proposal that the action withdraws, if that is what was signed
    , group :: Group
    -- ^ The group once the action or instant it belongs to is over
    , counted :: GroupView
    -- ^ Who was a member, an admin and active when this step was judged
    , before :: Money
    , after :: Money
    , known :: Supply
    -- ^ What was known of producers and purchases before the step
    , knownAfter :: Supply
    -- ^ And after it
    , noted :: Notebook
    -- ^ What was written of the producers before the step
    , notedAfter :: Notebook
    -- ^ And after it
    , what :: What
    }

between ::
    Integer -> Maybe Text -> Group -> GroupView -> Buying -> Buying -> What -> Step
between at by group counted old new what =
    Step
        { at
        , by
        , signedAs = Nothing
        , withdrew = Nothing
        , group
        , counted
        , before = money old
        , after = money new
        , known = supply old
        , knownAfter = supply new
        , noted = notebook old
        , notedAfter = notebook new
        , what
        }

{- | The opening of a purchase is one for the money, whoever it is from, and so
is the question about sharing out the fund, with what it was about: that is
what the group has once it is asked, or had when it is paid.
-}
did' :: Text -> Buying -> Buying -> Buying.Event -> What
did' who had has = \case
    Buying.OfMoney e -> Did who e
    Buying.OpenFrom c _ _ _ _ _ -> Did who (OpenPurchase c)
    Buying.OpenBefore c _ _ _ _ -> Did who (OpenPurchase c)
    Buying.CloseOn c closes -> Dated who c closes
    Buying.Settle c spent -> Closed who c spent
    Buying.AskSharing q
        | Just target <- lookup q (bindings (money has)) -> Did who (AskBound q target)
        | otherwise -> Signed who
    Buying.PaySharing q -> maybe (Signed who) (SharedOut who) (agreedSharing (Buying.spendingRound (Buying.spending had)) q (money had))
    Buying.OfSupply e -> Arranged who e
    Buying.OfProducer e -> Wrote who e

-- | Oldest first, up to the time the group is read.
walk :: Seen -> [Step]
walk = uncurry (<>) . walkOn

{- | The same in two parts: the steps of what was signed, which stay as they are
whatever comes, and what time alone has done since the last action, which is
told again when somebody signs. Where the reading goes on from what the reader
kept, both are only of what came after.
-}
walkOn :: Seen -> ([Step], [Step])
walkOn Seen{begun, reading, time} = (concat acted, waited <> lapsed)
  where
    (end, acted) = mapAccumL action begun (readShown reading)
    ((later, money), waited) = waiting time end
    (due, happened) = advance time later
    (_, lapsed) = told time Nothing due money happened

    action (group0, money0) (signed, given, shown) =
        let move = moveOf signed
            now = moveTime move
            who = signer signed
            ((group1, money1), waitedFirst) = waiting now (group0, money0)
            stepped = step clockSkew group1 move
            -- who counts once that time has passed, before the signer is back
            instant = fst (advance now group1)
            (money2, passedBy) = told now (Just who) instant money1 (passed stepped)
            (money3, did) = case (shown, decodeBuyingEvent <$> given) of
                (Counted, Just (Right event))
                    | Just judge <- judgeOf (rulesVersion (config instant))
                    , Right judged <- judge now (stepThreshold stepped) (stepView stepped) who event money2 ->
                        ( judged
                        , [(took (stepView stepped) money2 judged (did' who money2 judged event)){signedAs = Just (moveId move)}]
                        )
                _ -> (money2, [])
            (money4, caused') = told now (Just who) (stepGroup stepped) money3 (caused stepped)
            -- the signer who leaves is gone by their own action
            own s@Step{what = Told h@Happening{change = Removed k}}
                | moved move == Leave, k == who = s{what = Quit h}
            own s = s
            took view = between now (Just who) (stepGroup stepped) view
            withdrawn = case moved move of
                Withdraw i -> Just i
                _ -> Nothing
         in ( (stepGroup stepped, money4)
            , waitedFirst
                <> passedBy
                <> [ s{withdrew = withdrawn}
                   | s <-
                        [took (stepView stepped) money2 money2 (Signed who)]
                            <> did
                            <> map own caused'
                   ]
            )

{- | Let the decisions that waited take effect, each at its own instant, up
to this time.
-}
waiting :: Integer -> (Group, Buying) -> ((Group, Buying), [Step])
waiting t start@(initial, _) = concat <$> mapAccumL one start instants
  where
    instants =
        nub (sort [d | Proposal{due = Just d} <- proposals initial, d <= t])
    one (group, money) d =
        let instant = max d (lastTime group)
            (group', happened) = advance instant group
            (money', steps) = told instant Nothing group' money happened
         in ((group'{lastTime = instant}, money'), steps)

-- | Tell the money of what happened to the members, one change at a time.
told ::
    Integer -> Maybe Text -> Group -> Buying -> [Happening] -> (Buying, [Step])
told now who group = mapAccumL one
  where
    one money happening =
        let money' = applyChange happening money
            view = Happening.after happening
         in (money', between now who group view money money' (Told happening))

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
) where

import Data.List (mapAccumL, nub, sort)
import Data.Text (Text)
import KelGroups.App (Change (Removed), Happening (Happening, change))
import KelGroups.Group (
    Action (signer),
    Group (lastTime, proposals),
    Move (..),
    Payload (Leave),
    Proposal (..),
    Stepped (..),
    advance,
    clockSkew,
    emptyGroup,
    moveOf,
    step,
 )
import KelGroups.Reading (Reading (..), Shown (..))
import Reactivegas.Json (decodeEvent)
import Reactivegas.Money (Event, Money, applyChange, applyEvent, noMoney)
import Reactivegas.Reading (Seen (..))

data What
    = -- | The members changed
      Told Happening
    | -- | A member left: nobody removed them
      Quit Happening
    | -- | Somebody signed an action, whatever it was
      Signed Text
    | -- | An event about money that counted
      Did Text Event

data Step = Step
    { at :: Integer
    , by :: Maybe Text
    -- ^ Who signed; nobody when a decision that was waiting took effect
    , group :: Group
    -- ^ The group then, which says who counted
    , before :: Money
    , after :: Money
    , what :: What
    }

-- | Oldest first, up to the time the group is read.
walk :: Seen -> [Step]
walk Seen{reading, time} = concat acted <> waited <> lapsed
  where
    (end, acted) = mapAccumL action (emptyGroup, noMoney) (readShown reading)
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
            (money3, did) = case (shown, decodeEvent <$> given) of
                (Counted, Just (Right event))
                    | Right judged <-
                        applyEvent (stepThreshold stepped) (stepView stepped) who event money2 ->
                        (judged, [took money2 judged (Did who event)])
                _ -> (money2, [])
            (money4, caused') = told now (Just who) (stepGroup stepped) money3 (caused stepped)
            -- the signer who leaves is gone by their own action
            own s@Step{what = Told h@Happening{change = Removed k}}
                | moved move == Leave, k == who = s{what = Quit h}
            own s = s
            took old new = Step now (Just who) (stepGroup stepped) old new
         in ( (stepGroup stepped, money4)
            , waitedFirst
                <> passedBy
                <> [took money2 money2 (Signed who)]
                <> did
                <> map own caused'
            )

{- | Let the decisions that waited take effect, each at its own instant, up
to this time.
-}
waiting :: Integer -> (Group, Money) -> ((Group, Money), [Step])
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
    Integer -> Maybe Text -> Group -> Money -> [Happening] -> (Money, [Step])
told now who group = mapAccumL one
  where
    one money happening =
        let money' = applyChange happening money
         in (money', Step now who group money money' (Told happening))

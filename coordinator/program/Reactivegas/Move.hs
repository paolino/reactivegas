{- |
Module      : Reactivegas.Move
Description : A group taken to another server, as the command line says it
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Move (
    Checked (..),
    Whole.holds,
    Whole.movedSince,
    Whole.placeOf,
    Whole.urlOf,
    checked,
    whyNot,
) where

import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import KelGroups.Address (addressText)
import KelGroups.Copy (StartRefusal (..))
import KelGroups.Kel.Store (StoreRefusal (..))
import KelGroups.ServerKey (serverKeyText)
import Reactivegas.Sentences (Own (..), ownName, sentenceFor)
import Reactivegas.Whole (Checked (..), NotWhole (..))
import Reactivegas.Whole qualified as Whole

-- | Replay a copy whole, at this time.
checked :: Integer -> ByteString -> Either Text Checked
checked now = either (Left . said) Right . Whole.checked now
  where
    said = \case
        Unreadable -> "This is not a copy of a group."
        Broken why -> whyNot (CopyRefused why)
        InClear why -> whyNot (uncurry AppRefusedCopy why)

-- | Why a copy is not taken, in a sentence.
whyNot :: StoreRefusal -> Text
whyNot = \case
    CopyRefused why
        | Whole.older why -> sentenceFor (ownName GroupOfBefore) ""
        | Whole.newer why -> sentenceFor (ownName NewerRecipe) ""
        | Whole.newerKind why -> sentenceFor "newerKind" ""
    CopyRefused why -> case why of
        StillServed -> "This group is on this server already."
        BadHistory _ -> broken "the history of a member was changed"
        NotOfThisGroup _ -> broken "it has the history of somebody who is not of this group"
        Diverges who -> "This copy tells another story than the one this server kept, from the history of " <> who <> " on."
        BadLine _ -> broken "an action is missing, or breaks the rules"
        CopyAhead -> "The last action of this copy is later than the clock here."
        NotMovedHere Nothing -> "The admins did not move this group."
        NotMovedHere (Just there) -> "The admins moved this group to " <> addressText there <> ", not here."
        MovedToAnotherKey key -> "The admins moved this group to this address, for a server that signs with another key: " <> serverKeyText key <> "."
    AppRefusedCopy _ _ -> broken "what a member wrote in it is not locked, as in older versions"
  where
    broken what = "This copy does not hold together: " <> what <> "."

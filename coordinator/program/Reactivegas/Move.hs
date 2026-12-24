{- |
Module      : Reactivegas.Move
Description : A group taken to another server
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A copy is the signed histories of the members, with no key and none of the
names people gave to each other. It is never trusted: whoever gives or takes
one replays it whole, with the group's rules. What is locked in it opens for its
members alone.
-}
module Reactivegas.Move (
    Checked (..),
    checked,
    holds,
    movedSince,
    whyNot,
    placeOf,
    urlOf,
) where

import Data.Aeson (eitherDecode)
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Address (Address, address, addressText)
import KelGroups.App (AppRefusal (..))
import KelGroups.Copy (Copy (..), How (Recover), StartRefusal (..), Started (..), decodeCopy, startGroup)
import KelGroups.Group (Group (place), Hosted (..), Stepped (stepGroup), actionDigest, chainActions, clockSkew, emptyGroup, moveOf, step)
import KelGroups.Kel.Store (StoreRefusal (..))
import KelGroups.Reading (nothingInClear)
import KelGroups.Replay (replayChain)
import Keri.Event (eventDigest)
import Keri.Kel (SignedEvent (event))

-- | A copy that holds together, and the group it is.
data Checked = Checked
    { copy :: Copy
    , state :: Group
    , latest :: Text
    -- ^ The digest of its last action
    , places :: [(Text, Maybe Address)]
    -- ^ Where the admins had put it after each action, oldest first
    }

-- | Replay a copy whole, at this time.
checked :: Integer -> ByteString -> Either Text Checked
checked now body = do
    copy <- first (const "This is not a copy of a group.") (eitherDecode body >>= decodeCopy)
    started <- first (whyNot . CopyRefused) (startGroup now Nothing Recover nobody copy)
    state <- fst <$> first (whyNot . uncurry AppRefusedCopy) (replayChain nothingInClear (startedChain started))
    let actions = chainActions (startedChain started)
        after = drop 1 (scanl (\g a -> stepGroup (step clockSkew g (moveOf a))) emptyGroup actions)
        places = zip (map actionDigest actions) (map place after)
    latest <- maybe (Left "This is not a copy of a group.") (Right . fst) (listToMaybe (reverse places))
    pure Checked{copy, state, latest, places}
  where
    nobody = Hosted Map.empty Map.empty Map.empty

-- | Whether a copy has an action, by its digest.
holds :: Text -> Checked -> Bool
holds digest Checked{copy} = any (any ((== digest) . eventDigest . event)) (copyKels copy)

{- | Whether the admins moved the group after this action, which the copy has.
They can move it away and back again: where it is does not tell.
-}
movedSince :: Text -> Checked -> Bool
movedSince digest Checked{places} = or (zipWith (/=) later (drop 1 later))
  where
    later = map snd (dropWhile ((/= digest) . fst) places)

-- | Why a copy is not taken, in a sentence.
whyNot :: StoreRefusal -> Text
whyNot = \case
    CopyRefused why -> case why of
        StillServed -> "This group is on this server already."
        BadHistory _ -> broken "the history of a member was changed"
        NotOfThisGroup _ -> broken "it has the history of somebody who is not of this group"
        Diverges who -> "This copy tells another story than the one this server kept, from the history of " <> who <> " on."
        BadLine _ -> broken "an action is missing, or breaks the rules"
        CopyAhead -> "The last action of this copy is later than the clock here."
        NotMovedHere Nothing -> "The admins did not move this group."
        NotMovedHere (Just there) -> "The admins moved this group to " <> addressText there <> ", not here."
    AppRefusedCopy _ AppRefusal{refusalClass} -> broken ("a money action breaks the rules, " <> refusalClass)
  where
    broken what = "This copy does not hold together: " <> what <> "."

-- | The address admins vote, from the one people open.
placeOf :: Text -> Either Text Address
placeOf written = first ("This is not the address of a server: " <>) (address host)
  where
    bare = T.toLower (T.strip written)
    host = T.dropWhileEnd (== '/') (foldr (\s t -> fromMaybe t (T.stripPrefix s t)) bare ["https://", "http://"])

-- | Where a voted address is opened. A name of this computer has no certificate.
urlOf :: Address -> Text
urlOf there
    | T.takeWhile (/= ':') name `elem` ["localhost", "127.0.0.1"] = "http://" <> name
    | otherwise = "https://" <> name
  where
    name = addressText there

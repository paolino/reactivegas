{- |
Module      : Reactivegas.Whole
Description : The whole of a group, in a copy, and where it is
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A copy is the signed histories of the members, with no key and none of the
names people gave to each other. It is never trusted: whoever gives or takes
one replays it whole, with the group's rules. What is locked in it opens for its
members alone, who judge the money when they read the group. The command line
and the web page judge a copy with this.
-}
module Reactivegas.Whole (
    Checked (..),
    NotWhole (..),
    checked,
    holds,
    older,
    newerKind,
    newer,
    movedSince,
    placeOf,
    urlOf,
) where

import Data.Aeson (eitherDecode)
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.List (isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Address (Address, address, addressText)
import KelGroups.App (AppRefusal)
import KelGroups.Copy (Copy (..), How (Recover), StartRefusal (..), Started (..), decodeCopy, startGroup)
import KelGroups.Group (Group (place), GroupRefusal (UnknownRecipe), Hosted (..), Stepped (stepGroup), actionDigest, chainActions, clockSkew, emptyGroup, moveOf, step)
import KelGroups.Kel (KelRefusal (NewerKind, NoQuantumKey))
import KelGroups.Reading (nothingInClear)
import KelGroups.Replay (replayChain)
import KelGroups.ServerKey (noServerKey)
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

-- | Why something is not a copy that holds together.
data NotWhole
    = -- | It is not written as a copy
      Unreadable
    | -- | Its histories do not make the group
      Broken StartRefusal
    | -- | An action of it is for everybody to read, and none may be
      InClear (Text, AppRefusal)

{- | Whether a file is refused because it was made before the second key: a
history whose events have none. Nobody changed it, as removing the key from
an event would change its digest, which is looked at first.
-}
older :: StartRefusal -> Bool
older = \case
    BadHistory NoQuantumKey -> True
    _ -> False

{- | Whether a file is refused because a history in it has a key, a promise
or a server key written in a way this program does not know: a newer one made
it, and nothing says it is wrong.
-}
newerKind :: StartRefusal -> Bool
newerKind = \case
    BadHistory NewerKind -> True
    _ -> False

{- | Whether a file is refused because its key is locked by a recipe this
program does not know. The line of actions is refused in words, which end with
the name of the refusal.
-}
newer :: StartRefusal -> Bool
newer = \case
    BadLine why -> (": " <> show UnknownRecipe) `isSuffixOf` why
    _ -> False

-- | Replay a copy whole, at this time.
checked :: Integer -> ByteString -> Either NotWhole Checked
checked now body = do
    copy <- first (const Unreadable) (eitherDecode body >>= decodeCopy)
    started <- first Broken (startGroup noServerKey now Nothing Recover nobody copy)
    state <- fst <$> first InClear (replayChain nothingInClear (startedChain started))
    let actions = chainActions (startedChain started)
        after = drop 1 (scanl (\g a -> stepGroup (step clockSkew g (moveOf a))) emptyGroup actions)
        places = zip (map actionDigest actions) (map place after)
    latest <- maybe (Left Unreadable) (Right . fst) (listToMaybe (reverse places))
    pure Checked{copy, state, latest, places}
  where
    nobody = Hosted Map.empty Map.empty Map.empty Map.empty Set.empty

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

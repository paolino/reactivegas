{- |
Module: Reactivegas.Called
Description: The names a group says, beside the reader's own

The same rule as the page's (@learned@ in @web/src/Reactivegas/Model.purs@):
a name the reader wrote stays; else a member goes by the name they said, and
the group by the one an admin said. Two members by one name, and one called
by a word that says who reads or is read to, have the first letters of their
identifiers after it.
-}
module Reactivegas.Called (
    learned,
    alike,
    withLetters,
) where

import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

{- | The names, with those this group says: its members' of themselves, in the
order they are given, and an admin's of the group.
-}
learned ::
    -- | The group
    Text ->
    -- | What members say they are called
    [(Text, Text)] ->
    -- | What an admin says the group is called
    Maybe Text ->
    -- | Its members
    [Text] ->
    Map Text Text ->
    Map Text Text
learned gid called groupName members names =
    foldl' learn names (map theirs called <> [("group " <> gid, n) | Just n <- [groupName]])
  where
    learn known (key, name)
        | mine known key = known
        | otherwise = Map.insert key name (Map.insert (saidKey key) name known)
    -- written by the reader, and not only heard from the group
    mine known key = case Map.lookup key known of
        Nothing -> False
        now -> now /= Map.lookup (saidKey key) known
    theirs (member, name)
        | taken member name = (member, withLetters member name)
        | otherwise = (member, name)
    taken member name =
        alike name `elem` ["me", "io", "you", "tu"]
            || any (\(other, theirName) -> other /= member && alike theirName == alike name) called
            || any
                (\other -> other /= member && mine names other && (alike <$> Map.lookup other names) == Just (alike name))
                members
    saidKey = ("said " <>)

-- | A name as two are compared.
alike :: Text -> Text
alike = T.toLower . T.strip

-- | A name with the letters that tell its bearer apart.
withLetters :: Text -> Text -> Text
withLetters member name = name <> " " <> T.take 6 member

{- |
Module: Reactivegas.Called
Description: The names a group says, beside the reader's own

The same rule as the page's (@learned@ in @web/src/Reactivegas/Model.purs@):
a name the reader wrote stays; else a member goes by the name they said, and
the group by the one an admin said. Two members by one name, one called by a
word that says who reads or is read to, and one whose name is written to look
like either of these, have the first letters of their identifiers after it, as
many as it takes to tell them apart.
-}
module Reactivegas.Called (
    learned,
    alike,
) where

import Data.List (find, foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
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
        | taken member name = (member, name <> " (" <> T.take (enough member name) member <> ")")
        | otherwise = (member, name)
    enough member name = fromMaybe (T.length member) (find (apart member name) [6 .. T.length member])
    apart member name n =
        and
            [ other == member || alike theirName /= alike name || T.take n other /= T.take n member
            | (other, theirName) <- called
            ]
    taken member name =
        T.any (== '(') name
            || alike name `elem` ["me", "io", "you", "tu"]
            || any (\other -> other /= member && alike (T.take 10 other) == alike name) members
            || any (\(other, theirName) -> other /= member && alike theirName == alike name) called
            || any
                (\other -> other /= member && mine names other && (alike <$> Map.lookup other names) == Just (alike name))
                members
    saidKey = ("said " <>)

-- | A name as two are compared.
alike :: Text -> Text
alike = T.toLower . T.strip

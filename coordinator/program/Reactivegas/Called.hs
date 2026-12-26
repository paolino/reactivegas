{- |
Module: Reactivegas.Called
Description: The names a group says, beside the reader's own

The same rule as the page's (@learned@ in @web/src/Reactivegas/Model.purs@):
a name the reader wrote stays; else a member goes by the name they said, and
the group by the one an admin said. Two members by one name, one called by a
word that says who reads or is read to, and one whose name is written to look
like either of these, have the first letters of their identifiers after it, as
many as it takes to tell them apart, also from a name the reader gave. Whoever
has no name goes by the first ten letters, and by more when somebody shares
them.
-}
module Reactivegas.Called (
    learned,
    alike,
) where

import Data.Char (GeneralCategory (..), generalCategory, isSpace)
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
    foldl' learn names (map theirs called <> unnamed <> [("group " <> gid, n) | Just n <- [groupName]])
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
            && all
                (\other -> other == member || written other /= Just (alike (name <> " (" <> T.take n member <> ")")))
                members
    unnamed =
        [ (member, T.take (fromMaybe (T.length member) (find (not . shared member) [11 .. T.length member])) member)
        | member <- members
        , not (mine names member)
        , member `notElem` map fst called
        , shared member 10
        ]
    shared member n =
        any
            (\other -> other /= member && (T.take n other == T.take n member || written other == Just (alike (T.take n member))))
            members
    written other = if mine names other then alike <$> Map.lookup other names else Nothing
    taken member name =
        T.any (== '(') name
            || alike name `elem` ["me", "io", "you", "tu"]
            || any (\other -> other /= member && alike (T.take 10 other) == alike name) members
            || any (\(other, theirName) -> other /= member && alike theirName == alike name) called
            || any (\other -> other /= member && written other == Just (alike name)) members
    saidKey = ("said " <>)

-- | A name as two are compared.
alike :: Text -> Text
alike = T.toLower . T.filter (not . unseen)

-- | A space, or a character that is not drawn.
unseen :: Char -> Bool
unseen c = isSpace c || generalCategory c `elem` [Control, LineSeparator, ParagraphSeparator] || any (\(a, b) -> a <= c && c <= b) ignorable
  where
    -- Unicode's Default_Ignorable_Code_Point, and the blank Braille pattern
    ignorable =
        [ ('\x00AD', '\x00AD')
        , ('\x034F', '\x034F')
        , ('\x061C', '\x061C')
        , ('\x115F', '\x1160')
        , ('\x17B4', '\x17B5')
        , ('\x180B', '\x180F')
        , ('\x200B', '\x200F')
        , ('\x202A', '\x202E')
        , ('\x2060', '\x206F')
        , ('\x2800', '\x2800')
        , ('\x3164', '\x3164')
        , ('\xFE00', '\xFE0F')
        , ('\xFEFF', '\xFEFF')
        , ('\xFFA0', '\xFFA0')
        , ('\xFFF0', '\xFFF8')
        , ('\x1BCA0', '\x1BCA3')
        , ('\x1D173', '\x1D17A')
        , ('\xE0000', '\xE0FFF')
        ]

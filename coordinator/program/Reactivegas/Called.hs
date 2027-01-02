{- |
Module: Reactivegas.Called
Description: The names a group says, beside the reader's own

The same rule as the page's (@learned@ in @web/src/Reactivegas/Model.purs@):
a name the reader wrote stays, with the official one shown beside it unless they
chose not to see it; else a member goes by the name they said, and
the group by the one an admin said. Whoever has
no name goes by the first ten letters of their identifier.

What is shown is what is compared: as long as two of a group are shown alike,
both get more of their identifiers after the name, in the end all of it. A name
that says who reads, or is written to look like an identifier, has some from the
start. So has one with a character that can pass for another: any but the
letters of English and of its neighbours, whole, signs and pictures.
-}
module Reactivegas.Called (
    learned,
    calling,
    beside,
    showOfficial,
    alike,
) where

import Data.Char (GeneralCategory (..), generalCategory, isSpace)
import Data.List (foldl', nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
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
learned gid said groupName members names =
    foldl'
        official
        (foldl' learn names (mapMaybe labelled (apart (map start others)) <> [(groupKey, n) | Just n <- [groupName]]))
        ([(member, officially (start member)) | member <- everybody] <> [(groupKey, groupName)])
  where
    groupKey = "group " <> gid
    everybody = nub (members <> map fst said)
    others = filter (not . mine names) everybody
    -- those the reader named are shown so
    fixed =
        [ alike name
        | member <- everybody
        , mine names member
        , Just own <- [Map.lookup member names]
        , name <- own : [own <> " (" <> n <> ")" | Just n <- [officially (start member)], differs own n]
        ]
    -- one that can pass for something else has some of the identifier here too
    officially Label{member, name, more} =
        (\n -> if more == 0 then n else n <> " (" <> T.take 6 member <> ")") <$> name
    -- the reader's own identity is "me", and has no other name to see
    differs own n = own /= "me" && alike own /= alike n
    official known (key, name) = case (name, Map.lookup key known) of
        (Just n, Just own) | mine known key && differs own n -> Map.insert (officialKey key) n known
        _ -> Map.delete (officialKey key) known
    start member =
        let name = lookup member said
         in Label{member, name, more = if maybe False (looksLikeAnother member) name then 1 else 0}
    looksLikeAnother member name =
        T.any (\c -> c == '(' || passesForAnother c) name
            || alike name `elem` ["me", "io", "you", "tu", "te"]
            || (T.length (alike name) >= 6 && any (\other -> other /= member && alike name `T.isPrefixOf` alike other) everybody)
    apart labels
        | any clashes labels = apart [if clashes l then l{more = more l + 1} else l | l <- labels]
        | otherwise = labels
      where
        seen = Map.fromListWith (+) [(t, 1 :: Int) | t <- fixed <> map (alike . shown) labels]
        clashes l = Map.lookup (alike (shown l)) seen /= Just 1
    -- the first ten letters need not be written, but where more were before
    labelled l@Label{member, name, more}
        | isJust name || more > 0 || Map.member member names = Just (member, shown l)
        | otherwise = Nothing
    learn known (key, name)
        | mine known key = known
        | otherwise = Map.insert key name (Map.insert (saidKey key) name known)
    -- written by the reader, and not only heard from the group
    mine known key = case Map.lookup key known of
        Nothing -> False
        now -> now /= Map.lookup (saidKey key) known

{- | The names, with one the reader gives to this key. The official name, written
here, is not a name of theirs: the key goes by what is official again, also when
that changes.
-}
calling :: Text -> Text -> Map Text Text -> Map Text Text
calling key name names
    | Map.lookup (officialKey key) names == Just name = Map.delete (officialKey key) (Map.insert (saidKey key) name given)
    | otherwise = given
  where
    given = Map.insert key name names

-- | Where the name last heard from the group is kept.
saidKey :: Text -> Text
saidKey = ("said " <>)

{- | The name this key goes by, with the official one beside it where it is the
reader's own, unless they chose not to see it.
-}
beside :: Map Text Text -> Text -> Maybe Text
beside names key = shownOwn <$> Map.lookup key names
  where
    shownOwn own = case Map.lookup (officialKey key) names of
        Just official | not (Map.member officialHidden names) -> own <> " (" <> official <> ")"
        _ -> own

-- | Show the official names beside the reader's own, or do not.
showOfficial :: Bool -> Map Text Text -> Map Text Text
showOfficial yes = if yes then Map.delete officialHidden else Map.insert officialHidden "1"

officialHidden :: Text
officialHidden = "official names hidden"

officialKey :: Text -> Text
officialKey = ("official " <>)

-- | How somebody is shown: the name they said, and how much of the identifier.
data Label = Label {member :: Text, name :: Maybe Text, more :: Int}

shown :: Label -> Text
shown Label{member, name, more} = case name of
    Just said
        | more == 0 -> said
        | otherwise -> said <> " (" <> some [6, 14] (more - 1) <> ")" <> again
    Nothing -> some [10, 14, 20] more <> again
  where
    some lengths n = maybe member (`T.take` member) (listToMaybe (drop n lengths))
    -- the whole identifier, and the reader calls somebody else just so
    again = if more > 3 then " " <> T.pack (show (more - 2)) else ""

{- | A name as two are compared. The small sigma that ends a word is the other;
a capital i, a small l and a one look the same, and so do an o and a zero, and
the two apostrophes.
-}
alike :: Text -> Text
alike = T.map same . T.toLower . T.filter (not . unseen)
  where
    same = \case
        'ς' -> 'σ'
        'l' -> 'i'
        '1' -> 'i'
        '|' -> 'i'
        '0' -> 'o'
        '’' -> '\''
        c -> c

{- | A character that can look like another one: an accent apart from its
letter, a letter of another alphabet, one written in a frame, a dash of another
length.
-}
passesForAnother :: Char -> Bool
passesForAnother c =
    not (c < '\x80' || c == '’' || latin || unseen c || picture)
  where
    latin = c >= '\xC0' && c <= '\x17E' && c `notElem` ['\xD7', '\xF7', '\x131', '\x138', '\x13F', '\x140', '\x149']
    picture = generalCategory c == OtherSymbol && not (c >= '\x2460' && c <= '\x24FF' || c >= '\x1F100' && c <= '\x1F1FF')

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

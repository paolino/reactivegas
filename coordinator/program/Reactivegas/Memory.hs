{- |
Module      : Reactivegas.Memory
Description : What this computer has seen of each group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The actions of each group as they were last read, by digest and time, so
that a server which has lost some can be noticed. Only what was read from a
server is kept, never what was only sent to one. With them are the last thing
the server signed of the group, see "Reactivegas.ServerWord", and the names of
the checks of changes of key that came out right, so that the next reading
makes no copy of those. With each action is the servers it was seen on: only
of those can it be said that they lost it. It is for its owner alone, one file for each group:
whoever could write it could make a wrong change be taken as right.
-}
module Reactivegas.Memory (
    remembered,
    signedBefore,
    keepSeen,
    seenOn,
    placeSeen,
    forgotten,
    Known (..),
    knownOf,
    keepKnown,
    goBack,
    givenUpOf,
    keepFrom,
    broughtHad,
    checksKept,
    keepChecks,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Aeson (decodeFileStrict, encodeFile, object, withObject, (.!=), (.:?), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Said (Said)
import Reactivegas.Reading (Actions, namesOfChecks)
import Reactivegas.ServerWord (Signed (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileCreationMask)

-- | What is kept of one group.
data Kept = Kept
    { seen :: Actions
    , on :: Map Text (Set Text)
    -- ^ By server, the actions seen on it
    , said :: Maybe Said
    -- ^ What the server had signed of what is seen
    , known :: Known
    , checked :: Set Text
    -- ^ The names of the checks
    , givenUp :: Set Text
    {- ^ The actions seen that went with another history, when the admins chose
    the one the group goes on with: none of them is new if it is seen again
    -}
    }
    deriving stock (Eq)

{- | Who the admins of a group were when it was last read with nothing to
ask about, the question the person last said yes to, and the server the
group was on for them.
-}
data Known = Known
    { knownAdmins :: Maybe [Text]
    , agreedTo :: Maybe Text
    , knownAt :: Maybe Text
    , toldUpTo :: Maybe Integer
    {- ^ Where only an identity file says what was seen: when the last of it
    was signed
    -}
    }
    deriving stock (Eq)

file :: FilePath -> Text -> FilePath
file folder group = folder </> "seen" </> T.unpack group <> ".json"

readKept :: FilePath -> Text -> IO Kept
readKept folder group = do
    there <- doesFileExist (file folder group)
    if not there
        then pure none
        else do
            written <- decodeFileStrict (file folder group)
            pure . fromMaybe none $ written >>= parseMaybe parse
  where
    none = Kept [] Map.empty Nothing (Known Nothing Nothing Nothing Nothing) Set.empty Set.empty
    -- What is known of the group is read one thing at a time: what cannot be
    -- read of it takes nothing else with it
    alone o key = o .:? key <|> pure Nothing
    parse = withObject "seen" $ \o ->
        Kept
            <$> o .:? "seen" .!= []
            <*> (fromMaybe Map.empty <$> alone o "on")
            <*> (fmap (\(Signed s) -> s) <$> o .:? "said")
            <*> (Known <$> alone o "admins" <*> alone o "agreed" <*> alone o "server" <*> alone o "told")
            -- read by itself: damaged, it takes nothing else with it
            <*> (namesOfChecks <$> o .:? "checked")
            <*> (fromMaybe Set.empty <$> alone o "givenUp")

writeKept :: FilePath -> Text -> Kept -> IO ()
writeKept folder group kept@Kept{seen, on, said, known = Known admins agreed from told, checked, givenUp} = do
    before <- readKept folder group
    unless (before == kept) $ do
        old <- setFileCreationMask 0o077
        createDirectoryIfMissing True (folder </> "seen")
        encodeFile (file folder group <> ".new") (object ["seen" .= seen, "on" .= on, "said" .= fmap Signed said, "admins" .= admins, "agreed" .= agreed, "server" .= from, "checked" .= checked, "told" .= told, "givenUp" .= givenUp])
        _ <- setFileCreationMask old
        renameFile (file folder group <> ".new") (file folder group)

change :: FilePath -> Text -> (Kept -> Kept) -> IO ()
change folder group how = readKept folder group >>= writeKept folder group . how

-- | Nothing for a group never read here.
remembered :: FilePath -> Text -> IO Actions
remembered folder group = seen <$> readKept folder group

-- | By server, the actions that were seen on it.
seenOn :: FilePath -> Text -> IO (Map Text (Set Text))
seenOn folder group = on <$> readKept folder group

{- | What is remembered with no server was seen where the person had the
group: the server recorded for them, or else the one given. A folder of an
earlier release records neither with what it saw.
-}
placeSeen :: FilePath -> Text -> Text -> IO ()
placeSeen folder group server = change folder group $ \kept ->
    let had = fromMaybe server (knownAt (known kept))
        placed = Set.unions (Map.elems (on kept))
        bare = Set.fromList [d | (d, _) <- seen kept, d `Set.notMember` placed]
     in if Set.null bare
            then kept
            else
                kept
                    { on = Map.insertWith Set.union had bare (on kept)
                    , known = (known kept){knownAt = Just had}
                    }

-- | The last thing the server signed that was true of the group.
signedBefore :: FilePath -> Text -> IO (Maybe Said)
signedBefore folder group = said <$> readKept folder group

{- | What was read on a server adds to what is remembered, and never takes
from it: another command may have read more meanwhile.
-}
keepSeen :: FilePath -> Text -> Text -> Actions -> Maybe Said -> IO ()
keepSeen folder group server actions now = change folder group $ \kept ->
    let held = Set.fromList (map fst (seen kept))
        latest = if length actions < length (seen kept) then said kept else now <|> said kept
     in kept
            { seen = seen kept <> filter ((`Set.notMember` held) . fst) actions
            , on = Map.insertWith Set.union server (Set.fromList (map fst actions)) (on kept)
            , said = latest
            }

-- | The server the person knew the group on, where none is recorded yet.
keepFrom :: FilePath -> Text -> Text -> IO ()
keepFrom folder group server = do
    known' <- knownOf folder group
    when (isNothing (knownAt known')) $ keepKnown folder group known'{knownAt = Just server}

{- | What an identity file says the person had seen: where, the last action
and the admins. It takes the place of nothing seen later here.
-}
broughtHad :: FilePath -> Text -> Text -> (Text, Integer) -> [Text] -> IO ()
broughtHad folder group server lastSeen@(digest, at) admins = change folder group $ \kept ->
    let tagged = kept{on = Map.insertWith Set.union server (Set.singleton digest) (on kept)}
     in if any (\(d, t) -> d == digest || t > at) (seen kept)
            then tagged
            else tagged{seen = seen kept <> [lastSeen], known = (known kept){knownAdmins = Just admins, knownAt = Just server, toldUpTo = Just at}}

knownOf :: FilePath -> Text -> IO Known
knownOf folder group = known <$> readKept folder group

keepKnown :: FilePath -> Text -> Known -> IO ()
keepKnown folder group known' = change folder group $ \kept -> kept{known = known'}

{- | The admins chose another history for the group, and the person goes on with
it: what was seen and is not in it is theirs no more.
-}
goBack :: FilePath -> Text -> Text -> Actions -> Known -> IO ()
goBack folder group server actions known' = change folder group $ \kept ->
    let there = Set.fromList (map fst actions)
     in kept
            { seen = actions
            , on = Map.insertWith Set.union server there (on kept)
            , said = Nothing
            , known = known'
            , givenUp = Set.union (givenUp kept) (Set.fromList (map fst (seen kept)) `Set.difference` there)
            }

givenUpOf :: FilePath -> Text -> IO (Set Text)
givenUpOf folder group = givenUp <$> readKept folder group

-- | The names of the checks of the last reading of the group that went through.
checksKept :: FilePath -> Text -> IO (Set Text)
checksKept folder group = checked <$> readKept folder group

keepChecks :: FilePath -> Text -> Set Text -> IO ()
keepChecks folder group checks = change folder group $ \kept -> kept{checked = checks}

forgotten :: FilePath -> Text -> IO ()
forgotten folder group = do
    there <- doesFileExist (file folder group)
    when there $ removeFile (file folder group)

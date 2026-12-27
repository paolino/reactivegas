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
    keepShown,
    shownBefore,
    seenOn,
    placeSeen,
    sayYes,
    goOnWith,
    dropMissing,
    forgotten,
    Known (..),
    knownOf,
    keepKnown,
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
    , shown :: Maybe (Actions, Maybe Text)
    {- ^ What was on show when something was said missing, and what a yes
    to it is kept as
    -}
    , said :: Maybe Said
    -- ^ What the server had signed of what is seen
    , known :: Known
    , checked :: Set Text
    -- ^ The names of the checks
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
    none = Kept [] Map.empty Nothing Nothing (Known Nothing Nothing Nothing) Set.empty
    -- What is known of the group is read one thing at a time: what cannot be
    -- read of it takes nothing else with it
    alone o key = o .:? key <|> pure Nothing
    parse = withObject "seen" $ \o ->
        Kept
            <$> o .:? "seen" .!= []
            <*> (fromMaybe Map.empty <$> alone o "on")
            <*> (traverse (\actions -> (actions,) <$> alone o "asked") =<< o .:? "shown")
            <*> (fmap (\(Signed s) -> s) <$> o .:? "said")
            <*> (Known <$> alone o "admins" <*> alone o "agreed" <*> alone o "server")
            -- read by itself: damaged, it takes nothing else with it
            <*> (namesOfChecks <$> o .:? "checked")

writeKept :: FilePath -> Text -> Kept -> IO ()
writeKept folder group kept@Kept{seen, on, shown, said, known = Known admins agreed from, checked} = do
    before <- readKept folder group
    unless (before == kept) $ do
        old <- setFileCreationMask 0o077
        createDirectoryIfMissing True (folder </> "seen")
        encodeFile (file folder group <> ".new") (object ["seen" .= seen, "on" .= on, "shown" .= fmap fst shown, "asked" .= (snd =<< shown), "said" .= fmap Signed said, "admins" .= admins, "agreed" .= agreed, "server" .= from, "checked" .= checked])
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
from it: another command may have read more meanwhile. Nothing being missing
now, what was on show when something was is past.
-}
keepSeen :: FilePath -> Text -> Text -> Actions -> Maybe Said -> IO ()
keepSeen folder group server actions now = change folder group $ \kept ->
    let held = Set.fromList (map fst (seen kept))
        latest = if length actions < length (seen kept) then said kept else now <|> said kept
     in kept
            { seen = seen kept <> filter ((`Set.notMember` held) . fst) actions
            , on = Map.insertWith Set.union server (Set.fromList (map fst actions)) (on kept)
            , shown = Nothing
            , said = latest
            }

{- | What the person is looking at when told that actions are missing, and
what a yes to it is kept as.
-}
keepShown :: FilePath -> Text -> Actions -> Maybe Text -> IO ()
keepShown folder group actions asked = change folder group $ \kept -> kept{shown = Just (actions, asked)}

shownBefore :: FilePath -> Text -> IO (Maybe (Actions, Maybe Text))
shownBefore folder group = shown <$> readKept folder group

-- | The person goes on with what they were shown by a server.
goOnWith :: FilePath -> Text -> Text -> Actions -> IO ()
goOnWith folder group server actions = change folder group $ \kept ->
    let there = Set.fromList (map fst actions)
     in kept
            { seen = actions
            , on = Map.insertWith Set.union server there (Set.intersection there <$> on kept)
            , shown = Nothing
            , said = Nothing
            }

-- | What was accepted as missing is forgotten, and nothing is added.
dropMissing :: FilePath -> Text -> Actions -> IO ()
dropMissing folder group now = change folder group $ \kept ->
    let there = Set.fromList (map fst now)
     in kept
            { seen = filter ((`Set.member` there) . fst) (seen kept)
            , on = Set.intersection there <$> on kept
            , shown = Nothing
            , said = Nothing
            }

-- | The server the person knew the group on, where none is recorded yet.
keepFrom :: FilePath -> Text -> Text -> IO ()
keepFrom folder group server = do
    known' <- knownOf folder group
    when (isNothing (knownAt known')) $ keepKnown folder group known'{knownAt = Just server}

-- | The person said yes to a question about the group.
sayYes :: FilePath -> Text -> Text -> IO ()
sayYes folder group key = do
    known' <- knownOf folder group
    keepKnown folder group known'{agreedTo = Just key}

{- | What an identity file says the person had seen: where, the last action
and the admins. It takes the place of nothing seen later here.
-}
broughtHad :: FilePath -> Text -> Text -> (Text, Integer) -> [Text] -> IO ()
broughtHad folder group server lastSeen@(digest, at) admins = change folder group $ \kept ->
    let tagged = kept{on = Map.insertWith Set.union server (Set.singleton digest) (on kept)}
     in if any (\(d, t) -> d == digest || t > at) (seen kept)
            then tagged
            else tagged{seen = seen kept <> [lastSeen], known = (known kept){knownAdmins = Just admins, knownAt = Just server}}

knownOf :: FilePath -> Text -> IO Known
knownOf folder group = known <$> readKept folder group

keepKnown :: FilePath -> Text -> Known -> IO ()
keepKnown folder group known' = change folder group $ \kept -> kept{known = known'}

-- | The names of the checks of the last reading of the group that went through.
checksKept :: FilePath -> Text -> IO (Set Text)
checksKept folder group = checked <$> readKept folder group

keepChecks :: FilePath -> Text -> Set Text -> IO ()
keepChecks folder group checks = change folder group $ \kept -> kept{checked = checks}

forgotten :: FilePath -> Text -> IO ()
forgotten folder group = do
    there <- doesFileExist (file folder group)
    when there $ removeFile (file folder group)

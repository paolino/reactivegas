{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Memory
Description : What this computer keeps of each group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What each group has come to for who reads it here, so that the next command
reads only what was signed since ("Reactivegas.Kept"), and beside it, never read
but when somebody asks, what only grows ("Reactivegas.Rows").

The actions of each group are here by digest and time, so that a server which
has lost some can be noticed. Only what was read from a server is kept, never
what was only sent to one. With them are the last thing the server signed of the
group, see "Reactivegas.ServerWord", and the names of the checks of changes of
key that came out right, so that the next reading makes no copy of those. With
each action is the servers it was seen on: only of those can it be said that
they lost it.

It is for its owner alone, one file for each group: whoever could write it could
make a wrong change be taken as right. What one reading changes is written
together or not at all, and what the group has come to only on what that reading
went on from: another command may have gone on meanwhile.
-}
module Reactivegas.Memory (
    -- * What the group has come to
    Base (..),
    keptBy,
    Put (..),
    keepReading,
    begunBy,
    isBegun,
    keepPiece,
    dropBegun,
    rowsIn,
    accountsIn,
    amongPutAway,

    -- * What was seen
    remembered,
    rememberedSince,
    hasSeen,
    lastSeen,
    signedBefore,
    keepSeen,
    keepMissing,
    serversOf,
    anyOn,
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
import Control.Exception (bracket, catch, throwIO)
import Control.Monad (mfilter, unless, when)
import Data.Aeson (FromJSON, Key, decode, decodeFileStrict, encode, object, withObject, (.!=), (.:?), (.=))
import Data.Aeson.Types (Object, Parser, parseMaybe)
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Database.SQLite.Simple
import KelGroups.Said (Said)
import Reactivegas.Kept (Kept, decodeKept, encodeKept)
import Reactivegas.Reading (Actions, Ends, namesOfChecks)
import Reactivegas.Rows (Row, decodeRow, encodeRow, listsOf)
import Reactivegas.ServerWord (Signed (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileCreationMask)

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
    , knownEnds :: Ends
    -- ^ The last event read of each one's own history: a key replaced stays so
    }
    deriving stock (Eq)

nothingKnown :: Known
nothingKnown = Known Nothing Nothing Nothing Nothing Map.empty

-- | What is not one of many: written as one.
data About = About
    { known :: Known
    , said :: Maybe Said
    -- ^ What the server had signed of what is seen
    , checked :: Set Text
    -- ^ The names of the checks
    }
    deriving stock (Eq)

{- | What is known of the group is read one thing at a time: what cannot be
read of it takes nothing else with it.
-}
aboutIn :: Object -> Parser About
aboutIn o =
    About
        <$> (Known <$> alone o "admins" <*> alone o "agreed" <*> alone o "server" <*> alone o "told" <*> (fromMaybe Map.empty <$> alone o "ends"))
        <*> (fmap (\(Signed s) -> s) <$> alone o "said")
        <*> (namesOfChecks <$> o .:? "checked")
  where
    alone :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
    alone p key = p .:? key <|> pure Nothing

aboutOut :: About -> ByteString
aboutOut About{known = Known admins agreed from told ends, said, checked} =
    encode (object ["said" .= fmap Signed said, "admins" .= admins, "agreed" .= agreed, "server" .= from, "checked" .= checked, "told" .= told, "ends" .= ends])

-- ----------------------------------------------------------
-- The file
-- ----------------------------------------------------------

file, older :: FilePath -> Text -> FilePath
file folder group = folder </> "seen" </> T.unpack group <> ".db"
-- What releases before kept, until it is read once
older folder group = folder </> "seen" </> T.unpack group <> ".json"

-- | What this gives of a group never read here.
asked :: a -> FilePath -> Text -> (Connection -> IO a) -> IO a
asked none folder group act = do
    there <- (||) <$> doesFileExist (file folder group) <*> doesFileExist (older folder group)
    if there then opened folder group act else pure none

-- | One change, all of it or nothing.
change :: FilePath -> Text -> (Connection -> IO ()) -> IO ()
change folder group act = opened folder group $ \c -> withImmediateTransaction c (act c)

opened :: FilePath -> Text -> (Connection -> IO a) -> IO a
opened folder group act =
    acted `catch` \e ->
        -- what is damaged is as none: the group is read again from its history
        if sqlError e `elem` [ErrorNotADatabase, ErrorCorrupt]
            then do
                let aside = file folder group <> ".damaged"
                renameFile (file folder group) aside
                hPutStrLn stderr ("What was kept here of the group is damaged: it is now in " <> aside <> ". The group is read again from its first action, and what you had seen of it before is not known.")
                acted
            else throwIO e
  where
    acted = bracket (bracket (setFileCreationMask 0o077) setFileCreationMask (const made)) close (\c -> ready c *> act c)
    -- for nobody else, from the first moment
    made = do
        createDirectoryIfMissing True (folder </> "seen")
        c <- open (file folder group)
        execute_ c "PRAGMA busy_timeout = 30000"
        _ <- query_ c "PRAGMA user_version" :: IO [Only Int]
        pure c
    ready c = do
        there <- query_ c "SELECT 1 FROM sqlite_master WHERE name = 'rows'" :: IO [Only Int]
        before <- doesFileExist (older folder group)
        when (null there || before) $ do
            withImmediateTransaction c $ do
                for_ tables (execute_ c)
                when before $ decodeFileStrict (older folder group) >>= mapM_ (takeOver c)
            when before $ removeFile (older folder group)
    tables =
        [ "CREATE TABLE IF NOT EXISTS about (one INTEGER PRIMARY KEY CHECK (one = 1), value BLOB NOT NULL)"
        , -- in the order they were seen; the place is the one in the history that
          -- was read last, and nothing for one that is not in it
          "CREATE TABLE IF NOT EXISTS actions (n INTEGER PRIMARY KEY, digest TEXT NOT NULL UNIQUE, time INTEGER NOT NULL, place INTEGER, bare INTEGER NOT NULL DEFAULT 0)"
        , "CREATE INDEX IF NOT EXISTS placed ON actions (place)"
        , -- those that nothing says where they were seen
          "CREATE INDEX IF NOT EXISTS bare ON actions (n) WHERE bare = 1"
        , "CREATE INDEX IF NOT EXISTS latest ON actions (time, n)"
        , "CREATE TABLE IF NOT EXISTS shown (digest TEXT, server TEXT, PRIMARY KEY (digest, server)) WITHOUT ROWID"
        , -- the actions seen that went with another history, when the admins chose
          -- the one the group goes on with: none is new if it is seen again
          "CREATE TABLE IF NOT EXISTS given_up (digest TEXT PRIMARY KEY) WITHOUT ROWID"
        , "CREATE TABLE IF NOT EXISTS kept (reader TEXT PRIMARY KEY, latest TEXT NOT NULL, count INTEGER NOT NULL, value BLOB NOT NULL)"
        , -- the actions of what is read in pieces, until its end is read
          "CREATE TABLE IF NOT EXISTS unfinished (reader TEXT, n INTEGER, digest TEXT NOT NULL, time INTEGER NOT NULL, PRIMARY KEY (reader, n)) WITHOUT ROWID"
        , -- each with how many actions the group had when it was put away
          "CREATE TABLE IF NOT EXISTS rows (reader TEXT, list TEXT, n INTEGER, settled INTEGER NOT NULL, value BLOB NOT NULL, PRIMARY KEY (reader, list, n)) WITHOUT ROWID"
        ]

-- | What a release before had written, one file read and written whole.
takeOver :: Connection -> Object -> IO ()
takeOver c o = do
    there <- query_ c "SELECT 1 FROM actions LIMIT 1" :: IO [Only Int]
    when (null there) $ do
        let part :: (FromJSON a) => a -> Key -> a
            part none key = fromMaybe none (parseMaybe (const (o .:? key .!= none)) ())
            on = part Map.empty "on" :: Map Text (Set Text)
            placed = Set.unions (Map.elems on)
        for_ (part [] "seen") $ \(digest, at) ->
            execute c "INSERT OR IGNORE INTO actions (digest, time, bare) VALUES (?, ?, ?)" (digest :: Text, at :: Integer, digest `Set.notMember` placed)
        for_ (Map.toList on) $ \(server, digests) -> showed c server (Set.toList digests)
        for_ (part [] "givenUp") $ \d -> execute c "INSERT OR IGNORE INTO given_up VALUES (?)" (Only (d :: Text))
        for_ (parseMaybe (const (aboutIn o)) ()) (writeAbout c)

readAbout :: Connection -> IO About
readAbout c = do
    found <- query_ c "SELECT value FROM about"
    pure . fromMaybe (About nothingKnown Nothing Set.empty) $
        listToMaybe found >>= decode . fromOnly >>= parseMaybe (withObject "about" aboutIn)

writeAbout :: Connection -> About -> IO ()
writeAbout c it = execute c "INSERT OR REPLACE INTO about VALUES (1, ?)" (Only (aboutOut it))

about :: Connection -> (About -> About) -> IO ()
about c how = do
    before <- readAbout c
    let after = how before
    unless (after == before) $ writeAbout c after

showed :: Connection -> Text -> [Text] -> IO ()
showed c server digests =
    for_ digests $ \d -> execute c "INSERT OR IGNORE INTO shown VALUES (?, ?)" (d, server)

-- | These are the actions of the history from this place on.
place :: Connection -> Int -> Actions -> IO ()
place c from actions = do
    -- those of another history that were there are in no place of this one
    execute c "UPDATE actions SET place = NULL WHERE place >= ? AND place < ?" (from, from + length actions)
    for_ (zip [from ..] actions) $ \(n, (digest, at)) ->
        execute c "INSERT INTO actions (digest, time, place) VALUES (?, ?, ?) ON CONFLICT (digest) DO UPDATE SET place = excluded.place" (digest, at, n)

-- ----------------------------------------------------------
-- What the group has come to
-- ----------------------------------------------------------

-- | What a reading goes on from.
data Base = Base
    { from :: Kept
    , upTo :: Text
    -- ^ The last action that is in it
    , ofActions :: Int
    -- ^ How many are
    , under :: Text
    -- ^ The name what is put away for this reader is under
    }

-- | What is kept of a group for this reader, if this program can read it.
keptBy :: FilePath -> Text -> Text -> IO (Maybe Base)
keptBy folder group name = asked Nothing folder group $ \c -> do
    found <- query c "SELECT value, latest, count FROM kept WHERE reader = ?" (Only name)
    pure $ do
        (value, latest, count) <- listToMaybe found
        point <- decode value >>= decodeKept
        pure (Base point latest count name)

{- | What is read of a group for the first time, some actions at a time, is not
the person's own before its end is read, and what there is to ask about it is
answered: until then it is put away under another name. A command that is
stopped goes on from there the next time.
-}
unfinished :: Text -> Text
unfinished reader = reader <> " unfinished"

begunBy :: FilePath -> Text -> Text -> IO (Maybe Base)
begunBy folder group reader = keptBy folder group (unfinished reader)

isBegun :: Base -> Bool
isBegun = (" unfinished" `T.isSuffixOf`) . under

-- | Put away a piece that was read, after the one before it.
keepPiece :: FilePath -> Text -> Maybe Base -> Actions -> Put -> IO Bool
keepPiece folder group base actions Put{by, point, last', count', rows} = opened folder group $ \c -> withImmediateTransaction c $ do
    let name = unfinished by
    when (isNothing base) $ dropUnder c name
    there <- listToMaybe <$> query c "SELECT latest FROM kept WHERE reader = ?" (Only name)
    let mayPut = fmap fromOnly there == fmap upTo base
    when mayPut $ do
        for_ (zip [maybe 0 ofActions base ..] actions) $ \(n, (digest, at)) ->
            execute c "INSERT INTO unfinished VALUES (?, ?, ?, ?)" (name, n, digest, at)
        putRows c name count' rows
        execute c "INSERT OR REPLACE INTO kept VALUES (?, ?, ?, ?)" (name, last', count', encode (encodeKept point))
    pure mayPut

-- | What was read in pieces is not of the history the server has now.
dropBegun :: FilePath -> Text -> Text -> IO ()
dropBegun folder group reader = change folder group $ \c -> dropUnder c (unfinished reader)

dropUnder :: Connection -> Text -> IO ()
dropUnder c name = do
    execute c "DELETE FROM kept WHERE reader = ?" (Only name)
    execute c "DELETE FROM rows WHERE reader = ?" (Only name)
    execute c "DELETE FROM unfinished WHERE reader = ?" (Only name)

putRows :: Connection -> Text -> Int -> [Row] -> IO ()
putRows c name count rows =
    for_ rows $ \row ->
        for_ (listsOf row) $ \list ->
            execute c "INSERT INTO rows SELECT ?, ?, coalesce(max(n) + 1, 0), ?, ? FROM rows WHERE reader = ? AND list = ?" (name, list, count, encode (encodeRow row), name, list)

-- | What a reading leaves to put away.
data Put = Put
    { by :: Text
    -- ^ Who reads
    , point :: Kept
    , last' :: Text
    , count' :: Int
    , rows :: [Row]
    -- ^ Those that were not put away yet
    }

{- | What was read on a server and is the person's own: the actions after those
it went on from, what the server signed, who the admins are, and what the group
has come to. Whether the last was put away: not where another command has gone
on meanwhile.
-}
keepReading :: FilePath -> Text -> Text -> Maybe Base -> Actions -> Ends -> Maybe Said -> [Text] -> Maybe Put -> IO Bool
keepReading folder group server based news ends now admins put = opened folder group $ \c -> withImmediateTransaction c $ do
    -- what was read in pieces is all the person's own now, from its start
    before <- case based of
        Just Base{under} | maybe False isBegun based -> query c "SELECT digest, time FROM unfinished WHERE reader = ? ORDER BY n" (Only under)
        _ -> pure []
    let base = mfilter (not . isBegun) based
        actions = before <> news
        begun = maybe 0 ofActions base
    -- all that was put away before is on this server too
    here <- query c "SELECT 1 FROM actions JOIN shown USING (digest) WHERE place = ? AND server = ?" (begun - 1, server) :: IO [Only Int]
    when (null here) $
        execute c "INSERT OR IGNORE INTO shown SELECT digest, ? FROM actions WHERE place < ?" (server, begun)
    seen c server begun actions now
    about c $ \it -> it{known = Known (Just admins) (agreedTo (known it)) (Just server) Nothing ends}
    case put of
        Nothing -> pure False
        Just Put{by, point, last', count', rows} -> do
            there <- listToMaybe <$> query c "SELECT latest, count FROM kept WHERE reader = ?" (Only by)
            dropped <- maybe (pure False) (\(l, _) -> isGiven c l) there
            let mayPut = case base of
                    Nothing -> dropped || maybe True (\(_, n) -> n <= count') there
                    Just Base{upTo} -> fmap fst there == Just upTo
            when mayPut $ do
                when (isNothing base) $ execute c "DELETE FROM rows WHERE reader = ?" (Only by)
                for_ (mfilter isBegun based) $ \Base{under} -> do
                    execute c "UPDATE rows SET reader = ? WHERE reader = ?" (by, under)
                    dropUnder c under
                putRows c by count' rows
                execute c "INSERT OR REPLACE INTO kept VALUES (?, ?, ?, ?)" (by, last', count', encode (encodeKept point))
            pure mayPut
  where
    isGiven :: Connection -> Text -> IO Bool
    isGiven c d = not . null <$> (query c "SELECT 1 FROM given_up WHERE digest = ?" (Only d) :: IO [Only Int])

{- | The rows of a list that were put away when the group had no more actions
than these, oldest first.
-}
rowsIn :: FilePath -> Text -> Text -> Int -> Text -> IO [Row]
rowsIn folder group reader settled list = asked [] folder group $ \c -> do
    found <- query c "SELECT value FROM rows WHERE reader = ? AND list = ? AND settled <= ? ORDER BY n" (reader, list, settled)
    pure (mapMaybe (\(Only value) -> decode value >>= decodeRow) found)

-- | The names of the lists there are, that begin so, without that beginning.
accountsIn :: FilePath -> Text -> Text -> Text -> IO [Text]
accountsIn folder group reader start = asked [] folder group $ \c ->
    mapMaybe (T.stripPrefix start . fromOnly)
        <$> query c "SELECT DISTINCT list FROM rows WHERE reader = ? AND list >= ? AND list < ?" (reader, start, start <> "\x10FFFF")

-- | Whether an action is among the first ones of the history, this many.
amongPutAway :: FilePath -> Text -> Base -> Text -> IO Bool
amongPutAway folder group base digest = asked False folder group $ \c ->
    not . null
        <$> if isBegun base
            then query c "SELECT 1 FROM unfinished WHERE reader = ? AND digest = ?" (under base, digest) :: IO [Only Int]
            else query c "SELECT 1 FROM actions WHERE digest = ? AND place < ?" (digest, ofActions base)

-- ----------------------------------------------------------
-- What was seen
-- ----------------------------------------------------------

-- | Nothing for a group never read here.
remembered :: FilePath -> Text -> IO Actions
remembered folder group = asked [] folder group $ \c -> query_ c "SELECT digest, time FROM actions ORDER BY n"

-- | Those that are not in what a reading goes on from.
rememberedSince :: FilePath -> Text -> Base -> IO Actions
rememberedSince folder group base = asked [] folder group $ \c ->
    if isBegun base
        then query c "SELECT digest, time FROM actions WHERE digest NOT IN (SELECT digest FROM unfinished WHERE reader = ?) ORDER BY n" (Only (under base))
        else query c "SELECT digest, time FROM actions WHERE place IS NULL OR place >= ? ORDER BY n" (Only (ofActions base))

hasSeen :: FilePath -> Text -> IO Bool
hasSeen folder group = isJust <$> lastSeen folder group

-- | The latest, by the time it was signed.
lastSeen :: FilePath -> Text -> IO (Maybe (Text, Integer))
lastSeen folder group = asked Nothing folder group $ \c ->
    listToMaybe <$> query_ c "SELECT digest, time FROM actions ORDER BY time DESC, n DESC LIMIT 1"

-- | The servers an action was seen on, as far as that is known.
serversOf :: FilePath -> Text -> Text -> IO [Text]
serversOf folder group digest = asked [] folder group $ \c ->
    map fromOnly <$> query c "SELECT server FROM shown WHERE digest = ? ORDER BY server" (Only digest)

-- | Whether any action was seen on this server, or nothing says where.
anyOn :: FilePath -> Text -> Text -> IO Bool
anyOn folder group server = asked False folder group $ \c ->
    not . null <$> (query c "SELECT 1 FROM actions WHERE bare = 1 UNION ALL SELECT 1 FROM shown WHERE server = ? LIMIT 1" (Only server) :: IO [Only Int])

{- | What is remembered with no server was seen where the person had the
group: the server recorded for them, or else the one given. A folder of an
earlier release records neither with what it saw.
-}
placeSeen :: FilePath -> Text -> Text -> IO ()
placeSeen folder group server = asked () folder group $ \c -> do
    bare <- query_ c "SELECT 1 FROM actions WHERE bare = 1 LIMIT 1" :: IO [Only Int]
    unless (null bare) . withImmediateTransaction c $ do
        had <- fromMaybe server . knownAt . known <$> readAbout c
        execute c "INSERT OR IGNORE INTO shown SELECT digest, ? FROM actions WHERE bare = 1" (Only had)
        execute_ c "UPDATE actions SET bare = 0 WHERE bare = 1"
        about c $ \it -> it{known = (known it){knownAt = Just had}}

-- | The last thing the server signed that was true of the group.
signedBefore :: FilePath -> Text -> IO (Maybe Said)
signedBefore folder group = asked Nothing folder group (fmap said . readAbout)

{- | What was read on a server, from the first action on, adds to what is
remembered, and never takes from it: another command may have read more
meanwhile.
-}
keepSeen :: FilePath -> Text -> Text -> Actions -> Maybe Said -> IO ()
keepSeen folder group server actions now = change folder group $ \c -> seen c server 0 actions now

-- | The same, of what comes after so many.
seen :: Connection -> Text -> Int -> Actions -> Maybe Said -> IO ()
seen c server begun actions now = do
    place c begun actions
    showed c server (map fst actions)
    held <- maybe 0 fromOnly . listToMaybe <$> query_ c "SELECT count(*) FROM actions"
    unless (begun + length actions < held) $ about c $ \it -> it{said = now <|> said it}

{- | An action the server signed that it recorded, and does not show: from now on
it is missing, as if it had been seen there.
-}
keepMissing :: FilePath -> Text -> Text -> (Text, Integer) -> Said -> IO ()
keepMissing folder group server (digest, at) now = change folder group $ \c -> do
    execute c "INSERT OR IGNORE INTO actions (digest, time) VALUES (?, ?)" (digest, at)
    showed c server [digest]
    about c $ \it -> it{said = Just now}

-- | The server the person knew the group on, where none is recorded yet.
keepFrom :: FilePath -> Text -> Text -> IO ()
keepFrom folder group server = change folder group $ \c ->
    about c $ \it -> if isNothing (knownAt (known it)) then it{known = (known it){knownAt = Just server}} else it

{- | What an identity file says the person had seen: where, the last action
and the admins. It takes the place of nothing seen later here.
-}
broughtHad :: FilePath -> Text -> Text -> (Text, Integer) -> [Text] -> IO ()
broughtHad folder group server (digest, at) admins = change folder group $ \c -> do
    later <- query c "SELECT 1 FROM actions WHERE digest = ? OR time > ? LIMIT 1" (digest, at) :: IO [Only Int]
    showed c server [digest]
    when (null later) $ do
        execute c "INSERT INTO actions (digest, time) VALUES (?, ?)" (digest, at)
        about c $ \it -> it{known = (known it){knownAdmins = Just admins, knownAt = Just server, toldUpTo = Just at}}

knownOf :: FilePath -> Text -> IO Known
knownOf folder group = asked nothingKnown folder group (fmap known . readAbout)

keepKnown :: FilePath -> Text -> Known -> IO ()
keepKnown folder group known' = change folder group $ \c -> about c $ \it -> it{known = known'}

{- | The admins chose another history for the group, and the person goes on with
it: what was seen and is not in it is theirs no more, nor is what the group had
come to with it.
-}
goBack :: FilePath -> Text -> Text -> Actions -> Known -> IO ()
goBack folder group server actions known' = change folder group $ \c -> do
    place c 0 actions
    execute c "UPDATE actions SET place = NULL WHERE place >= ?" (Only (length actions))
    showed c server (map fst actions)
    execute_ c "INSERT OR IGNORE INTO given_up SELECT digest FROM actions WHERE place IS NULL"
    execute_ c "DELETE FROM actions WHERE place IS NULL"
    execute_ c "DELETE FROM kept"
    execute_ c "DELETE FROM rows"
    execute_ c "DELETE FROM unfinished"
    about c $ \it -> it{said = Nothing, known = known'}

givenUpOf :: FilePath -> Text -> IO (Set Text)
givenUpOf folder group = asked Set.empty folder group $ \c ->
    Set.fromList . map fromOnly <$> query_ c "SELECT digest FROM given_up"

-- | The names of the checks of the last reading of the group that went through.
checksKept :: FilePath -> Text -> IO (Set Text)
checksKept folder group = asked Set.empty folder group (fmap checked . readAbout)

keepChecks :: FilePath -> Text -> Set Text -> IO ()
keepChecks folder group checks = change folder group $ \c -> about c $ \it -> it{checked = checks}

forgotten :: FilePath -> Text -> IO ()
forgotten folder group =
    for_ [file folder group, older folder group] $ \name -> do
        there <- doesFileExist name
        when there $ removeFile name

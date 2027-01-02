{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Run
Description : Carrying out what the command line asks
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A person has one secret here, and one identity for each group. A command
that changes something first signs in as the identity of the group in use,
rebuilds the group from its signed histories, then signs the action on top
of it and sends it. Whether the action is allowed is decided by the rules
on the server; a refusal is shown as it comes.
-}
module Reactivegas.Run (
    run,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (Exception, bracket_, onException, throwIO, try)
import Control.Monad (filterM, forM, guard, join, unless, void, when, (>=>))
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value, decode, encode, object, withObject, (.:), (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Char (isControl)
import Data.Either (isLeft, isRight, lefts, rights)
import Data.Foldable (foldl', for_)
import Data.Functor (($>))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find, nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.IO qualified as TL
import Data.Text.Normalize (NormalizationMode (NFKC), normalize)
import Data.Time.Calendar (Day, addDays, showGregorian)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.LocalTime (LocalTime (LocalTime), TimeOfDay (TimeOfDay, todHour, todMin), ZonedTime (zonedTimeToLocalTime), getTimeZone, getZonedTime, localDay, localTimeOfDay, localTimeToUTC, midnight, utc, utcToLocalZonedTime)
import KelGroups.Address (Address, addressText)
import KelGroups.App (AppRefusal (..))
import KelGroups.Copy (Copy (copyGroup))
import KelGroups.Group (
    Config (Config),
    Group (groupRoster),
    Payload (App, Genesis, Leave, Propose),
    silentMembers,
    viewOf,
 )
import KelGroups.Group qualified as Group
import KelGroups.Kel (MemberKel, kelEvents, kelIntroduction, kelPrefix)
import KelGroups.Reading (Reader, Unwritten (NoCopyFor, Unread))
import KelGroups.Reading qualified as Reading (Unwritten (AsksForRules, Refused))
import KelGroups.Said (Answer (Last), Said)
import KelGroups.Said qualified as Said (holds)
import KelGroups.ServerKey (serverKey, serverKeyText)
import KelGroups.Vote.State (ClosureRecord (..), Question (questionProposer), VoteState (..))
import KelGroups.Vote.Types (Ballot (..), Threshold, Verdict (Negative, Positive))
import Keri.Event (eventDigest, eventPrefix)
import Keri.Kel (SignedEvent)
import Keri.Kel qualified as Keri
import Network.HTTP.Types (parseQueryText, urlEncode)
import Numeric.Natural (Natural)
import Reactivegas.Amount (showAmount, showSum)
import Reactivegas.Backup (backup)
import Reactivegas.Buying qualified as Buying
import Reactivegas.Called (alike, beside, calling, learned, showOfficial)
import Reactivegas.Changes (changesNow)
import Reactivegas.Client
import Reactivegas.Draft (Draft (..), encodeDraft)
import Reactivegas.Founders (Founder (Founder), Recovery (..), allow, anIdentifier, disallow, founders, letGo, putAway, recovering, withFounders)
import Reactivegas.Home (Home (..), Mine (..), changeHome, createHome, homeFolder, readHome)
import Reactivegas.Identity
import Reactivegas.Json (encodeEvent, encodeMoney)
import Reactivegas.Kept qualified as Kept
import Reactivegas.Listing qualified as Listing
import Reactivegas.Locked (GroupIdentity (..), Kept (Kept), Opener (place), lock, movedTo, open, openList, opener, seal, sealList, signChange, signListChange, together, unlock)
import Reactivegas.Locked qualified as Locked
import Reactivegas.Memory qualified as Memory
import Reactivegas.Money (
    Authorization (..),
    Departure (..),
    Event (AcceptPledge, AskBound, CastBallot, ClosePurchase, CorrectPledge, DenyPermission, FailPurchase, GrantPermission, MakePledge, RefusePledge, RenounceQuestion, ShareOut, TransferCash),
    Money (..),
    Pledge (..),
    Purchase (..),
    PurchaseId,
    Target (..),
    balance,
    commonFundKey,
    departure,
 )
import Reactivegas.Money qualified as Money
import Reactivegas.Move (Checked (Checked, copy, state), checked, placeOf, urlOf)
import Reactivegas.Move qualified as Move
import Reactivegas.Movements (noHistory)
import Reactivegas.Movements qualified as Movements
import Reactivegas.Options (
    Command (..),
    ContactCommand (..),
    FounderCommand (..),
    GroupCommand (AcceptServer, AdoptRules, ChangeRules, ChooseAdmin, Come, Create, DownloadGroup, Follow, LeaveGroup, List', MakeAdmin, Move, NameGroup, Show', UnmakeAdmin, Use),
    IdentityCommand (..),
    Majority (..),
    MoneyCommand (MoneyHistory),
    OfferCommand (CheckOffer, Offers, ShowOffer),
    Options (Options),
    ProducerCommand (..),
    PurchaseCommand (Accept, Arrives, Ask, Cancel, Change, Open, Order, Orders, Pay, PurchaseHistory, Refuse, TakeBack, Until, Vote),
    Quantities,
    RequestCommand (..),
    Rules (..),
    ShareCommand (..),
    Spent (..),
    Whose (CashHeld, Fund, Of, Own),
 )
import Reactivegas.Options qualified as Options
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading (Missing (..), actionsOf, missingFrom)
import Reactivegas.Reading qualified as Reading
import Reactivegas.Report (AboutMember (..), aboutMember, accountHistory, afterwards, ago, cashHistory, describe, noElection, notOpen, proposedBy, purchaseHistory, report, spans, vouched)
import Reactivegas.Report qualified as Report (rules)
import Reactivegas.Request
import Reactivegas.Rows (Row (..), ofAccount, ofCash, overs, oversOf, rowsOf)
import Reactivegas.Rows qualified as Rows
import Reactivegas.Sentences (Own (NotAnIdentifier), ownName, sentenceFor)
import Reactivegas.Serve (serve)
import Reactivegas.ServerWord (Broken (..), Worth (..), brokenAfter, worthAfter)
import Reactivegas.Short qualified as Short
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson (Offered (..), decodeBuyingEvent, encodeBuyingEvent, encodeSupply, largestContact, largestName, mostContacts, readOffered, supplyRefusalName)
import Reactivegas.Waiting (electionTime, electionsStall, othersDecide)
import Reactivegas.Walk (walkOn)
import System.Directory (createDirectoryIfMissing, doesFileExist, doesPathExist, removeFile, renameFile)
import System.Exit (exitSuccess)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, hFlush, hIsTerminalDevice, hSetEcho, isEOF, openBinaryTempFile, stderr, stdin, stdout)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Files (createLink)

-- | A command that cannot be done, in a sentence.
newtype Stop = Stop Text

instance Show Stop where
    show (Stop t) = T.unpack t

instance Exception Stop

stop :: Text -> IO a
stop = throwIO . Stop

run :: Options -> IO ()
run (Options folder' drafted command) = do
    folder <- homeFolder folder'
    let here = (fmap . fmap) (\a -> a{drafting = drafted}) (known folder >>= current)
    when (drafted && not (drafts command)) $ stop "This command has no draft: leave --draft out."
    case command of
        Serve port listen db web contact pin check reached -> serve port listen db web contact pin check reached
        Backup db to -> backup db to
        InFounders db c -> inFounders db c
        Recovering file db at over -> recover file db at over
        Joining at Nothing Nothing -> setUp folder at
        Joining _ Nothing (Just _) -> stop "Say which group you ask to join, with --group."
        Joining at (Just gid) introduce -> askToJoin folder at gid introduce
        WhoAmI -> known folder >>= chosen >>= T.putStrLn . identity . held
        NewKey -> known folder >>= changeKeys folder
        -- what one is called, and the group, are said to everybody; a name for
        -- somebody else is one's own
        Name "me" name -> known folder >>= current >>= \(_, a) -> sayName a Supply.CallMe name (\n -> "You are now called " <> n <> " in this group, by everybody who did not give you a name of their own.")
        Name "group" name -> known folder >>= current >>= \(_, a) -> sayName a Supply.CallGroup name (\n -> "The group is now called " <> n <> ", for everybody who did not give it a name of their own.")
        Name who name -> nameSomebody folder who name
        OfficialNames yes -> do
            _ <- keep folder $ \k -> k{names = showOfficial yes (names k)}
            T.putStrLn $
                if yes
                    then "The official names are shown in brackets beside those you gave."
                    else "The official names are hidden where you gave one of your own."
        InIdentity c -> inIdentity folder c
        -- whoever has the file starts it, with no identity
        InGroup (Options.Start file at) -> startFrom file at
        InGroup c -> known folder >>= \h -> inGroup folder h c
        InMoney c -> here >>= \(h, a) -> inMoney h a c
        InPurchase c -> here >>= \(h, a) -> inPurchase h a c
        InShare c -> here >>= \(h, a) -> inShare h a c
        InProducer c -> here >>= \(h, a) -> inProducer h a c
        InRequest c -> here >>= \(h, a) -> inRequest h a c
        -- a file is read with no group and no identity
        InOffer (CheckOffer path) -> checkOffer path
        InOffer c -> here >>= \(h, a) -> inOffer h a c
        Saying about words' -> here >>= \(_, a) -> saying a (`identified` about) words'
        SayingOf c words' -> here >>= \(_, a) -> saying a (lastNamed c) words'
        InContact c -> here >>= \(h, a) -> inContact h a c

-- | The commands whose only effect is what they sign in the group in use.
drafts :: Command -> Bool
drafts = \case
    InMoney _ -> True
    InPurchase _ -> True
    InShare _ -> True
    InProducer _ -> True
    InRequest _ -> True
    InOffer (CheckOffer _) -> False
    InOffer _ -> True
    Saying _ _ -> True
    SayingOf _ _ -> True
    InContact _ -> True
    _ -> False

inFounders :: FilePath -> FounderCommand -> IO ()
inFounders db c = do
    there <- doesFileExist db
    unless there $ stop ("There is no server file " <> T.pack db <> ".")
    withFounders db $ \fs -> case c of
        AllowFounder i -> do
            unless (anIdentifier i) $ stop "An identifier has 44 letters and numbers: ask for the whole of it."
            new <- allow fs i
            T.putStrLn $ i <> if new then " can create one group. If it is the identifier of a group, that group can move here." else " was already allowed."
        DisallowFounder i -> do
            gone <- disallow fs i
            unless gone $ stop (i <> " has no unused permission.")
            T.putStrLn (i <> " can no longer create a group.")
        ListFounders ->
            founders fs >>= \case
                [] -> T.putStrLn "Nobody was allowed yet."
                some -> for_ some $ \(Founder i made) ->
                    T.putStrLn (i <> maybe "  can create a group" ("  created " <>) made)

-- --------------------------------------------------------
-- What is kept here
-- --------------------------------------------------------

known :: FilePath -> IO Home
known folder =
    readHome folder >>= \case
        Nothing ->
            stop "You have no identity here yet. Start with: reactivegas join --server URL"
        Just (Left e) ->
            stop ("The identity file in " <> T.pack folder <> " cannot be read: " <> T.pack e)
        Just (Right h) -> pure h

-- | Change what is kept on this computer.
keep :: FilePath -> (Home -> Home) -> IO Home
keep folder change =
    changeHome folder change >>= \case
        Right h -> pure h
        Left e -> stop ("The identity file in " <> T.pack folder <> " cannot be changed: " <> T.pack e)

-- | Keep an identity, or what is new about one already here.
remember :: Mine -> Home -> Home
remember m h = case break (same m) (mine h) of
    (before, _ : after) -> h{mine = before <> (m : after)}
    _ -> h{mine = mine h <> [m]}
  where
    same a b = identity (held a) == identity (held b)

-- | Drop an identity that will never come to anything.
forget :: Mine -> Home -> Home
forget m h =
    h
        { mine = filter ((/= identity (held m)) . identity . held) (mine h)
        , names = Map.delete (identity (held m)) (names h)
        }

-- | A person reads their own identifiers as "me".
myself :: Mine -> Home -> Home
myself m h = h{names = Map.insertWith (\_ old -> old) (identity (held m)) "me" (names h)}

keysOf :: Home -> Mine -> [Seed]
keysOf h Mine{held} = keysFor (secrets h) (tag held)

-- | The identity of the group in use.
chosen :: Home -> IO Mine
chosen h =
    pick h (heldInUse h) >>= \case
        (_, Just e) -> stop (told e)
        (Just m, Nothing) -> pure m
        (Nothing, Nothing) -> stop (noneInUse h)

-- | The identities kept for the group in use.
heldInUse :: Home -> [Mine]
heldInUse Home{inUse, mine} = filter ((== inUse) . Just . group . held) mine

-- | The group in use, for what does not depend on the identity.
groupInUse :: Home -> IO Text
groupInUse h = maybe (stop (noneInUse h)) (pure . group . held) (listToMaybe (heldInUse h))

noneInUse :: Home -> Text
noneInUse Home{mine}
    | null mine = "You are not in a group yet. Create one, or ask to join one: reactivegas join --server URL --group GROUP"
    | otherwise = "No group is in use. Choose one of yours with: reactivegas group use GROUP (reactivegas group list shows them). Or create one, or ask to join one."

-- | What a server says of one identity among several.
data Standing
    = SaidMember
    | -- | Its key was replaced somewhere else
      IsReplaced
    | -- | The server has its history, and it is in no group
      IsKnown
    | -- | Never sent, or its place or its key is gone
      IsUnknown
    deriving (Eq)

{- | Which identity to go on with, of those kept here for one group: one that
is a member; else one whose key was replaced elsewhere; else one the server
knows; else one it was given; else one never sent. A file does not say which was
never sent, so the server is asked of each. With no member found, also what
kept it from going on: the server not telling, or a key replaced elsewhere.
-}
pick :: Home -> [Mine] -> IO (Maybe Mine, Maybe Problem)
pick h several@(_ : _ : _) = do
    answers <- forM several $ \m -> (,) m <$> standingOf m
    case [m | (m, Right SaidMember) <- answers] of
        members@(m : others) -> do
            unless (null others) . T.hPutStrLn stderr $
                "You are in this group "
                    <> (if length members == 2 then "twice" else T.pack (show (length members)) <> " times")
                    <> ", as "
                    <> T.intercalate " and as " (map (identity . held) members)
                    <> ". An admin can propose to take "
                    <> ( if length members == 2
                            then "one out, and what is on that account"
                            else "all but one out, and what is on each of those accounts"
                       )
                    <> " then goes to the common fund: \
                       \first record it as given back, with reactivegas money withdraw, and then as received on the one that \
                       \stays, with reactivegas money deposit. Money in a pledge is not on the account: before that, \
                       \wait until its purchases are paid or cancelled, or have the pledges there brought to zero. \
                       \Then: reactivegas group remove IDENTIFIER"
            pure (Just m, Nothing)
        [] ->
            -- A replaced key is said before anything of one that waits
            let replaced = [m | (m, Right IsReplaced) <- answers]
             in pure
                    ( listToMaybe $
                        replaced
                            <> [m | (m, Right IsKnown) <- answers]
                            <> filter (not . unsent) several
                            <> several
                    , listToMaybe $
                        [e | (_, Left e) <- answers]
                            <> [Refused "notProven" "olderKey" | not (null replaced)]
                    )
  where
    standingOf m =
        signedIn h m >>= \case
            Left (Refused "notProven" "olderKey") -> pure (Right IsReplaced)
            Left (Refused "notProven" _) -> pure (Right IsUnknown)
            Left e -> pure (Left e)
            Right a ->
                look a >>= \case
                    Right _ -> pure (Right SaidMember)
                    Left (Refused "notAMember" _) -> pure (Right IsKnown)
                    Left e -> pure (Left e)
pick _ one = pure (listToMaybe one, Nothing)

-- | The first of these identities that its server takes, signed in.
taken :: Home -> [Mine] -> IO (Maybe (Mine, Actor))
taken h = \case
    [] -> pure Nothing
    m : others -> signedIn h m >>= either (const (taken h others)) (pure . Just . (m,))

-- | A new random text, for a tag or a nonce.
random :: IO Text
random = secretText <$> newSecret

now :: IO Integer
now = floor <$> getPOSIXTime

-- --------------------------------------------------------
-- Signing in, and what the server is believed about
-- --------------------------------------------------------

-- | An identity signed in to the server of its group.
data Actor = Actor
    { me :: Mine
    , at :: Server
    , session :: Session
    , keys :: [Seed]
    , seenIn :: FilePath
    -- ^ Where what was seen is kept
    , warned :: IORef Bool
    -- ^ Whether actions missing have been said already
    , wholly :: Bool
    -- ^ Whether the group is read from its first action, and not from what is kept
    , drafting :: Bool
    -- ^ Whether what would be signed is only written down
    }

signedIn :: Home -> Mine -> IO (Either Problem Actor)
signedIn h m = do
    server <- connect (Locked.server (held m))
    let seeds = keysOf h m
    said <- newIORef False
    let entered = fmap (\s -> Actor m server s seeds (homeIn h) said False False) <$> signIn server (identity (held m)) seeds
    entered >>= \case
        -- Who waits to be added can lose the place to another: the first
        -- event, which the request holds, takes one again
        Left (Refused "notProven" _)
            | not (unsent m)
            , Just asked <- request m >>= either (const Nothing) Just . readRequest -> do
                offer server (requestEvent asked)
                entered
        answer -> pure answer

actor :: Home -> Mine -> IO Actor
actor h m = signedIn h m >>= believed . pure

current :: Home -> IO (Home, Actor)
current h = do
    m <- chosen h
    a <- actor h m
    (h,) <$> caughtUp h m a

{- | The server can hold an older key than the one kept here: an admin who
adds somebody who had lost their place sends their first event alone. The
replacement is then sent again.
-}
caughtUp :: Home -> Mine -> Actor -> IO Actor
caughtUp h m a =
    ownHistory (session a) >>= \case
        Right kel
            | Just (Just _) <- replacement (secrets h) (tag (held m)) kel ->
                moveKeys h m >>= \case
                    Nothing -> do
                        T.hPutStrLn stderr "The server had an older key of yours in this group: the newer one was sent again."
                        actor h m
                    Just (_, why) -> do
                        T.hPutStrLn stderr ("The server has an older key of yours in this group, and did not take the newer one: it is sent again the next time. " <> why)
                        pure a
        _ -> pure a

believed :: IO (Either Problem a) -> IO a
believed act = act >>= either (stop . told) pure

-- | A problem, as the user reads it.
told :: Problem -> Text
told = \case
    Unreachable e -> "The server does not answer. " <> e
    -- Which of the three it is, the server says
    Refused "notProven" "olderKey" -> keyReplaced
    Refused "notProven" "notHere" ->
        "This server has no trace of your identity: the group may not be on this server. Ask for the group again with reactivegas join --server URL --group GROUP, naming the server that has it."
    Refused "notProven" _ ->
        "The server does not take the key kept here. If the group has just been moved to this server, it has to be started here from its file first. If you replaced your key on another computer or browser, bring the new one here with identity download, or identity load."
    Refused name@"notSignedIn" detail -> sentenceFor name detail
    Refused "movedAway" there -> hasMoved there
    -- What exactly is wrong with the copy
    Refused name@"notStarted" detail -> "Refused: " <> detail <> " (" <> name <> ")"
    Refused name detail -> "Refused: " <> sentenceFor name detail <> " (" <> name <> ")"
    NotBelievable e -> "What the server shows does not hold together: " <> e
    ServerFailed -> "The server could not do it. Try again later."
    CannotRead e -> e
    Overloaded -> "The server is busy or limits how often it is asked: wait a minute and try again."
    Oversized -> "This is too large for the server, or for the web server in front of it. Tell whoever runs it."

-- | Of a key that another one has taken the place of.
keyReplaced :: Text
keyReplaced = "The server does not take the key kept here: it was replaced on another computer or browser. Bring the new one here with identity download, or identity load."

-- | The signed history shows the keys kept here are not those in use.
wrongKeys :: IO a
wrongKeys = stop keyReplaced

{- | What is said where the server takes none of several identities: that a
key was replaced only where it answers so of one of them, and that it has no
trace only where it answers so of every one.
-}
takenNone :: [Problem] -> IO a
takenNone refusals
    | Refused "notProven" "olderKey" `elem` refusals = say "olderKey"
    | all (== Refused "notProven" "notHere") refusals = say "notHere"
    | otherwise = say ""
  where
    say = stop . told . Refused "notProven"

-- --------------------------------------------------------
-- The list of groups on a server
-- --------------------------------------------------------

{- | Bring here the groups the person's list on a server has, and leave there
those this computer adds to it.
-}
sync :: FilePath -> Text -> IO (Either Problem Home)
sync folder server = go (5 :: Int)
  where
    go tries = do
        h <- known folder
        to <- connect server
        readLists to (reverse (secrets h)) >>= \case
            Left e -> pure (Left e)
            Right (theirs, newestList) -> do
                let here = [g{Locked.server = server} | g <- theirs]
                    others = [g | g <- here, identity g `notElem` map (identity . held) (mine h)]
                h' <- keep folder $ \k -> foldl (flip remember) k [Mine g Nothing False False | g <- others]
                -- An identity the server does not have is nobody else's business yet
                let onIt = [held m | m <- mine h', Locked.server (held m) == server, not (unsent m)]
                    merged = together here onIt
                if maybe (null merged) ((== merged) . fst) newestList
                    then pure (Right h')
                    else
                        write to h' merged (maybe 0 snd newestList) >>= \case
                            Left (Refused "olderChange" _) | tries > 1 -> go (tries - 1)
                            Left e -> pure (Left e)
                            Right () -> pure (Right h')
    -- The newest secret that has a list there, and that list
    readLists to = \case
        [] -> pure (Right ([], Nothing))
        newest : older -> do
            found <- listOf to newest
            case found of
                Left e -> pure (Left e)
                Right (Just list) -> pure (Right (fst list, Just list))
                Right Nothing -> do
                    before <- firstList to older
                    pure (fmap (\groups -> (groups, Nothing)) before)
    firstList to = \case
        [] -> pure (Right [])
        s : older ->
            listOf to s >>= \case
                Left e -> pure (Left e)
                Right (Just (groups, _)) -> pure (Right groups)
                Right Nothing -> firstList to older
    listOf to s =
        fetchList to (Locked.listPlace s) >>= \case
            Left e -> pure (Left e)
            Right Nothing -> pure (Right Nothing)
            Right (Just (sealed, time)) ->
                pure $
                    maybe
                        (Left (NotBelievable "the list of your groups does not open"))
                        (\groups -> Right (Just (groups, time)))
                        (openList s sealed)
    write to h groups after = do
        newest <- maybe (stop "There is no secret here.") pure (listToMaybe (reverse (secrets h)))
        nonce <- getRandomBytes 24
        sealed <- maybe (stop "The list could not be locked.") pure (sealList nonce newest groups)
        -- Later than the change before, also when that device's clock is ahead
        time <- max (after + 1) . floor . (* 1000) <$> getPOSIXTime
        -- A server keeps few lists for people who take part in nothing
        writer <- taken h [m | m <- mine h, Locked.server (held m) == server]
        let by = session . snd <$> writer
        changeList to by (signListChange newest time after sealed)

-- | The same, going on without it: the command itself does not depend on it.
synced :: FilePath -> Text -> IO Home
synced folder server =
    sync folder server >>= \case
        Right h -> pure h
        Left e -> do
            T.hPutStrLn stderr ("The list of your groups on the server could not be brought up to date (" <> told e <> "). Run this again later: reactivegas group list")
            known folder

-- --------------------------------------------------------
-- Setting up and asking to join
-- --------------------------------------------------------

-- | The secret and the server, made if there are none yet.
ensureHome :: FilePath -> Text -> IO Home
ensureHome folder server =
    readHome folder >>= \case
        Nothing -> do
            secret <- newSecret
            _ <- createHome folder (Home server [secret] [] Nothing Map.empty folder)
            known folder
        _ -> do
            _ <- known folder
            keep folder $ \h -> h{address = server}

setUp :: FilePath -> Text -> IO ()
setUp folder server = do
    _ <- ensureHome folder server
    _ <- believed (sync folder server)
    T.putStrLn "You are set up. Create a group, or ask to join one:"
    T.putStrLn ("  reactivegas join --server " <> server <> " --group GROUP")

askToJoin :: FilePath -> Text -> Text -> Maybe Text -> IO ()
askToJoin folder server gid introduce = do
    -- Before anything is made or saved
    unless (isIdentifier gid) $ stop (sentenceFor (ownName NotAnIdentifier) "" <> " (" <> ownName NotAnIdentifier <> ")")
    _ <- ensureHome folder server
    h <- synced folder server
    pick h [f{held = (held f){Locked.server = server}} | f <- mine h, group (held f) == gid] >>= \case
        (Nothing, _) -> newAsking h >>= sendAsking
        (_, Just e) -> stop (told e)
        -- What did not reach the server is finished by the next time
        (Just m, Nothing) ->
            signedIn h m >>= \case
                -- The server does not know this identity
                Left e@(Refused "notProven" _) -> askingAgain h m (Left e) >>= sendAsking
                Left e -> stop (told e)
                Right a ->
                    look a >>= \case
                        Right Seen{moved} -> alreadyIn h m moved
                        Left (Refused "notAMember" _) -> askingAgain h m (Right a) >>= sendAsking
                        Left e -> stop (told e)
  where
    sendAsking (m, asked) = do
        to <- connect server
        h <- known folder
        announce to (identity (held m)) (keysOf h m) (requestEvent asked) >>= \case
            -- Made by an older version, so no server takes it now: another one
            Left (Refused "noQuantumKey" _) | withoutSecondKey (requestEvent asked) -> do
                _ <- keep folder (forget m)
                T.putStrLn "The identity kept here for this group was made by an older version, so a new one was made: your identifier has changed. Send the admin the new request below, not one from before."
                known folder >>= newAsking >>= sendAsking
            answer -> taken (m, asked) answer
    taken (m, asked) answer = do
        case answer of
            -- What the server refuses for its group is not kept: nothing would
            -- ever come of it
            Left e@(Refused name _) | unsent m && name `elem` ["noGroupNamed", "movedAway"] -> do
                _ <- keep folder (forget m)
                stop $ case e of
                    Refused "movedAway" there ->
                        "This group has moved to " <> there <> ". Ask to join it there: reactivegas join --server " <> there <> " --group " <> gid
                    _ -> told e
            answered -> believed (pure (() <$ answered))
        -- As with a group created: in use only if there is no other
        now' <- keep folder $ \k -> (remember m{unsent = False, request = Just (writeRequest asked)} k){inUse = inUse k <|> Just gid}
        _ <- synced folder server
        T.putStrLn "Send this request to an admin of the group, who adds you with: reactivegas group add REQUEST"
        unless (inUse now' == Just gid) . T.putStrLn $
            "Once you are added, work in it with: reactivegas group use " <> gid
        T.putStrLn (writeRequest asked)
    alreadyIn h m went = do
        -- A server the group has left is not where to go on from
        let stays = case (went, [k | k <- mine h, identity (held k) == identity (held m)]) of
                (Just _, k : _) -> k
                _ -> m
        now' <- keep folder $ \k -> (remember stays{unsent = False} k){inUse = inUse k <|> Just gid}
        _ <- synced folder (Locked.server (held stays))
        T.putStrLn ("You are a member of this group already, " <> groupCalled h gid <> ": there is nothing to send.")
        for_ went $ \there ->
            T.putStrLn $
                if urlOf there == Locked.server (held stays)
                    then "This group has moved to " <> urlOf there <> ", and you go on there already."
                    else hasMoved (addressText there)
        unless (inUse now' == Just gid) . T.putStrLn $
            "Work in it with: reactivegas group use " <> gid
    -- The request of an identity that is here already. A file or a copy of it
    -- does not hold the request: it is written again.
    askingAgain h m signed'
        -- Only a create can tell whether the group was made
        | founding m && isRight signed' = stop "You made this identity to create a group, and are not in it: run reactivegas group create, which says what became of it."
        | founding m && unsent m = stop "You made this identity to create a group: run reactivegas group create, which says what became of it."
        | founding m = turnedDown []
        | Just text <- request m = (m,) <$> either stop pure (readRequest text)
        -- Who founded it and does not sign in was not told anything of it
        | gid == identity (held m) && isLeft signed' = turnedDown []
        | gid == identity (held m) =
            stop ("You founded this group and are not in it. Ask an admin to add you back: reactivegas group add " <> identity (held m))
        | Right a <- signed' = do
            kel <- believed (ownHistory (session a))
            first' <- maybe (stop "The server shows an empty history of yours.") pure (listToMaybe (kelEvents kel))
            when (isJust (kelIntroduction kel)) $
                T.putStrLn "It no longer says who you are in another group: the admin checks your identifier instead."
            pure (m, Request gid first' Nothing)
        | Just event <- plain h m = pure (m, Request gid event Nothing)
        | otherwise = do
            -- With none of the other identities here taken either, the keys are old
            others <- forM [o | o <- mine h, Locked.server (held o) == server, group (held o) /= gid] (signedIn h)
            -- Only a refused key shows that: a busy server says nothing of it
            when (null (rights others)) $
                for_ [e | Left e <- others, not (refusedKey e)] (stop . told)
            when (not (null others) && null (rights others)) $
                turnedDown (lefts others)
            stop cannotWrite
      where
        turnedDown more = takenNone (lefts [signed'] <> more)
    refusedKey = \case
        Refused "notProven" _ -> True
        _ -> False
    cannotWrite =
        "Your request cannot be written again: the server does not take the key kept here for this group. "
            <> "If you replaced your key on another computer or browser, bring the new one here with identity download, or identity load. "
            <> "If your place in the waiting list was given to somebody else, send the request from the computer or browser where you asked, "
            <> "or ask anew from a new folder: reactivegas --home FOLDER join --server "
            <> server
            <> " --group "
            <> gid
    -- The first event of an identity nothing introduces, as it was made
    plain h Mine{held} =
        find
            ((== identity held) . eventPrefix . Keri.event)
            (catMaybes [identityFor (Join gid) Nothing (take n (secrets h)) (tag held) | n <- [length (secrets h), length (secrets h) - 1 .. 1]])
    newAsking h = do
        tag <- random
        vouching <- forM introduce $ \there -> do
            theirs <- oneOf h [m | m <- mine h, Locked.server (held m) == server] there
            a <- actor h theirs
            kel <- believed (ownHistory (session a))
            Vouching (group (held theirs)) kel (keys a) <$> random
        asked <-
            maybe wrongKeys pure (requestToJoin gid (secrets h) tag vouching)
        let held' = GroupIdentity server gid (eventPrefix (Keri.event (requestEvent asked))) tag
            m = Mine held' (Just (writeRequest asked)) False True
        -- Saved first: an identity the server knows is never lost here
        _ <- keep folder (myself m . remember m)
        pure (m, asked)

-- | One of these groups of the person, by identifier, name or start.
oneOf :: Home -> [Mine] -> Text -> IO Mine
oneOf h among which =
    case if null exact then filter fits among else exact of
        [] -> stop ("You have no identity for a group " <> which <> " here. See: reactivegas group list")
        found@(m : _)
            | all ((== group (held m)) . group . held) found ->
                pick h found >>= \case
                    (_, Just e) -> stop (told e)
                    (best, Nothing) -> pure (fromMaybe m best)
            | otherwise -> stop (which <> " fits more than one of your groups; write more letters.")
  where
    exact = filter ((== which) . group . held) among
    fits m =
        let g = group (held m)
         in Map.lookup (groupKey g) (names h) == Just which || which `T.isPrefixOf` g

-- --------------------------------------------------------
-- Replacing the keys
-- --------------------------------------------------------

{- | Take a new secret and move every identity to its keys. A lost device
holds the key in use of each and the one after it: the first rotation puts in
use the one it has, only the second one a new one. Nor does it hold the
password of the copy on the server, which gets the new secret: that is asked
for each time, and kept nowhere.
-}
changeKeys :: FilePath -> Home -> IO ()
changeKeys folder h0 = do
    for_ (servers h0) (synced folder)
    h <- known folder
    -- A device whose keys were replaced already changes nothing
    tried <- mapM (signedIn h) (mine h)
    let refused = [e | Left e@(Refused "notProven" _) <- tried]
    when (not (null refused) && null [() | Right _ <- tried]) (takenNone refused)
    let taking = [group (held m) | (m, Right _) <- zip (mine h) tried]
        -- Never sent, or gone from the waiting list, beside one of its group
        -- that the server takes: not a group left behind
        spare = [identity (held m) | (m, Left (Refused "notProven" "notHere")) <- zip (mine h) tried, group (held m) `elem` taking]
    copies <- fmap catMaybes . forM (servers h) $ \server -> do
        holder <- copyHolder h server
        forM holder $ \m -> do
            T.putStrLn ("Your copy on " <> server <> " gets the new key too.")
            name <- askLine "No name: there is nothing to read it from. Run this in a terminal, or give it on standard input." "Its name: "
            password <- askPassword "Its password: "
            by <- maybe wrongPassword pure (opener (normalize NFKC name) password)
            to <- connect server
            found <- believed (fetchCopy to (place by))
            when (isNothing found) $
                stop "There is no copy for this name and password, and your key was not replaced. Try again, or delete the copy first with identity delete-copy."
            pure (m, by)
    secret <- newSecret
    -- Saved, here and in the copy, before anything is announced: no
    -- interruption can lose it
    saved <- keep folder $ \k -> k{secrets = secrets k <> [secret]}
    for_ copies $ \(m, by) -> putCopy saved m by
    let moving = [m | m <- mine saved, identity (held m) `notElem` spare]
    left <- fmap catMaybes . forM moving $ \m ->
        fmap ((,) m) <$> moveKeys saved m
    -- Of those of the same group, the ones that got the new key
    let beside m =
            [ identity (held o)
            | o <- moving
            , group (held o) == group (held m)
            , identity (held o) `notElem` map (identity . held . fst) left
            ]
        -- replaced elsewhere already, and the group goes on with another:
        -- nothing to run again for
        settled (m, (elsewhere, _)) = elsewhere && not (null (beside m))
    for_ (servers saved) (synced folder)
    -- Another device may have put another copy in its place meanwhile, or
    -- the first one
    whole <- forM (servers saved) $ \server -> do
        to <- connect server
        case [by | (m, by) <- copies, Locked.server (held m) == server] of
            by : _ ->
                either (const False) (maybe False (\k -> secret `elem` keptSecrets k) . (>>= open by))
                    <$> fetchCopy to (place by)
            [] -> do
                states <- forM [identity (held m) | m <- mine saved, Locked.server (held m) == server] (copyState to)
                pure (all (either (const False) (not . hasCopy)) states)
    case left of
        [] -> T.putStrLn "Your key was replaced in every group. The old one signs nothing any more, on any device."
        _
            | not (any (null . beside . fst) left) -> T.putStrLn "Your key was replaced, but not for every identity of yours."
            | otherwise -> T.putStrLn "Your key was replaced, but not in every group."
    T.putStrLn "A file saved before no longer works: write a new one with identity save."
    unless (null left) $
        stop . T.intercalate "\n" $
            map (\l -> notMoved saved (beside (fst l)) (settled l) l) left
                <> ["Run new-key again when that can be done." | not (all settled left)]
    unless (and whole) $
        stop "But a copy on the server may not have the new key: another device changed it meanwhile, or the server did not answer. If you keep one there, leave it again with identity upload."
  where
    servers k = nub (map (Locked.server . held) (mine k))
    keptSecrets (Kept s _ _ _) = s
    -- Where several identities are kept for the group, which one it is
    notMoved saved others done (m, (elsewhere, why)) =
        "In group "
            <> groupCalled saved (group (held m))
            <> (if several then " your identity " <> identity (held m) else " it")
            <> " could not be replaced: "
            <> ( if done
                    then "it was replaced on another computer or browser, and only the old key is kept here."
                    else why
               )
            <> case others of
                [] -> ""
                _ ->
                    (if length others > 1 then " Your other identities there, " else " Your other identity there, ")
                        <> T.intercalate " and " others
                        <> (if length others > 1 then ", got their new key." else ", got its new key.")
                        <> if elsewhere
                            then " If it was not you who replaced the old one, whoever did holds that identity: tell an admin of the group."
                            else ""
      where
        several = length [() | o <- mine saved, group (held o) == group (held m)] > 1

{- | Move one identity to the keys of the newest secret; why not, if it could
not be, and whether that is because its key was replaced elsewhere.
-}
moveKeys :: Home -> Mine -> IO (Maybe (Bool, Text))
moveKeys h m = go (3 :: Int)
  where
    go tries =
        signedIn h m >>= \case
            -- What never reached the server has no key to replace
            Left (Refused "notProven" _) | founding m || unsent m -> pure Nothing
            Left e -> pure (Just (failure e))
            Right a ->
                ownHistory (session a) >>= \case
                    Left e -> pure (Just (failure e))
                    Right kel -> case replacement (secrets h) (tag (held m)) kel of
                        Nothing -> pure (Just (False, keyReplaced))
                        Just Nothing -> pure Nothing
                        Just (Just event)
                            | tries > 0 ->
                                announce (at a) (identity (held m)) (keys a) event >>= \case
                                    Left e -> pure (Just (failure e))
                                    Right () -> go (tries - 1)
                            | otherwise -> pure (Just (False, "the server keeps showing the old key"))

    failure e = (e == Refused "notProven" "olderKey", told e)

-- --------------------------------------------------------
-- The identity on other computers and browsers
-- --------------------------------------------------------

inIdentity :: FilePath -> IdentityCommand -> IO ()
inIdentity folder = \case
    Save file -> do
        h0 <- known folder
        there <- doesPathExist file
        when there $ stop (T.pack file <> " is already there.")
        h <- synced folder (address h0)
        password <- newPassword
        salt <- getRandomBytes 16
        nonce <- getRandomBytes 24
        what <- kept h
        locked <- maybe (stop "The identity could not be locked.") pure (lock salt nonce password what)
        writeWhole file (encode locked)
        T.putStrLn ("Your identity is in " <> T.pack file <> ". Whoever has this file and the password signs as you.")
        T.putStrLn "Nobody can recover the password."
    Load server file -> do
        content <- LB.readFile file
        value <- maybe (stop (T.pack file <> " is not a locked identity.")) pure (decode content)
        password <- askPassword "Password: "
        k <- maybe wrongPassword pure (unlock password value)
        settle folder server k
    Upload name -> do
        h0 <- known folder
        h <- synced folder (address h0)
        holder <- copyHolder h (address h)
        let here = [m | m <- mine h, Locked.server (held m) == address h]
        signing <- maybe (fmap fst <$> taken h here) (pure . Just) holder
        m <-
            maybe (stop "There is nothing to keep yet: create a group, or ask to join one, first.") pure $
                signing <|> listToMaybe here
        password <- newPassword
        by <- maybe wrongPassword pure (opener (normalize NFKC name) password)
        putCopy h m by
        T.putStrLn "A locked copy of your identity is on the server. Open it anywhere with this name and password."
        T.putStrLn "Nobody can recover the password."
    Download server name -> do
        to <- connect server
        password <- askPassword "Password: "
        by <- maybe wrongPassword pure (opener (normalize NFKC name) password)
        found <- believed (fetchCopy to (place by))
        sealed <- maybe (stop "There is no copy for this name and password.") pure found
        k <- maybe wrongPassword pure (open by sealed)
        settle folder server k
    DeleteCopy -> do
        h <- known folder
        let onIt = [m | m <- mine h, Locked.server (held m) == address h]
        to <- connect (address h)
        states <- forM onIt $ \m -> (,) m <$> believed (copyState to (identity (held m)))
        (m, there) <-
            maybe (stop "You have no copy on the server.") pure (find (hasCopy . snd) states)
        a <- actor h m
        changeMyCopy a (changedAt there) "" Nothing >>= believed . pure
        T.putStrLn "The copy on the server is deleted. Your identity is still here."
  where
    newPassword = do
        one <- askPassword "Password (several words are better than one): "
        when (T.null one) $ stop "No password was given."
        two <- askPassword "The same again: "
        unless (one == two) $ stop "The two are different."
        pure one
kept :: Home -> IO Kept
kept Home{secrets, mine, names, homeIn} = do
    seenOf <- forM (nub (map (group . held) mine)) $ \g -> do
        seen <- Memory.lastSeen homeIn g
        known' <- Memory.knownOf homeIn g
        at <- maybe (pure []) (Memory.serversOf homeIn g . fst) seen
        pure $ case (Memory.knownAt known', Memory.knownAdmins known', seen) of
            (Just server, Just admins, Just (digest, signed')) ->
                -- with the last action goes a server it was seen on
                let from' = fromMaybe server (guard (server `notElem` at) *> listToMaybe at)
                 in Just (g, object ["server" .= from', "head" .= digest, "time" .= signed', "admins" .= admins])
            _ -> Nothing
    pure (Kept secrets (map held mine) names (Map.fromList (catMaybes seenOf)))

{- | What an identity file says was seen of a group: the server it was on,
the last action and when it was signed, and the admins.
-}
data Had = Had Text (Text, Integer) [Text]

-- | Nothing for what cannot be read.
hadOf :: Value -> Maybe Had
hadOf = parseMaybe . withObject "had" $ \o ->
    Had <$> o .: "server" <*> ((,) <$> o .: "head" <*> o .: "time") <*> o .: "admins"

-- | Of two accounts of what was seen of a group, the later one.
laterSeen :: Value -> Value -> Value
laterSeen one two = if lastAt one > lastAt two then one else two
  where
    lastAt v = (\(Had _ (_, t) _) -> t) <$> hadOf v

-- | The identity that holds the person's copy on a server, if one does.
copyHolder :: Home -> Text -> IO (Maybe Mine)
copyHolder h server = do
    to <- connect server
    let onIt = [m | m <- mine h, Locked.server (held m) == server]
    states <- forM onIt $ \m -> (,) m <$> copyState to (identity (held m))
    pure $ listToMaybe [m | (m, Right state) <- states, hasCopy state]

-- | Use here what was opened, beside what is already here of it.
settle :: FilePath -> Text -> Kept -> IO ()
settle folder server (Kept theirSecrets theirGroups theirNames theirHad) = do
    let groups = movedTo server theirGroups
        onIt = [g | g <- groups, Locked.server g == server]
    to <- connect server
    tried <- forM onIt $ \g -> signIn to (identity g) (keysFor theirSecrets (tag g))
    let refused = [e | Left e@(Refused "notProven" _) <- tried]
        opened = rights tried
    for_ (listToMaybe [e | null opened, null refused, Left e <- tried]) (stop . told)
    when (not (null refused) && null opened) $
        if Refused "notProven" "olderKey" `elem` refused
            then stop "This is from before your key was replaced, and no longer works. Open a newer file, or the copy on the server."
            else takenNone refused
    let theirs = [Mine g Nothing False False | g <- groups]
        first = group <$> listToMaybe onIt
    new <- createHome folder (Home server theirSecrets theirs first theirNames folder)
    unless new $ do
        h <- known folder
        unless (null (secrets h) || any (`elem` secrets h) theirSecrets) $
            stop ("There is another identity in " <> T.pack folder <> ". Use another --home for this one.")
        _ <- keep folder $ \k ->
            (foldl (flip remember) k [m | m <- theirs, identity (held m) `notElem` map (identity . held) (mine k)])
                { address = server
                , secrets = nub (secrets k <> theirSecrets)
                , inUse = inUse k <|> first
                , names = names k <> theirNames
                }
        pure ()
    -- What the person had seen comes with them, before anything is read: an
    -- older file says only where the group was
    here <- known folder
    for_ theirGroups $ \g -> do
        for_ (listToMaybe [Locked.server (held m) | m <- mine here, group (held m) == group g, identity (held m) == identity g]) $
            Memory.placeSeen folder (group g)
        case Map.lookup (group g) theirHad >>= hadOf of
            Just (Had from' lastSeen admins) -> Memory.broughtHad folder (group g) from' lastSeen admins
            Nothing -> do
                before <- Memory.hasSeen folder (group g)
                unless before $ Memory.keepFrom folder (group g) (Locked.server g)
    h <- synced folder server
    T.putStrLn "Your identity is here."
    for_ (nub (map (group . held) (mine h))) $ \g -> do
        (best, _) <- pick h [m | m <- mine h, group (held m) == g]
        for_ best $ \m ->
            T.putStrLn ("  group " <> groupCalled h g <> "  you are " <> identity (held m))
    -- Saved while a key was being replaced, it may sign and not replace
    histories' <- rights <$> mapM ownHistory opened
    let replaces kel = any (\g -> holdsNext (keysFor theirSecrets (tag g)) kel) onIt
    unless (all replaces histories') $
        T.putStrLn "It signs, but it was saved while your key was being replaced, and cannot replace it everywhere. If you have a newer file or copy, open that too."

{- | Leave a copy, or bring it up to date. What other devices put there,
secrets, groups and names, stays: if one of them changes it meanwhile, start
again from that.
-}
putCopy :: Home -> Mine -> Opener -> IO ()
putCopy h m by = go (5 :: Int)
  where
    go tries = do
        a <- actor h m
        before <- believed (copyState (at a) (identity (held m)))
        -- a first copy has nothing to keep, and to ask for it would be one of
        -- the few tries with a wrong password that a server grants to one house
        there <- if hasCopy before then believed (fetchCopy (at a) (place by)) else pure Nothing
        ours@(Kept _ _ _ ourHad) <- kept h
        let both = case there >>= open by of
                Just (Kept theirSecrets theirGroups theirNames theirHad)
                    | any (`elem` secrets h) theirSecrets ->
                        -- what the page wrote of what it had seen stays
                        Kept
                            (nub (secrets h <> theirSecrets))
                            (together (map held (mine h)) theirGroups)
                            (names h <> theirNames)
                            (Map.unionWith laterSeen theirHad ourHad)
                _ -> ours
        nonce <- getRandomBytes 24
        sealed <- maybe (stop "The identity could not be locked.") pure (seal nonce by both)
        changeMyCopy a (changedAt before) (place by) (Just sealed) >>= \case
            Left (Refused "olderChange" _) | tries > 1 -> go (tries - 1)
            r -> believed (pure r)

changeMyCopy :: Actor -> Integer -> Text -> Maybe Text -> IO (Either Problem ())
changeMyCopy a after where' sealed = do
    kel <- believed (ownHistory (session a))
    -- Later than the change before, also when that device's clock is ahead
    time <- max (after + 1) . floor . (* 1000) <$> getPOSIXTime
    change <-
        maybe wrongKeys pure . signChange (keys a) kel $
            Locked.Change
                { Locked.changeIdentity = identity (held (me a))
                , Locked.changeTime = time
                , Locked.changeAfter = after
                , Locked.changePlace = where'
                , Locked.changeCopy = sealed
                }
    changeCopy (at a) change

wrongPassword :: IO a
wrongPassword = stop "This does not open: the password is another one, or the content is damaged."

{- | A line typed, or given on standard input. With nothing to read it from,
say what was not done.
-}
sureOf :: Bool -> Text -> Text -> IO ()
sureOf yes refusal question = unless yes $ do
    hFlush stdout
    answer <- askLine (refusal <> " There is nothing to read your yes from: run it again with --yes.") (question <> " Type yes: ")
    unless (T.strip answer == "yes") $ stop refusal

askLine :: Text -> Text -> IO Text
askLine nothing prompt = do
    typed <- hIsTerminalDevice stdin
    when typed $ T.hPutStr stderr prompt >> hFlush stderr
    ended <- isEOF
    when ended $ stop nothing
    T.hGetLine stdin

{- | A password, not shown while it is typed.
| The same letters can be typed in more than one way: the page and the
commands write them in one.
-}
askPassword :: Text -> IO Text
askPassword prompt = do
    let none = "No password: there is nothing to read it from. Run this in a terminal, or give it on standard input."
    typed <- hIsTerminalDevice stdin
    normalize NFKC
        <$> if typed
            then bracket_ (hSetEcho stdin False) (hSetEcho stdin True >> T.hPutStrLn stderr "") (askLine none prompt)
            else askLine none prompt

-- --------------------------------------------------------
-- Reading and signing
-- --------------------------------------------------------

-- | A group as rebuilt here, as it stands now.
data Seen = Seen
    { latest :: Group
    , money :: Money
    , headDigest :: Text
    , gid :: Text
    , time :: Integer
    , histories :: Map Text MemberKel
    , moved :: Maybe Address
    -- ^ Where it is now, once the admins moved it
    , waits :: Maybe Address
    -- ^ Where it waits for the admins to say that it goes on
    , recorded :: Text -> IO Bool
    -- ^ Whether an action or a change of key, by its digest, is in the histories
    , within :: Reading.Seen
    , past :: Kept.Past
    {- ^ What the group does not say of itself, up to now. Of the lists that
    only grow, what is not put away
    -}
    , uncounted :: [Reading.NotCounted]
    -- ^ The same of what counts for nothing
    , putAway' :: Maybe (Text, Int)
    {- ^ The name the rest was put away under, and how many actions the group
    had then, if this goes on from there
    -}
    , lost :: Maybe Missing
    -- ^ What had been seen and is not there
    , lostThere :: Bool
    -- ^ Whether this server has lost it: it was seen on it
    , shownBy :: Text
    -- ^ The server that shows this
    , brokenWord :: Maybe Broken
    -- ^ What the server had signed of it, when it is not so any more
    , word :: Worth
    -- ^ What the signature of the server is worth
    , question :: Maybe Reading.Question
    -- ^ What there is to ask before anything here is taken as theirs
    }

-- | An arrival by its admins' signatures the person has not said yes to.
unagreed :: Seen -> Maybe Reading.Arrival
unagreed = question >=> Reading.askedArrival

see :: Actor -> IO Seen
see a =
    look a >>= \case
        Left (Refused name@"notAMember" _) -> do
            placeRemembered a
            before <- readBefore (seenIn a) (Locked.server (held (me a))) (group (held (me a)))
            stop ("Refused: " <> notIn <> " (" <> name <> ")" <> before)
        answered -> do
            seen <- believed (pure answered)
            for_ (lost seen) $ \gone -> do
                said <- readIORef (warned a)
                unless said $ do
                    h <- known (seenIn a)
                    missingWords (called (heard seen h)) seen gone >>= T.hPutStrLn stderr
                    for_ (brokenWord seen) (keepProof (seenIn a) (gid seen))
                    writeIORef (warned a) True
            pure seen

-- | Said to who a group does not answer: it cannot tell the two apart.
notIn :: Text
notIn = "You are not a member of this group: no admin has added you yet, or you are no longer in it."

look :: Actor -> IO (Either Problem Seen)
look a =
    once (wholly a) >>= \case
        -- Said only if it is still missing on a second reading, made after
        -- what is remembered was read, and from nothing but what the server has:
        -- another command may have read more meanwhile, or an answer have come
        -- late
        Right seen | isJust (lost seen) -> once True
        answered -> pure answered
  where
    g = group (held (me a))
    who = identity (held (me a))
    folder = seenIn a
    -- how many actions are read first by who reads the group from its start,
    -- and then, when this many were an answer of this size: about a million
    -- characters at a time, however much is in an action
    atOnce = 50
    -- who comes back has rarely missed this many
    whenBack = 300
    nextTime most size = max 10 (min 1000 (most * 1000 `div` max 1 (size `div` 1000)))
    once whole = some' whole (if whole then Nothing else Just Nothing)
    -- the second: nothing for all there is at once, or how many were asked for
    some' whole parts = do
        placeRemembered a
        own <- if whole then pure Nothing else Memory.keptBy folder g who
        base <- if whole || isJust own then pure own else Memory.begunBy folder g who
        let first' = not whole && isNothing own
            most = fromMaybe (if first' then atOnce else whenBack) <$> parts
            more how = some' whole (Just (Just (maybe atOnce how most)))
        -- what is in what is kept need not be remembered beside it
        before <- maybe (Memory.remembered folder g) (Memory.rememberedSince folder g) base
        saidBefore <- Memory.signedBefore folder g
        known' <- Memory.knownOf folder g
        gave <- Memory.givenUpOf folder g
        checks <- Memory.checksKept folder g
        clock <- clockWith (at a)
        fetchGroup (session a) (reader a) most (Memory.from <$> base) checks clock g >>= \case
            Left e -> pure (Left e)
            -- it was read in pieces from another history: from the start again
            Right Nothing | first' -> Memory.dropBegun folder g who *> once whole
            -- what is kept and what the server has are no one history
            Right Nothing -> once True
            -- who comes back takes each piece as if they had connected then. Where
            -- there is something to ask them, or to tell, all that is new is read
            -- at once
            Right (Just found)
                | fetchedMore found
                , isJust own -> do
                    (put, seen) <- if fetchedStays found then fmap Just <$> judged base before saidBefore known' gave found else pure (False, Nothing)
                    if
                        | put -> more (`nextTime` fetchedSize found)
                        -- there is nothing to go on from just after members changed
                        | Just s <- seen, isNothing (question s), isNothing (lost s) -> more (* 2)
                        | otherwise -> some' whole Nothing
            Right (Just found) | fetchedMore found -> case pieceOf before gave base found of
                -- there is nothing to go on from just after members changed
                Nothing -> more (* 2)
                Just piece -> Memory.keepPiece folder g base (actionsOf (fetchedSeen found)) piece *> more (`nextTime` fetchedSize found)
            Right (Just found) -> do
                -- a reading that stops keeps the names it had
                Memory.keepChecks folder g (Reading.checksOf (fetchedSeen found))
                Right . snd <$> judged base before saidBefore known' gave found
    pieceOf before gave base Fetched{fetchedKels = kels, fetchedHead = end, fetchedSeen = within} =
        let hadSeen = Set.union gave (Set.fromList (map fst before))
            told' = Kept.pastOn who (Kept.resumed (Memory.from <$> base) within) (fst (walkOn within))
            count = Reading.earlierCount (Reading.earlier within) + length (actionsOf within)
         in either
                (const Nothing)
                (\p -> Just (Memory.Put who p end count (rowsOf (Kept.history told') (Reading.notCounted within))))
                (Kept.keptOf who (Just hadSeen) kels within told')
    -- whether it was put away, and what there is
    judged base before saidBefore known' gave Fetched{fetchedKels = kels, fetchedHead = headDigest, fetchedMoved = moved, fetchedWaits = waits, fetchedSaid = said, fetchedSeen = within@Reading.Seen{Reading.latest, Reading.money, Reading.time}} = do
        let actions = actionsOf within
            already = Reading.earlier within
            url = Locked.server (held (me a))
            -- A server the group left has rightly less than the new one
            keysGone = Reading.goneEnds (Memory.knownEnds known') kels
            gone = guard (isNothing moved) *> missingFrom before actions keysGone
            asked =
                Reading.questionOn
                    who
                    (recordOf before known' gave actions keysGone)
                    (Reading.Held (isJust waits) (isJust moved))
                    within
            recorded digest
                | any (holdsEvent digest) kels = pure True
                | otherwise = maybe (pure False) (\b -> Memory.amongPutAway folder g b digest) base
            word = worthAfter already (Group.acceptedKey latest) g actions said
            brokenWord = gone *> brokenAfter already g saidBefore said actions
            toKeep = case word of
                Agreed it -> Just it
                _ -> Nothing
            (signed', timed) = walkOn within
            told' = Kept.pastOn who (Kept.resumed (Memory.from <$> base) within) signed'
            past = Kept.pastOn who told' timed
            uncounted = Reading.notCounted within
            count = Reading.earlierCount already + length actions
            point = either (const Nothing) Just (Kept.keptOf who Nothing kels within told')
            -- What a server shows is the person's own only when there is nothing
            -- to ask them about it
            own = isNothing moved && isNothing asked && isNothing waits && isNothing gone
        put <-
            if own
                then
                    Memory.keepReading folder g url base actions (Reading.endsOf kels) toKeep (Group.admins (Group.groupRoster latest)) $
                        (\p -> Memory.Put who p headDigest count (rowsOf (Kept.history told') uncounted)) <$> point
                else pure False
        lostThere <- case [d | (d, _) <- before, d `notElem` map fst actions] of
            [] -> pure (isJust gone && Memory.knownAt known' == Just url)
            ds -> if isJust gone then hadThere folder g url ds else pure False
        let seen = Seen{latest, money, headDigest, gid = g, time, histories = kels, moved, waits, recorded, within, past, uncounted, putAway' = (\b -> (Memory.under b, Memory.ofActions b)) <$> base, lost = gone, lostThere, shownBy = url, brokenWord, word, question = asked}
        pure (put, if put then seen{past = sinceThen told' past, uncounted = [], putAway' = Just (who, count)} else seen)
    -- what time alone did since the last action is put away by nobody
    sinceThen before after =
        let (was, is) = (Kept.history before, Kept.history after)
         in after
                { Kept.history =
                    is
                        { Movements.movements = take (length (Movements.movements is) - length (Movements.movements was)) (Movements.movements is)
                        , Movements.over = take (length (Movements.over is) - length (Movements.over was)) (Movements.over is)
                        }
                }

-- | The same, that reads the group from its first action.
fromTheFirst :: Actor -> Actor
fromTheFirst a = a{wholly = True}

-- | The rows of a list that were put away, oldest first.
rowsPutAway :: Actor -> Seen -> Text -> IO [Row]
rowsPutAway a seen list =
    maybe (pure []) (\(name, n) -> Memory.rowsIn (seenIn a) (gid seen) name n list) (putAway' seen)

-- | What moved an account, or the common fund, oldest first.
movementsOf :: Actor -> Seen -> Text -> IO [Movements.Movement]
movementsOf a seen = movementsIn a seen . ofAccount

-- | The same, of a list of them.
movementsIn :: Actor -> Seen -> Text -> IO [Movements.Movement]
movementsIn a seen list = do
    older <- rowsPutAway a seen list
    pure ([m | Moved m <- older] <> reverse (Movements.movements (Kept.history (past seen))))

-- | The purchases of a list that are over, oldest first.
oversIn :: Actor -> Seen -> Text -> IO [Movements.Over]
oversIn a seen list = do
    older <- rowsPutAway a seen list
    pure ([o | Ended o <- older] <> reverse (Movements.over (Kept.history (past seen))))

-- | Every action that counts for nothing, oldest first.
everyUncounted :: Actor -> Seen -> IO [Reading.NotCounted]
everyUncounted a seen = do
    older <- rowsPutAway a seen Rows.uncounted
    pure ([n | Uncounted n <- older] <> uncounted seen)

{- | Where what is remembered has no server recorded, it is the one this
identity is kept for, before a command that names another replaces it.
-}
placeRemembered :: Actor -> IO ()
placeRemembered a = do
    h <- known (seenIn a)
    let g = group (held (me a))
    for_ (listToMaybe [Locked.server (held m) | m <- mine h, group (held m) == g, identity (held m) == identity (held (me a))]) $
        Memory.placeSeen (seenIn a) g

-- | What there is of what a person had seen of a group, against what is shown.
recordOf :: Reading.Actions -> Memory.Known -> Set Text -> Reading.Actions -> [(Text, Text)] -> Reading.Before
recordOf before knew gave now' keysGone =
    Reading.Before
        (Set.union gave (Set.fromList (map fst before)))
        (listToMaybe ([d | (d, _) <- sortOn (Down . snd) before, d `Set.notMember` there] <> map snd keysGone))
        (not (null before) || isJust (Memory.knownAt knew))
        (Memory.agreedTo knew)
        (fromMaybe [] (Memory.knownAdmins knew))
        (Memory.toldUpTo knew)
  where
    there = Set.fromList (map fst now')

{- | Whether a server has lost some of these: one of them was seen on it, or
nothing says where that one was seen.
-}
hadThere :: FilePath -> Text -> Text -> [Text] -> IO Bool
hadThere folder g url = go
  where
    go [] = pure False
    go (d : ds) = do
        at <- Memory.serversOf folder g d
        if null at || url `elem` at then pure True else go ds

{- | What the server had signed of the group, and what it shows instead, in a
file for whoever wants to check it.
-}
keepProof :: FilePath -> Text -> Broken -> IO ()
keepProof folder g Broken{signedAt, signedCount, byAnother, proof} = do
    let file = folder </> T.unpack ("proof-" <> T.take 10 g <> "-" <> T.pack (show signedAt) <> ".json")
    there <- doesFileExist file
    unless there $ writeWhole file (encode proof)
    day <- daysOf [signedAt]
    T.hPutStrLn stderr $
        "On "
            <> day signedAt
            <> (if byAnother then " another server" else " the server")
            <> " had signed that the group had "
            <> (if signedCount == 1 then "1 action" else T.pack (show signedCount) <> " actions")
            <> ( if byAnother
                    then ". This one has another key, and shows the group without the last of them: it may have been started from an older copy. What the other signed is in "
                    else ", and now it shows a group without the last of them. The proof, for whoever has the group, is in "
               )
            <> T.pack file

-- | What there is to say of the signature of the server, if anything.
wordOfServer :: Seen -> Maybe Text
wordOfServer seen
    -- A group that is moving here has not accepted the key yet
    | isJust (moved seen) || isJust (waits seen) = Nothing
    | otherwise = case word seen of
        Agreed _ -> Nothing
        OtherKey key ->
            Just $
                "This server signs with a key the group has not accepted, "
                    <> serverKeyText key
                    <> ". It is so when a group was started again from a copy. Ask whoever runs the server whether the key is theirs: then an admin proposes to accept it, with reactivegas group accept-server"
        _ -> Just "This server does not sign what it says of the group, or what it signs is not so: if it loses something you cannot prove it. Tell whoever runs it."

{- | What is said of actions that are missing. Only the server where they
were seen is said to have lost them.
-}
missingWords :: (Text -> Text) -> Seen -> Missing -> IO Text
missingWords called' seen gone = do
    how <- howMany called' gone
    pure $
        if
            | isJust (waits seen) ->
                "What waits on "
                    <> shownBy seen
                    <> " lacks actions you have seen: "
                    <> how
                    <> ". If the admins say that the group goes on from it, they are not part of the group any more. Whoever has them can still give the group in a file to whoever runs the server."
            | isJust (question seen >>= Reading.yesTo) ->
                "On "
                    <> shownBy seen
                    <> " the group goes on without actions you have seen: "
                    <> how
                    <> ". The admins chose that. See what they chose, and decide whether you go on with them: reactivegas group follow"
            | lostThere seen ->
                "The server no longer has actions you have seen: "
                    <> how
                    <> ". "
                    <> givenBack
                    <> " If the group has moved, open it at its new address."
            | otherwise ->
                "What is on "
                    <> shownBy seen
                    <> " does not have everything you had seen: "
                    <> how
                    <> ". "
                    <> givenBack

{- | No device goes back by itself: how a server gets again what it has not,
and who can choose to go on without.
-}
givenBack :: Text
givenBack = "Nothing is signed there until it has them. Whoever has them, an admin above all, gives the group in a file to whoever runs the server, who loads it with: reactivegas recover. Only more than half of the admins can choose to go on without them."

howMany :: (Text -> Text) -> Missing -> IO Text
howMany called' Missing{missingSince, missingCount, missingKeys} = do
    day <- daysOf [missingSince]
    pure . T.intercalate "; " $
        ["1 action, signed on " <> day missingSince | missingCount == 1]
            <> [T.pack (show missingCount) <> " actions, the first signed on " <> day missingSince | missingCount > 1]
            <> ["the change of key of " <> T.intercalate ", " (map called' missingKeys) <> ", so whoever has the old key could sign there with it" | not (null missingKeys)]

-- | For a reading on the way: what is missing is said by who reads for it.
unwarned :: Actor -> IO Actor
unwarned a = a <$ writeIORef (warned a) True

{- | Said to who is not let in and had read the group: either they were
removed, or the server lost what let them in. Which, nobody here can tell.
-}
readBefore :: FilePath -> Text -> Text -> IO Text
readBefore folder url g =
    Memory.lastSeen folder g >>= \case
        Nothing -> pure ""
        Just (_, newest) -> do
            day <- daysOf [newest]
            there <- Memory.anyOn folder g url
            pure $
                " You have read this group before, up to "
                    <> day newest
                    <> ": if nobody removed you, "
                    <> ( if there
                            then "the server has lost actions you had seen. Whoever runs the server, or another member, may have them."
                            else "what is on " <> url <> " does not have everything you had seen."
                       )

-- | Who reads: the identity, with every key it has had.
reader :: Actor -> Reader
reader a = Reading.readerOf (identity (held (me a))) (keys a)

{- | Sign what the given function chooses on the group as it stands, and
send it. It is done when the histories, read again, hold it: the server's
answer alone is never reported. If somebody else signed in between, the
choice is made anew on the new group, a dozen times at most, each after a moment
that is longer than the last and never the same for two: of many who sign
together each has a turn.

One command is recorded once at most. A new attempt is signed on a history
of one's own that does not hold the earlier ones, so it takes their place in
it: no history can hold both.

The group afterwards, or nothing if the signer no longer reads it.
-}
sign :: Actor -> (Seen -> IO Payload) -> IO (Maybe Seen)
sign a choose = snd <$> signed a choose

-- | The same, with the digest of what was signed.
signed :: Actor -> (Seen -> IO Payload) -> IO (Text, Maybe Seen)
signed a choose = do
    (digest, _, there) <- signedOn a choose
    pure (digest, there)

-- | The same, with the group it was signed on: what it did is what it does there.
signedOn :: Actor -> (Seen -> IO Payload) -> IO (Text, Seen, Maybe Seen)
signedOn a choose = go tries []
  where
    go n tried = do
        seen <- see a
        -- Said above, with how to go on
        when (isJust (lost seen) && isNothing (waits seen)) $ stop "Nothing was signed."
        -- Once, before the first signature where its admins brought it
        when (isNothing (waits seen) && isJust (unagreed seen)) $
            stop "Nothing was signed. This group came here by its admins' own signatures: see from where, and who its admins are now, with reactivegas group follow."
        payload <- choose seen
        when (drafting a) $ writtenDown a seen payload
        (digest, answer) <- send a (map fst tried) (time seen) (Just seen) payload
        confirmed a digest answer >>= \case
            -- An earlier attempt may be the one recorded
            Right there -> pure (digest, fromMaybe seen (lookup digest tried), there)
            Left (Refused name _)
                | name `elem` ["prevNotHead", "notTipSuccessor", "keyNeeded", "keyNotForThem"]
                , n > 1 -> do
                    -- one part in 256 of the longest wait, as many times as chance says
                    part <- maybe 0 (fromIntegral . fst) . B.uncons <$> getRandomBytes 1
                    threadDelay (part * min 2_000_000 (150_000 * 2 ^ (tries - n)) `div` 256)
                    go (n - 1) ((digest, seen) : tried)
            Left e -> believed (pure (Left e))
    tries = 12 :: Int

{- | The group after something was sent, if it is recorded. A group that
cannot be read is asked for again, for about a second. Who is no longer a
member reads it no more: then their own history says what was recorded.
-}
confirmed :: Actor -> Text -> Either Problem (Maybe Said) -> IO (Either Problem (Maybe Seen))
confirmed a digest answer = do
    after <- patient (4 :: Int)
    there <- either (const (pure False)) (`recorded` digest) after
    case (after, answer) of
        (Right seen, _) | there -> pure (Right (Just seen))
        (Right _, Left e@(Refused _ _)) -> pure (Left e)
        (Right _, Left e@Overloaded) -> stop (told e <> " " <> absent)
        (Right _, Left e@Oversized) -> stop (told e <> " " <> absent)
        (Right _, Left e@ServerFailed) -> stop (told e <> " " <> absent)
        (Right seen, Right (Just said))
            | Just word' <- brokenAfter (Reading.earlier (within seen)) (gid seen) (Just said) (saidNow (word seen)) (actionsOf (within seen))
            , Just (Last _ _ missingOne moment) <- Said.holds said -> do
                -- from now on it is missing, as if it had been seen
                Memory.keepMissing (seenIn a) (gid seen) (shownBy seen) (missingOne, moment) said
                keepProof (seenIn a) (gid seen) word'
                stop "The server signed that it recorded this, and shows the group without it."
        (Right _, _) -> stop absent
        (Left _, Left e@(Refused _ _)) ->
            ownHistory (session a) >>= \case
                Right kel | not (holdsEvent digest kel) -> pure (Left e)
                _ -> unknown
        (Left (Refused "notAMember" _), _) ->
            ownHistory (session a) >>= \case
                Right kel | holdsEvent digest kel -> pure (Right Nothing)
                _ -> unknown
        (Left _, _) -> unknown
  where
    patient n =
        look a >>= \case
            Left (Unreachable _) | n > 1 -> again n
            Left (NotBelievable _) | n > 1 -> again n
            Left Overloaded | n > 1 -> again n
            Left ServerFailed | n > 1 -> again n
            other -> pure other
    again n = threadDelay 300_000 *> patient (n - 1)
    saidNow = \case
        Agreed said -> Just said
        _ -> Nothing
    absent = "This is not in the group's history. Nothing happened, unless the server records it later: look with: reactivegas group show"
    unknown =
        stop "It is not known whether this was recorded. Before trying again, look with: reactivegas group show"

{- | Print what would be signed here, and stop: no key is used on it. The rules
judge it first, as they would judge it signed now, so what they refuse is not
handed to anybody.
-}
writtenDown :: Actor -> Seen -> Payload -> IO a
writtenDown a seen payload = do
    kel <- believed (maybe ownHistory (flip ownHistoryAfter) (Map.lookup (identity (held (me a))) (histories seen)) (session a))
    _ <- anchored a kel (time seen) (Just seen) payload
    T.putStrLn written
    -- the page writes an order in its boxes; the rest it cannot open yet
    when (isOrder payload) $
        T.putStrLn ("To look at it and sign it on the page: " <> Locked.server (held (me a)) <> "/#group=" <> gid seen <> "&draft=" <> inLink written)
    exitSuccess
  where
    written =
        TL.toStrict . encodeToLazyText . encodeDraft $
            Draft{draftGroup = Just (gid seen), draftBy = Just (identity (held (me a))), draftSteps = [payload]}
    inLink = decodeUtf8Lenient . urlEncode True . encodeUtf8
    isOrder = \case
        App d | Right (Buying.OfSupply (Supply.PlaceOrder _ _)) <- decodeBuyingEvent d -> True
        _ -> False

{- | Sign a payload and send it; the digest names what was signed. If one of
the earlier attempts is recorded after all, that one stands and nothing is
signed.
-}
send ::
    Actor ->
    [Text] ->
    Integer ->
    Maybe Seen ->
    Payload ->
    IO (Text, Either Problem (Maybe Said))
send a tried time seen payload = do
    -- It would be signed for nobody: the server and the members' pages would not count it
    when (behind (session a)) $ stop "This program is newer than the server, so nothing was signed: the server would not count it. Whoever runs the server updates it first. Until then use the program that goes with it."
    kel <- believed (maybe ownHistory (flip ownHistoryAfter) (Map.lookup (identity (held (me a))) . histories =<< seen) (session a))
    before <- maybe (pure []) (\s -> filterM (recorded s) tried) seen
    case find (`holdsEvent` kel) tried <|> listToMaybe before of
        Just digest -> pure (digest, Right Nothing)
        Nothing -> do
            anchor <- anchored a kel time seen payload
            event <- maybe wrongKeys pure (interaction (keys a) anchor kel)
            (,) (eventDigest (Keri.event event)) <$> submit (at a) event

-- | What a signature would hold, if the rules take it here and now.
anchored :: Actor -> MemberKel -> Integer -> Maybe Seen -> Payload -> IO Value
anchored a kel time seen payload = do
    fresh <- getRandomBytes 56 >>= maybe (stop "No good random numbers here.") pure . Reading.freshFrom
    others <- maybe (pure Map.empty) (arriving payload) seen
    let known' = Map.insert (kelPrefix kel) kel (maybe Map.empty histories seen <> others)
        here = (\s -> (gid s, within s)) <$> seen
    either (stop . unsigned) pure (Reading.signedAnchor (reader a) known' here fresh time payload)
  where
    -- The key of who comes in: the group's is locked for them now
    arriving (Group.Add who) s
        | who `Map.notMember` histories s =
            historyIn (session a) (gid s) who >>= \case
                Left (Refused "notInThisGroup" _) ->
                    stop "Nobody with this identifier has asked to join this group. They ask with: reactivegas join --server URL --group GROUP"
                other -> Map.singleton who <$> believed (pure other)
    arriving _ _ = pure Map.empty
    unsigned = \case
        Reading.Unwritten (Unread stopped) -> told (CannotRead (Reading.unreadable (Reading.stoppedBy stopped)))
        Reading.Unwritten (Reading.Refused AppRefusal{refusalClass, refusalDetail}) -> told (Refused refusalClass refusalDetail)
        Reading.Unwritten (NoCopyFor who) -> "There is no key to give to " <> T.intercalate ", " who <> "."
        Reading.Unwritten (Reading.AsksForRules v) -> told (Refused "rulesNotHere" (T.pack (show v)))
        Reading.OutOfPlace -> "This group is there already."

-- | A name the user gave, or the first letters of an identifier.
resolve :: Home -> [Text] -> Text -> IO Text
resolve h candidates who
    | isIdentifier who =
        if who `elem` candidates then pure who else stop ("Nobody here is called " <> who <> ".")
    | otherwise = case filter (`elem` candidates) (Map.keys (Map.filter (== who) (names h))) of
        [i] -> pure i
        _ -> case filter (who `T.isPrefixOf`) candidates of
            [i] -> pure i
            [] -> stop ("Nobody here is called " <> who <> ".")
            _ -> stop (who <> " fits more than one member; write more letters.")

called :: Home -> Text -> Text
called h i = fromMaybe (T.take 10 i) (beside (names h) i)

{- | A group is named after its founder, so what a person calls it is kept
apart from what they call that member.
-}
groupKey :: Text -> Text
groupKey = ("group " <>)

groupCalled :: Home -> Text -> Text
groupCalled h g = fromMaybe (T.take 10 g) (beside (names h) (groupKey g))

-- | An identifier typed later means that identifier: no name can stand for it.
notAnIdentifier :: Text -> IO ()
notAnIdentifier name =
    when (isIdentifier name) $
        stop (name <> " looks like an identifier: give a name that is something else.")

somebody :: Home -> Seen -> Text -> IO Text
somebody h seen = meant h seen (Group.members (groupRoster (latest seen)))

-- | These names, with those the group says of its members and of itself.
learnedIn :: Seen -> Map Text Text -> Map Text Text
learnedIn seen =
    learned
        (gid seen)
        (Supply.memberNames said)
        (Supply.groupName said)
        (Group.members (groupRoster (latest seen)))
  where
    said = Reading.supply (within seen)

-- | What is shown of a group, and typed about it, goes by these names.
heard :: Seen -> Home -> Home
heard seen h = h{names = learnedIn seen (names h)}

{- | Who is meant, among these: by a name this person reads, by one a single
member said, or by the first letters of an identifier.
-}
meant :: Home -> Seen -> [Text] -> Text -> IO Text
meant h seen candidates who
    | isIdentifier who || read' = resolve with candidates who
    | [i] <- sayers = pure i
    | _ : _ : _ <- sayers =
        stop $
            (if length sayers == 2 then "Two" else T.pack (show (length sayers)))
                <> " members here are called "
                <> who
                <> ": "
                <> T.intercalate ", " [Listing.quoted (called with i) <> " (" <> T.take 10 i <> ")" | i <- sayers]
                <> ". Write one of these names, or the first letters of an identifier."
    | otherwise = resolve with candidates who
  where
    with = heard seen h
    read' = any (\i -> Map.lookup i (names with) == Just who) candidates
    sayers =
        [ i
        | (i, name) <- Supply.memberNames (Reading.supply (within seen))
        , alike name == alike who
        , i `elem` candidates
        ]

{- | Say what one is called, or what the group is, to the whole group. A name
is one short line.
-}
sayName :: Actor -> (Text -> Supply.Event) -> Text -> (Text -> Text) -> IO ()
sayName a event written done = do
    let name = T.strip written
    when (T.length name > largestName || T.any isControl name) $
        stop ("A name is one line of at most " <> T.pack (show largestName) <> " letters.")
    unless (T.null name) $ notAnIdentifier name
    _ <- supplied a (const (pure (event name)))
    T.putStrLn (done name)

nameSomebody :: FilePath -> Text -> Text -> IO ()
nameSomebody folder who name = do
    notAnIdentifier name
    h <- known folder
    -- A whole identifier can be named before its owner is in the group
    i <-
        if T.length who == 44
            then pure who
            else do
                (_, a) <- current h
                seen <- see a
                somebody h seen who
    _ <- keep folder $ \k -> k{names = calling i name (names k)}
    T.putStrLn (name <> " is " <> i)

-- --------------------------------------------------------
-- The group
-- --------------------------------------------------------

inGroup :: FilePath -> Home -> GroupCommand -> IO ()
inGroup folder h = \case
    Show' asJson -> do
        (_, a) <- current h
        seen <- see a
        -- kept, as the page keeps them, for what is listed without reading
        unless (learnedIn seen (names h) == names h) . void $
            keep folder $
                \k -> k{names = learnedIn seen (names k)}
        let with = heard seen h
        if asJson
            then everyUncounted a seen >>= TL.putStrLn . encodeToLazyText . asValue seen
            else do
                T.putStrLn ("Group " <> gid seen <> maybe "" (" called " <>) (beside (names with) (groupKey (gid seen))) <> "\n")
                for_ (moved seen) $ \there -> T.putStrLn (hasMoved (addressText there) <> "\n")
                for_ (waits seen) $ \there -> do
                    said <- waitingLines (called with) seen there "reactivegas group come"
                    T.putStrLn (T.unlines said)
                for_ (Reading.countersigned (within seen)) $ \c ->
                    unless (Reading.enoughSigned c) $
                        T.putStrLn (confirmedBy (called with) c <> "\n")
                for_ (wordOfServer seen) (T.putStrLn . (<> "\n"))
                let self = identity (held (me a))
                    mine = changesNow self (latest seen) (Kept.changes (past seen))
                days <- daysOfPurchases seen
                notCounted <- everyUncounted a seen
                mapM_ T.putStrLn $
                    report days self (called with) mine (isJust (moved seen) || isJust (waits seen)) (fixedIn seen) (within seen){Reading.notCounted}
    List' -> listGroups folder h
    NameGroup name -> do
        notAnIdentifier name
        g <- groupInUse h
        _ <- keep folder $ \k -> k{names = calling (groupKey g) name (names k)}
        T.putStrLn (name <> " is the group " <> g)
    Create rules -> create folder h rules
    Use which -> do
        m <- oneOf h (mine h) which
        _ <- keep folder $ \k -> k{inUse = Just (group (held m)), address = Locked.server (held m)}
        signedIn h m >>= \case
            Left e -> stop (told e)
            Right a ->
                look a >>= \case
                    Right _ -> T.putStrLn "You are a member of this group."
                    Left (Refused "notAMember" _) -> T.putStrLn notIn
                    Left e -> stop (told e)
    Options.Add who yes -> do
        (_, a) <- current h
        add folder h a who yes
    Options.Remove who yes -> propose yes who Group.Remove
    MakeAdmin who -> propose False who Group.Grant
    UnmakeAdmin who yes -> propose yes who Group.Revoke
    ChooseAdmin who -> propose False who Group.Elect
    ChangeRules rules -> do
        let wanted seen = settings (Group.rulesVersion (Group.config (latest seen))) rules
        after <- proposal False (pure . Group.Configure . wanted)
        -- Alone, they are in force at once; otherwise they wait
        for_ after $ \seen -> sayElectionTime (Group.config (latest seen) == wanted seen) rules
    AdoptRules ->
        void . proposal False $ \seen -> do
            let now = Group.config (latest seen)
            when (Group.rulesVersion now >= Buying.newestRules) $
                stop "The group is on the newest rules this program has."
            unless (Group.rulesVersion now >= 3) $ do
                T.putStrLn "With the newer rules a pledge is the most a member pays:"
                T.putStrLn "  only whoever pledged changes their pledge, up or down, and the buyer accepts it again;"
                T.putStrLn "  whoever closes a purchase says what each part came to, and the rest goes back to each member."
            T.putStrLn "With the newer rules the common fund goes back to who bought:"
            T.putStrLn "  when the admins vote to share it out, all of it goes to the members, and no longer in equal parts:"
            T.putStrLn "  each gets their part by what they spent on purchases since the last time, the first time since the group began."
            T.putStrLn "What was done until then stays as it is. There is no way back to the rules of before."
            pure (Group.Configure now{Group.rulesVersion = Buying.newestRules})
    Options.Approve which yes -> do
        (_, a) <- current h
        before <- see a
        chosen' <- pick before which
        let g = standing before
        when (Group.mayApprove (my a) g chosen' && brings a before g chosen') $
            forewarn yes a before (Group.mutation chosen') ("Not approved.", "Approve it?")
        case Group.mutation chosen' of
            Group.Configure c
                | Group.mayApprove (my a) g chosen'
                , electionsStall c -> do
                    T.putStrLn noElection
                    sureOf yes "Not approved." "Approve it?"
            _ -> pure ()
        seen <- sign a $ \seen -> do
            p <- pick seen which
            when (othersDecide (identity (held (me a))) (latest seen) p) $
                stop "This is about you: the others decide."
            pure (Group.Approve (Group.proposalId p))
        T.putStrLn "Approved."
        mapM_ (waiting a) seen
    Options.WithdrawChange which -> do
        (_, a) <- current h
        _ <- sign a $ \seen -> do
            p <- pick seen which
            when (Group.proposer p /= my a) $
                stop (sentenceFor "notProposer" "")
            pure (Group.Withdraw (Group.proposalId p))
        T.putStrLn "Withdrawn: it changes nothing."
    Options.Present -> do
        (_, a) <- current h
        seen <- sign a (const (pure Group.Present))
        T.putStrLn "You signed that you are taking part."
        mapM_ (waiting a) seen
    LeaveGroup yes -> do
        (_, a) <- current h
        unless yes $ do
            seen <- see a
            let Departure _ _ _ staying = departure (viewOf (latest seen)) (identity (held (me a))) (money seen)
                ending = proposedBy (my a) (called h) (latest seen) (my a)
            unless (null ending) . T.putStrLn $
                "What you have proposed ends without effect: " <> T.intercalate "; " ending <> ". Another can propose it again."
            let said = [Producers.recordName (Producers.knownRecord k) | k <- Producers.everyone (Reading.supply (within seen)) (Reading.notebook (within seen)), any ((== my a) . Producers.opinionAuthor) (Producers.knownOpinions k)]
            unless (null said) . T.putStrLn $ "What you said of the producers goes with you: " <> T.intercalate ", " said <> "."
            unless (null staying) $ do
                T.putStrLn
                    ( "You have pledges in others' purchases, which stay in them: "
                        <> listed staying
                        <> ". If one comes back while you are not a member, it goes to the common fund."
                    )
                sureOf yes "Not left." "Leave the group?"
        (_, on, _) <- signedOn a (const (pure Leave))
        _ <- keep folder $ \k -> k{inUse = Nothing}
        Memory.forgotten folder (gid on)
        -- What this leaving did, whatever else was recorded around it
        let Departure account cash cancelled pledges = departure (viewOf (latest on)) (identity (held (me a))) (money on)
        T.putStrLn
            ( "You left the group. "
                <> if account > 0
                    then euros account <> " from your account went to the common fund."
                    else "Your account was empty: nothing went to the common fund."
            )
        unless (null pledges) . T.putStrLn $
            "Your pledges in others' purchases stay in them: "
                <> listed pledges
                <> ". If one comes back while you are not a member, it goes to the common fund."
        when (cash > 0) . T.putStrLn $
            "The " <> euros cash <> " of the group's cash you held is taken out of the common fund."
        when (cash < 0) . T.putStrLn $
            "The group owed you "
                <> euros (negate cash)
                <> ", which you had paid from your own pocket: it stays in the common fund."
        unless (null cancelled) . T.putStrLn $
            "The purchases you opened are cancelled and their pledges returned: "
                <> T.intercalate ", " cancelled
                <> "."
    DownloadGroup to -> do
        there <- doesPathExist to
        when there $ stop (T.pack to <> " is already there.")
        (_, a) <- current h
        (_, body) <- wholeGroup a
        writeWhole to body
        T.putStrLn ("The whole group is in " <> T.pack to <> ". Whoever has this file sees who the members are and when they signed, and can start the group again on a server. Only a member reads the rest, and nobody can sign with it.")
    Move there given -> do
        voted <- either stop pure (placeOf there)
        key <- case given of
            Just written -> either stop pure (serverKey (T.strip written))
            Nothing ->
                connect (urlOf voted) >>= fetchServerKey >>= \case
                    Right key -> pure key
                    Left e -> stop ("The new server has to say which key it signs with. " <> told e <> " Whoever runs it reads the key at " <> urlOf voted <> "/server: give it with --key KEY.")
        void (proposal False (const (pure (Group.MoveTo voted key))))
    AcceptServer -> do
        (_, a) <- current h
        seen <- see a
        case word seen of
            OtherKey key -> void (proposal False (const (pure (Group.Accept key))))
            Agreed _ -> T.putStrLn "The group accepts the key of this server already."
            _ -> stop "This server does not sign what it says of the group: there is no key to accept."
    Follow to file yes -> follow folder h to file yes
    Come to yes -> come folder h to yes
    Options.Start file at -> startFrom file at
  where
    propose yes who make = void (proposal yes (\seen -> make <$> somebody h seen who))
    -- the group as it is once proposed, where it could be read
    proposal yes make = do
        (_, a) <- current h
        seen0 <- see a
        wanted <- make seen0
        -- Alone, this command brings it about: say first what that does
        let g = standing seen0
            asked =
                fromMaybe
                    (Group.Proposal "" (my a) wanted [] Nothing)
                    (find ((== wanted) . Group.mutation) (Group.proposals g))
            offered = g{Group.proposals = filter (/= asked) (Group.proposals g) <> [asked]}
        when (aloneIn a offered asked && brings a seen0 offered asked) $
            forewarn yes a seen0 wanted $ case wanted of
                Group.Remove _ -> ("Not removed.", "Remove them?")
                _ -> ("Not ended.", "End the admin role?")
        -- The same proposal, still open: one is enough, also after a command
        -- that was stopped
        (digest, after) <- case find ((== wanted) . Group.mutation) (Group.proposals (latest seen0)) of
            Just p
                | alone a seen0 p -> pure (Group.proposalId p, Just seen0)
                | Group.proposer p == identity (held (me a)) ->
                    stop "You proposed this already: another admin has to approve it."
                | otherwise ->
                    stop ("This is already proposed. Approve it with: reactivegas group approve " <> T.take 10 (Group.proposalId p))
            Nothing -> signed a (fmap Propose . make)
        -- With nobody else to approve, the proposer approves too.
        case after of
            Nothing -> Nothing <$ T.putStrLn "Proposed."
            Just seen -> case find ((== digest) . Group.proposalId) (Group.proposals (latest seen)) of
                Just p
                    | alone a seen p -> do
                        approved <- sign a (const (pure (Group.Approve (Group.proposalId p))))
                        T.putStrLn "Proposed and approved."
                        mapM_ (waiting a) approved
                        pure approved
                _ -> after <$ (T.putStrLn "Proposed." >> waiting a seen)
    -- whoever signs can approve, and nobody else who is there can
    alone a seen = aloneIn a (latest seen)
    aloneIn a g p =
        Group.mayApprove (my a) g p && all (== my a) (Group.awaited g p)
    my a = identity (held (me a))
    -- the group as it stands now, the time that has passed counted in
    standing seen = fst (Group.advance (time seen) (latest seen))
    -- whether an approval of mine, signed now, is what brings a removal or the
    -- end of a role about: at once, or with time if nothing stops it. The
    -- group's own step says, on a copy nobody else sees
    brings a seen g p =
        let approved =
                Group.stepGroup $
                    Group.step Group.clockSkew g (Group.Move "" (my a) (time seen) (Group.Approve (Group.proposalId p)))
            held' x = case Group.mutation p of
                Group.Remove who -> who `elem` Group.members (groupRoster x)
                Group.Revoke who -> who `elem` Group.admins (groupRoster x)
                _ -> False
            timed x = any (\q -> Group.proposalId q == Group.proposalId p && isJust (Group.due q)) (Group.proposals x)
         in held' g && (not (held' approved) || (timed approved && not (timed g)))
    -- what the removal or the end of the role does to the money, said before
    -- signing, and the yes asked for when something is lost or stays behind
    forewarn yes a seen wanted (refusal, question) = do
        let (said, lost) = afterwards (my a) (called h) (latest seen) (money seen) wanted
        mapM_ T.putStrLn said
        when lost $ sureOf yes refusal question
    pick seen which =
        case filter ((which `T.isPrefixOf`) . Group.proposalId) (Group.proposals (latest seen)) of
            [p] -> pure p
            [] -> stop ("There is no open proposal " <> which <> ".")
            _ -> stop (which <> " fits more than one proposal; write more letters.")
    waiting a seen = do
        for_ (moved seen) (T.putStrLn . hasMoved . addressText)
        case Group.proposals (latest seen) of
            [] -> pure ()
            some -> do
                T.putStrLn "Open proposals:"
                mapM_ (T.putStrLn . ("  " <>) . line a (heard seen h)) some
    line a with p =
        T.take 10 (Group.proposalId p) <> "  " <> describe (identity (held (me a))) (called with) (Group.mutation p)
    asValue seen notCounted =
        object
            [ "group" .= gid seen
            , "time" .= time seen
            , "movedTo" .= fmap addressText (moved seen)
            , "members" .= Group.members (groupRoster (latest seen))
            , "admins" .= Group.admins (groupRoster (latest seen))
            , "silent" .= silentMembers (latest seen)
            , "money" .= encodeMoney (Money.onlyAnswers (forSharing seen))
            , "supply" .= encodeSupply (Reading.supply (within seen))
            , "notCounted" .= [object ["by" .= Reading.by n, "time" .= Reading.at n, "why" .= Reading.reasonName (Reading.why n)] | n <- notCounted]
            , "countersigned" .= fmap Reading.signers (Reading.countersigned (within seen))
            ]

-- --------------------------------------------------------
-- Another server
-- --------------------------------------------------------

-- | How many admins have signed for what a newcomer sees, until it is enough.
confirmedBy :: (Text -> Text) -> Reading.Countersigned -> Text
confirmedBy name c =
    T.unwords $
        [ case length (Reading.signedBy c) of
            0 -> "No admin has confirmed what you see yet."
            1 -> "1 of " <> asked <> " admins has confirmed what you see."
            n -> T.pack (show n) <> " of " <> asked <> " admins have confirmed what you see."
        , name (Reading.letInBy c) <> " let you in and gave you the key to read this group."
        , "The other admins confirm it with the next thing they sign, whatever it is. You can rely on it when more than half of the admins have."
        ]
            <> ["Still missing: " <> T.intercalate ", " (map name missing) <> "." | not (null missing)]
            <> ["Nothing is held back meanwhile. If a figure looks wrong, ask another admin."]
  where
    missing = Reading.notSignedBy c
    asked = T.pack (show (length (Reading.signedBy c) + length missing))

hasMoved :: Text -> Text
hasMoved there = "This group has moved to " <> there <> ". Go on there with: reactivegas group follow"

{- | Write a file that is there only when it is whole: what is left by a
command that was stopped does not keep it from being written again. A file
that came there meanwhile is not replaced.
-}
writeWhole :: FilePath -> LB.ByteString -> IO ()
writeWhole file body = do
    (part, handle) <- openBinaryTempFile (takeDirectory file) (takeFileName file)
    (LB.hPut handle body *> hClose handle *> publish part)
        `onException` (hClose handle *> removeFile part)
  where
    publish part =
        try (createLink part file) >>= \case
            Right () -> removeFile part
            Left e | isAlreadyExistsError e -> occupied
            -- Not every disk has links, and without them another command could
            -- have its file replaced
            Left _ -> stop ("It could not be written as " <> T.pack file <> ": not every disk can. Write it to another folder and copy it from there.")
    occupied = stop (T.pack file <> " is already there.")

-- | The copy of the group as it stands, replayed whole before it is used.
wholeGroup :: Actor -> IO (Checked, LB.ByteString)
wholeGroup a = do
    let gid = group (held (me a))
    seen <- see a
    body <- believed (downloadGroup (session a) gid)
    -- by the clock here: what the server says of its own can be a second late,
    -- and what was signed in that second would be taken for the future
    clock <- now
    whole <- either (stop . ("The server gave no good copy. " <>)) pure (checked clock body)
    unless (copyGroup (copy whole) == gid && Move.holds (headDigest seen) whole) $
        stop "The server gave a copy that is not of this group as it stands."
    pure (whole, body)

{- | Go on with the group in use on another server: where the admins moved
it, or where somebody says it is. Whoever comes first takes the group there,
and who comes late goes on from server to server. What is found at the end is
compared with what is known here, and said if it is older.
-}
follow :: FilePath -> Home -> Maybe Text -> Maybe FilePath -> Bool -> IO ()
follow folder h to file yes = do
    -- The server left may be gone: what it does not say stops nothing
    -- Where it cannot be told which of several identities is the member, that
    -- is said, and not what another one is refused
    (best, unclear) <- pick h (heldInUse h)
    m <- maybe (stop (noneInUse h)) pure best
    let gid = group (held m)
        movedMine url o = o{held = (held o){Locked.server = url}}
        -- Of several kept for the group, the one that server knows
        mineAt url = first (fromMaybe (movedMine url m)) <$> pick h (map (movedMine url) (heldInUse h))
    given <- forM file $ \f -> do
        body <- LB.readFile f
        clock <- now
        whole <- either stop pure (checked clock body)
        unless (copyGroup (copy whole) == gid) $ stop (T.pack f <> " is a copy of another group.")
        pure (whole, body)
    -- What is known of the group: what its server has, and the file
    here <- signedIn h m >>= either (pure . Left) (look . fromTheFirst)
    -- What the person has seen, with what their server has now: what is read on
    -- the way is not yet theirs
    before <- Memory.remembered folder gid
    knew <- Memory.knownOf folder gid
    gave <- Memory.givenUpOf folder gid
    served <- either (const (pure Nothing)) (const (Just <$> (actor h m >>= unwarned >>= wholeGroup))) here
    let known' = foldl' learn [] (catMaybes [served, given])
        inUse = Locked.server (held m)
        votedIn = fmap urlOf . Group.place . state . fst
        -- What was voted after what the server in use has. A vote it has had
        -- does not send away from it.
        news = do
            g <- given
            s <- served
            guard (Move.movedSince (latestOf (fst s)) (fst g))
            votedIn g
    first' <- case (to, here) of
        (Just url, _) -> pure url
        (_, Left e) -> maybe (stop (told (fromMaybe e unclear))) pure (given >>= votedIn)
        (_, Right seen)
            | Just next <- news -> pure next
            | Just next <- moved seen -> pure (urlOf next)
            | isJust (served >>= votedIn) -> pure inUse
            | otherwise -> stop "The admins have not moved this group. They can, with: reactivegas group move ADDRESS"
    let goOn n url known''
            | n == (0 :: Int) = stop "This group moved from server to server too many times. Say where it is, with --server."
            | otherwise = do
                (theirs, why) <- mineAt url
                answer <- signedIn h theirs >>= either (pure . Left) (look . fromTheFirst)
                -- whether a copy at hand is longer than what is there
                longer <- case (first (`fromMaybe` why) answer, known'') of
                    (Right seen, (whole, _) : _) -> not <$> recorded seen (latestOf whole)
                    _ -> pure False
                case first (`fromMaybe` why) answer of
                    Right seen
                        -- A server that waits for the group takes a longer copy
                        -- in place of its own, until an admin has signed there
                        | isJust (waits seen)
                        , (_, body) : _ <- known''
                        , longer
                        , n == 10 ->
                            begin url body
                        -- Who names a server that waits for the group to come
                        -- back means that one
                        | Just next <- moved seen
                        , isNothing (waits seen) || to /= Just url ->
                            case known'' of
                                -- It comes back to a server it had left, or
                                -- was moved to where it already was
                                k@(whole, body) : _
                                    | votedIn k == Just url
                                    , Move.holds (headDigest seen) whole ->
                                        begin url body
                                _ -> do
                                    whole <- actor h theirs >>= unwarned >>= wholeGroup
                                    goOn (n - 1) (urlOf next) (learn known'' whole)
                        | otherwise -> pure (url, seen, known'')
                    Left e@(Unreachable _) -> stop (told e)
                    Left e@Overloaded -> stop (told e)
                    Left e@ServerFailed -> stop (told e)
                    Left e -> maybe (stop (told e)) (begin url . snd) (listToMaybe known'')
          where
            begin at body = do
                there <- connect at
                startHere there gid body >>= \case
                    Right _ -> pure ()
                    -- Somebody else came first
                    Left (Refused "stillServed" _) -> pure ()
                    Left (Refused "signedToComeHere" _) -> pure ()
                    Left (Refused "notMovedHere" voted) ->
                        stop $
                            ( if T.null voted
                                then "The admins did not move this group"
                                else "The admins moved this group to " <> voted
                            )
                                <> ". Whoever runs "
                                <> at
                                <> " can start it there from a copy, with: reactivegas recover"
                    Left (Refused "notAllowed" detail) ->
                        stop (detail <> " The group: " <> gid <> " (notAllowed)")
                    Left e -> stop (told e)
                seen <- mineAt at >>= actor h . fst >>= unwarned >>= see . fromTheFirst
                when (isNothing (waits seen)) $ for_ (moved seen) (stop . hasMoved . addressText)
                pure (at, seen, known'')
    (url, seen, known'') <- goOn 10 first' known'
    -- Nothing here is replaced by a group that lacks what was seen
    let
        -- A server left that still serves is not the one followed to
        asked =
            Reading.questionOn
                (identity (held m))
                (recordOf before knew gave (actionsOf (within seen)) keysGone)
                (Reading.Held (isJust (waits seen)) False)
                (within seen)
        with = heard seen h
        admins = T.intercalate ", " . map (called with) . Group.admins . Group.groupRoster
        lacking = missingFrom before (actionsOf (within seen)) keysGone
        keysGone = Reading.goneEnds (Memory.knownEnds knew) (histories seen)
    stored <- keptCopy folder gid
    gone <- traverse (howMany (called with)) lacking
    -- The admins they knew can choose that the group goes on without some of it
    for_ gone $ \how ->
        unless (isJust (waits seen) || isJust (asked >>= Reading.yesTo)) $
            stop $
                "What is on "
                    <> url
                    <> " is not the group as you have seen it: actions you have seen are not there: "
                    <> how
                    <> ". The admins there: "
                    <> admins (latest seen)
                    <> "."
                    <> foldMap (\(w, _) -> " In the copy you have: " <> admins (state w) <> ".") (listToMaybe known'' <|> stored)
                    <> " Nothing here was changed. "
                    <> givenBack
    -- A server left that still serves the group keeps whoever is on it, until
    -- the group has gone on
    let leftServes = either (const False) (isNothing . moved) here
    case waits seen of
        Just there -> do
            unless leftServes $ do
                -- The group moved: every identity kept for it goes there
                _ <- keep folder $ \k -> (foldl (flip (remember . movedMine url)) k (heldInUse h)){address = url}
                -- What is read where the group waits is not yet theirs
                unless (null before) $ Memory.keepFrom folder gid inUse
            for_ (lacking *> gone) $ \how ->
                T.putStrLn ("What waits there lacks actions you have seen: " <> how <> ". If the admins say that the group goes on from it, they are not part of the group any more.")
            waitingLines (called with) seen there (if leftServes then "reactivegas group come --server " <> url else "reactivegas group come")
                >>= mapM_ T.putStrLn
        Nothing -> do
            older <- not . and <$> mapM (recorded seen . latestOf . fst) known''
            let missing = "What is on " <> url <> " is not the whole group as you have it: the last actions are missing."
            when (older && isJust given && isNothing lacking) $
                stop missing
            -- A group that its admins brought here by themselves is asked
            -- about once: nobody where it was voted for it
            for_ asked $ \q ->
                for_ (Reading.askedArrival q) $ \came -> do
                    moment <- momentOf (Reading.arrivedAt came)
                    let there = Group.admins (Group.groupRoster (latest seen))
                        gone' = filter (`notElem` there) (fromMaybe [] (Memory.knownAdmins knew))
                        named = T.intercalate ", " . map (called with)
                        arrivedAt' = urlOf (Reading.arrivedTo came)
                        left = fromMaybe inUse (Memory.knownAt knew)
                    T.putStrLn $
                        "This group came to "
                            <> arrivedAt'
                            <> " on "
                            <> moment
                            <> " by its admins' own signatures"
                            <> (if arrivedAt' == left then "" else ", from " <> left)
                            <> ": nobody "
                            <> (if arrivedAt' == url then "there" else "where it was")
                            <> " voted it."
                    unless (arrivedAt' == url) $ T.putStrLn ("It has moved since, to " <> url <> ".")
                    T.putStrLn ("Its admins: " <> named there <> ".")
                    for_ gone $ \how ->
                        T.putStrLn ("Actions you have seen are not there: " <> how <> ". The admins chose to go on without them: if they are still wanted, whoever signed them signs them again.")
                    unless (null gone') $ T.putStrLn ("Admins you knew who are not among them: " <> named gone' <> ".")
                    sureOf yes "You did not go on. Nothing here was changed." "Go on with this group there?"
                    let after = Memory.Known (Just there) (Reading.yesTo q) (Just url) Nothing (Reading.endsOf (histories seen))
                    if isJust lacking
                        then Memory.goBack folder gid url (actionsOf (within seen)) after
                        else Memory.keepKnown folder gid after
            -- The group moved: every identity kept for it goes there
            _ <- keep folder $ \k -> (foldl (flip (remember . movedMine url)) k (heldInUse h)){address = url}
            _ <- synced folder url
            when (older && isNothing lacking) $ T.putStrLn missing
            Memory.keepSeen folder gid url (actionsOf (within seen)) Nothing
            T.putStrLn ("You go on with this group on " <> url <> ".")
            unless (url == inUse) $
                T.putStrLn "A copy of your identity left on the old server does not follow: leave a new one with reactivegas identity upload."
            (there, _) <- mineAt url
            signedIn h there >>= either (const (pure ())) (\a -> unwarned a >>= wholeGroup >>= keepCopy folder gid . snd)
  where
    latestOf = Move.latest
    -- What is known is not lost for an older history, nor for another one:
    -- what the last server has not is said at the end
    learn ks k
        | any (Move.holds (latestOf (fst k)) . fst) ks = ks
        | otherwise = k : filter (not . (`Move.holds` fst k) . latestOf . fst) ks

{- | Say, on the server where the group waits, that it goes on there: an
admin's signature, taken by that server alone.
-}
come :: FilePath -> Home -> Maybe Text -> Bool -> IO ()
come folder h to yes = do
    (best, _) <- pick h (heldInUse h)
    m <- maybe (stop (noneInUse h)) pure best
    let url = fromMaybe (Locked.server (held m)) to
        movedMine o = o{held = (held o){Locked.server = url}}
    (theirs, why) <- first (fromMaybe (movedMine m)) <$> pick h (map movedMine (heldInUse h))
    a <- signedIn h theirs >>= either (stop . told . (`fromMaybe` why)) pure
    seen <- see a
    key <- fetchServerKey (at a) >>= either (stop . told) pure
    -- A server that does not wait says so when it is asked
    there <- maybe (either stop pure (placeOf url)) pure (waits seen)
    -- see has said what is not there
    when (isJust (lost seen) && isJust (waits seen)) $
        sureOf yes "Nothing was signed." "Go on from what waits there, without them?"
    T.putStrLn ("You sign that the group goes on at " <> url <> ", with this server.")
    after <- sign a (const (pure (Group.Come there key)))
    for_ after $ \now' -> case waits now' of
        Just still -> do
            names' <- heard now' <$> known folder
            waitingLines (called names') now' still "reactivegas group come" >>= mapM_ T.putStrLn
        Nothing -> do
            -- it is here now: every identity kept for the group goes there
            _ <- keep folder $ \k -> (foldl (flip (remember . movedMine)) k (heldInUse h)){address = url}
            T.putStrLn ("The group is on " <> url <> " now. Its members go on there with: reactivegas group follow --server " <> url)

{- | Give a server the copy of a group. Where the admins had not moved it
there, it waits for them to say that it comes.
-}
startFrom :: FilePath -> Text -> IO ()
startFrom file url = do
    body <- LB.readFile file
    clock <- now
    Checked{copy, state = g} <- either stop pure (checked clock body)
    let gid = copyGroup copy
    to <- connect url
    startHere to gid body >>= \case
        Right Nothing ->
            T.putStrLn ("The group is on " <> url <> ". Its members go on there with: reactivegas group follow --server " <> url)
        Right (Just _) -> do
            moment <- momentOf (Group.lastTime g)
            let admins = length (Group.admins (Group.groupRoster g))
            T.putStrLn ("The group waits on " <> url <> " for its admins to say that it goes on there: " <> majorityOf admins <> " of its " <> plural admins "admin" <> " must.")
            T.putStrLn ("What you gave was signed up to " <> moment <> ": what came later is not in it.")
            T.putStrLn ("Each admin who agrees gives:\n  reactivegas group follow --server " <> url <> "\n  reactivegas group come")
        Left (Refused "notAllowed" detail) -> stop (detail <> " The group: " <> gid <> " (notAllowed)")
        Left e -> stop (told e)
  where
    majorityOf n = T.pack (show (n `div` 2 + 1))

-- | A number of things, in words: "1 admin", "3 admins".
plural :: Int -> Text -> Text
plural n what = T.pack (show n) <> " " <> what <> (if n == 1 then "" else "s")

{- | What there is to say of a group that waits for its admins: how old it
is, who they are, who of them has said that it goes on there, and how many
more must. The last argument is the command that says it.
-}
waitingLines :: (Text -> Text) -> Seen -> Address -> Text -> IO [Text]
waitingLines name seen there say = do
    moment <- momentOf (Reading.signedUpTo (within seen))
    let g = latest seen
        admins = Group.admins (Group.groupRoster g)
        said = Reading.saidToCome g there
        more = length admins `div` 2 + 1 - length said
        has x = name x <> (if x `elem` said then " (has said so)" else "")
    pure
        [ "The group is not here yet: it waits on " <> urlOf there <> " for its admins to say that it goes on there."
        , "What it shows was signed up to " <> moment <> "."
        , "Admins: " <> T.intercalate ", " (map has admins) <> "."
        , T.pack (show (length said))
            <> " of its "
            <> plural (length admins) "admin"
            <> (if length said == 1 then " has" else " have")
            <> " said so; "
            <> T.pack (show more)
            <> " more must."
        , "An admin says so with: " <> say
        ]

-- | The day and the minute of an instant, where the person is.
momentOf :: Integer -> IO Text
momentOf t = do
    there <- utcToLocalZonedTime (posixSecondsToUTCTime (fromIntegral t))
    let local = zonedTimeToLocalTime there
        TimeOfDay{todHour, todMin} = localTimeOfDay local
        two n = (if n < 10 then "0" else "") <> show n
    pure (T.pack (showGregorian (localDay local) <> " at " <> two todHour <> ":" <> two todMin))

-- | The whole copy of a group, as last followed.
copyFileOf :: FilePath -> Text -> FilePath
copyFileOf folder gid = folder </> "copies" </> T.unpack gid <> ".group"

keepCopy :: FilePath -> Text -> LB.ByteString -> IO ()
keepCopy folder gid body = do
    let to = copyFileOf folder gid
    createDirectoryIfMissing True (folder </> "copies")
    LB.writeFile (to <> ".new") body
    renameFile (to <> ".new") to

keptCopy :: FilePath -> Text -> IO (Maybe (Checked, LB.ByteString))
keptCopy folder gid = do
    there <- doesFileExist (copyFileOf folder gid)
    if not there
        then pure Nothing
        else do
            body <- LB.readFile (copyFileOf folder gid)
            clock <- now
            pure (either (const Nothing) (Just . (,body)) (checked clock body))

{- | Start a group from a copy that its admins did not move here, or give the
server the actions it lost of one, for whoever runs the server. With a file for
what the server has now, the group starts over from the copy. The running
server does it: it alone writes its file.
-}
recover :: FilePath -> FilePath -> Text -> Maybe FilePath -> IO ()
recover file db at over = do
    ready <- doesFileExist db
    unless ready $ stop ("There is no server file " <> T.pack db <> ".")
    body <- LB.readFile file
    clock <- now
    Checked{copy, state = g} <- either stop pure (checked clock body)
    let gid = copyGroup copy
    to <- connect at
    how <- case over of
        Nothing -> pure GiveBack
        Just old -> do
            taken <- doesPathExist old
            when taken $ stop (T.pack old <> " is already there.")
            withFounders db $ \fs ->
                putAway fs gid >>= \earlier -> for_ (listToMaybe earlier) $ \(n, held') -> do
                    writeWhole old held'
                    letGo fs n
                    stop ("What the server had before an earlier start over is now in " <> T.pack old <> ". Nothing else was changed: to start over again, give another file.")
            either stop (pure . StartOver) (placeOf at)
    done <- withFounders db $ \fs -> recovering fs how body (startHere to gid body)
    case done of
        Left (Refused "notMovedHere" _) ->
            stop ("The server at " <> at <> " does not keep " <> T.pack db <> ".")
        Left (Refused _ detail) -> stop detail
        Left e -> stop (told e)
        Right _ | Just old <- over -> do
            before <- withFounders db $ \fs ->
                putAway fs gid >>= \kept' -> forM (listToMaybe kept') $ \(n, held') -> writeWhole old held' <* letGo fs n
            moment <- momentOf (Group.lastTime g)
            let admins = length (Group.admins (Group.groupRoster g))
            T.putStrLn (if isJust before then "What the server had of the group is in " <> T.pack old <> "." else "The server had nothing of this group.")
            T.putStrLn ("The group starts over on " <> at <> " from what was signed up to " <> moment <> ". It waits for its admins to say that it goes on from there: " <> T.pack (show (admins `div` 2 + 1)) <> " of its " <> plural admins "admin" <> " must.")
            T.putStrLn ("Each admin who agrees gives:\n  reactivegas group follow --server " <> at <> "\n  reactivegas group come")
        Right _ -> do
            let counted = length (Group.members (groupRoster g))
                people = if counted == 1 then "1 member" else T.pack (show counted) <> " members"
            T.putStrLn ("The group " <> gid <> " is on this server, with " <> people <> ".")
            T.putStrLn ("Its last action is of " <> ago (max 0 (clock - Group.lastTime g)) <> " ago: what came later is not in this copy.")
            T.putStrLn ("Who has it on this server goes on as before. Members who had it elsewhere go on here with: reactivegas group follow --server " <> at)

{- | The settings of a group, with the version its rules of the money have: a
vote on the others does not change it.
-}
settings :: Natural -> Rules -> Config
settings version Rules{majority, silence, wait} =
    Config
        { Group.rulesVersion = version
        , Group.silence = silence
        , Group.wait = wait
        , Group.threshold = case majority of
            MoreThan a b -> Group.MoreThan (fromInteger a) (fromInteger b)
            AtLeast a b -> Group.AtLeast (fromInteger a) (fromInteger b)
        }

{- | Said of the periods of a group that was made, or of rules that were
proposed: the time they leave to approve an election, once they are in force;
and that they leave none, already while they wait for approval.
-}
sayElectionTime :: Bool -> Rules -> IO ()
sayElectionTime inForce rules
    | not (Group.configValid Group.clockSkew chosenRules) = pure ()
    | electionsStall chosenRules =
        T.putStrLn noElection
    | otherwise =
        when inForce . T.putStrLn $
            "If every admin goes silent, members have " <> time <> " to approve an election."
  where
    chosenRules = settings Buying.newestRules rules
    -- the periods are longer than what the clocks may differ by, so this
    -- can be under a minute only when a time is given in seconds
    time = case spans (electionTime (Group.silence chosenRules) (Group.wait chosenRules)) of
        [] -> "less than a minute"
        some -> T.intercalate " and " some

-- | The person's groups, on every server they have one on.
listGroups :: FilePath -> Home -> IO ()
listGroups folder h0 = do
    for_ (nub (address h0 : map (Locked.server . held) (mine h0))) (synced folder)
    h <- known folder
    when (null (mine h)) $
        T.putStrLn "You are in no group yet. Create one, or ask to join one: reactivegas join --server URL --group GROUP"
    let why = \case
            Refused name detail -> sentenceFor name detail
            e -> told e
    standings <- forM (mine h) $ \m -> do
        -- Each with how much it says of where the person stands, least first
        standing <-
            signedIn h m >>= \case
                Left (Refused "notProven" _)
                    | unsent m && founding m -> pure (5, "not created yet: run group create again")
                    | unsent m -> pure (5, "your request has not reached the server: ask again with join --group")
                Left e
                    | founding m && unsent m -> pure (5, "not created yet: " <> why e)
                    | Refused "notProven" "olderKey" <- e -> pure (2, told e)
                    | Refused "notProven" _ <- e -> pure (4, told e)
                    | otherwise -> pure (1, told e)
                Right a ->
                    look a >>= \case
                        Right Seen{lost = Nothing} -> pure (0, "you are a member")
                        Right Seen{lostThere = True} -> pure (0, "you are a member; you had seen actions it no longer has: reactivegas group show")
                        Right _ -> pure (0, "you are a member; it does not have everything you had seen: reactivegas group show")
                        Left (Refused "notAMember" _)
                            | founding m -> pure (3, "not created yet, or you are no longer in it: run group create again")
                            | otherwise -> pure (3, "you are not a member")
                        Left e -> pure (1, told e)
        pure (group (held m), standing)
    -- One line for a group, whatever is held for it: of the identity gone on
    -- with, and both where two are members
    for_ (nub (map fst standings)) $ \g -> do
        let theirs = sortOn fst [s | (of', s) <- standings, of' == g]
            members = takeWhile ((== (0 :: Int)) . fst) theirs
            mark = if inUse h == Just g then "* " else "  "
            named = maybe "" ("  " <>) (beside (names h) (groupKey g))
        for_ (if null members then take 1 theirs else members) $ \(_, standing) ->
            T.putStrLn (mark <> g <> named <> "  " <> standing)

{- | Create a group, as an identity made to found it. The same one is used
again until the group exists: a server that asks for a permission gives it to
that identifier.
-}
create :: FilePath -> Home -> Rules -> IO ()
create folder h0 rules = do
    let server = address h0
    h <- synced folder server
    kept <- case find (\m -> founding m && Locked.server (held m) == server) (mine h) of
        -- Made by an older version: let go, unless this server knows it
        Just m
            | identity (held m) `elem` olderAs Found (secrets h) (tag (held m)) ->
                signedIn h m >>= \case
                    Left (Refused "notProven" _) -> do
                        _ <- keep folder (forget m)
                        T.putStrLn "The identity kept here to create a group was made by an older version, so a new one was made: your identifier has changed. If somebody had to allow you to create a group, send them the new one."
                        pure Nothing
                    _ -> pure (Just m)
        found -> pure found
    m <- case kept of
        Just m -> pure m
        Nothing -> do
            tag <- random
            event <- maybe (stop "There is no secret here.") pure (identityFor Found Nothing (secrets h) tag)
            let i = eventPrefix (Keri.event event)
            pure (Mine (GroupIdentity server i i tag) Nothing True True)
    -- A group not created yet is in use only if there is no other
    _ <- keep folder $ \k -> (myself m (remember m k)){inUse = inUse k <|> Just (group (held m))}
    let i = identity (held m)
    to <- connect server
    -- Whether an earlier try may have made the group
    let reached = not (unsent m)
    -- The inception on the secrets of the time it was made
    for_ (inceptionOf h m) (announce to i (keysOf h m) >=> either (notMade reached) pure)
    _ <- keep folder (remember m{unsent = False})
    a <- signedIn h m >>= either (notMade reached) pure
    -- A create stopped before the answer leaves a group that is there
    look a >>= \case
        Right seen -> do
            inIt m
            T.putStrLn "This group exists already: an earlier group create made it and did not finish. Its rules are these, whatever was asked for now:"
            for_ (Report.rules (Group.config (latest seen))) (T.putStrLn . ("  " <>))
            T.putStrLn "To start another group, run group create again. Its identifier, for those you add:"
            T.putStrLn i
            toldOf m
        Left (Refused "notAMember" _) -> do
            key <- fetchServerKey to >>= believed . pure
            moment <- clockWith to
            (digest, answer) <- send a [] moment Nothing (Genesis (settings Buying.newestRules rules) key)
            confirmed a digest answer >>= \case
                Right _ -> pure ()
                Left (Refused "notAllowed" detail) ->
                    stop (detail <> " Your identifier, to send them: " <> i <> " (notAllowed)")
                -- There, and not answering this identity: nothing more to create with it
                Left (Refused name@"groupExists" _) -> do
                    _ <- keep folder (remember m{founding = False, unsent = False})
                    stop ("This group exists already and you are not a member of it. To start another one, run group create again. (" <> name <> ")")
                Left e -> stop (told e)
            inIt m
            sayElectionTime True rules
            T.putStrLn "The group exists and you are its admin. Its identifier, for those you add:"
            T.putStrLn i
            toldOf m
        Left e -> stop (told e)
  where
    inIt m = do
        _ <- keep folder $ \k -> (remember m{unsent = False} k){inUse = Just (identity (held m))}
        _ <- synced folder (address h0)
        pure ()
    -- The last thing done: stopped before it, the same command again tells of
    -- the same group
    toldOf m = do
        hFlush stdout
        _ <- keep folder (remember m{founding = False, unsent = False})
        pure ()
    notMade :: Bool -> Problem -> IO a
    notMade reached e = stop $ case e of
        Refused "notProven" _ -> told e
        _
            | reached -> "Nothing was done now. " <> told e <> " Run group create again later: it uses the same identifier."
            | otherwise -> "The group is not created. " <> told e <> " When that is put right, run group create again: it uses the same identifier."

-- | The first event of a founder's identity, as it was made.
inceptionOf :: Home -> Mine -> Maybe SignedEvent
inceptionOf h Mine{held} =
    find
        ((== identity held) . eventPrefix . Keri.event)
        (catMaybes [identityFor Found Nothing (take n (secrets h)) (tag held) | n <- [length (secrets h), length (secrets h) - 1 .. 1]])

{- | Add who sent a request, showing first who they are in another group if
they say and it holds.
-}
add :: FilePath -> Home -> Actor -> Text -> Bool -> IO ()
add folder h a who yes = do
    let gid' = group (held (me a))
    sent <- linked who
    case readRequest sent of
        Right asked -> do
            i <- either stop pure (newcomer gid' asked)
            known' <- introducedBy asked
            T.putStrLn ("Identifier: " <> i)
            sure
            offer (at a) (requestEvent asked)
            _ <- sign a (const (pure (Group.Add i)))
            for_ known' $ \name ->
                keep folder $ \k -> k{names = Map.insertWith (\_ old -> old) i name (names k)}
            T.putStrLn (aboutMember (i == identity (held (me a))) (maybe (called h i) id known') TellsMember)
        Left why
            | "reactivegas-request:" `T.isPrefixOf` T.strip sent -> stop why
            | T.any (== '#') who -> stop "This link asks for nobody to be added: a request to join is another one."
            | otherwise -> do
                -- Somebody not in the group yet: only their whole identifier
                -- names them
                let people = Map.filterWithKey (\k _ -> isIdentifier k) (names h)
                    i = case Map.keys (Map.filter (== who) people) of
                        [one] | not (isIdentifier who) -> one
                        _ -> who
                unless (isIdentifier i) $
                    stop "Nobody with this identifier has asked to join this group. They ask with: reactivegas join --server URL --group GROUP"
                T.putStrLn ("Identifier: " <> i)
                sure
                _ <- sign a (const (pure (Group.Add i)))
                T.putStrLn (aboutMember (i == identity (held (me a))) (called h i) TellsMember)
  where
    -- The request a link of the page stands for; a short one is opened at the
    -- server of the group, where it was left
    linked said = case T.breakOnEnd "#" (T.strip said) of
        ("", _) -> pure said
        (_, code) | Short.isCode code -> do
            kept <- fetchLink (at a) (Short.place code) >>= either (stop . told) pure
            maybe (stop (sentenceFor "noLink" "")) (pure . requested) (Short.unlocked code kept)
        (_, whole) -> pure (requested whole)
    requested whole = fromMaybe whole (join (lookup "request" (parseQueryText (encodeUtf8 whole))))
    sure = sureOf yes "Not added." "Add them to the group?"
    -- The name of who asks, when the introduction shows it
    introducedBy asked = case introduction asked of
        Nothing -> do
            T.putStrLn "Nothing in this request says who it is from. Ask them to read you the first characters of their identifier (reactivegas whoami), and add them only if they match."
            pure Nothing
        Just i ->
            pick h [m | m <- mine h, group (held m) == fromGroup i, Locked.server (held m) == Locked.server (held (me a))] >>= \case
                (_, Just e) -> unchecked (told e)
                (Nothing, Nothing) -> unchecked "you are not in the group it comes from"
                (Just theirs, Nothing) ->
                    signedIn h theirs >>= \case
                        Left e -> unchecked (told e)
                        Right b ->
                            look b >>= \case
                                Left _ -> unchecked "you are not in the group it comes from"
                                Right there ->
                                    historyIn (session b) (gid there) (introducer i) >>= \case
                                        Left (Refused _ _) -> unchecked (uncheckedReason NotAMemberThere)
                                        Left e -> unchecked (told e)
                                        Right kel -> case checkIntroduction kel (Group.members (groupRoster (latest there))) asked of
                                            Left reason -> unchecked (uncheckedReason reason)
                                            Right () -> do
                                                T.putStrLn (vouched (introducer i == identity (held theirs)) (called h (introducer i)) (groupCalled h (fromGroup i)))
                                                pure (Map.lookup (introducer i) (names h))
    unchecked why = do
        T.putStrLn ("The request carries a signature from another group saying who this is, and it could not be checked: " <> why <> ". Ask them to read you the first characters of their identifier (reactivegas whoami), and add them only if they match.")
        pure Nothing

-- --------------------------------------------------------
-- Money
-- --------------------------------------------------------

-- | Who is a member of the group as seen.
roster :: Seen -> [Text]
roster = Group.members . groupRoster . latest

-- | What each one has in an open purchase, accepted or waiting.
pledgedTo :: Seen -> Text -> [(Text, Integer)]
pledgedTo seen p =
    [ (pledgeMember x, pledgeAmount x)
    | c <- purchases (money seen)
    , purchaseId c == p
    , x <- accepted c <> pending c
    ]

{- | A member, or somebody who left a pledge in this purchase: their pledge can
still be accepted, refused or lowered.
-}
pledger :: Home -> Seen -> Text -> Text -> IO Text
pledger h seen p = resolve h (nub (roster seen <> map fst (pledgedTo seen p)))

{- | An accepted pledge is changed by the buyer only: say that, rather than
let the rules answer that one is no admin.
-}
buyerOnly :: Actor -> Home -> Seen -> Text -> Text -> IO ()
buyerOnly a h seen p u =
    case find ((== p) . purchaseId) (purchases (money seen)) of
        Just c
            | referente c /= identity (held (me a))
            , u `elem` map pledgeMember (accepted c) ->
                stop
                    ( (if u == identity (held (me a)) then "Your pledge" else "This pledge")
                        <> " is accepted: only "
                        <> called (heard seen h) (referente c)
                        <> " can change it."
                    )
        _ -> pure ()

{- | A purchase that is not open any more: say what became of it and by
whom, rather than let the rules answer that there is none.
-}
stillOpen :: Actor -> Home -> Seen -> Text -> IO ()
stillOpen a h seen p =
    unless (p `elem` map purchaseId (purchases (money seen))) $ do
        overs' <- oversIn a seen (oversOf p)
        for_ (lastOf overs') $ \o ->
            stop $
                notOpen
                    (identity (held (me a)))
                    (called (heard seen h))
                    p
                    (Movements.outcome o == Movements.Paid)
                    (Movements.overBy o)
  where
    lastOf = listToMaybe . reverse . filter ((== p) . Movements.overPurchase)

-- | The pledge waiting to be accepted or refused, and what it comes to.
waitingPledge :: Actor -> Home -> Seen -> Text -> Text -> Text -> IO Integer
waitingPledge a h seen p u who = do
    stillOpen a h seen p
    let of' part = [pledgeAmount x | c <- purchases (money seen), purchaseId c == p, x <- part c, pledgeMember x == u]
        about = aboutMember (u == identity (held (me a))) who
    case (of' pending, of' accepted) of
        (v : _, _) -> pure v
        (_, v : _) -> stop (about (TellsAcceptedBefore v))
        _ -> stop (about TellsNoneWaits)

-- | Sign one money event.
event' :: Actor -> (Seen -> IO Event) -> IO (Maybe Seen)
event' a choose = sign a (fmap (App . encodeEvent) . choose)

euros :: Integer -> Text
euros = T.pack . showSum

-- | An amount as a command takes it.
asTyped :: Integer -> Text
asTyped = T.pack . showAmount

-- | Amounts in purchases, one after the other.
listed :: [(Text, Integer)] -> Text
listed pledges = T.intercalate ", " [c <> " " <> euros v | (c, v) <- pledges]

inMoney :: Home -> Actor -> MoneyCommand -> IO ()
inMoney h a = \case
    MoneyHistory whose -> moneyHistory h a whose
    c -> moving h a c

moving :: Home -> Actor -> MoneyCommand -> IO ()
moving h a c = do
    _ <- event' a $ \seen -> case c of
        Options.Deposit who v -> (`Money.Deposit` v) <$> somebody h seen who
        Options.Withdraw who v -> (`Money.Withdraw` v) <$> somebody h seen who
        Options.Collect who v -> (`TransferCash` v) <$> somebody h seen who
        Options.Donate v -> pure (Money.Donate v)
        MoneyHistory _ -> stop "Nothing to record."
    T.putStrLn $ case c of
        Options.Deposit who v -> euros v <> " deposited by " <> who <> "."
        Options.Withdraw who v -> euros v <> " given back to " <> who <> "."
        Options.Collect who v -> euros v <> " collected from " <> who <> "."
        Options.Donate v -> euros v <> " given to the common fund from your account."
        MoneyHistory _ -> ""

moneyHistory :: Home -> Actor -> Whose -> IO ()
moneyHistory h a whose = do
    seen <- see a
    let own = identity (held (me a))
    putAwayOf <- maybe (pure []) (\(name, _) -> Memory.accountsIn (seenIn a) (gid seen) name (ofAccount "")) (putAway' seen)
    let
        -- who is gone can still be asked about
        ever =
            nub $
                Group.members (groupRoster (latest seen))
                    <> filter (/= commonFundKey) (putAwayOf <> [Movements.account l | m <- Movements.movements (Kept.history (past seen)), l <- Movements.entries m])
    k <- case whose of
        Own -> pure own
        Of who -> meant h seen ever who
        Fund -> pure commonFundKey
        CashHeld -> pure own
    moves <- case whose of
        CashHeld -> movementsIn a seen (ofCash k)
        _ -> movementsOf a seen k
    days <- daysOf (map Movements.movedAt moves)
    let total = euros (balance k (Money.accounts (money seen)))
        with = heard seen h
        (heading, nothing) = case whose of
            Fund -> ("The common fund: " <> total, "Nothing has moved the common fund yet.")
            CashHeld -> ("The cash of the group you hold: " <> euros (balance k (Money.cashBoxes (money seen))), "Nothing has moved the cash you hold yet.")
            _
                | k == own -> ("Your account: " <> total, "Nothing has moved your account yet.")
                | otherwise -> ("The account of " <> called with k <> ": " <> total, "Nothing has moved the account of " <> called with k <> " yet.")
    T.putStrLn (heading <> "\n")
    let told = case whose of
            CashHeld -> cashHistory
            _ -> accountHistory
    case told own (called with) days k noHistory{Movements.movements = moves} of
        [] -> T.putStrLn nothing
        rows -> mapM_ T.putStrLn rows

dayText :: Day -> Text
dayText = T.pack . showGregorian

-- | The first instant after a day, where the person is.
endOf :: Day -> IO Integer
endOf day = do
    let after = LocalTime (addDays 1 day) midnight
    -- the hour of the clock is that of the day itself, not of today: asked at
    -- midnight elsewhere it can be the hour of before a change, so asked again
    nearly <- getTimeZone (localTimeToUTC utc after)
    zone <- getTimeZone (localTimeToUTC nearly after)
    pure (floor (utcTimeToPOSIXSeconds (localTimeToUTC zone after)))

-- | The last day to order of each open purchase.
daysOfPurchases :: Seen -> IO (Integer -> Text)
daysOfPurchases seen =
    daysOf [closes - 1 | Just closes <- map Supply.buyCloses (Supply.buys (Reading.supply (within seen)))]

-- | The day of each of these instants, where the person is.
daysOf :: [Integer] -> IO (Integer -> Text)
daysOf instants = do
    known' <- forM (nub instants) $ \t -> do
        there <- utcToLocalZonedTime (posixSecondsToUTCTime (fromIntegral t))
        pure (t, T.pack (showGregorian (localDay (zonedTimeToLocalTime there))))
    pure (\t -> fromMaybe "" (lookup t known'))

inPurchase :: Home -> Actor -> PurchaseCommand -> IO ()
inPurchase h a = \case
    Open p from offer request until' arrives -> do
        closes <- endOf until'
        _ <- sign a $ \seen -> do
            producer <- producerOf seen from
            let supply = Reading.supply (within seen)
            case Supply.canOpen producer offer request supply of
                Left r -> stop (refusedBy r (Listing.nextToOpen supply producer r))
                Right () -> pure (App (encodeBuyingEvent (Buying.OpenFrom p producer offer request (Just closes) (dayText <$> arrives))))
        T.putStrLn ("The purchase " <> p <> " is open for " <> maybe "pledges" (const "orders") offer <> " until " <> dayText until' <> ", that day included.")
    Until p day -> do
        closes <- endOf day
        _ <- sign a $ \seen -> App (encodeBuyingEvent (Buying.CloseOn p closes)) <$ stillOpen a h seen p
        T.putStrLn ("The last day to order for " <> p <> " is now " <> dayText day <> ".")
    Arrives p day -> do
        _ <- supplied a $ \seen -> Supply.ArriveOn p (dayText <$> day) <$ stillOpen a h seen p
        T.putStrLn $ case day of
            Just d -> "The goods for " <> p <> " arrive on " <> dayText d <> "."
            Nothing -> "It is not known when the goods for " <> p <> " arrive."
    Order p quantities -> do
        (event, after) <- supplied a $ \seen -> do
            stillOpen a h seen p
            let supply = Reading.supply (within seen)
            Supply.PlaceOrder p <$> linesFor (Supply.buyOf p supply >>= Supply.buyOffer) supply quantities
        case event of
            Supply.PlaceOrder _ [] -> for_ after $ \seen ->
                T.putStrLn $
                    "Your order for "
                        <> p
                        <> " is taken away. "
                        <> if boundIn seen p then "What it came to is on your account again." else "Your pledge stays as it is."
            Supply.PlaceOrder _ ls -> for_ after $ \seen -> do
                let supply = Reading.supply (within seen)
                    taken = Supply.buyOf p supply >>= Supply.buyOffer >>= (`Supply.offerNamed` supply)
                    cost = maybe 0 (`Supply.orderCost` ls) taken
                    pledged =
                        [ ()
                        | c <- purchases (money seen)
                        , purchaseId c == p
                        , x <- pending c <> accepted c
                        , pledgeMember x == own
                        ]
                T.putStrLn ("Your order for " <> p <> ": " <> Listing.lineWords taken ls <> ", " <> euros cost <> ".")
                T.putStrLn $
                    if
                        | boundIn seen p, cost == 0 -> "It costs nothing."
                        | boundIn seen p -> "This money is pledged now, and " <> maybe "" (accepting h own seen) (Supply.buyOf p supply) <> " it with your order."
                        | null pledged -> "Pledge it with: reactivegas purchase pledge " <> Listing.quoted p <> " " <> asTyped cost
                        | otherwise -> "Your pledge is not changed by it: reactivegas purchase change " <> Listing.quoted p <> " " <> asTyped cost
            _ -> pure ()
    Orders p -> do
        seen <- see a
        stillOpen a h seen p
        days <- daysOfPurchases seen
        mapM_ T.putStrLn (Listing.ordersShown (Reading.time (within seen)) days (listing h a seen) p)
    Options.StopOrders p -> do
        _ <- supplied a $ \seen -> Supply.StopOrders p <$ stillOpen a h seen p
        T.putStrLn ("No more changes are taken to the orders for " <> p <> ".")
    Options.TakeOrders p -> do
        _ <- supplied a $ \seen -> Supply.TakeOrders p <$ stillOpen a h seen p
        T.putStrLn ("Changes to the orders for " <> p <> " are taken again.")
    Options.Pledge p v -> do
        onOpen p (MakePledge own p v)
        T.putStrLn (euros v <> " pledged to " <> p <> ".")
    Change p v who -> do
        (_, on, _) <- signedOn a $ \seen -> do
            u <- maybe (pure own) (pledger h seen p) who
            stillOpen a h seen p
            unless (withRest seen) (buyerOnly a h seen p u)
            when (withRest seen && u /= own) $
                stop ("Only " <> called (heard seen h) u <> " changes their pledge. What was not spent goes back to them when you pay.")
            pure (App (encodeEvent (CorrectPledge u p v)))
        u <- maybe (pure own) (pledger h on p) who
        T.putStrLn $
            "The pledge to "
                <> p
                <> " is now "
                <> euros v
                <> "."
                <> mconcat
                    [ " " <> (if own == referente c then "You have" else called (heard on h) (referente c) <> " has") <> " to accept it again."
                    | c <- purchases (money on)
                    , purchaseId c == p
                    , withRest on
                    , v > 0
                    , -- the buyer's own waits only in what an earlier program opened
                    u /= referente c || ownWaits c
                    , u `elem` map pledgeMember (accepted c)
                    ]
        let taken = sum [old - v | (x, old) <- pledgedTo on p, x == u, old > v]
        when (taken > 0 && u `notElem` roster on) . T.putStrLn $
            called h u <> " is not a member: the " <> euros taken <> " taken off went to the common fund."
    Accept p who -> do
        -- the amount is read on the group the acceptance is signed on
        (_, on, _) <- signedOn a $ \seen -> do
            u <- pledger h seen p who
            _ <- waitingPledge a h seen p u who
            pure (App (encodeEvent (AcceptPledge u p)))
        u <- pledger h on p who
        amount <- waitingPledge a h on p u who
        T.putStrLn (aboutMember (u == own) who (TellsAccepted amount))
    Refuse p who -> do
        (_, on, _) <- signedOn a $ \seen -> do
            u <- pledger h seen p who
            _ <- waitingPledge a h seen p u who
            pure (App (encodeEvent (RefusePledge u p)))
        u <- pledger h on p who
        T.putStrLn $
            if u `elem` roster on
                then aboutMember (u == own) who TellsRefused
                else "The pledge of " <> who <> " is refused. " <> called h u <> " is not a member: it went to the common fund."
    Ask p -> do
        opened p
        asking a ("purchase-" <> p) (ClosePermission p)
    Vote p yes -> do
        opened p
        voting a (ClosePermission p) yes
    TakeBack p -> do
        opened p
        takingBack a (ClosePermission p)
    Pay p spent -> do
        opened p
        seen0 <- see a
        _ <- figures p spent seen0
        right p seen0
        _ <- step $ \seen ->
            if any (\c -> purchaseId c == p && permitted c) (purchases (money seen))
                then Nothing
                else Just (GrantPermission p)
        -- on the very group it is signed on: an order may have changed since
        _ <- signedOn a $ \seen -> do
            stillOpen a h seen p
            right p seen
            App . encodeBuyingEvent . maybe (Buying.OfMoney (ClosePurchase p)) (Buying.Settle p) <$> figures p spent seen
        T.putStrLn (p <> " is paid from your cash.")
    Cancel p -> do
        (_, on, _) <- signedOn a $ \seen -> do
            stillOpen a h seen p
            pure . App . encodeEvent $
                if holds (ClosePermission p) Negative seen
                    then DenyPermission p
                    else FailPurchase p
        T.putStrLn (p <> " is cancelled and every pledge returned.")
        let gone = nub [u | (u, _) <- pledgedTo on p, u `notElem` roster on]
        unless (null gone) . T.putStrLn $
            T.intercalate " and " (map (called h) gone)
                <> (if length gone == 1 then " is not a member" else " are not members")
                <> ": what they had pledged went to the common fund."
    PurchaseHistory -> do
        seen <- see a
        ended <- oversIn a seen overs
        days <- daysOf (map Movements.overAt ended)
        case purchaseHistory own (called (heard seen h)) days (\c n -> Listing.said (listing h a seen) (Supply.AboutPurchase c n)) noHistory{Movements.over = ended} of
            [] -> T.putStrLn "No purchase is over yet."
            rows -> mapM_ T.putStrLn rows
  where
    own = identity (held (me a))
    did e = () <$ event' a (const (pure e))
    boundIn seen p = maybe False Supply.buyBound (Supply.buyOf p (Reading.supply (within seen)))
    accepting h' me' seen b
        | Supply.buyBuyer b == me' = "you accept"
        | otherwise = called (heard seen h') (Supply.buyBuyer b) <> " accepts"
    opened p = see a >>= \seen -> stillOpen a h seen p
    -- paying spends the pledges, not the orders
    right p seen =
        let uneven = Listing.unevenShown (listing h a seen) p
         in unless (null uneven) $
                stop (T.intercalate "\n" uneven <> "\nNothing is paid.")
    -- the rules where a pledge is the most a member pays
    withRest seen = Group.rulesVersion (Group.config (latest seen)) >= 3
    -- what each part came to, for the rules that ask it
    figures p spent seen
        | not (withRest seen) = case spent of
            NotSaid -> pure Nothing
            _ -> stop "In this group a purchase is paid without figures, until the admins take the newer rules: reactivegas group new-rules"
        | otherwise = case spent of
            NotSaid ->
                stop . T.intercalate "\n" $
                    ["Say what each part came to, or --as-pledged when everything came as it was pledged for:"]
                        <> ["  " <> called (heard seen h) u <> " pledged " <> euros v | (u, v) <- pledged]
            AsPledged -> pure (Just pledged)
            Each said -> do
                named <- traverse (\(who, v) -> (,v) <$> pledger h seen p who) said
                for_ pledged $ \(u, _) ->
                    when (u `notElem` map fst named) $ stop ("Nothing is said of the part of " <> called (heard seen h) u <> ". Write 0 when nothing came.")
                pure (Just named)
      where
        pledged = [(u, v) | c <- purchases (money seen), purchaseId c == p, Pledge u v <- reverse (accepted c)]
    onOpen p e = () <$ event' a (\seen -> e <$ stillOpen a h seen p)
    step choose = do
        seen <- see a
        traverse did (choose seen)

inShare :: Home -> Actor -> ShareCommand -> IO ()
inShare h a = \case
    ShowShares -> do
        seen <- see a
        newer seen
        mapM_ T.putStrLn (sharesNow h seen)
    AskShare (Just v) -> older >> asking a ("share-" <> asTyped v) (EqualShare v)
    VoteShare yes (Just v) -> older >> voting a (EqualShare v) yes
    TakeBackShare (Just v) -> older >> takingBack a (EqualShare v)
    PayShare (Just v) -> do
        older
        _ <- event' a (const (pure (ShareOut v)))
        T.putStrLn (euros v <> " returned to every member.")
    AskShare Nothing -> do
        _ <- sign a $ \seen -> do
            newer seen
            when (isJust (askedAbout seen)) $
                stop "The admins are already voting on this."
            mapM_ T.putStrLn (sharesNow h seen)
            unless (worthSharing seen) $
                stop (sentenceFor "nothingToShare" "nothingToShare")
            App . encodeBuyingEvent . Buying.AskSharing <$> freeQuestion "share" seen
        T.putStrLn "The admins can vote now. Asking is not voting: your own vote counts too."
    VoteShare yes Nothing -> votingOn a (\seen -> askedAbout seen <$ newer seen) yes
    TakeBackShare Nothing -> takingBackOn a (\seen -> askedAbout seen <$ newer seen)
    PayShare Nothing -> do
        paid <- newIORef []
        _ <- sign a $ \seen -> do
            newer seen
            case [ (authorizationQuestion s, what)
                 | s@Authorization{authorizationTarget = BySpending what, authorizationVerdict = Positive} <- Money.answers (forSharing seen)
                 ] of
                (q, what) : _ -> do
                    let total = sum (map snd (Reading.partsOf (within seen) what))
                    when (total == 0) $
                        stop "Nobody who had a part in it has stayed in the group since. Ask the admins again with: reactivegas share ask"
                    when (total > Money.commonFund (money seen)) $
                        stop ("That is " <> euros total <> " in all, and the common fund holds " <> euros (Money.commonFund (money seen)) <> ". Wait for a donation, or ask the admins again.")
                    writeIORef paid (partsShown h seen what)
                    pure (App (encodeBuyingEvent (Buying.PaySharing q)))
                [] -> stop "No vote about sharing out the common fund has said yes. Ask with: reactivegas share ask"
        T.putStrLn "The common fund is shared out:"
        readIORef paid >>= mapM_ T.putStrLn
  where
    bySpending seen = Buying.sharesBySpending (Group.rulesVersion (Group.config (latest seen)))
    older = do
        seen <- see a
        when (bySpending seen) $
            stop "This group shares out the whole common fund, by what each member spent: leave --each out."
    newer seen =
        unless (bySpending seen) $
            stop "This group is on older rules, where each member gets the same amount: say how much with --each AMOUNT. The admins can adopt the newer rules."
    askedAbout seen =
        listToMaybe
            [q | (q, BySpending _) <- bindings (forSharing seen), isJust (lookup q (openQuestions (votes (money seen))))]

-- | The money, without the votes about the common fund that decide nothing now.
forSharing :: Seen -> Money
forSharing seen =
    Money.onlyThisRound
        (Buying.sharesBySpending (Group.rulesVersion (Group.config (latest seen))))
        (Money.sharingRound (Reading.sharingNow (within seen)))
        (money seen)

{- | What each member spent since the common fund was last shared out, and what
they would get if the admins were asked now.
-}
sharesNow :: Home -> Seen -> [Text]
sharesNow h seen =
    ("The common fund holds " <> euros (Money.commonFund (money seen)) <> ".")
        : if worthSharing seen
            then "Shared out now, by what each member spent since the last time:" : partsShown h seen (Reading.sharingNow (within seen))
            else [if Money.commonFund (money seen) < 0 then "There is nothing to share out while the common fund is below zero." else sentenceFor "nothingToShare" "nothingToShare"]

-- | Would anybody get a cent if the admins were asked now?
worthSharing :: Seen -> Bool
worthSharing seen = any ((> 0) . snd) (Reading.partsOf (within seen) (Reading.sharingNow (within seen)))

-- | One line for each member who gets a part: what it is, and what they spent.
partsShown :: Home -> Seen -> Money.Sharing -> [Text]
partsShown h seen what =
    [ "  " <> called (heard seen h) u <> " " <> euros v <> ", having spent " <> euros (fromMaybe 0 (lookup u (Money.sharingSpent what)))
    | (u, v) <- Reading.partsOf (within seen) what
    ]

-- --------------------------------------------------------
-- Producers, offers, requests and words
-- --------------------------------------------------------

-- | The group's listings, as this person reads them.
listing :: Home -> Actor -> Seen -> Listing.Reading
listing h a seen =
    Listing.readBy (identity (held (me a))) (called (heard seen h)) (fixedIn seen) (within seen)

-- | Whose accepted pledge the buyer set themselves for their order, oldest first.
fixedIn :: Seen -> [(PurchaseId, Text)]
fixedIn = reverse . Movements.fixed . Kept.history . past

-- | Whether members say what they think of a producer here, and none is on a list.
byOpinion :: Seen -> Bool
byOpinion = Buying.knowsByOpinion . Group.rulesVersion . Group.config . latest

-- | How many admins have to say yes here.
adminsRule :: Seen -> Threshold
adminsRule = Group.thresholdOf . Group.threshold . Group.config . latest

{- | The identifier of the producer called so. Two can have the same name: then
it takes the number each has in the list.
-}
producerOf :: Seen -> Text -> IO Supply.Name
producerOf seen n = case [Producers.knownId k | k <- there, Producers.recordName (Producers.knownRecord k) == n] of
    [i] -> pure i
    [] -> pure n
    some
        | n `elem` some -> pure n
        | otherwise -> stop ("There is more than one producer called " <> n <> ". Say its number: " <> T.intercalate ", " some)
  where
    there = Producers.everyone (Reading.supply (within seen)) (Reading.notebook (within seen))

-- | What somebody speaks of, with the identifier of the producer they named.
identified :: Seen -> Supply.About -> IO Supply.About
identified seen = \case
    Supply.AboutProducer n -> Supply.AboutProducer <$> producerOf seen n
    about -> pure about

{- | Sign one event about what is written of a producer, as 'supplied' does the
others. Gives the group after it, with the producer it was about.
-}
noted :: Actor -> (Seen -> IO (Supply.Name, Producers.Event)) -> (Seen -> Maybe Producers.Known -> [Text]) -> IO ()
noted a choose sentences = do
    sent <- newIORef Nothing
    after <- sign a $ \seen -> do
        (i, event) <- choose seen
        let now = within seen
        case Producers.step (adminsRule seen) (viewOf (latest seen)) (identity (held (me a))) event (Reading.supply now) (Reading.notebook now) of
            Left r -> stop (refusedBy r (if r == Supply.NoSuchProducer then Just "reactivegas producer list" else Nothing))
            Right _ -> App (encodeBuyingEvent (Buying.OfProducer event)) <$ writeIORef sent (Just i)
    i <- readIORef sent
    for_ ((,) <$> after <*> i) $ \(seen, i') ->
        mapM_ T.putStrLn (sentences seen (Producers.find i' (Reading.supply (within seen)) (Reading.notebook (within seen))))

{- | Sign one event about producers, offers, requests or orders. One the
rules would refuse on the group as it stands is not sent: what is said then
has the command that helps. Gives what was signed, and the group after it.
-}
supplied :: Actor -> (Seen -> IO Supply.Event) -> IO (Supply.Event, Maybe Seen)
supplied a choose = do
    sent <- newIORef Nothing
    after <- sign a $ \seen -> do
        event <- choose seen
        let supply = Reading.supply (within seen)
        case Supply.step (viewOf (latest seen)) (identity (held (me a))) event supply of
            Left r -> stop (refusedBy r (Listing.next supply event r))
            Right _ -> do
                writeIORef sent (Just event)
                pure (App (encodeBuyingEvent (Buying.OfSupply event)))
    readIORef sent >>= \case
        Just event -> pure (event, after)
        Nothing -> stop "Nothing was signed."

refusedBy :: Supply.Refusal -> Maybe Text -> Text
refusedBy r following =
    "Refused: " <> sentenceFor name name <> " (" <> name <> ")" <> maybe "" ("\nNext: " <>) following
  where
    name = supplyRefusalName r

{- | The lines of an order or a wish. A good counted otherwise than it was
written is said here, where the offer is known.
-}
linesFor :: Maybe Supply.Name -> Supply.Supply -> Quantities -> IO [Supply.Line]
linesFor offerName supply = traverse one
  where
    offer = offerName >>= (`Supply.offerNamed` supply)
    one (code, (n, measure)) = do
        let good = offer >>= find ((== code) . Supply.goodCode) . Supply.offerGoods
        for_ good $ \g ->
            unless (Supply.goodMeasure g == measure) . stop $
                code <> " is counted in " <> counted (Supply.goodMeasure g)
        pure (Supply.Line code n)
    counted = \case
        Supply.Piece -> "pieces: write it like " <> "6."
        Supply.Gram -> "weight: write it like 500g or 1.5kg."
        Supply.Millilitre -> "volume: write it like 250ml or 2l."

inProducer :: Home -> Actor -> ProducerCommand -> IO ()
inProducer h a = \case
    Producers -> see a >>= mapM_ T.putStrLn . Listing.producerList . listing h a
    ProposeProducer n about -> do
        opinions <- byOpinion <$> see a
        if opinions
            then
                noted
                    a
                    ( \seen -> do
                        let number = Producers.nextNumber (Reading.supply (within seen)) (Reading.notebook (within seen))
                        pure (Producers.idOf number, Producers.Introduce number (Producers.Record n about []))
                    )
                    ( \seen mine ->
                        let now = Producers.everyone (Reading.supply (within seen)) (Reading.notebook (within seen))
                            own = Producers.knownId <$> mine
                            same = [Producers.knownId k | k <- now, Just (Producers.knownId k) /= own, alike (Producers.recordName (Producers.knownRecord k)) == alike n]
                            called = if null same then n else fromMaybe n own
                         in (n <> " is written down. Say what you think of it with: reactivegas producer think " <> Listing.quoted called <> " yes|no WHY")
                                : [ "There was one with this name already, number " <> T.intercalate ", " same <> ". If it is the same, an admin takes this one off with: reactivegas producer remove " <> called
                                  | not (null same)
                                  ]
                    )
            else signedAbout n (Supply.ProposeProducer n about) $ \p ->
                if Supply.producerListed p then n <> " is on the group's list." else n <> " is proposed."
    ThinkOfProducer n yes why ->
        noted a (\seen -> (\i -> (i, Producers.Think i (Just (yes, why)))) <$> producerOf seen n) $ \_ _ ->
            ["You said what you think of " <> n <> ". You can say something else any time."]
    UnthinkProducer n ->
        noted a (\seen -> (\i -> (i, Producers.Think i Nothing)) <$> producerOf seen n) $ \_ _ ->
            ["You took back what you said of " <> n <> "."]
    RemoveProducer n ->
        noted a (\seen -> (\i -> (i, Producers.TakeOff i)) <$> producerOf seen n) $ \_ _ ->
            [n <> " is taken off, with its offers, the requests for it and what was said about it."]
    ChangeProducer n name about lines' without -> do
        opinions <- byOpinion <$> see a
        let asked = isJust name || isJust about || not (null lines') || not (null without)
        if
            | opinions && not asked -> stop ("Say what should change, for example: reactivegas producer change " <> Listing.quoted n <> " --line \"quality=very good\"")
            | opinions -> do
                entries <- traverse entryIn lines'
                noted
                    a
                    ( \seen -> do
                        i <- producerOf seen n
                        let now = maybe (Producers.Record n "" []) Producers.knownRecord (Producers.find i (Reading.supply (within seen)) (Reading.notebook (within seen)))
                            kept = [e | e <- Producers.recordEntries now, Producers.entryTitle e `notElem` without]
                            put es e
                                | any ((== Producers.entryTitle e) . Producers.entryTitle) es =
                                    [if Producers.entryTitle e' == Producers.entryTitle e then e else e' | e' <- es]
                                | otherwise = es <> [e]
                        pure
                            ( i
                            , Producers.ProposeRecord i $
                                Producers.Record
                                    (fromMaybe (Producers.recordName now) name)
                                    (fromMaybe (Producers.recordAbout now) about)
                                    (foldl' put kept entries)
                            )
                    )
                    (openOr ("The admins can vote on the change to " <> n <> " now."))
            | asked -> stop (refusedBy Supply.NoRecordsYet Nothing)
            | otherwise -> signedAbout n (Supply.ProposeChange n) $ \p ->
                case Supply.producerPoll p of
                    Just _ -> "The members can vote on " <> n <> " now."
                    Nothing -> n <> " is " <> standing p <> "."
    VoteProducer n yes -> do
        opinions <- byOpinion <$> see a
        let ballot = if yes then Assent else Dissent
        if opinions
            then noted a (\seen -> (\i -> (i, Producers.VoteRecord i ballot)) <$> producerOf seen n) $ \seen k ->
                case k >>= Producers.knownChange of
                    Just _ -> openOr "You voted. The vote is still open." seen k
                    Nothing -> ["You voted, and the vote is over. See: reactivegas producer list"]
            else signedAbout n (Supply.VoteProducer n ballot) $ \p ->
                case Supply.producerPoll p of
                    Just _ -> "You voted. The vote is still open."
                    Nothing -> "You voted. " <> n <> " is " <> standing p <> "."
    WithdrawProducer n -> do
        opinions <- byOpinion <$> see a
        if opinions
            then noted a (\seen -> (\i -> (i, Producers.WithdrawRecord i)) <$> producerOf seen n) $ \_ _ ->
                ["Your proposal about " <> n <> " is withdrawn."]
            else signedAbout n (Supply.WithdrawProposal n) $ \_ ->
                "Your proposal about " <> n <> " is withdrawn."
  where
    openOr sentence seen k =
        sentence : concat [Listing.changeState (adminsRule seen) (listing h a seen) k' c | Just k' <- [k], Just c <- [Producers.knownChange k']]
    entryIn written = case T.breakOn "=" written of
        (heading, rest)
            | not (T.null (T.strip heading)) && not (T.null (T.strip (T.drop 1 rest))) ->
                pure (Producers.Entry (T.strip heading) (T.strip (T.drop 1 rest)))
        _ -> stop ("Write a line as HEADING=TEXT: " <> written)
    standing p = if Supply.producerListed p then "on the group's list" else "not on the group's list"
    -- what is said of the producer as the group has it after the signature
    signedAbout n event sentence = do
        (_, after) <- supplied a (const (pure event))
        for_ after $ \seen ->
            for_ (Supply.producerNamed n (Reading.supply (within seen))) $ \p -> do
                T.putStrLn (sentence p)
                for_ (Supply.producerPoll p) $ T.putStrLn . Listing.voteState (listing h a seen) p

inRequest :: Home -> Actor -> RequestCommand -> IO ()
inRequest h a = \case
    Requests -> see a >>= mapM_ T.putStrLn . Listing.requestList . listing h a
    MakeRequest n from offer words' quantities -> do
        _ <- supplied a $ \seen -> do
            producer <- producerOf seen from
            ls <- linesFor offer (Reading.supply (within seen)) quantities
            pure (Supply.AskFor n producer offer words' (Supply.Wish "" ls))
        T.putStrLn ("Your request " <> n <> " is made. Others join it with: reactivegas request join " <> Listing.quoted n <> " TEXT")
    JoinRequest n words' quantities -> do
        _ <- supplied a $ \seen -> do
            let supply = Reading.supply (within seen)
            ls <- linesFor (Supply.requestNamed n supply >>= Supply.requestOffer) supply quantities
            pure (Supply.JoinRequest n (Supply.Wish words' ls))
        T.putStrLn ("You joined the request " <> n <> ".")
    LeaveRequest n -> do
        _ <- supplied a (const (pure (Supply.LeaveRequest n)))
        T.putStrLn ("You left the request " <> n <> ".")
    TakeBackRequest n -> do
        _ <- supplied a (const (pure (Supply.TakeBackRequest n)))
        T.putStrLn ("The request " <> n <> " is taken back.")

inOffer :: Home -> Actor -> OfferCommand -> IO ()
inOffer h a = \case
    Offers -> see a >>= mapM_ T.putStrLn . Listing.offerList . listing h a
    ShowOffer n -> do
        seen <- see a
        case Supply.offerNamed n (Reading.supply (within seen)) of
            Nothing -> stop (refusedBy Supply.NoSuchOffer (Just "reactivegas offer list"))
            Just o -> do
                day <- today
                mapM_ T.putStrLn (Listing.offerShown (listing h a seen) day o)
    Options.AddOffer n producer path -> do
        Offered from until' note terms goods <- offeredIn path
        _ <- supplied a $ \seen -> do
            i <- producerOf seen producer
            pure (Supply.AddOffer n i from until' note terms goods)
        day <- today
        mapM_ T.putStrLn (Listing.daysOver day until')
        T.putStrLn ("The offer " <> n <> " is added. An admin opens a purchase by it with: reactivegas purchase open PURCHASE --from " <> Listing.quoted producer <> " --by " <> Listing.quoted n <> " --until DAY")
    CheckOffer path -> checkOffer path

-- | The offer written in a file, which the rules would take.
offeredIn :: FilePath -> IO Offered
offeredIn path = do
    there <- doesFileExist path
    unless there $ stop ("There is no file " <> T.pack path <> ".")
    written <- B.readFile path
    offered <- either (stop . unread) pure (either (Left . show) readOffered (decodeUtf8' written))
    case Listing.offeredWrong offered of
        [] -> pure offered
        wrong -> do
            day <- today
            mapM_ T.putStrLn (Listing.offeredShown day offered)
            stop (T.intercalate "\n" ("It cannot be added:" : map ("  " <>) wrong))
  where
    unread e = "This is not an offer as this program reads it: " <> T.pack e

checkOffer :: FilePath -> IO ()
checkOffer path = do
    offered <- offeredIn path
    day <- today
    mapM_ T.putStrLn (Listing.offeredShown day offered)
    T.putStrLn ("Nothing was signed. Add it with: reactivegas offer add NAME --from PRODUCER " <> Listing.quoted (T.pack path))

-- | The day it is where the person is, as an offer writes its days.
today :: IO Text
today = T.pack . showGregorian . localDay . zonedTimeToLocalTime <$> getZonedTime

saying :: Actor -> (Seen -> IO Supply.About) -> Text -> IO ()
saying a about words' = do
    _ <- supplied a (fmap (`Supply.Say` words') . about)
    T.putStrLn "You said it. Everybody in the group reads it, and it stays."

-- | The purchase opened last with this name, open or over.
lastNamed :: Text -> Seen -> IO Supply.About
lastNamed c seen = case Supply.timesOpened c (Reading.supply (within seen)) of
    0 -> stop ("No purchase was ever called " <> c <> ". See: reactivegas group show, or reactivegas purchase history")
    n -> pure (Supply.AboutPurchase c n)

{- | How the signer is reached is signed whole each time: one kind is put in, or
taken away, beside the others.
-}
inContact :: Home -> Actor -> ContactCommand -> IO ()
inContact h a = \case
    Contacts -> see a >>= mapM_ T.putStrLn . Listing.contactList . listing h a
    SetContact kind written -> do
        let value = T.strip written
        when (T.length value > largestContact || T.any isControl value) $
            stop ("A contact is one line of at most " <> T.pack (show largestContact) <> " letters.")
        reach $ \mine -> do
            when (length (others kind mine) >= mostContacts) $
                stop ("You can write at most " <> T.pack (show mostContacts) <> " contacts.")
            pure (others kind mine <> [Supply.Contact kind value])
        T.putStrLn (kind <> ": " <> value <> ". The members of the group read it now. If you change it, the old one stays in the group's history.")
    RemoveContact kind -> do
        reach $ \mine -> do
            when (length (others kind mine) == length mine) $
                stop ("You have no contact called " <> kind <> ". See: reactivegas contact list")
            pure (others kind mine)
        T.putStrLn (kind <> " is taken away. It stays in the group's history, where members can still find it.")
  where
    others kind = filter ((/= kind) . Supply.contactKind)
    reach change = supplied a $ \seen ->
        Supply.ReachMe <$> change (Supply.contactsOf (identity (held (me a))) (Reading.supply (within seen)))

holds :: Target -> Verdict -> Seen -> Bool
holds target verdict seen =
    any
        (\a -> authorizationTarget a == target && authorizationVerdict a == verdict)
        (Money.answers (money seen))

{- | Ask the group to vote on spending. Names of questions are never used
twice, so a number follows the ones already asked.
-}
asking :: Actor -> Text -> Target -> IO ()
asking a stem target = do
    _ <- event' a $ \seen -> do
        when (isJust (questionOn target seen)) $
            stop "The admins are already voting on this."
        -- said before it is asked; it may still be, for a donation to come
        case target of
            EqualShare v
                | total <- v * fromIntegral (length (Group.members (groupRoster (latest seen))))
                , total > Money.commonFund (money seen) ->
                    T.putStrLn ("That is " <> euros total <> " in all, and the common fund holds " <> euros (Money.commonFund (money seen)) <> ". Nothing is returned until the fund holds it.")
            _ -> pure ()
        (`AskBound` target) <$> freeQuestion stem seen
    T.putStrLn "The admins can vote now. Asking is not voting: your own vote counts too."

freeQuestion :: Text -> Seen -> IO Text
freeQuestion stem seen = case free of
    q : _ -> pure q
    [] -> stop "No name is left for this question."
  where
    used =
        map fst (openQuestions (votes (money seen)))
            <> map closureQuestionId (closed (votes (money seen)))
    free = [q | n <- [1 :: Int ..], let q = stem <> "-" <> T.pack (show n), q `notElem` used]

voting :: Actor -> Target -> Bool -> IO ()
voting a target = votingOn a (pure . questionOn target)

-- | The same, on the question found in the group as it is.
votingOn :: Actor -> (Seen -> IO (Maybe Text)) -> Bool -> IO ()
votingOn a find' yes = do
    asked <- newIORef Nothing
    let vote = \case
            Nothing -> stop "There is no open vote on this."
            Just q -> do
                writeIORef asked (Just q)
                pure (CastBallot q (if yes then Assent else Dissent))
    after <- event' a (find' >=> vote)
    voted <- readIORef asked
    -- what this vote said, not an answer held from an earlier one
    let said = do
            q <- voted
            seen <- after
            closureVerdict
                <$> find
                    ((== q) . closureQuestionId)
                    (closed (votes (money seen)))
    T.putStrLn $ case said of
        Just Positive -> "You voted, and the vote said yes."
        Just Negative -> "You voted, and the vote said no."
        _ -> "You voted. The vote is still open."

-- | Whoever asked for a vote takes it back, whatever was voted so far.
takingBack :: Actor -> Target -> IO ()
takingBack a target = takingBackOn a (pure . questionOn target)

takingBackOn :: Actor -> (Seen -> IO (Maybe Text)) -> IO ()
takingBackOn a find' = do
    _ <- event' a $ \seen ->
        find' seen >>= \case
            Nothing -> stop "There is no open vote on this."
            Just q -> do
                let asker = questionProposer <$> lookup q (openQuestions (votes (money seen)))
                when (asker /= Just (identity (held (me a)))) $
                    stop "Only the admin who asked for this vote can take it back."
                pure (RenounceQuestion q)
    T.putStrLn "The vote is taken back: it decides nothing. The admins can be asked again."

questionOn :: Target -> Seen -> Maybe Text
questionOn target seen =
    fst
        <$> find
            ((== Just target) . (`lookup` bindings (money seen)) . fst)
            (openQuestions (votes (money seen)))

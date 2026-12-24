{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Run
Description : Carrying out what the command line asks
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A command that changes something first rebuilds the group from its signed
histories, then signs the action on top of it and sends it. Whether the
action is allowed is decided by the rules on the server; a refusal is
shown as it comes.
-}
module Reactivegas.Run (
    run,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, bracket_, throwIO)
import Control.Monad (mfilter, unless, when, (>=>))
import Crypto.Random (getRandomBytes)
import Data.Aeson (decode, encode, object, (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.ByteString.Lazy qualified as LB
import Data.Foldable (for_)
import Data.List (find, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Text.Lazy.IO qualified as TL
import Data.Text.Normalize (NormalizationMode (NFKC), normalize)
import Data.Time.Clock.POSIX (getPOSIXTime)
import KelGroups.Group (
    Config (Config),
    Group (..),
    Payload (App, Genesis, Leave, Propose),
    actionAnchor,
    silentMembers,
    viewOf,
 )
import KelGroups.Group qualified as Group
import KelGroups.Replay (advanceTo)
import KelGroups.Vote.State (ClosureRecord (..), VoteState (..))
import KelGroups.Vote.Types (Ballot (..), Verdict (Negative, Positive))
import Keri.Event (eventDigest, eventPrefix)
import Keri.Kel qualified as Keri
import Reactivegas.Amount (showAmount)
import Reactivegas.Client
import Reactivegas.Founders (Founder (Founder), allow, disallow, founders, withFounders)
import Reactivegas.Home (Home (..), changeHome, createHome, homeFolder, readHome)
import Reactivegas.Home qualified as Home
import Reactivegas.Identity (holdsKey, holdsNext, inception, interaction, newSeed, rotation)
import Reactivegas.Json (encodeEvent, encodeMoney)
import Reactivegas.Locked (Kept (Kept, secrets), Opener (place), lock, open, opener, seal, signChange, unlock)
import Reactivegas.Locked qualified as Locked
import Reactivegas.Money (
    Authorization (..),
    Departure (..),
    Event (AcceptPledge, AskBound, CastBallot, ClosePurchase, CorrectPledge, DenyPermission, FailPurchase, GrantPermission, MakePledge, OpenPurchase, RefusePledge, ShareOut, TransferCash),
    Money (..),
    Pledge (..),
    Purchase (..),
    Target (..),
    departure,
 )
import Reactivegas.Money qualified as Money
import Reactivegas.Options (
    Command (..),
    FounderCommand (..),
    GroupCommand (ChangeRules, ChooseAdmin, Create, LeaveGroup, MakeAdmin, Show', UnmakeAdmin, Use),
    IdentityCommand (..),
    Majority (..),
    MoneyCommand,
    Options (Options),
    PurchaseCommand (Accept, Ask, Cancel, Change, Open, Pay, Refuse, Vote),
    Rules (..),
    ShareCommand (..),
 )
import Reactivegas.Options qualified as Options
import Reactivegas.Report (describe, report)
import Reactivegas.Rules (moneyRules)
import Reactivegas.Sentences (sentenceFor)
import Reactivegas.Serve (serve)
import System.Directory (doesFileExist, doesPathExist)
import System.IO (hFlush, hIsTerminalDevice, hSetEcho, stderr, stdin)

-- | A command that cannot be done, in a sentence.
newtype Stop = Stop Text

instance Show Stop where
    show (Stop t) = T.unpack t

instance Exception Stop

stop :: Text -> IO a
stop = throwIO . Stop

run :: Options -> IO ()
run (Options folder' command) = do
    folder <- homeFolder folder'
    case command of
        Serve port db web contact -> serve port db web contact
        InFounders db c -> inFounders db c
        Join address -> join folder address
        WhoAmI -> known folder >>= T.putStrLn . identity
        NewKey -> known folder >>= changeKey folder
        Name who name -> do
            h <- known folder
            others <- maybe (pure []) (fmap (Group.members . groupRoster . latest) . see h) (group h)
            -- A whole identifier can be named before its owner is in the group
            i <- if T.length who == 44 then pure who else resolve h others who
            keep folder $ \h' -> h'{names = Map.insert i name (names h')}
            T.putStrLn (name <> " is " <> i)
        InIdentity c -> inIdentity folder c
        InGroup c -> known folder >>= \h -> inGroup folder h c
        InMoney c -> known folder >>= (`inMoney` c)
        InPurchase c -> known folder >>= (`inPurchase` c)
        InShare c -> known folder >>= (`inShare` c)

inFounders :: FilePath -> FounderCommand -> IO ()
inFounders db c = do
    there <- doesFileExist db
    unless there $ stop ("There is no server file " <> T.pack db <> ".")
    withFounders db $ \fs -> case c of
        AllowFounder i -> do
            unless (T.length i == 44) $ stop "An identifier has 44 letters and numbers: ask for the whole of it."
            new <- allow fs i
            T.putStrLn $ i <> if new then " can create one group." else " was already allowed."
        DisallowFounder i -> do
            gone <- disallow fs i
            unless gone $ stop (i <> " has no unused permission.")
            T.putStrLn (i <> " can no longer create a group.")
        ListFounders ->
            founders fs >>= \case
                [] -> T.putStrLn "Nobody was allowed yet."
                some -> for_ some $ \(Founder i made) ->
                    T.putStrLn (i <> maybe "  can create a group" ("  created " <>) made)

known :: FilePath -> IO Home
known folder =
    readHome folder >>= \case
        Nothing ->
            stop "You have no identity here yet. Start with: reactivegas join --server URL"
        Just (Left e) ->
            stop ("The identity file in " <> T.pack folder <> " cannot be read: " <> T.pack e)
        Just (Right h) -> pure h

join :: FilePath -> Text -> IO ()
join folder address = do
    (seeds, event) <-
        readHome folder >>= \case
            Nothing -> do
                first <- newSeed
                second <- newSeed
                pure ([first, second], inception first second)
            -- A join that did not reach the server is finished by the next one
            Just (Right Home{seeds = [first, second], group = Nothing}) ->
                pure ([first, second], inception first second)
            Just _ ->
                stop ("There is already an identity in " <> T.pack folder <> ". Use another --home for a second one.")
    server <- connect address
    let prefix = eventPrefix (Keri.event event)
    -- Saved first: an identity the server knows is never lost here.
    new <-
        createHome
            folder
            Home
                { server = address
                , identity = prefix
                , seeds
                , group = Nothing
                , names = Map.singleton prefix "me"
                }
    unless new $ keep folder (\h -> h{server = address})
    believed (announce server event)
    T.putStrLn "Your identity is ready. Give this identifier to an admin, who can add you:"
    T.putStrLn prefix

-- | Change what is kept on this computer.
keep :: FilePath -> (Home -> Home) -> IO ()
keep folder change =
    changeHome folder change >>= \case
        Right _ -> pure ()
        Left e -> stop ("The identity file in " <> T.pack folder <> " cannot be changed: " <> T.pack e)

{- | Replace the key in use and the one after it. A lost device holds both:
the first rotation puts in use the one it has, only the second one a new one.
Nor does it hold the password of the copy on the server, which gets the new
keys: that is asked for each time, and kept nowhere.
-}
changeKey :: FilePath -> Home -> IO ()
changeKey folder h = do
    server <- connect (Home.server h)
    (first, second) <- (,) <$> newSeed <*> newSeed
    let rotate known' next = do
            kel <- believed (fetchHistory server (identity h))
            maybe wrongKeys pure (rotation (seeds known') next kel)
    _ <- rotate h first
    copied <- hasCopy <$> believed (copyState server (identity h))
    by <- if copied then Just <$> openerOfCopy server else pure Nothing
    -- Saved, here and in the copy, before they are announced: no interruption
    -- can lose them.
    keep folder $ \h' -> h'{seeds = seeds h' <> [first, second]}
    saved <- known folder
    for_ by $ \o -> putCopy saved o
    for_ [first, second] $ rotate saved >=> believed . announce server
    T.putStrLn "Your key was replaced. The old one signs nothing any more, on any device."
    T.putStrLn "A file saved before no longer works: write a new one with identity save."
    -- Another device may have put another copy in its place meanwhile
    whole <- case by of
        Just o ->
            either (const False) (maybe False (\k -> all (`elem` secrets k) [first, second]) . (>>= open o))
                <$> fetchCopy server (place o)
        -- or the first one
        Nothing -> either (const False) (not . hasCopy) <$> copyState server (identity h)
    unless whole $
        stop "But a copy on the server may not have the new key: another device changed it meanwhile, or the server did not answer. If you keep one there, leave it again with identity upload."
  where
    openerOfCopy server = do
        T.putStrLn "Your copy on the server gets the new key too."
        name <- askLine "Its name: "
        password <- askPassword "Its password: "
        by <- maybe wrongPassword pure (opener (normalize NFKC name) password)
        found <- believed (fetchCopy server (place by))
        when (isNothing found) $
            stop
                "There is no copy for this name and password, and your key was not replaced. Try again, or delete the copy first with identity delete-copy."
        pure by

wrongKeys :: IO a
wrongKeys =
    stop
        "Your key was replaced on another computer or browser. Bring the new one here with identity download, or identity load."

-- --------------------------------------------------------
-- The identity on other computers and browsers
-- --------------------------------------------------------

inIdentity :: FilePath -> IdentityCommand -> IO ()
inIdentity folder = \case
    Save file -> do
        h <- known folder
        there <- doesPathExist file
        when there $ stop (T.pack file <> " is already there.")
        password <- newPassword
        salt <- getRandomBytes 16
        nonce <- getRandomBytes 24
        locked <- maybe (stop "The identity could not be locked.") pure (lock salt nonce password (kept h))
        LB.writeFile file (encode locked)
        T.putStrLn ("Your identity is in " <> T.pack file <> ". Whoever has this file and the password signs as you.")
        T.putStrLn "Nobody can recover the password."
    Load address file -> do
        content <- LB.readFile file
        value <- maybe (stop (T.pack file <> " is not a locked identity.")) pure (decode content)
        password <- askPassword "Password: "
        k <- maybe wrongPassword pure (unlock password value)
        settle folder address k
    Upload name -> do
        h <- known folder
        password <- newPassword
        by <- maybe wrongPassword pure (opener (normalize NFKC name) password)
        putCopy h by
        T.putStrLn "A locked copy of your identity is on the server. Open it anywhere with this name and password."
        T.putStrLn "Nobody can recover the password."
    Download address name -> do
        server <- connect address
        password <- askPassword "Password: "
        by <- maybe wrongPassword pure (opener (normalize NFKC name) password)
        found <- believed (fetchCopy server (place by))
        sealed <- maybe (stop "There is no copy for this name and password.") pure found
        k <- maybe wrongPassword pure (open by sealed)
        settle folder address k
    DeleteCopy -> do
        h <- known folder
        server <- connect (Home.server h)
        there <- believed (copyState server (identity h))
        unless (hasCopy there) $ stop "You have no copy on the server."
        changeMyCopy h (changedAt there) "" Nothing >>= believed . pure
        T.putStrLn "The copy on the server is deleted. Your identity is still here."
  where
    newPassword = do
        one <- askPassword "Password (several words are better than one): "
        when (T.null one) $ stop "No password was given."
        two <- askPassword "The same again: "
        unless (one == two) $ stop "The two are different."
        pure one

kept :: Home -> Kept
kept Home{identity, seeds, names} = Kept{Locked.identity = identity, secrets = seeds, Locked.names = names}

-- | Use here an identity that was opened, beside what is already here of it.
settle :: FilePath -> Text -> Kept -> IO ()
settle folder address k = do
    server <- connect address
    kel <- believed (fetchHistory server (Locked.identity k))
    unless (holdsKey (secrets k) kel) $
        stop "This is from before your key was replaced, and no longer works. Open a newer file, or the copy on the server."
    new <-
        createHome
            folder
            Home
                { server = address
                , identity = Locked.identity k
                , seeds = secrets k
                , group = Nothing
                , names = Locked.names k
                }
    unless new $ do
        h <- known folder
        unless (identity h == Locked.identity k) $
            stop ("There is another identity in " <> T.pack folder <> ". Use another --home for this one.")
        keep folder $ \h' ->
            h'
                { server = address
                , seeds = nub (seeds h' <> secrets k)
                , names = names h' <> Locked.names k
                }
    T.putStrLn "Your identity is here:"
    T.putStrLn (Locked.identity k)
    unless (holdsNext (secrets k) kel) $
        T.putStrLn "It signs, but it was saved while your key was being replaced, and cannot replace it. If you have a newer file or copy, open that too."

{- | Leave a copy, or bring it up to date. What other devices put there, keys
and names, stays: if one of them changes it meanwhile, start again from that.
-}
putCopy :: Home -> Opener -> IO ()
putCopy h by = go (5 :: Int)
  where
    go tries = do
        server <- connect (Home.server h)
        before <- believed (copyState server (identity h))
        there <- believed (fetchCopy server (place by))
        let mine = mfilter ((== identity h) . Locked.identity) (there >>= open by)
            h' =
                h
                    { names = names h <> maybe Map.empty Locked.names mine
                    , seeds = nub (seeds h <> maybe [] secrets mine)
                    }
        nonce <- getRandomBytes 24
        sealed <- maybe (stop "The identity could not be locked.") pure (seal nonce by (kept h'))
        changeMyCopy h' (changedAt before) (place by) (Just sealed) >>= \case
            Left (Refused "olderChange" _) | tries > 1 -> go (tries - 1)
            r -> believed (pure r)

changeMyCopy :: Home -> Integer -> Text -> Maybe Text -> IO (Either Problem ())
changeMyCopy h after where' sealed = do
    server <- connect (Home.server h)
    kel <- believed (fetchHistory server (identity h))
    -- Later than the change before, also when that device's clock is ahead
    time <- max (after + 1) . floor . (* 1000) <$> getPOSIXTime
    change <-
        maybe wrongKeys pure . signChange (seeds h) kel $
            Locked.Change
                { Locked.changeIdentity = identity h
                , Locked.changeTime = time
                , Locked.changeAfter = after
                , Locked.changePlace = where'
                , Locked.changeCopy = sealed
                }
    changeCopy server change

wrongPassword :: IO a
wrongPassword = stop "This does not open: the password is another one, or the content is damaged."

askLine :: Text -> IO Text
askLine prompt = do
    typed <- hIsTerminalDevice stdin
    when typed $ T.hPutStr stderr prompt >> hFlush stderr
    T.hGetLine stdin

{- | A password, not shown while it is typed.
| The same letters can be typed in more than one way: the page and the
commands write them in one.
-}
askPassword :: Text -> IO Text
askPassword prompt = do
    typed <- hIsTerminalDevice stdin
    normalize NFKC
        <$> if typed
            then bracket_ (hSetEcho stdin False) (hSetEcho stdin True >> T.hPutStrLn stderr "") (askLine prompt)
            else askLine prompt

believed :: IO (Either Problem a) -> IO a
believed act =
    act >>= \case
        Right a -> pure a
        Left (Unreachable e) -> stop ("The server does not answer. " <> e)
        Left (Refused name detail) -> stop ("Refused: " <> sentenceFor name detail <> " (" <> name <> ")")
        Left (NotBelievable e) ->
            stop ("What the server shows does not hold together: " <> e)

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
    , recorded :: Text -> Bool
    -- ^ Whether an event, by its digest, is in the histories replayed
    }

now :: IO Integer
now = floor <$> getPOSIXTime

see :: Home -> Text -> IO Seen
see h gid = look h gid >>= believed . pure

look :: Home -> Text -> IO (Either Problem Seen)
look h gid = do
    server <- connect (Home.server h)
    clock <- now
    fmap (shown clock) <$> fetchGroup server gid
  where
    shown clock (kels, headDigest, state) =
        let time = max (Group.lastTime (fst state)) clock
            (latest, money) = advanceTo moneyRules time state
            recorded digest = any (holdsEvent digest) kels
         in Seen{latest, money, headDigest, gid, time, recorded}

seeInUse :: Home -> IO Seen
seeInUse h =
    maybe
        (stop "You are not in a group yet. Create one, or: reactivegas group use GROUP")
        (see h)
        (group h)

{- | Sign what the given function chooses on the group as it stands, and
send it. It is done when the histories, read again, hold it: the server's
answer alone is never reported. If somebody else signed in between, the
choice is made anew on the new group, a few times.

One command is recorded once at most. A new attempt is signed on a history
of one's own that does not hold the earlier ones, so it takes their place in
it: no history can hold both.
-}
sign :: Home -> (Seen -> IO Payload) -> IO Seen
sign h choose = snd <$> signed h choose

-- | The same, with the digest of what was signed.
signed :: Home -> (Seen -> IO Payload) -> IO (Text, Seen)
signed h choose = do
    (digest, _, there) <- signedOn h choose
    pure (digest, there)

-- | The same, with the group it was signed on: what it did is what it does there.
signedOn :: Home -> (Seen -> IO Payload) -> IO (Text, Seen, Seen)
signedOn h choose = go (5 :: Int) []
  where
    go n tried = do
        seen <- seeInUse h
        payload <- choose seen
        (digest, answer) <- send h (map fst tried) (time seen) (Just (gid seen, headDigest seen)) payload
        after <- confirmed h (gid seen) digest answer
        case after of
            -- An earlier attempt may be the one recorded
            Right there -> pure (digest, fromMaybe seen (lookup digest tried), there)
            Left (Refused name _)
                | name `elem` ["prevNotHead", "notTipSuccessor"], n > 1 -> go (n - 1) ((digest, seen) : tried)
            Left e -> believed (pure (Left e))

{- | The group after something was sent, if it is recorded there. A group that
cannot be read is asked for again, for about a second.
-}
confirmed :: Home -> Text -> Text -> Either Problem () -> IO (Either Problem Seen)
confirmed h gid digest answer = do
    after <- patient (4 :: Int)
    case (after, answer) of
        (Right seen, _) | recorded seen digest -> pure (Right seen)
        (Right _, Left e@(Refused _ _)) -> pure (Left e)
        (Left _, Left e@(Refused _ _)) -> do
            server <- connect (Home.server h)
            mine <- fetchHistory server (identity h)
            case mine of
                Right kel | not (holdsEvent digest kel) -> pure (Left e)
                _ -> unknown
        (Right _, _) ->
            stop "This is not in the group's history. Nothing happened, unless the server records it later: look with: reactivegas group show"
        (Left _, _) -> unknown
  where
    patient n =
        look h gid >>= \case
            Left (Unreachable _) | n > 1 -> again n
            Left (NotBelievable _) | n > 1 -> again n
            other -> pure other
    again n = threadDelay 300_000 *> patient (n - 1)
    unknown =
        stop "It is not known whether this was recorded. Before trying again, look with: reactivegas group show"

{- | Sign a payload and send it; the digest names what was signed. If one of
the earlier attempts is recorded after all, that one stands and nothing is
signed.
-}
send ::
    Home ->
    [Text] ->
    Integer ->
    Maybe (Text, Text) ->
    Payload ->
    IO (Text, Either Problem ())
send h tried time place payload = do
    server <- connect (Home.server h)
    kel <- believed (fetchHistory server (identity h))
    case find (`holdsEvent` kel) tried of
        Just digest -> pure (digest, Right ())
        Nothing -> do
            event <-
                maybe wrongKeys pure $
                    interaction (seeds h) (actionAnchor time place payload) kel
            (,) (eventDigest (Keri.event event)) <$> submit server event

-- | A name the user gave, or the first letters of an identifier.
resolve :: Home -> [Text] -> Text -> IO Text
resolve h candidates who =
    case Map.keys (Map.filter (== who) (names h)) of
        [i] -> pure i
        _ -> case filter (who `T.isPrefixOf`) candidates of
            [i] -> pure i
            [] -> stop ("Nobody here is called " <> who <> ".")
            _ -> stop (who <> " fits more than one member; write more letters.")

called :: Home -> Text -> Text
called h i = Map.findWithDefault (T.take 10 i) i (names h)

somebody :: Home -> Seen -> Text -> IO Text
somebody h seen = resolve h (Group.members (groupRoster (latest seen)))

-- --------------------------------------------------------
-- The group
-- --------------------------------------------------------

inGroup :: FilePath -> Home -> GroupCommand -> IO ()
inGroup folder h = \case
    Show' asJson -> do
        seen <- seeInUse h
        if asJson
            then TL.putStrLn (encodeToLazyText (asValue seen))
            else do
                T.putStrLn ("Group " <> gid seen <> "\n")
                mapM_ T.putStrLn $
                    report (called h) (time seen) (latest seen) (money seen)
    Create rules -> do
        time <- now
        -- A group is named by the event that creates it
        (gid, answer) <- send h [] time Nothing (Genesis (settings rules))
        _ <- believed (confirmed h gid gid answer)
        keep folder $ \h' -> h'{group = Just gid}
        T.putStrLn "The group exists and you are its admin. Its identifier, for those you add:"
        T.putStrLn gid
    Use gid -> do
        seen <- see h gid
        keep folder $ \h' -> h'{group = Just gid}
        T.putStrLn $
            if identity h `elem` Group.members (groupRoster (latest seen))
                then "You are a member of this group."
                else "You can read this group, but you are not a member yet."
    Options.Add who -> do
        -- Someone not in the group yet: only their whole identifier names them.
        let i = case Map.keys (Map.filter (== who) (names h)) of
                [known'] -> known'
                _ -> who
        _ <- sign h (const (pure (Group.Add i)))
        T.putStrLn (called h i <> " is a member.")
    Options.Remove who -> propose who Group.Remove
    MakeAdmin who -> propose who Group.Grant
    UnmakeAdmin who -> propose who Group.Revoke
    ChooseAdmin who -> propose who Group.Elect
    ChangeRules rules -> proposal (const (pure (Group.Configure (settings rules))))
    Options.Approve which -> do
        seen <- sign h $ \seen -> do
            p <- pick seen which
            pure (Group.Approve (Group.proposalId p))
        T.putStrLn "Approved."
        waiting seen
    Options.Present -> do
        seen <- sign h (const (pure Group.Present))
        T.putStrLn "You signed that you are taking part."
        waiting seen
    LeaveGroup -> do
        (_, on, _) <- signedOn h (const (pure Leave))
        keep folder $ \h' -> h'{group = Nothing}
        -- What this leaving did, whatever else was recorded around it
        let Departure account cash cancelled = departure (viewOf (latest on)) (identity h) (money on)
        T.putStrLn ("You left the group. " <> euros account <> " from your account went to the common fund.")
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
  where
    propose who make = proposal (\seen -> make <$> somebody h seen who)
    proposal make = do
        let ask seen = Propose <$> make seen
        (digest, seen) <- signed h ask
        -- With nobody else to approve, the proposer approves too.
        case find ((== digest) . Group.proposalId) (Group.proposals (latest seen)) of
            Just p
                | alone seen p -> do
                    after <- sign h (const (pure (Group.Approve (Group.proposalId p))))
                    T.putStrLn "Proposed and approved."
                    waiting after
            _ -> T.putStrLn "Proposed." >> waiting seen
    alone seen p = voters seen p == [identity h]
    voters seen p =
        filter
            (`notElem` silentMembers (latest seen))
            ( case Group.mutation p of
                Group.Elect _ -> Group.members (groupRoster (latest seen))
                _ -> Group.admins (groupRoster (latest seen))
            )
    pick seen which =
        case filter ((which `T.isPrefixOf`) . Group.proposalId) (Group.proposals (latest seen)) of
            [p] -> pure p
            [] -> stop ("There is no open proposal " <> which <> ".")
            _ -> stop (which <> " fits more than one proposal; write more letters.")
    waiting seen =
        case Group.proposals (latest seen) of
            [] -> pure ()
            some -> do
                T.putStrLn "Open proposals:"
                mapM_ (T.putStrLn . ("  " <>) . line) some
    line p =
        T.take 10 (Group.proposalId p) <> "  " <> describe (called h) (Group.mutation p)
    asValue seen =
        object
            [ "group" .= gid seen
            , "time" .= time seen
            , "members" .= Group.members (groupRoster (latest seen))
            , "admins" .= Group.admins (groupRoster (latest seen))
            , "silent" .= silentMembers (latest seen)
            , "money" .= encodeMoney (money seen)
            ]

settings :: Rules -> Config
settings Rules{majority, silence, wait} =
    Config
        { Group.silence = silence
        , Group.wait = wait
        , Group.threshold = case majority of
            MoreThan a b -> Group.MoreThan (fromInteger a) (fromInteger b)
            AtLeast a b -> Group.AtLeast (fromInteger a) (fromInteger b)
        }

-- --------------------------------------------------------
-- Money
-- --------------------------------------------------------

{- | An accepted pledge is changed by the buyer only: say that, rather than
let the rules answer that one is no admin.
-}
buyerOnly :: Home -> Seen -> Text -> Text -> IO ()
buyerOnly h seen p u =
    case find ((== p) . purchaseId) (purchases (money seen)) of
        Just c
            | referente c /= identity h
            , u `elem` map pledgeMember (accepted c) ->
                stop
                    ( (if u == identity h then "Your pledge" else "This pledge")
                        <> " is accepted: only "
                        <> called h (referente c)
                        <> " can change it."
                    )
        _ -> pure ()

-- | Sign one money event.
event' :: Home -> (Seen -> IO Event) -> IO Seen
event' h choose = sign h (fmap (App . encodeEvent) . choose)

euros :: Integer -> Text
euros = T.pack . showAmount

inMoney :: Home -> MoneyCommand -> IO ()
inMoney h c = do
    _ <- event' h $ \seen -> case c of
        Options.Deposit who v -> (`Money.Deposit` v) <$> somebody h seen who
        Options.Withdraw who v -> (`Money.Withdraw` v) <$> somebody h seen who
        Options.Collect who v -> (`TransferCash` v) <$> somebody h seen who
        Options.Donate v -> pure (Money.Donate v)
    T.putStrLn $ case c of
        Options.Deposit who v -> euros v <> " deposited by " <> who <> "."
        Options.Withdraw who v -> euros v <> " given back to " <> who <> "."
        Options.Collect who v -> euros v <> " collected from " <> who <> "."
        Options.Donate v -> euros v <> " added to the common fund."

inPurchase :: Home -> PurchaseCommand -> IO ()
inPurchase h = \case
    Open p -> do
        did (OpenPurchase p)
        T.putStrLn ("The purchase " <> p <> " is open for pledges.")
    Options.Pledge p v -> do
        did (MakePledge me p v)
        T.putStrLn (euros v <> " pledged to " <> p <> ".")
    Change p v who -> do
        _ <- event' h $ \seen -> do
            u <- maybe (pure me) (somebody h seen) who
            buyerOnly h seen p u
            pure (CorrectPledge u p v)
        T.putStrLn ("The pledge to " <> p <> " is now " <> euros v <> ".")
    Accept p who -> do
        _ <- event' h $ \seen -> (`AcceptPledge` p) <$> somebody h seen who
        T.putStrLn ("The pledge of " <> who <> " is accepted.")
    Refuse p who -> do
        _ <- event' h $ \seen -> (`RefusePledge` p) <$> somebody h seen who
        T.putStrLn ("The pledge of " <> who <> " is refused and returned.")
    Ask p -> asking h ("purchase-" <> p) (ClosePermission p)
    Vote p yes -> voting h (ClosePermission p) yes
    Pay p -> do
        _ <- step $ \seen ->
            if any (\c -> purchaseId c == p && permitted c) (purchases (money seen))
                then Nothing
                else Just (GrantPermission p)
        did (ClosePurchase p)
        T.putStrLn (p <> " is paid from your cash.")
    Cancel p -> do
        _ <- event' h $ \seen ->
            pure $
                if holds (ClosePermission p) Negative seen
                    then DenyPermission p
                    else FailPurchase p
        T.putStrLn (p <> " is cancelled and every pledge returned.")
  where
    me = identity h
    did e = () <$ event' h (const (pure e))
    step choose = do
        seen <- seeInUse h
        traverse did (choose seen)

inShare :: Home -> ShareCommand -> IO ()
inShare h = \case
    AskShare v -> asking h ("share-" <> euros v) (EqualShare v)
    VoteShare v yes -> voting h (EqualShare v) yes
    PayShare v -> do
        _ <- event' h (const (pure (ShareOut v)))
        T.putStrLn (euros v <> " returned to every member.")

holds :: Target -> Verdict -> Seen -> Bool
holds target verdict seen =
    any
        (\a -> authorizationTarget a == target && authorizationVerdict a == verdict)
        (authorizations (money seen))

{- | Ask the group to vote on spending. Names of questions are never used
twice, so a number follows the ones already asked.
-}
asking :: Home -> Text -> Target -> IO ()
asking h stem target = do
    _ <- event' h $ \seen -> do
        when (isJust (questionOn target seen)) $
            stop "The admins are already voting on this."
        let used =
                map fst (openQuestions (votes (money seen)))
                    <> map closureQuestionId (closed (votes (money seen)))
            free = [q | n <- [1 :: Int ..], let q = stem <> "-" <> T.pack (show n), q `notElem` used]
        case free of
            q : _ -> pure (AskBound q target)
            [] -> stop "No name is left for this question."
    T.putStrLn "The admins can vote now. Asking is not voting: your own vote counts too."

voting :: Home -> Target -> Bool -> IO ()
voting h target yes = do
    seen <- event' h $ \seen -> case questionOn target seen of
        Nothing -> stop "There is no open vote on this."
        Just q -> pure (CastBallot q (if yes then Assent else Dissent))
    T.putStrLn $
        if holds target Positive seen
            then "You voted, and the vote said yes."
            else
                if holds target Negative seen
                    then "You voted, and the vote said no."
                    else "You voted. The vote is still open."

questionOn :: Target -> Seen -> Maybe Text
questionOn target seen =
    fst
        <$> find
            ((== Just target) . (`lookup` bindings (money seen)) . fst)
            (openQuestions (votes (money seen)))

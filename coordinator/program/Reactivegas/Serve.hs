{- |
Module      : Reactivegas.Serve
Description : The server of a group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The kelgroups server with the money rules: it hosts the members' signed
histories, admits an action only if the group and the money rules allow
it, answers a group only to its members, and serves the web page.
-}
module Reactivegas.Serve (
    serve,
) where

import Control.Exception (bracket, catch, handle, throwIO)
import Control.Monad (mfilter, when)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import KelGroups.Access (defaultLimits, newAccess)
import KelGroups.Kel.Store (Opening (..), closeMemberKels, openMemberKels, personNow, withRules)
import KelGroups.Reading (nothingInClear)
import KelGroups.Server (kelApp)
import Keri.Event (eventPrefix)
import Keri.Kel (SignedEvent (event))
import Network.Wai (FilePart (FilePart), Middleware, mapResponseHeaders, pathInfo, requestMethod)
import Network.Wai.Application.Static (defaultFileServerSettings, ssListing, ssMaxAge, staticApp)
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Internal (Response (ResponseFile))
import Network.Wai.Middleware.Gzip (GzipFiles (GzipIgnore, GzipPreCompressed), defaultGzipSettings, gzip, gzipFiles)
import Reactivegas.Alerts (withAlerts)
import Reactivegas.Buying (judgeOf)
import Reactivegas.Copies (withCopies)
import Reactivegas.Founders (isOpen, onlyFounders, openDoor, ownerSays, withFounders)
import Reactivegas.Help (builtAs)
import Reactivegas.Limits (aDay, allowance, largest, noneWritten, upTo)
import Reactivegas.Proof (sayWhy)
import Reactivegas.Reads (onlyWhoReads)
import Reactivegas.Request (largestStep)
import System.Directory (doesFileExist, getFileSize, makeAbsolute)
import System.Environment (getExecutablePath)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.IO.Error (ioeGetErrorString)
import WaiAppStatic.Types (MaxAge (NoCache), ssUseHash)

{- | Serve the groups of one file. A member signs the name they reach the
server under, and only these names are taken: the ones given, or else the
loopback names of the port.
-}
serve :: Int -> Maybe String -> FilePath -> Maybe FilePath -> Maybe Text -> Maybe Text -> Bool -> [Text] -> IO ()
serve port listen db web contact written check given = do
    when (maybe False ((< 6) . T.length) pin) $
        die "The PIN is too short: give at least 6 letters or numbers (--owner-pin)."
    when (isJust pin && isNothing contact) $
        die "A PIN is for saying who can create a group, and without --ask-at anybody can: give --ask-at too."
    program <- getExecutablePath
    -- Read at once by who keeps the server running
    hSetBuffering stdout LineBuffering
    path <- makeAbsolute db
    new <- not <$> doesFileExist db
    listening <- newIORef False
    let page = fromMaybe (takeDirectory (takeDirectory program) </> "share/reactivegas/web") web
        clock = floor <$> getPOSIXTime
        milliseconds = floor . (* 1000) <$> getPOSIXTime
        names = if null given then loopback else map T.toLower given
        -- A copy of a group is measured where it is let in
        small app req
            | requestMethod req == "POST" && pathInfo req == ["groups"] = app req
            | pathInfo req == ["kel"] = upTo largestStep app req
            | otherwise = upTo largest app req
        -- A browser and the commands leave port 80 out
        loopback =
            [ name
            | host <- ["localhost", "127.0.0.1", "[::1]"]
            , name <- (host <> ":" <> T.pack (show port)) : [host | port == 80]
            ]
        at = case listen of
            Nothing -> ""
            Just address -> " of " <> address <> if address `elem` everywhere then "" else " only"
        everywhere = ["0.0.0.0", "::", "*", "*4", "*6"]
        settings open =
            maybe id (Warp.setHost . fromString) listen
                . Warp.setPort port
                . flip Warp.setBeforeMainLoop Warp.defaultSettings
                $ do
                    writeIORef listening True
                    putStrLn ("Listening on port " <> show port <> at <> ", keeping the group in " <> path)
                    when new $
                        putStrLn "This file is new: the server starts with no group. If there should be some, stop it and give --data the file that holds them."
                    putStrLn ("Members reach it as " <> T.unpack (T.intercalate ", " names))
                    when open $
                        putStrLn "To manage it from its page, open its address with /#owner at the end and write the PIN."
                    when (isJust pin && not open) $
                        putStrLn "This PIN was used already: it opens nothing. To take over again, give another one."
        cannotListen e = do
            already <- readIORef listening
            when already $ throwIO e
            die $
                "Cannot listen on "
                    <> fromMaybe "this computer" listen
                    <> ", port "
                    <> show port
                    <> ": "
                    <> ioeGetErrorString e
    access <- newAccess defaultLimits (`elem` names) clock
    bracket (withRules (isJust . judgeOf) <$> openMemberKels opening nothingInClear clock db `catch` notRead) closeMemberKels $ \kels ->
        withFounders db $ \allowed -> withCopies db milliseconds access kels $ \copies -> withAlerts db milliseconds names access kels $ \alerts -> do
            asked <- onlyFounders contact allowed kels
            door <- openDoor allowed pin
            open <- isOpen door
            sofar <- noneWritten
            let today = aDay milliseconds (\isAction signed -> (\now -> allowance now isAction signed) <$> personNow kels (eventPrefix (event signed))) sofar
            handle cannotListen . Warp.runSettings (settings open) . alone . small . onlyWhoReads . copies . alerts . ownerSays milliseconds names contact door allowed . asked . today . sayWhy kels $
                kelApp access kels (Just (whole (packed (staticApp (pageFiles page)))))
  where
    -- What another program kept beside the histories is made again from them, and
    -- of one built by hand nobody can say which it is
    opening = case builtAs of
        Just program | not check -> GoingOn (T.pack program)
        _ -> Checking (foldMap T.pack builtAs)
    -- No other page draws this one inside itself, to lead somebody to press
    -- its buttons unseen. Nothing is said of scripts: a browser of some years
    -- ago knows no way to be allowed WebAssembly alone, and would stop the page
    alone :: Middleware
    alone app req respond = app req (respond . mapResponseHeaders (headers <>))
    headers =
        [ ("Content-Security-Policy", "frame-ancestors 'none'; object-src 'none'; base-uri 'none'")
        , ("X-Frame-Options", "DENY")
        , ("X-Content-Type-Options", "nosniff")
        ]
    -- A setting left empty is no PIN
    pin = mfilter (not . T.null) (T.strip <$> written)
    -- The files of the page that were built with a compressed one beside them
    -- are sent as that: they are what takes long on a phone. What the server
    -- says of a group is sent as it is
    packed = gzip defaultGzipSettings{gzipFiles = GzipPreCompressed GzipIgnore}
    -- A browser left with half of a file asks for the rest of it. The plain and
    -- the packed file go by one name, and a half of each is no file: it would
    -- never have the page. Each file is sent from its beginning
    whole :: Middleware
    whole app req respond = app req $ \case
        ResponseFile s hs file Nothing -> do
            size <- toInteger <$> getFileSize file
            respond (ResponseFile s hs file (Just (FilePart 0 size size)))
        r -> respond r
    -- A browser asks each time whether its copy of the page still holds,
    -- and what says so is the content: every build dates its files alike
    pageFiles page =
        (defaultFileServerSettings page)
            { ssListing = Nothing
            , ssUseHash = True
            , ssMaxAge = NoCache
            }
    -- Said for whoever starts the server; anything else is as it was
    notRead e
        | "refuses to open" `isInfixOf` show e =
            die $
                db <> " is not read by this version: an older one made it, or it is damaged. Start with a new file (--data), or go on with the version that made it. (" <> ioeGetErrorString e <> ")"
        | otherwise = throwIO (e :: IOError)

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

import Control.Exception (bracket)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import KelGroups.Access (defaultLimits, newAccess)
import KelGroups.Kel.Store (closeMemberKels, openMemberKels)
import KelGroups.Server (kelApp)
import Network.Wai.Application.Static (defaultFileServerSettings, ssListing, staticApp)
import Network.Wai.Handler.Warp qualified as Warp
import Reactivegas.Copies (withCopies)
import Reactivegas.Founders (onlyFounders, withFounders)
import Reactivegas.Limits (upTo)
import Reactivegas.Rules (moneyRules)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stdout)

{- | Serve the groups of one file. A member signs the name they reach the
server under, and only these names are taken: the ones given, or else the
loopback names of the port.
-}
serve :: Int -> FilePath -> Maybe FilePath -> Maybe Text -> [Text] -> IO ()
serve port db web contact given = do
    program <- getExecutablePath
    let page = fromMaybe (takeDirectory (takeDirectory program) </> "share/reactivegas/web") web
        clock = floor <$> getPOSIXTime
        names = if null given then loopback else map T.toLower given
        -- A browser and the commands leave port 80 out
        loopback =
            [ name
            | host <- ["localhost", "127.0.0.1", "[::1]"]
            , name <- (host <> ":" <> T.pack (show port)) : [host | port == 80]
            ]
        settings =
            Warp.setPort port . flip Warp.setBeforeMainLoop Warp.defaultSettings $ do
                putStrLn ("Listening on port " <> show port <> ", keeping the group in " <> db)
                putStrLn ("Members reach it as " <> T.unpack (T.intercalate ", " names))
                hFlush stdout
    access <- newAccess defaultLimits (`elem` names) clock
    bracket (openMemberKels moneyRules clock db) closeMemberKels $ \kels ->
        withFounders db $ \allowed -> withCopies db (floor . (* 1000) <$> getPOSIXTime) access kels $ \copies -> do
            asked <- onlyFounders contact allowed kels
            Warp.runSettings settings . upTo largest . copies . asked $
                kelApp access kels (Just (staticApp (defaultFileServerSettings page){ssListing = Nothing}))

{- | A signed action is about one kilobyte. This leaves room for long names
and many keys.
-}
largest :: Int
largest = 65536

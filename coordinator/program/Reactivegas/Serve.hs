{- |
Module      : Reactivegas.Serve
Description : The server of a group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The kelgroups server with the money rules: it hosts the members' signed
histories, admits an action only if the group and the money rules allow
it, and serves the web page.
-}
module Reactivegas.Serve
    ( serve
    ) where

import Control.Exception (bracket)
import Data.Maybe (fromMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import KelGroups.Kel.Store (closeMemberKels, openMemberKels)
import KelGroups.Server (kelApp)
import Network.Wai.Application.Static (defaultWebAppSettings, ssAddTrailingSlash, staticApp)
import Network.Wai.Handler.Warp qualified as Warp
import Reactivegas.Rules (moneyRules)
import System.Environment (getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stdout)

serve :: Int -> FilePath -> Maybe FilePath -> IO ()
serve port db web = do
    program <- getExecutablePath
    let page = fromMaybe (takeDirectory (takeDirectory program) </> "share/reactivegas/web") web
        clock = floor <$> getPOSIXTime
        settings =
            Warp.setPort port . flip Warp.setBeforeMainLoop Warp.defaultSettings $ do
                putStrLn ("Listening on port " <> show port <> ", keeping the group in " <> db)
                hFlush stdout
    bracket (openMemberKels moneyRules clock db) closeMemberKels $ \kels ->
        Warp.runSettings settings $
            kelApp kels (Just (staticApp (defaultWebAppSettings page){ssAddTrailingSlash = True}))

{- |
Module      : Reactivegas.Serve
Description : The server of a group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The kelgroups server with the money rules: it hosts the members' signed
histories, admits an action only if the group and the money rules allow
it, and serves the web page.
-}
module Reactivegas.Serve (
    serve,
) where

import Control.Exception (bracket)
import Data.Aeson (encode, object, (.=))
import Data.ByteString qualified as B
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import KelGroups.Kel.Store (closeMemberKels, openMemberKels)
import KelGroups.Server (kelApp)
import Network.HTTP.Types (hContentType, status413)
import Network.Wai
import Network.Wai.Application.Static (defaultFileServerSettings, ssListing, staticApp)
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
        Warp.runSettings settings . upTo largest $
            kelApp kels (Just (staticApp (defaultFileServerSettings page){ssListing = Nothing}))

{- | A signed action is about one kilobyte. This leaves room for long names
and many keys.
-}
largest :: Int
largest = 65536

{- | Refuse a request whose body is larger than this many bytes, without
reading past them.
-}
upTo :: Int -> Middleware
upTo most app req respond = case requestBodyLength req of
    KnownLength n
        | n > fromIntegral most -> tooLarge
        | otherwise -> app req respond
    ChunkedBody -> collect 0 [] >>= maybe tooLarge replay
  where
    collect size chunks = do
        chunk <- getRequestBodyChunk req
        let size' = size + B.length chunk
        if B.null chunk
            then pure (Just (reverse chunks))
            else if size' > most then pure Nothing else collect size' (chunk : chunks)
    replay chunks = do
        left <- newIORef chunks
        let next = atomicModifyIORef' left $ \case
                [] -> ([], B.empty)
                c : cs -> (cs, c)
        app (setRequestBodyChunks next req) respond
    tooLarge =
        respond . responseLBS status413 [(hContentType, "application/json")] . encode $
            object
                [ "error" .= ("tooLarge" :: Text)
                , "detail" .= ("A request can be of " <> T.pack (show most) <> " bytes at most.")
                ]

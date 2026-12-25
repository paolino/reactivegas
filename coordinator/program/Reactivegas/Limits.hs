{- |
Module      : Reactivegas.Limits
Description : What a server reads from a stranger
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Limits (
    upTo,
    largest,
    largestStep,
    largestCopy,
    replay,
    refusal,
) where

import Data.Aeson (encode, object, (.=))
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Network.HTTP.Types (Status, hContentType, status413)
import Network.Wai
import Reactivegas.Sentences (Own (TooLarge), ownName)

{- | A signed action is about one kilobyte. The one that brings a new key to the
group has a copy of it for each member, of less than 250 bytes: this is a
thousand members.
-}
largest :: Int
largest = 262144

{- | One step of an identity is less than one kilobyte. A stranger may post
them, and each key in one is tried when that identity signs in: this has room
for some eighty.
-}
largestStep :: Int
largestStep = 8192

-- | A whole group: tens of thousands of actions.
largestCopy :: Int
largestCopy = 67108864

{- | Refuse a request whose body is larger than this many bytes: unread when it
says its length, otherwise as soon as it has gone past them.
-}
upTo :: Int -> Middleware
upTo most app req respond = case requestBodyLength req of
    KnownLength n
        | n > fromIntegral most -> tooLarge
        | otherwise -> app req respond
    ChunkedBody ->
        collect 0 [] >>= \case
            Nothing -> tooLarge
            Just body -> replay body req >>= (`app` respond)
  where
    collect size chunks = do
        chunk <- getRequestBodyChunk req
        let size' = size + B.length chunk
        if B.null chunk
            then pure (Just (map LB.fromStrict (reverse chunks)))
            else if size' > most then pure Nothing else collect size' (chunk : chunks)
    tooLarge =
        respond $
            refusal status413 TooLarge ("A request can be of " <> T.pack (show most) <> " bytes at most.")

-- | The same request, with a body that was already read.
replay :: [LB.ByteString] -> Request -> IO Request
replay body req = do
    left <- newIORef (concatMap LB.toChunks body)
    pure . (`setRequestBodyChunks` req) . atomicModifyIORef' left $ \case
        [] -> ([], B.empty)
        c : cs -> (cs, c)

-- | A stable name and a sentence, as every refusal of the server.
refusal :: Status -> Own -> Text -> Response
refusal status own detail =
    responseLBS status [(hContentType, "application/json")] . encode $
        object ["error" .= ownName own, "detail" .= detail]

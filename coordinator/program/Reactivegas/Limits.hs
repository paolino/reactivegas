{- |
Module      : Reactivegas.Limits
Description : What a server reads from a stranger
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Limits (
    upTo,
    largest,
    largestCopy,
    fitsACopy,
    passOver,
    replay,
    refusal,
    refused,
    skew,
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

-- | A whole group: tens of thousands of actions.
largestCopy :: Int
largestCopy = 67108864

{- | Whether a body has no more parts than a copy of this size can have. In a
copy there is one for each hundred bytes; read into a tree, each takes about two
hundred, so a body of nothing but parts would take a hundred times its size.
-}
fitsACopy :: LB.ByteString -> Bool
fitsACopy body = sum (map (`LB.count` body) [44, 91, 123]) <= 1500000 -- , [ {

-- | How far a clock may be from the server's, in milliseconds.
skew :: Integer
skew = 300000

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

{- | Let a body of up to this many bytes go by and keep nothing of it. Who is
answered while they are still sending may see the connection close, not the answer.
-}
passOver :: Int -> Request -> IO ()
passOver most req = go 0
  where
    go size = do
        chunk <- getRequestBodyChunk req
        let size' = size + B.length chunk
        if B.null chunk || size' > most then pure () else go size'

-- | The same request, with a body that was already read.
replay :: [LB.ByteString] -> Request -> IO Request
replay body req = do
    left <- newIORef (concatMap LB.toChunks body)
    pure . (`setRequestBodyChunks` req) . atomicModifyIORef' left $ \case
        [] -> ([], B.empty)
        c : cs -> (cs, c)

-- | A stable name and a sentence, as every refusal of the server.
refusal :: Status -> Own -> Text -> Response
refusal status own = refused status (ownName own)

-- | A refusal by the stable name it has in kelgroups.
refused :: Status -> Text -> Text -> Response
refused status name detail =
    responseLBS status [(hContentType, "application/json")] . encode $
        object ["error" .= name, "detail" .= detail]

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
    Written,
    noneWritten,
    aDay,
    replay,
    refusal,
    refused,
    skew,
) where

import Control.Monad (mfilter, when)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Kel.Codec (decodeSignedEvent)
import Keri.Event (eventPrefix)
import Keri.Kel (SignedEvent (..))
import Network.HTTP.Types (Status, hContentType, status200, status409, status413)
import Network.Wai
import Reactivegas.Sentences (Own (TooLarge, WroteTooMuch), ownName)

{- | A signed action is about one kilobyte. The one that brings a new key to the
group has a copy of it for each member, of less than 250 bytes: this is a
thousand members.
-}
largest :: Int
largest = 262144

-- | A whole group: tens of thousands of actions.
largestCopy :: Int
largestCopy = 67108864

{- | Whether a body has no more parts than a copy of this size can have, and no
number of a great many digits. The densest action of a copy, a sign of presence,
has twenty parts in nine hundred bytes, one for each 45: 64 MB of those are
1.48 million, and an action made any shorter needs this raised. Read into a
tree each part takes about two hundred bytes, so a body of nothing but parts
would take a hundred times its size; and a number of millions of digits takes a
minute to read.
-}
fitsACopy :: LB.ByteString -> Bool
fitsACopy body = sum (map (`LB.count` body) [44, 91, 123]) <= 1500000 && noLongNumber body -- , [ {
  where
    noLongNumber = (<= (1000 :: Int)) . longest . LB.foldl' digit (Run 0 0)
    digit (Run most now) c
        | c >= 48 && c <= 57 = let next = now + 1 in Run (max most next) next
        | otherwise = Run most 0

-- | The longest run of digits so far, and the present one.
data Run = Run {longest :: !Int, _present :: !Int}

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

{- | What each person had recorded today: when their day began, in
milliseconds, and how many bytes since.
-}
newtype Written = Written (IORef (Map Text (Integer, Integer)))

noneWritten :: IO Written
noneWritten = Written <$> newIORef Map.empty

{- | What the server records for one person in a day, in bytes: some two
thousand actions. Nothing can be taken out of a history, and what is locked
the server cannot judge; without this, one person could in a minute make a
group too large to be moved ('largestCopy'). With it they need a month, and
the group sees them. Only what was recorded counts, and only of who takes
part in a group: whoever does not has little room already.
-}
dailyAmount :: Integer
dailyAmount = 2000000

aDay :: IO Integer -> (Text -> IO Bool) -> Written -> Middleware
aDay clock takesPart (Written written) app req respond
    | requestMethod req /= "POST" || pathInfo req `notElem` [["actions"], ["kel"]] = app req respond
    | otherwise = do
        body <- strictRequestBody req
        again <- replay [body] req
        case eitherDecode body >>= decodeSignedEvent of
            Left _ -> app again respond
            Right signed -> do
                let who = eventPrefix (event signed)
                now <- clock
                sofar <- maybe 0 snd . mfilter (within now) . Map.lookup who <$> readIORef written
                if sofar >= dailyAmount
                    then respond (refusal status409 WroteTooMuch "This server records no more of this person today.")
                    else app again $ \answer -> do
                        when (responseStatus answer == status200) $ do
                            counts <- if pathInfo req == ["actions"] then pure True else takesPart who
                            when counts . atomicModifyIORef' written $ \all_ ->
                                (Map.insertWith add who (now, fromIntegral (LB.length body)) (Map.filter (within now) all_), ())
                        respond answer
  where
    within now (began, _) = now - began < 86400000
    add (_, more) (began, before) = (began, before + more)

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

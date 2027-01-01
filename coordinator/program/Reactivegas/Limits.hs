{-# LANGUAGE TupleSections #-}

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
    allowance,
    neverActed,
    identityNow,
    aDay,
    replay,
    refusal,
    refused,
    skew,
) where

import Control.Monad (mfilter, when)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Either (rights)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Group (Hosted (..), admins, decodeAction, members, roster)
import KelGroups.Kel (MemberKel, kelEvents, lastSn, standsFrom)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Kel.Store (MemberKels, personNow)
import Keri.Event (eventPrefix, eventSequenceNumber)
import Keri.Kel (SignedEvent (..))
import Network.HTTP.Types (Status, hContentType, status200, status409, status413)
import Network.Wai
import Reactivegas.Sentences (Own (TooLarge, WroteTooMuch), ownName)

{- | A signed action is about one kilobyte. The one that brings a new key to the
group has a copy of it for each member, of some 1700 bytes: this is a hundred
and fifty members.
-}
largest :: Int
largest = 262144

-- | A whole group: tens of thousands of actions.
largestCopy :: Int
largestCopy = 67108864

{- | Whether a body can be a copy of a group: no more parts than one of this
size has, and no longer number than kelgroups reads. Read into a tree each part
takes about two hundred bytes, so a body of nothing but parts would take a
hundred times its size; and a number of millions of digits takes a minute to
read. What is inside a text, as the content of an action is, was written by a
member and is judged alone: nothing the server records of anybody may keep their
group from being copied.
-}
fitsACopy :: LB.ByteString -> Bool
fitsACopy body =
    outside shape <= largestCopy `div` eachPart
        && digits shape <= 4300
        && inText shape <= largest
        && digitsInText shape <= largest
  where
    shape = shapeOf body

{- | How many bytes there are for each part of a copy, at least. What is
recorded with more parts than this counts as larger ('aDay').
-}
eachPart :: Int
eachPart = 45

{- | The parts of a body and the longest run of digits, outside its texts; and
of its texts, the most parts and digits in one.
-}
data Shape = Shape {outside :: Int, digits :: Int, inText :: Int, digitsInText :: Int}

shapeOf :: LB.ByteString -> Shape
shapeOf = done . LB.foldl' step (Reading (Shape 0 0 0 0) 0 0 0)
  where
    done (Reading shape _ _ _) = shape
    -- where it is (0 outside, 1 in a text, 2 after a backslash there), the
    -- digits just before, and the parts of this text
    step (Reading shape place run parts) c = case place :: Int of
        0
            | c == 34 -> Reading shape 1 0 0
            | digit -> Reading shape{digits = max (digits shape) (run + 1)} 0 (run + 1) 0
            | part -> Reading shape{outside = outside shape + 1} 0 0 0
            | otherwise -> Reading shape 0 0 0
        1
            | c == 34 -> Reading shape 0 0 0
            | c == 92 -> Reading shape 2 0 parts
            | digit -> Reading shape{digitsInText = max (digitsInText shape) (run + 1)} 1 (run + 1) parts
            | part -> Reading shape{inText = max (inText shape) (parts + 1)} 1 0 (parts + 1)
            | otherwise -> Reading shape 1 0 parts
        _ -> Reading shape 1 0 parts
      where
        digit = c >= 48 && c <= 57
        part = c == 44 || c == 91 || c == 123 -- , [ {

data Reading = Reading Shape Int Int Int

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

{- | What the server records for one person in a day, in bytes. Nothing can be
taken out of a history, and what is locked the server cannot judge; without
this, one person could in a minute make a group too large to be moved
('largestCopy').

A member has some two thousand actions a day, and would need a month. Who
administers a group has ten times that: each person they add gets a copy of the
key for every member, and a group of a hundred and fifty is made in an evening.

A stranger has none that is counted: they have little room already. Nor has
what is in the history already: whoever read it can send it again, and it is not
recorded twice.
-}
allowance :: Hosted -> Bool -> SignedEvent -> Maybe Integer
allowance Hosted{hostedKels, hostedChains} isAction signed
    | already = Nothing
    | who `elem` concatMap admins rosters = Just 20000000
    | isAction || acted || who `elem` concatMap members rosters = Just 2000000
    | otherwise = Nothing
  where
    who = eventPrefix (event signed)
    kel = Map.lookup who hostedKels
    rosters = map roster (Map.elems hostedChains)
    already = maybe False ((>= eventSequenceNumber (event signed)) . lastSn) kel
    acted = maybe False (not . neverActed) kel

{- | Whether a member signed nothing in a group. Who did has a history that goes
on from there.
-}
neverActed :: MemberKel -> Bool
neverActed kel = isNothing (standsFrom kel) && null (rights (map decodeAction (kelEvents kel)))

-- | An identity as it stands now, without its history.
identityNow :: MemberKels s -> Text -> IO (Maybe MemberKel)
identityNow kels who = Map.lookup who . hostedKels <$> personNow kels who

aDay :: IO Integer -> (Bool -> SignedEvent -> IO (Maybe Integer)) -> Written -> Middleware
aDay clock most (Written written) app req respond
    | requestMethod req /= "POST" || pathInfo req `notElem` [["actions"], ["kel"]] = app req respond
    | otherwise = do
        body <- strictRequestBody req
        again <- replay [body] req
        let counted signed = fmap (signed,) <$> most (pathInfo req == ["actions"]) signed
        either (const (pure Nothing)) counted (eitherDecode body >>= decodeSignedEvent) >>= \case
            Nothing -> app again respond
            Just (signed, amount) -> do
                let who = eventPrefix (event signed)
                    -- as a copy has it, however it was written when sent
                    kept = encodingToLazyByteString (encodeSignedEvent signed)
                    size = fromIntegral (max (fromIntegral (LB.length kept)) (eachPart * outside (shapeOf kept)))
                now <- clock
                sofar <- maybe 0 snd . mfilter (within now) . Map.lookup who <$> readIORef written
                if sofar >= amount
                    then respond (refusal status409 WroteTooMuch "This server records no more of this person today.")
                    else app again $ \answer -> do
                        when (responseStatus answer == status200) $
                            atomicModifyIORef' written $ \all_ ->
                                (Map.insertWith add who (now, size) (Map.filter (within now) all_), ())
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

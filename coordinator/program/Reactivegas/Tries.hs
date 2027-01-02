{- |
Module      : Reactivegas.Tries
Description : How often names and passwords can be tried through a server
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Who asks for the copy of an identity with a name and a password that open none
has guessed wrong. From one address that can be done 'most' times in an hour;
then nothing is said to it of any copy, not even with the right password, or the
tries would go on. Leaving a first copy is not counted: a whole group can do it
from one house.

What is counted is lost when the server stops.
-}
module Reactivegas.Tries (
    Tries,
    noTries,
    most,
    spent,
    spentOf,
    wrong,
    addressOf,
) where

import Data.ByteString.Char8 qualified as B
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.IP (AddrRange, IP (..), IPv4, IPv6, addr, fromSockAddr, isMatchedTo, makeAddrRange, toIPv4)
import Data.IP qualified as IP
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Wai (Request, remoteHost, requestHeaders)
import Text.Read (readMaybe)

-- | For each address, when its hour began, in milliseconds, and how many since.
newtype Tries = Tries (IORef (Map Text (Integer, Int)))

noTries :: IO Tries
noTries = Tries <$> newIORef Map.empty

-- | How many wrong ones an address has in an hour.
most :: Int
most = 20

-- | Whether this address had all it has in this hour.
spent :: Tries -> Integer -> Text -> IO Bool
spent = spentOf most

-- | The same, of so many.
spentOf :: Int -> Tries -> Integer -> Text -> IO Bool
spentOf n (Tries tries) now from = maybe False (\t -> within now t && snd t >= n) . Map.lookup from <$> readIORef tries

-- | One more from this address. Of an hour that is over nothing is kept.
wrong :: Tries -> Integer -> Text -> IO ()
wrong (Tries tries) now from = atomicModifyIORef' tries $ \all_ ->
    (Map.insertWith (\_ (began, n) -> (began, n + 1)) from (now, 1) (Map.filter (within now) all_), ())

within :: Integer -> (Integer, Int) -> Bool
within now (began, _) = now - began < 3600000

{- | Where a request comes from. A web server in front asks from this computer
or its own network, and writes last who asked it; from anywhere else what the
request says of itself is not believed. One home has a whole range of the long
addresses, so that is one.
-}
addressOf :: Request -> Text
addressOf req = case fst <$> fromSockAddr (remoteHost req) of
    Nothing -> fromMaybe "here" written
    Just ip
        | near (short ip) -> fromMaybe (named ip) written
        | otherwise -> named ip
  where
    written = named <$> (lastOf [value | ("X-Forwarded-For", value) <- requestHeaders req] >>= parsed)
    parsed = readMaybe . B.unpack . B.strip . snd . B.breakEnd (== ',')
    lastOf = foldl (\_ x -> Just x) Nothing
    named ip = T.pack $ case short ip of
        IPv4 four -> show four
        IPv6 six -> show (addr (makeAddrRange six 64))

-- | An address of the older kind, also where it is written as a long one.
short :: IP -> IP
short = \case
    IPv6 six
        | [0, 0, 0, 0, 0, 0xffff, high, low] <- IP.fromIPv6 six ->
            IPv4 (toIPv4 [high `div` 256, high `mod` 256, low `div` 256, low `mod` 256])
    ip -> ip

-- | Whether an address is this computer's or of a private network.
near :: IP -> Bool
near = \case
    IPv4 four -> any (four `isMatchedTo`) (["127.0.0.0/8", "10.0.0.0/8", "172.16.0.0/12", "192.168.0.0/16"] :: [AddrRange IPv4])
    IPv6 six -> any (six `isMatchedTo`) (["::1/128", "fc00::/7", "fe80::/10"] :: [AddrRange IPv6])

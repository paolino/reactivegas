{- |
Module      : Reactivegas.Reads
Description : A page or a program that reads less than the server, or more
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What a program does not read, it shows wrong: a page left open while the server
was replaced takes the actions with something newer in them as broken, and what
its reader then signs, on those accounts, counts for nothing. So a page and a
program say up to where they read, and one that reads less than the server signs
nothing here and opens nothing here.

One from before this was said is answered with a refusal it already has the
words for: to reload the page, or to get the program that goes with the server.

The other way round, a program newer than its server would sign what the server
does not count, and what others sign after it would stop counting once the server
is updated. So the server says with each answer up to where it reads, and a
program that reads more signs nothing there.
-}
module Reactivegas.Reads (
    readsHeader,
    onlyWhoReads,
    readsLess,
) where

import Data.Aeson (encode, object, (.=))
import Data.ByteString.Char8 qualified as B
import Data.Text (Text)
import Network.HTTP.Types (Header, HeaderName, hContentType, status400)
import Network.Wai
import Reactivegas.Limits (refusal)
import Reactivegas.Sentences (Own (OlderProgram), sentenceFor)

{- | Up to where this version reads. It goes up by one with each release that
signs something the one before does not read, or reads something otherwise, here
and in the page (@Browser.js@).
-}
readsUpTo :: Int
readsUpTo = 9

named :: HeaderName
named = "Reactivegas-Reads"

-- | Said by this program with each request.
readsHeader :: Header
readsHeader = (named, B.pack (show readsUpTo))

{- | Whether a server, by what its answer carries, reads less than this program.
One that does not say it is of before it was said, and reads up to 9 at most.
-}
readsLess :: [Header] -> Bool
readsLess answered = maybe 9 fst (B.readInt =<< lookup named answered) < readsUpTo

{- | Say with each answer up to where this server reads. Refuse a signed action,
and a session to read a group with, to whoever reads less.
-}
onlyWhoReads :: Middleware
onlyWhoReads app req answer = case (requestMethod req, pathInfo req) of
    ("POST", ["actions"]) -> ifItReads "notAGroupAction"
    ("POST", ["sessions"]) -> ifItReads "badQuery"
    _ -> app req respond
  where
    respond = answer . mapResponseHeaders (readsHeader :)
    ifItReads before = case fst <$> (B.readInt =<< lookup named (requestHeaders req)) of
        Just n
            | n >= readsUpTo -> app req respond
            | otherwise -> respond (refusal status400 OlderProgram (sentenceFor "olderProgram" ""))
        Nothing -> respond (known before)
    known :: Text -> Response
    known name =
        responseLBS status400 [(hContentType, "application/json")] . encode $
            object ["error" .= name, "detail" .= sentenceFor name ""]

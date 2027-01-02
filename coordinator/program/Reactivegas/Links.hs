{- |
Module      : Reactivegas.Links
Description : What a short link stands for, kept locked beside the histories

An invitation says the group, its name and who invites, and a request to join
says a whole first event: written in the link they make it long, the second one
of three thousand letters. The page leaves them here locked, and the link is a
code of sixteen letters ("Reactivegas.Short"). The code gives both the place and the key, and is
never sent to the server, which can neither read what it keeps nor put something else
in its place.

Anybody can leave one, since who asks to join is in no group yet. So they are
small, so many an hour from one address, so many in all, and one that nobody
opens for three months is forgotten.
-}
module Reactivegas.Links (links) where

import Data.Aeson (eitherDecode, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair, parseEither)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase)
import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.SQLite.Simple
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (refusal)
import Reactivegas.Sentences (Own (..))
import Reactivegas.Tries (Tries, addressOf, spentOf, wrong)

-- | Keep them in this file, one request at a time, by this clock in milliseconds.
links :: Connection -> (forall a. IO a -> IO a) -> IO Integer -> Tries -> Middleware
links c alone clock tries app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["links", at]) -> do
        now <- clock
        found <- alone $ do
            forget now
            execute c "UPDATE links SET time = ? WHERE place = ?" (now, at)
            listToMaybe <$> query c "SELECT content FROM links WHERE place = ?" (Only at)
        respond $ case found of
            Just (Only content) -> answer ["content" .= (content :: Text)]
            Nothing -> refusal status404 NoLink "There is nothing under this link."
    ("POST", ["links"]) -> do
        body <- strictRequestBody req
        now <- clock
        case eitherDecode body >>= parseEither (withObject "link" $ \o -> (,) <$> o .: "place" <*> o .: "content") of
            Right (at, content) | sound at content -> alone (keep now at content) >>= respond
            _ -> respond (refusal status400 NotALink "This is not what a link stands for.")
    _ -> app req respond
  where
    from = addressOf req
    forget now = execute c "DELETE FROM links WHERE time < ?" (Only (now - lasting))
    keep now at content =
        spentOf anHour tries now from >>= \case
            True -> pure full
            False -> do
                forget now
                there <- maybe 0 fromOnly . listToMaybe <$> query_ c "SELECT count(*) FROM links"
                if there >= (atMost :: Int)
                    then pure full
                    else do
                        wrong tries now from
                        -- what is there already stays
                        execute c "INSERT OR IGNORE INTO links (place, time, content) VALUES (?, ?, ?)" (at, now, content)
                        pure (answer ["kept" .= True])
    full = refusal status429 TooManyLinks "This server keeps no more short links now."

-- | A place is a digest, and what is kept is locked: nothing else is taken.
sound :: Text -> Text -> Bool
sound at content =
    T.length at == 64
        && T.all (\x -> isDigit x || isAsciiLower x) at
        && T.length content <= 8000
        && not (T.null content)
        && either (const False) (const True) (convertFromBase Base64URLUnpadded (TE.encodeUtf8 content) :: Either String ByteString)

-- | How long one that nobody opens is kept, in milliseconds: ninety days.
lasting :: Integer
lasting = 90 * 86400000

anHour, atMost :: Int
anHour = 300
atMost = 20000

answer :: [Pair] -> Response
answer = responseLBS status200 [(hContentType, "application/json")] . encode . object

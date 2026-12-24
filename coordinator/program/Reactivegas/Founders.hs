{- |
Module      : Reactivegas.Founders
Description : Who can create a group on a server
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

On a public server a new group is asked for by email. The people present
themselves to whoever runs the server, who then allows the identifier of the
first admin, on the server itself. That person, and nobody else, can create
one group.

The allowed identifiers are in a file beside the signed histories: they are
nobody's signed action, and losing them loses no group.
-}
module Reactivegas.Founders (
    Founders,
    Founder (..),
    withFounders,
    founders,
    allow,
    disallow,
    onlyFounders,
) where

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Text (Text)
import Database.SQLite.Simple
import KelGroups.Group (Action (..), Payload (Genesis), decodeAction)
import KelGroups.Kel.Codec (decodeSignedEvent)
import KelGroups.Kel.Store (MemberKels, lookupGroup)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (refusal, replay)

newtype Founders = Founders Connection

-- | Somebody allowed to create a group, and the group once they did.
data Founder = Founder {identity :: Text, created :: Maybe Text}
    deriving stock (Eq, Show)

-- | The founders of the server that keeps its histories in this file.
withFounders :: FilePath -> (Founders -> IO a) -> IO a
withFounders histories use =
    bracket (open (histories <> ".founders")) close $ \c -> do
        -- The server and the commands use the file at once
        execute_ c "PRAGMA busy_timeout = 5000"
        execute_ c "CREATE TABLE IF NOT EXISTS founders (identity TEXT PRIMARY KEY, created TEXT)"
        use (Founders c)

founders :: Founders -> IO [Founder]
founders (Founders c) =
    map (uncurry Founder) <$> query_ c "SELECT identity, created FROM founders ORDER BY rowid"

-- | Allow one group more. Whether anything changed.
allow :: Founders -> Text -> IO Bool
allow (Founders c) i = do
    execute c "INSERT OR IGNORE INTO founders (identity) VALUES (?)" (Only i)
    (> 0) <$> changes c

-- | Take back a permission that was not used. Whether anything changed.
disallow :: Founders -> Text -> IO Bool
disallow (Founders c) i = do
    execute c "DELETE FROM founders WHERE identity = ? AND created IS NULL" (Only i)
    (> 0) <$> changes c

find :: Founders -> Text -> IO (Maybe Founder)
find (Founders c) i = do
    rows <- query c "SELECT identity, created FROM founders WHERE identity = ?" (Only i)
    pure $ case rows of
        [] -> Nothing
        (who, g) : _ -> Just (Founder who g)

{- | Let nobody create a group who was not allowed. @GET /new-groups@ says how
groups are made here: by anyone, or by asking at this email address.
@GET /new-groups/<identifier>@ says whether that person can create one.
-}
onlyFounders :: Maybe Text -> Founders -> MemberKels s -> IO Middleware
onlyFounders contact fs@(Founders c) kels = do
    lock <- newMVar ()
    pure $ \app req respond -> case (requestMethod req, pathInfo req) of
        ("GET", ["new-groups"]) -> respond (answer ["contact" .= contact])
        ("GET", ["new-groups", i]) -> do
            can <- maybe (pure True) (const (maybe (pure False) unused =<< find fs i)) contact
            respond (answer ["allowed" .= can])
        ("POST", ["actions"]) | Just _ <- contact -> do
            body <- strictRequestBody req
            again <- replay [body] req
            case eitherDecode body >>= decodeSignedEvent of
                Right e
                    | Right Action{signer, gid, payload = Genesis _} <- decodeAction e ->
                        -- One at a time: a permission is for one group
                        withMVar lock $ \() -> do
                            can <- mayCreate signer gid
                            if can
                                then app again $ \r -> do
                                    -- What the rules refused used nothing
                                    when (responseStatus r /= status200) (unmake signer)
                                    respond r
                                else respond notAllowed
                _ -> app again respond
        _ -> app req respond
  where
    answer = responseLBS status200 [(hContentType, "application/json")] . encode . object
    notAllowed =
        refusal
            status403
            "notAllowed"
            "On this server a new group is asked for by email. Create it when you are told that you can."
    -- A creation that the rules refused, or that was interrupted, used nothing
    unused Founder{created} = maybe (pure True) (fmap null . lookupGroup kels) created
    unmake signer = do
        made <- maybe (pure True) (fmap not . unused) =<< find fs signer
        unless made $ execute c "UPDATE founders SET created = NULL WHERE identity = ?" (Only signer)
    {- The group is written down before it is created, so that a program that
    stops in between never lets a second one through. The same creation sent
    again passes: it is answered as the first time. -}
    mayCreate signer gid =
        lookupGroup kels gid >>= \case
            Just _ -> pure True
            Nothing ->
                find fs signer >>= maybe (pure False) unused >>= \case
                    False -> pure False
                    True -> do
                        execute c "UPDATE founders SET created = ? WHERE identity = ?" (gid, signer)
                        pure True

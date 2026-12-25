{- |
Module      : Reactivegas.Founders
Description : Who can create a group on a server
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

On a public server a new group is asked for by email. The people present
themselves to whoever runs the server, who then allows the identifier of the
first admin, on the server itself. That person, and nobody else, can create
one group. A group that wants to move here from another server is allowed in the
same way, by its own identifier.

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
    recovering,
    onlyFounders,
) where

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket, bracket_, finally)
import Control.Monad (join, when)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.ByteString.Lazy qualified as LB
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Database.SQLite.Simple
import KelGroups.Copy (Copy (..), How (Recover), decodeCopy)
import KelGroups.Group (Action (..), Payload (Genesis), decodeAction)
import KelGroups.Kel.Codec (decodeSignedEvent)
import KelGroups.Kel.Store (MemberKels, lookupGroup, startFrom)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (largestCopy, refusal, replay, upTo)
import Reactivegas.Move (whyNot)
import Reactivegas.Sentences (Own (NotAllowed, NotStarted))

newtype Founders = Founders Connection

-- | Somebody allowed to create a group, and the group once they did.
data Founder = Founder {identity :: Text, created :: Maybe Text}
    deriving stock (Eq, Show)

-- | The founders of the server that keeps its histories in this file.
withFounders :: FilePath -> (Founders -> IO a) -> IO a
withFounders histories use =
    bracket (open (histories <> ".founders")) close $ \c -> do
        -- The server and the commands use the file at once
        execute_ c "PRAGMA busy_timeout = 30000"
        execute_ c "CREATE TABLE IF NOT EXISTS founders (identity TEXT PRIMARY KEY, created TEXT)"
        execute_ c "CREATE TABLE IF NOT EXISTS recoveries (copy TEXT PRIMARY KEY)"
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

{- | During the action, the server starts this copy of a group wherever its
history ends. Only who runs the server can write this here.
-}
recovering :: Founders -> LB.ByteString -> IO a -> IO a
recovering (Founders c) body =
    bracket_
        (execute c "INSERT OR IGNORE INTO recoveries (copy) VALUES (?)" (Only (digestOf body)))
        (execute c "DELETE FROM recoveries WHERE copy = ?" (Only (digestOf body)))

digestOf :: LB.ByteString -> Text
digestOf body = T.pack (show (hashlazy body :: Digest SHA256))

find :: Founders -> Text -> IO (Maybe Founder)
find (Founders c) i = do
    rows <- query c "SELECT identity, created FROM founders WHERE identity = ?" (Only i)
    pure $ case rows of
        [] -> Nothing
        (who, g) : _ -> Just (Founder who g)

{- | Let nobody create a group who was not allowed. @GET /new-groups@ says how
groups are made here: by anyone, or by asking at this email address.
@GET /new-groups/<identifier>@ says whether that person can create one.

@POST /groups?group=<identifier>@ takes in a group from its copy. What the
admins voted is judged by kelgroups; here, only whether it is let in. A large
body is read only from a group that was named and allowed.
-}
onlyFounders :: Maybe Text -> Founders -> MemberKels s -> IO Middleware
onlyFounders contact fs@(Founders c) kels = do
    -- What was interrupted when the program stopped
    founders fs >>= mapM_ (settle . identity)
    execute_ c "DELETE FROM recoveries"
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
                                then app again respond `finally` settle signer
                                else respond notAllowed
                _ -> app again respond
        ("POST", ["groups"]) -> do
            let named = join (lookup "group" (queryToQueryText (queryString req)))
            may <- maybe (pure False) mayStart named
            if may || isNothing contact
                then upTo largestCopy (takeIn lock named app) req respond
                else respond notTakenIn
        _ -> app req respond
  where
    takeIn lock named app req respond = do
        body <- strictRequestBody req
        again <- replay [body] req
        withMVar lock $ \() -> do
            [Only asked] <- query c "SELECT count(*) FROM recoveries WHERE copy = ?" (Only (digestOf body))
            case eitherDecode body >>= decodeCopy of
                Right copy
                    | asked > (0 :: Int) ->
                        startFrom kels Nothing Recover copy >>= \case
                            Right _ -> respond (answer ["group" .= copyGroup copy])
                            Left why -> respond (refusal status422 NotStarted (whyNot why))
                    | isJust contact -> do
                        -- Written down first, as for a creation
                        can <- if Just (copyGroup copy) == named then mayCreate (copyGroup copy) (copyGroup copy) else pure False
                        if can
                            then app again respond `finally` settle (copyGroup copy)
                            else respond notTakenIn
                _ -> app again respond
    mayStart g = do
        [Only recoveries] <- query_ c "SELECT count(*) FROM recoveries"
        here <- lookupGroup kels g
        allowed <- maybe (pure False) unused =<< find fs g
        pure (recoveries > (0 :: Int) || isJust here || allowed)
    notTakenIn =
        refusal
            status403
            NotAllowed
            ("On this server a group moves in after asking by email" <> at <> ". Send its identifier, and try again when you are told that it can.")
    answer = responseLBS status200 [(hContentType, "application/json")] . encode . object
    notAllowed =
        refusal
            status403
            NotAllowed
            ("On this server a new group is asked for by email" <> at <> ". Create it when you are told that you can.")
    -- The page says it in the language of the reader, and has the address itself
    at = foldMap (", at " <>) contact
    unused Founder{created} = maybe (pure True) (fmap null . lookupGroup kels) created
    -- A creation that the rules refused, or that was interrupted, used nothing
    settle who = do
        nothing <- maybe (pure False) unused =<< find fs who
        when nothing $ execute c "UPDATE founders SET created = NULL WHERE identity = ?" (Only who)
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

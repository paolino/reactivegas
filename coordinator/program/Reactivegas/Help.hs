{- |
Module      : Reactivegas.Help
Description : What the program says about itself
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The option parser prints the commands and their options. This adds what it
does not know: the identity of the build, examples, exit statuses, and the
command somebody probably meant.
-}
module Reactivegas.Help (
    packedVersion,
    identityLine,
    builtAs,
    commandAsked,
    epilogue,
    suggestion,
) where

import Data.List (isInfixOf, isPrefixOf, minimumBy)
import Data.Ord (comparing)
import Data.Version (Version (..), showVersion)

identityLine :: Version -> String
identityLine v = "reactivegas " <> showVersion v <> " (commit " <> shown <> ")"
  where
    shown = if "@" `isPrefixOf` commit then "unknown, built by hand" else commit

{- | Forty bytes the packaging overwrites with the commit it builds, so that
a new commit does not recompile the program.
-}
commit :: String
commit = "@the-commit-goes-here-when-it-is-packed@"
{-# NOINLINE commit #-}

{- | The version and the commit of a program that was packaged from a commit;
nothing for one built by hand or with changes of no commit.
-}
builtAs :: Maybe String
builtAs
    | "@" `isPrefixOf` commit || "dirty" `isInfixOf` commit = Nothing
    | otherwise = Just (written <> " " <> commit)

{- | The version the packaging wrote, with the label that a Cabal version
cannot have: 2.0.0-alpha.
-}
packedVersion :: Maybe Version
packedVersion
    | "@" `isPrefixOf` written = Nothing
    | otherwise = Just (Version (numbers core) [drop 1 label | not (null label)])
  where
    (core, label) = break (== '-') (takeWhile (/= ' ') written)
    numbers s = case break (== '.') s of
        (n, '.' : rest) -> read n : numbers rest
        (n, _) -> [read n]

written :: String
written = "@the-version-goes-here-when-it-is-packed@"
{-# NOINLINE written #-}

{- | The command a line asks about: the words that name one, whatever is
written before it, between its words or after it.
-}
commandAsked :: [String] -> [String]
commandAsked = go [] . named
  where
    named = \case
        "--home" : _ : rest -> named rest
        word : rest
            | "-" `isPrefixOf` word -> named rest
            | otherwise -> word : named rest
        [] -> []
    go before = \case
        word : rest | word `elem` following before -> go (before <> [word]) rest
        _ -> before

-- | The words that can come after these.
following :: [String] -> [String]
following before = [p !! n | (p, _) <- examples, length p > n, take n p == before]
  where
    n = length before

-- | What follows the options in the help of a command.
epilogue :: [String] -> [String]
epilogue path = case path of
    [] ->
        [ "Examples:"
        , "  reactivegas serve --port 8080 --data group.db"
        , "  reactivegas join --server https://gas.example.org"
        , "  reactivegas group list"
        , "  reactivegas group --help"
        , ""
        , "Exit status:"
        , "  0  done"
        , "  1  refused by the group's rules or by the server, or no answer"
        , "  2  the command was not understood"
        ]
    _ | null found -> []
    _ -> "Examples:" : map ("  reactivegas " <>) found
  where
    found = [unwords (p <> e) | (p, e) <- examples, path `isPrefixOf` p]

examples :: [([String], [String])]
examples =
    [ (["join"], ["--server", "https://gas.example.org"])
    , (["join"], ["--server", "https://gas.example.org", "--group", "FAYPF6VYxcomXqBogzySuiCohXHHAGStMaQPRq5oewmE"])
    , (["join"], ["--server", "https://gas.example.org", "--group", "FAYPF6VYxcomXqBogzySuiCohXHHAGStMaQPRq5oewmE", "--introduce", "choir"])
    , (["group", "list"], [])
    , (["group", "show"], [])
    , (["group", "show"], ["--json"])
    , (["group", "create"], ["--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"])
    , (["group", "use"], ["FAYPF6VYxcomXqBogzySuiCohXHHAGStMaQPRq5oewmE"])
    , (["group", "name"], ["choir"])
    , (["group", "add"], ["reactivegas-request:eyJldmVudCI6..."])
    , (["group", "add"], ["reactivegas-request:eyJldmVudCI6...", "--yes"])
    , (["group", "remove"], ["bruno"])
    , (["group", "make-admin"], ["bruno"])
    , (["group", "unmake-admin"], ["bruno"])
    , (["group", "choose-admin"], ["carla"])
    , (["group", "change-rules"], ["--majority", "at-least-2/3", "--silence", "30d", "--wait", "7d"])
    , (["group", "new-rules"], [])
    , (["group", "approve"], ["FHwg0645wu"])
    , (["group", "withdraw"], ["FHwg0645wu"])
    , (["group", "present"], [])
    , (["group", "leave"], [])
    , (["group", "download"], ["choir.group"])
    , (["group", "move"], ["https://gas.example.org"])
    , (["group", "accept-server"], [])
    , (["group", "follow"], [])
    , (["group", "follow"], ["--server", "https://gas.example.org", "--copy", "choir.group"])
    , (["group", "start"], ["choir.group", "--server", "https://new.example.org"])
    , (["group", "come"], [])
    , (["group", "come"], ["--server", "https://new.example.org"])
    , (["money", "deposit"], ["bruno", "50"])
    , (["money", "withdraw"], ["bruno", "12.50"])
    , (["money", "collect"], ["bruno", "100"])
    , (["money", "donate"], ["5"])
    , (["money", "history"], [])
    , (["money", "history"], ["bruno"])
    , (["money", "history"], ["--fund"])
    , (["producer", "list"], [])
    , (["producer", "propose"], ["mill", "\"Flour from the mill by the river\""])
    , (["producer", "think"], ["mill", "yes", "\"The flour keeps well\""])
    , (["producer", "unsay"], ["mill"])
    , (["producer", "change"], ["mill", "--name", "\"New mill\"", "--line", "\"quality=very good\""])
    , (["producer", "vote"], ["mill", "yes"])
    , (["producer", "withdraw"], ["mill"])
    , (["producer", "remove"], ["mill"])
    , (["offer", "list"], [])
    , (["offer", "show"], ["spring"])
    , (["offer", "check"], ["spring.json"])
    , (["offer", "add"], ["spring", "--from", "mill", "spring.json"])
    , (["request", "list"], [])
    , (["request", "make"], ["bread", "--from", "mill", "\"Flour for the winter\""])
    , (["request", "join"], ["bread", "\"Some for me too\""])
    , (["request", "leave"], ["bread"])
    , (["request", "take-back"], ["bread"])
    , (["say"], ["\"The bread was good\"", "--producer", "mill"])
    , (["say"], ["\"Can mine be cut in two?\"", "--purchase", "oil"])
    , (["contact", "list"], [])
    , (["contact", "set"], ["Telegram", "@anna"])
    , (["contact", "set"], ["phone", "\"+39 000 0000000\""])
    , (["contact", "remove"], ["Telegram"])
    , (["purchase", "open"], ["oil", "--from", "mill", "--until", "2027-01-31"])
    , (["purchase", "open"], ["flour", "--from", "mill", "--by", "spring", "--for", "bread", "--until", "2027-01-31", "--arrives", "2027-02-10"])
    , (["purchase", "until"], ["flour", "2027-02-03"])
    , (["purchase", "arrives"], ["flour", "2027-02-12"])
    , (["purchase", "order"], ["flour", "farina=1.5kg", "eggs=6"])
    , (["purchase", "orders"], ["flour"])
    , (["purchase", "stop-orders"], ["flour"])
    , (["purchase", "take-orders"], ["flour"])
    , (["purchase", "pledge"], ["oil", "20"])
    , (["purchase", "change"], ["oil", "15"])
    , (["purchase", "accept"], ["oil", "bruno"])
    , (["purchase", "refuse"], ["oil", "bruno"])
    , (["purchase", "ask"], ["oil"])
    , (["purchase", "vote"], ["oil", "yes"])
    , (["purchase", "take-back"], ["oil"])
    , (["purchase", "pay"], ["oil", "bruno=13.40", "carla=20"])
    , (["purchase", "pay"], ["oil", "--as-pledged"])
    , (["purchase", "cancel"], ["oil"])
    , (["purchase", "history"], [])
    , (["share", "show"], [])
    , (["share", "ask"], [])
    , (["share", "vote"], ["yes"])
    , (["share", "take-back"], [])
    , (["share", "pay"], [])
    , (["name"], ["me", "Bruno"])
    , (["name"], ["group", "\"The choir\""])
    , (["name"], ["FIQoTLVdsj", "bruno"])
    , (["official-names"], ["hide"])
    , (["whoami"], [])
    , (["new-key"], [])
    , (["identity", "save"], ["anna.identity"])
    , (["identity", "load"], ["anna.identity", "--server", "https://gas.example.org"])
    , (["identity", "upload"], ["anna"])
    , (["identity", "download"], ["anna", "--server", "https://gas.example.org"])
    , (["identity", "delete-copy"], [])
    , (["serve"], ["--port", "8080", "--data", "group.db"])
    , (["serve"], ["--port", "8080", "--data", "group.db", "--name", "gas.example.org"])
    , (["serve"], ["--listen", "127.0.0.1", "--data", "group.db", "--name", "gas.example.org"])
    , (["backup"], ["--data", "group.db", "--to", "backup-2026-12-24"])
    , (["founder", "allow"], ["FIQoTLVdsj8vKcmsXSHnhLe7gb1jQjWsKZBGMZYKqUEl", "--data", "group.db"])
    , (["founder", "disallow"], ["FIQoTLVdsj8vKcmsXSHnhLe7gb1jQjWsKZBGMZYKqUEl", "--data", "group.db"])
    , (["founder", "list"], ["--data", "group.db"])
    , (["recover"], ["choir.group", "--data", "group.db", "--server", "http://localhost:8080"])
    ]

-- | The command nearest to one that does not exist.
suggestion :: [String] -> Maybe String
suggestion = go [] . filter (not . ("-" `isPrefixOf`))
  where
    go _ [] = Nothing
    go before (word : rest)
        | null known = Nothing
        | word `elem` known = go (before <> [word]) rest
        | distance word nearest <= 1 + length nearest `div` 3 =
            Just (unwords ("reactivegas" : before <> [nearest]))
        | otherwise = Nothing
      where
        known = following before
        nearest = minimumBy (comparing (distance word)) known

-- | How many letters to insert, delete, change or swap with the next.
distance :: String -> String -> Int
distance a b = at (length a) (length b)
  where
    at i j
        | i == 0 = j
        | j == 0 = i
        | otherwise = table !! i !! j
    table = [[cost i j | j <- [0 .. length b]] | i <- [0 .. length a]]
    cost 0 j = j
    cost i 0 = i
    cost i j =
        minimum $
            [ at (i - 1) j + 1
            , at i (j - 1) + 1
            , at (i - 1) (j - 1) + (if a !! (i - 1) == b !! (j - 1) then 0 else 1)
            ]
                <> [ at (i - 2) (j - 2) + 1
                   | i > 1
                   , j > 1
                   , a !! (i - 1) == b !! (j - 2)
                   , a !! (i - 2) == b !! (j - 1)
                   ]

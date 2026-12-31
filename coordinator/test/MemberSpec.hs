{- |
Module      : MemberSpec
Description : A person's secret, identities and requests, and what the web page accepts as history
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Main (main) where

import Control.Monad (forM_, when)
import Data.Aeson
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LB
import Data.Foldable (foldlM)
import Data.List (isPrefixOf)
import Data.Maybe (fromJust, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import KelGroups.Kel (MemberKel, currentKeys, kelHome, kelIntroduction, kelPrefix, quantumFor, replayKel, rotate)
import KelGroups.Kel.Codec (encodeSignedEvent)
import KelGroups.Locked (quantumOf)
import Keri.Event (eventPrefix)
import Keri.Kel (SignedEvent (event, signatures))
import Reactivegas.Identity
import Reactivegas.Locked
import Reactivegas.Owner (Act (..), Said (..), ownerKey, said, say)
import Reactivegas.Page (answer)
import Reactivegas.Request
import System.Directory (listDirectory)
import System.Environment (lookupEnv)
import Test.Hspec
import Test.QuickCheck

main :: IO ()
main = hspec $ do
    questionsAsked

    describe "the identities of a person" $ do
        let founder = made Found anna "aa"
            founded = prefixOf founder
        it "come from the secret: the same again, another for another tag or secret" $ do
            prefixOf (made Found anna "aa") `shouldBe` founded
            prefixOf (made Found anna "bb") `shouldNotBe` founded
            prefixOf (made Found bruno "aa") `shouldNotBe` founded
        it "of a founder are for the group named after them" $
            kelHome (replayed [founder]) `shouldBe` founded
        it "of somebody joining are for that group, introduced or not" $ do
            let plain = replayed [made (Join founded) bruno "cc"]
                known = replayed [fromJust (identityFor (Join founded) (Just founded) bruno "cc")]
            (kelHome plain, kelIntroduction plain) `shouldBe` (founded, Nothing)
            (kelHome known, kelIntroduction known) `shouldBe` (founded, Just founded)

    describe "replacing the keys" $ do
        let started = replayed [made Found anna "aa"]
        it "takes two rotations to the new secret, and then there is nothing to do" $ do
            let both = anna <> bruno
            (kel, taken) <- replaced both "aa" started
            taken `shouldBe` 2
            holdsKey (keysFor bruno "aa") kel `shouldBe` True
            holdsNext (keysFor bruno "aa") kel `shouldBe` True
            holdsKey (keysFor anna "aa") kel `shouldBe` False
        it "writes the ML-KEM key of each signing key, when the identity is made and when replaced" $ do
            let both = anna <> bruno
            (kel, _) <- replaced both "aa" started
            let used =
                    [ s
                    | s <- keysFor both "aa"
                    , isJust (quantumFor kel (publicKeyText s))
                    ]
            length used `shouldBe` 3
            forM_ used $ \s ->
                quantumFor kel (publicKeyText s)
                    `shouldBe` Just (base64Url (quantumOf (seedBytes s)))
        it "gets there again and again, however often it was interrupted" $
            property $ \stops -> do
                let step (secrets, kel) (n, Small k) = do
                        let now = secrets <> [secretOf n]
                        (kel', _) <- replacedUpTo (abs k `mod` 3) now "aa" kel
                        pure (now, kel')
                (secrets, interrupted) <- foldlM step (anna, started) (zip [10 ..] (take 6 (stops :: [Small Int])))
                (kel, _) <- replaced (secrets <> [secretOf 99]) "aa" interrupted
                holdsKey (keysFor [secretOf 99] "aa") kel `shouldBe` True
                holdsNext (keysFor [secretOf 99] "aa") kel `shouldBe` True
                length (fst (currentKeys kel)) `shouldBe` 1
        it "keeps in mind only the last sixteen keys, for who signs in with one that was replaced" $ do
            let step (secrets, kel) n = do
                    let now = secrets <> [secretOf n]
                    (kel', _) <- replaced now "aa" kel
                    pure (now, kel')
                allBut n = drop n . reverse . map publicKeyText . (`keysFor` "aa")
            (few, once) <- step (anna, started) 10
            keysReplaced once `shouldBe` allBut 2 few
            (many, often) <- foldlM step (anna, started) [10 .. 21]
            keysReplaced often `shouldBe` take 16 (allBut 2 many)
        it "is refused with somebody else's secret" $
            isNothing (replacement bruno "aa" started) `shouldBe` True
        it "signs in with whichever key is in use, the newest tried first" $ do
            let both = anna <> bruno
            (kel, _) <- replacedUpTo 1 both "aa" started
            any (\s -> signedText kel "a challenge" (signWith s "a challenge")) (keysInTurn both "aa")
                `shouldBe` True
            any (\s -> signedText kel "a challenge" (signWith s "a challenge")) (keysInTurn bruno "aa")
                `shouldBe` False

    describe "a request to join" $ do
        let founder = made Found anna "aa"
            choir = prefixOf founder
            club = prefixOf (made Found carla "aa")
            brunoInChoir = made (Join choir) bruno "bb"
            choirKel = replayed [brunoInChoir]
            vouching = Vouching{voucherGroup = choir, voucher = choirKel, voucherSeeds = keysFor bruno "bb", nonce = "n1"}
            request = fromJust (requestToJoin club bruno "cc" (Just vouching))
            members = [choir, prefixOf brunoInChoir]
        it "is read back as it was written, and names who asks" $ do
            let line = writeRequest request
            readRequest ("  " <> line <> "\n") `shouldBe` Right request
            newcomer club request `shouldBe` Right (prefixOf (requestEvent request))
            kelHome (replayed [requestEvent request]) `shouldBe` club
        it "is refused if it is for another group, or is no request" $ do
            newcomer choir request `shouldSatisfy` isLeft'
            -- the group it says is not the one its identity is for
            newcomer choir request{requestGroup = choir} `shouldSatisfy` isLeft'
            newcomer choir request{requestEvent = brunoInChoir} `shouldSatisfy` isLeft'
            readRequest "hello" `shouldSatisfy` isLeft'
            readRequest (T.dropEnd 5 (writeRequest request)) `shouldSatisfy` isLeft'
        it "is written again from the history the server keeps, without saying who asks" $ do
            let written events = field "request" =<< field "ok" (pageAnswer [("ask", "written"), ("group", String club), ("history", toJSON (map wireOf events))])
                again = case written [requestEvent request] of
                    Just (String line) -> readRequest line
                    _ -> Left "nothing written"
            fmap (\r -> (newcomer club r, introduction r)) again `shouldBe` Right (Right (prefixOf (requestEvent request)), Nothing)
            -- an identity made for another group asks for nothing here
            written [brunoInChoir] `shouldBe` Nothing
        it "says by name what is wrong with it, for the page to say in its language" $ do
            let asked line = pageAnswer [("ask", "asked"), ("request", String line), ("group", String club)]
                refusal = field "error" . asked
                signedBy = requestEvent (fromJust (requestToJoin club carla "cc" Nothing))
                forged = request{requestEvent = (requestEvent request){signatures = signatures signedBy}}
                -- another program could write one with a great many keys and signatures
                crowded = request{requestEvent = (requestEvent request){signatures = concat (replicate 100 (signatures (requestEvent request)))}}
                why =
                    pageAnswer
                        [ ("ask", "introduced")
                        , ("request", String (writeRequest request))
                        , ("history", toJSON ([wireOf brunoInChoir]))
                        , ("members", toJSON [choir])
                        ]
            refusal "hello" `shouldBe` Just (String "notARequest")
            refusal (writeRequest request{requestGroup = choir}) `shouldBe` Just (String "madeForAnotherGroup")
            refusal (writeRequest forged) `shouldBe` Just (String "damagedRequest")
            (fits request, refusal (writeRequest crowded)) `shouldBe` (True, Just (String "requestTooLarge"))
            either (T.isInfixOf "more keys than a server takes") (const False) (newcomer club crowded) `shouldBe` True
            (field "ok" why >>= field "why") `shouldBe` Just (String "notAMemberThere")
        it "is not made for what is no group, so that nothing of it is kept" $ do
            let asking gid =
                    pageAnswer
                        [ ("ask", "request")
                        , ("secrets", toJSON (map secretText bruno))
                        , ("tag", "bb")
                        , ("group", String gid)
                        , ("nonce", "cc")
                        , ("vouching", Null)
                        ]
            -- cut short, too long, and not written as an identifier is
            forM_ [T.init club, club <> "A", "x" <> T.drop 1 club] $ \typo ->
                field "error" (asking typo) `shouldBe` Just (String "notAnIdentifier")
            field "error" (asking club) `shouldBe` Nothing
        it "is refused if its identity is not signed by its own keys" $ do
            let signedBy = requestEvent (fromJust (requestToJoin club carla "cc" Nothing))
                forged = request{requestEvent = (requestEvent request){signatures = signatures signedBy}}
            newcomer club forged `shouldSatisfy` isLeft'
        it "shows who it is when a member of that group signed it with their present key" $
            checkIntroduction choirKel members request `shouldBe` Right ()
        it "shows nothing without an introduction" $ do
            let plain = fromJust (requestToJoin club bruno "cc" Nothing)
            introduction plain `shouldBe` Nothing
            checkIntroduction choirKel members plain `shouldBe` Left NotOfThisRequest
        it "does not show who it is when who signed is not a member there" $
            checkIntroduction choirKel [choir] request `shouldBe` Left NotAMemberThere
        it "does not show who it is when the key that signed was replaced" $ do
            (now, _) <- replaced (bruno <> [secretOf 50]) "bb" choirKel
            checkIntroduction now members request `shouldBe` Left NotSignedByThem
        it "does not show who it is with another's history" $
            checkIntroduction (replayed [founder]) (choir : members) request `shouldBe` Left NotOfThisRequest
        it "does not show who it is with any part of the introduction changed" $ do
            let i = fromJust (introduction request)
                changed = [i{nonceOf = "n2"}, i{fromGroup = club}, i{introducedKeys = []}]
            forM_ changed $ \c ->
                checkIntroduction choirKel members request{introduction = Just c}
                    `shouldBe` Left NotOfThisRequest
        it "does not take an introduction made for somebody else's identity" $ do
            -- Carla copies Bruno's signed introduction into an identity of hers
            let i = fromJust (introduction request)
                hers = fromJust (identityFor (Join club) (Just (introductionDigest i)) carla "cc")
            checkIntroduction choirKel members (Request club hers (Just i)) `shouldBe` Left NotOfThisRequest
        it "does not take an introduction made to join another group" $ do
            let i = fromJust (introduction request)
                there = fromJust (identityFor (Join choir) (Just (introductionDigest i)) bruno "cc")
            checkIntroduction choirKel members (Request choir there (Just i)) `shouldBe` Left NotOfThisRequest

    describe "what a person keeps" $ do
        let groups = [GroupIdentity "here" "group one" "identity one" "aa", GroupIdentity "here" "group two" "identity two" "bb"]
            kept = Kept{secrets = anna, identities = groups, names = mempty, had = mempty}
        it "is locked in a file that opens with its password, and with no other" $ do
            let file = fromJust (lock (BS.replicate 16 1) (BS.replicate 24 2) pass kept)
            unlock pass file == Just kept `shouldBe` True
            isNothing (unlock "caffe con latte" file) `shouldBe` True
            isNothing (unlock (pass <> " ") file) `shouldBe` True
            forM_ (anna <> []) $ \s -> T.isInfixOf (secretText s) (written file) `shouldBe` False
            forM_ ["salt", "sealed"] $ \piece ->
                isNothing (unlock pass (altered piece file)) `shouldBe` True
        it "is copied to a place that the name and password make" $ do
            let by = fromJust (opener "Anna" pass)
                copy = fromJust (seal (BS.replicate 24 3) by kept)
            open (fromJust (opener " anna " pass)) copy == Just kept `shouldBe` True
            forM_ [("anna", "caffe con latte"), ("bruno", pass)] $ \(n, p) -> do
                let other = fromJust (opener n p)
                place other `shouldNotBe` place by
                isNothing (open other copy) `shouldBe` True
        it "lists the groups where only the secret finds and opens them" $ do
            let s = secretOf 1
                sealed = fromJust (sealList (BS.replicate 24 4) s groups)
            openList s sealed `shouldBe` Just groups
            isNothing (openList ((secretOf 2)) sealed) `shouldBe` True
            listPlace s `shouldNotBe` listPlace ((secretOf 2))
            T.isInfixOf "group one" sealed `shouldBe` False
        it "keeps every group when two lists are put together" $
            together groups [GroupIdentity "there" "group three" "identity three" "cc", GroupIdentity "moved" "group one" "identity one" "aa"]
                `shouldBe` groups <> [GroupIdentity "there" "group three" "identity three" "cc"]
        it "stays whole when what it says was seen cannot be read" $ do
            let Object o = toJSON kept
            forM_ [Number 5, String "seen", Array mempty] $ \damaged ->
                parseMaybe parseJSON (Object (KeyMap.insert "had" damaged o)) == Just kept `shouldBe` True
        it "takes the address given for the one server its groups are on" $ do
            movedTo "now" groups `shouldBe` [GroupIdentity "now" "group one" "identity one" "aa", GroupIdentity "now" "group two" "identity two" "bb"]
            let two = [GroupIdentity "here" "group one" "identity one" "aa", GroupIdentity "there" "group two" "identity two" "bb"]
            movedTo "now" two `shouldBe` two

    describe "a change of a copy on the server" $ do
        let kel = replayed [made Found anna "aa"]
            change = Change (kelPrefix kel) 7 6 "a place" (Just "a copy")
            sent = fromJust (signChange (keysFor anna "aa") kel change)
            valid by v = maybe False (flip snd by) (parseMaybe signedChange v)
        it "is taken only as signed by the key in use, for what it was signed" $ do
            valid kel sent `shouldBe` True
            valid (replayed [made Found bruno "aa"]) sent `shouldBe` False
            forM_ [("time", Number 8), ("after", Number 5), ("copy", Null), ("place", "elsewhere"), ("identity", "somebody")] $ \(k, v) ->
                valid kel (with k v sent) `shouldBe` False
            isNothing (signChange (keysFor bruno "aa") kel change) `shouldBe` True

    describe "a change of the list of groups on the server" $ do
        let sent = signListChange (secretOf 1) 7 6 "sealed"
        it "is taken only from who has the secret of its place, as it was signed" $ do
            parseMaybe signedListChange sent
                `shouldBe` Just (ListChange (listPlace (secretOf 1)) 7 6 "sealed")
            forM_ [("time", Number 8), ("after", Number 5), ("list", "other"), ("place", String (listPlace (secretOf 2)))] $ \(k, v) ->
                parseMaybe signedListChange (with k v sent) `shouldBe` Nothing

    describe "what the owner of a server says" $ do
        let mine = fromJust (ownerKey (secretOf 1) "six words" "gas.example.org")
            sent = say mine (Said "gas.example.org" 7 (Allow "somebody"))
        it "is read as it was signed, with the key that signed it" $ do
            parseMaybe said sent `shouldBe` Just (publicKeyText mine, Said "gas.example.org" 7 (Allow "somebody"))
            forM_ [("time", Number 8), ("act", "disallow"), ("identifier", "another"), ("server", "other.example.org"), ("key", String (publicKeyText (fromJust (ownerKey (secretOf 2) "six words" "gas.example.org"))))] $ \(k, v) ->
                parseMaybe said (with k v sent) `shouldBe` Nothing
        it "is the same said once, however the server's name is written" $
            forM_ ["GAS.example.org", " gas.Example.org "] $ \name ->
                parseMaybe said (with "server" name sent) `shouldBe` parseMaybe said sent
        it "is signed with a key that needs the secret, the password and the server" $ do
            let public s p at = publicKeyText <$> ownerKey (secretOf s) p at
                one = public 1 "six words" "gas.example.org"
            public 1 "six words" " Gas.Example.org " `shouldBe` one
            forM_ [public 2 "six words" "gas.example.org", public 1 "six word" "gas.example.org", public 1 "six words" "gas.example.com"] (`shouldNotBe` one)

        it "is signed by the page with whichever identity the server listens to" $ do
            let page' secrets key password =
                    ask
                        [ "ask" .= ("ownerSays" :: Text)
                        , "secrets" .= map (secretText . secretOf) secrets
                        , "password" .= (password :: Text)
                        , "server" .= ("gas.example.org" :: Text)
                        , "key" .= (key :: Maybe Text)
                        , "act" .= ("list" :: Text)
                        , "time" .= (7 :: Int)
                        ]
                signer v = field "ok" v >>= parseMaybe said
            forM_ [[1], [1, 2], [2, 1, 3]] $ \secrets ->
                signer (page' secrets (Just (publicKeyText mine)) "six words")
                    `shouldBe` Just (publicKeyText mine, Said "gas.example.org" 7 List)
            -- where the server names nobody yet, with the newest
            fmap fst (signer (page' [2, 1] Nothing "six words")) `shouldBe` Just (publicKeyText mine)
            field "error" (page' [1, 2] (Just (publicKeyText mine)) "six word") `shouldBe` Just "wrongPassword"

    describe "a group shown by the web page" $ do
        it "is refused when a history is somebody else's" $ do
            let there = see [(annaHere, annaEvents), (brunoHere, brunoEvents)] 5
                swapped = see [(annaHere, annaEvents), (brunoHere, carlaEvents)] 5
                missing = see [(annaHere, annaEvents)] 5
            field "ok" there `shouldSatisfy` (/= Nothing)
            field "error" swapped `shouldBe` Just "historyNotBelievable"
            field "error" missing `shouldBe` Just "groupNotBelievable"
        it "is never dated before its last action" $ do
            let at n = field "ok" (see [(annaHere, annaEvents), (brunoHere, brunoEvents)] n) >>= field "time"
            at 5 `shouldBe` Just (Number 2000)
            at 3000 `shouldBe` Just (Number 3000)
        it "holds one of two attempts at the same action, never both" $ do
            let one = attempt [] annaEvents
                retry = attempt [text (ok "signed" one)]
                two = retry annaEvents
                shown new = field "ok" (see [(annaHere, annaEvents <> map (ok "event") new), (brunoHere, brunoEvents)] 5000)
            shown [one] `shouldNotBe` Nothing
            shown [two] `shouldNotBe` Nothing
            shown [one, two] `shouldBe` Nothing
            retry (annaEvents <> [ok "event" one])
                `shouldBe` object ["ok" .= object ["event" .= Null, "signed" .= ok "signed" one]]
        it "says whether a signed event is in it" $ do
            let recorded d =
                    field "ok" (seeAbout [("signed", String d)] [(annaHere, annaEvents), (brunoHere, brunoEvents)] 3000)
                        >>= field "recorded"
            recorded addDigest `shouldBe` Just (Bool True)
            recorded "EsomethingElse" `shouldBe` Just (Bool False)
        it "gives back the names of the checks it kept, and takes them" $ do
            let shown more = field "ok" (seeAbout more [(annaHere, annaEvents), (brunoHere, brunoEvents)] 3000)
                names = shown [] >>= field "checked"
            names `shouldSatisfy` maybe False (/= toJSON ([] :: [Text]))
            shown (maybe [] (\n -> [("checked", n)]) names) `shouldBe` shown []
        it "says what is missing also to who goes on from what they put away" $ do
            let whole = field "ok" (see [(annaHere, annaEvents), (brunoHere, brunoEvents)] 5000)
                put = whole >>= field "kept"
                had i = maybe (-1) (\case Number n -> truncate n; _ -> -1) (put >>= field "have" >>= field (Key.fromText i))
                on remembered =
                    seeAbout
                        [("from", fromJust (put >>= field "point")), ("remembered", toJSON (remembered :: [(Text, Integer)])), ("knew", Bool True)]
                        [(i, es) | (i, events) <- [(annaHere, annaEvents), (brunoHere, brunoEvents)], let es = drop (had i + 1) events, not (null es)]
                        5000
                gone remembered = field "ok" (on remembered) >>= field "missing"
            gone [] `shouldBe` Just Null
            -- the last that was put away is there
            gone [(addDigest, 2000)] `shouldBe` Just Null
            (gone [(addDigest, 2000), (approveDigest, 3000)] >>= field "count") `shouldBe` Just (Number 1)
            -- and nothing is put away on it
            (field "ok" (on [(approveDigest, 3000)]) >>= field "kept") `shouldBe` Just Null
            (field "ok" (on []) >>= field "kept") `shouldSatisfy` maybe False (/= Null)
        it "has what concerns the money locked, and opens it for its members" $ do
            let deposit = ask depositing
                shown = field "ok" (see [(annaHere, annaEvents <> [ok "event" deposit]), (brunoHere, brunoEvents)] 5000)
            written (ok "event" deposit) `shouldNotSatisfy` (\w -> "deposit" `T.isInfixOf` w || "1234" `T.isInfixOf` w)
            (shown >>= field "money" >>= field "accounts" >>= field (Key.fromText brunoHere)) `shouldBe` Just (Number 1234)
            (shown >>= field "notCounted") `shouldBe` Just (toJSON ([] :: [Value]))
        it "is not signed when the rules of the money refuse it, with the reason" $ do
            let tooMuch = signAgain [] annaEvents 3000 onAdded (moneyOf "withdraw")
            field "error" tooMuch `shouldNotBe` Nothing
            field "ok" tooMuch `shouldBe` Nothing
        it "says where it moved, only when its admins voted that address" $ do
            let there said head' events =
                    seeAt head' [("movedTo", said)] [(annaHere, events), (brunoHere, brunoEvents)] 5000
                moved said = field "ok" (there said approveDigest movedEvents) >>= field "movedTo"
            moved (String "gas.example.org") `shouldBe` Just (String "https://gas.example.org")
            -- the server it moved to says nothing: the group is at home there
            moved Null `shouldBe` Just Null
            field "error" (there (String "other.example.org") approveDigest movedEvents)
                `shouldBe` Just "groupNotBelievable"
            field "error" (there (String "gas.example.org") addDigest annaEvents)
                `shouldBe` Just "groupNotBelievable"
    describe "another server, as the web page reads and writes it" $ do
        it "is written as people write an address, and voted as one" $ do
            let placed typed = pageAnswer [("ask", "place"), ("written", String typed)]
                partOf name typed = field "ok" (placed typed) >>= field name
            partOf "address" " HTTPS://Gas.Example.org/ " `shouldBe` Just (String "gas.example.org")
            partOf "url" "gas.example.org" `shouldBe` Just (String "https://gas.example.org")
            partOf "url" "http://localhost:8080" `shouldBe` Just (String "http://localhost:8080")
            forM_ ["", "not a server", "gas.example.org/page"] $ \wrong ->
                field "error" (placed wrong) `shouldBe` Just (String "notAnAddress")
        it "takes a whole copy of a group, and says where its admins put it" $ do
            let read' = checkedCopy 5000 addDigest [annaEvents, brunoEvents]
                moved = checkedCopy 5000 addDigest [movedEvents, brunoEvents]
                said name v = field "ok" v >>= field name
            said "group" read' `shouldBe` Just (String group)
            said "movedTo" read' `shouldBe` Just Null
            said "holds" read' `shouldBe` Just (Bool True)
            said "address" moved `shouldBe` Just (String "gas.example.org")
            said "movedTo" moved `shouldBe` Just (String "https://gas.example.org")
            -- an older copy has not what came later
            said "holds" (checkedCopy 5000 approveDigest [annaEvents, brunoEvents])
                `shouldBe` Just (Bool False)
        it "refuses by name what is no copy, or does not hold together" $ do
            let why now kels = field "error" (checkedCopy now addDigest kels)
                whole = [annaEvents, brunoEvents]
            forM_ ["", "hello", "{}"] $ \text' ->
                field "error" (copyAsked 5000 addDigest text') `shouldBe` Just (String "notACopy")
            -- an action is missing from the middle of a history
            why 5000 [take 1 annaEvents <> drop 2 annaEvents, brunoEvents] `shouldBe` Just (String "badHistory")
            -- somebody who was added has no history in it
            why 5000 [annaEvents] `shouldBe` Just (String "badLine")
            why 5000 (whole <> [carlaEvents]) `shouldBe` Just (String "notOfThisGroup")
            why 1500 whole `shouldBe` Just (String "copyAhead")

    describe "what was kept of earlier readings, damaged" $
        it "costs time only: the group is read and signed in as if nothing was kept" $
            forM_ [toJSON [5 :: Int], Number 5, String "x", object [], Null] $ \kept -> do
                let reading = seeing [(annaHere, annaEvents), (brunoHere, brunoEvents)] 5
                (kept, isJust (field "ok" (ask (reading <> [("checked", kept)])))) `shouldBe` (kept, True)
                (kept, isJust (field "ok" (ask (depositing <> [("checked", kept)])))) `shouldBe` (kept, True)

    describe "a history of a newer kind beside a false one" $
        it "tells the false one, whatever their order" $ do
            newer <- LB.readFile "test/newer/history.json" >>= maybe (fail "no history") pure . decode :: IO [Value]
            let read' histories = seeing histories 5
                said fields = field "error" (ask fields)
                false = said (read' [(annaHere, annaEvents), (brunoHere, [])])
            said (read' [(annaHere, annaEvents), (brunoHere, newer)]) `shouldBe` Just (String "newerKind")
            false `shouldNotBe` Just (String "newerKind")
            said (read' [(annaHere, newer), (brunoHere, [])]) `shouldBe` false
            said (read' [(annaHere, []), (brunoHere, newer)]) `shouldBe` false
            -- when signing, too: one's own history newer, another's false
            let own = signing [] newer 3000 onAdded (moneyOf "deposit") <> [("histories", object [Key.fromText brunoHere .= ([] :: [Value])])]
            said own `shouldBe` false
  where
    questionsAsked = describe "the questions asked of the page's rules and of the program's" $ do
        update <- runIO (lookupEnv "UPDATE_QUESTIONS")
        when (update == Just "1") . runIO . forM_ questions $ \(name, fields) ->
            LB.writeFile (stored name) (encode (KeyMap.fromList fields) <> "\n")
        committed <- runIO (listDirectory "test/questions")
        it "are committed, and none is left over" $
            length committed `shouldBe` length questions
        forM_ questions $ \(name, fields) ->
            it (name <> if refused name then ", which is refused" else "") $ do
                asked <- LB.readFile (stored name)
                decode asked `shouldBe` Just (Object (KeyMap.fromList fields))
                isNothing (field "ok" (ask fields)) `shouldBe` refused name
    stored name = "test/questions/" <> name <> ".json"
    refused = ("refused-" `isPrefixOf`)
    -- What the two builds of the rules are compared on; written with
    -- UPDATE_QUESTIONS=1
    questions :: [(FilePath, [(Key, Value)])]
    questions =
        [ ("identity-founder", identifying anna "aa" Null)
        , ("identity-joining", identifying bruno "bb" (String group))
        , ("sign-genesis", signing [] [ok "event" founderAsked] 1000 Null (object ["t" .= ("genesis" :: Text), "config" .= rules, "server" .= aServer]))
        , ("sign-add", signing [] [ok "event" founderAsked, ok "event" genesis] 2000 (object ["group" .= group, "head" .= genesisDigest]) (object ["t" .= ("add" :: Text), "member" .= brunoHere]))
        , ("sign-deposit", depositing)
        , ("see", seeing [(annaHere, annaEvents), (brunoHere, brunoEvents)] 5)
        , ("see-deposit", seeing [(annaHere, annaEvents <> [ok "event" (ask depositing)]), (brunoHere, brunoEvents)] 900000)
        , ("offered", [("ask", "offered"), ("text", String "Here it is:\n{\"note\":\"\",\"terms\":{\"minBoxes\":40},\"goods\":[{\"code\":\"f1\",\"title\":\"Flour\",\"measure\":\"gram\",\"price\":180,\"per\":1000,\"tax\":400,\"box\":5000}]}\nDone.")])
        , ("refused-offered-without-goods", [("ask", "offered"), ("text", String "{\"note\":\"\",\"terms\":{}}")])
        , ("cost", [("ask", "cost"), ("goods", toJSON [flour]), ("lines", toJSON [object ["code" .= ("f1" :: Text), "quantity" .= (3000 :: Int)]])])
        , ("holds", [("ask", "holds"), ("identity", String annaHere), ("history", toJSON annaEvents), ("signed", String addDigest)])
        , ("replace", [("ask", "replace"), ("secrets", toJSON (map secretText (anna <> bruno))), ("tag", "aa"), ("history", toJSON annaEvents)])
        , ("lock", [("ask", "lock"), ("password", String pass), ("kept", keeping), ("random", noise)])
        , ("unlock", [("ask", "unlock"), ("password", String pass), ("file", locked)])
        , ("refused-unlock-with-another-password", [("ask", "unlock"), ("password", "another"), ("file", locked)])
        , ("refused-see-wrong-history", seeing [(annaHere, annaEvents), (brunoHere, carlaEvents)] 5)
        , ("refused-withdraw", signing [] annaEvents 3000 onAdded (moneyOf "withdraw"))
        , ("refused-not-a-question", [("ask", "nothing")])
        ]
    keeping = object ["secrets" .= map secretText anna, "identities" .= ([] :: [Value]), "names" .= object []]
    noise = toJSON [T.replicate 64 "1", T.replicate 64 "2"]
    locked = fromJust (field "ok" (ask [("ask", "lock"), ("password", String pass), ("kept", keeping), ("random", noise)]))
    onAdded = object ["group" .= group, "head" .= addDigest]
    flour = object ["code" .= ("f1" :: Text), "title" .= ("Flour" :: Text), "measure" .= ("gram" :: Text), "price" .= (180 :: Int), "per" .= (1000 :: Int), "tax" .= (400 :: Int)]
    moneyOf t = object ["t" .= ("app" :: Text), "data" .= object ["t" .= (t :: Text), "member" .= brunoHere, "amount" .= (1234 :: Int)]]
    depositing = signing [] annaEvents 3000 onAdded (moneyOf "deposit")
    anna = [secretOf 1]
    bruno = [secretOf 2]
    carla = [secretOf 3]
    pass = "sei parole a caso" :: Text

    -- Anna creates a group and adds Bruno, as the page would.
    identified secrets tag joining = ask (identifying secrets tag joining)
    identifying secrets tag joining =
        [ ("ask", "identity")
        , ("secrets", toJSON (map secretText secrets))
        , ("tag", String tag)
        , ("group", joining)
        ]
    founderAsked = identified anna "aa" Null
    annaHere = text (ok "identity" founderAsked)
    group = annaHere
    brunoAsked = identified bruno "bb" (String group)
    brunoHere = text (ok "identity" brunoAsked)
    brunoEvents = [ok "event" brunoAsked]
    carlaEvents = [ok "event" (identified carla "cc" (String group))]
    genesis =
        signAs [ok "event" founderAsked] 1000 Null $
            object ["t" .= ("genesis" :: Text), "config" .= rules, "server" .= aServer]
    genesisDigest = text (ok "signed" genesis)
    added =
        signAs [ok "event" founderAsked, ok "event" genesis] 2000 (object ["group" .= group, "head" .= genesisDigest]) $
            object ["t" .= ("add" :: Text), "member" .= brunoHere]
    addDigest = text (ok "signed" added)
    annaEvents = [ok "event" founderAsked, ok "event" genesis, ok "event" added]
    -- Then Anna, the only admin, proposes to move and approves
    proposed =
        signAs annaEvents 3000 (object ["group" .= group, "head" .= addDigest]) $
            object ["t" .= ("propose" :: Text), "mutation" .= object ["t" .= ("move" :: Text), "to" .= ("gas.example.org" :: Text), "key" .= aServer]]
    proposedDigest = text (ok "signed" proposed)
    approved =
        signAs (annaEvents <> [ok "event" proposed]) 3001 (object ["group" .= group, "head" .= proposedDigest]) $
            object ["t" .= ("approve" :: Text), "proposal" .= proposedDigest]
    approveDigest = text (ok "signed" approved)
    movedEvents = annaEvents <> [ok "event" proposed, ok "event" approved]
    copyAsked now holding written' =
        pageAnswer
            [ ("ask", "copy")
            , ("copy", String written')
            , ("holds", String holding)
            , ("now", Number now)
            ]
    checkedCopy now holding kels =
        copyAsked now holding . written $
            object ["copy" .= ("kelgroups 1" :: Text), "group" .= group, "kels" .= (kels :: [[Value]])]
    signAs = signAgain []
    -- Two attempts differ by their time, as after a conflict
    attempt tried events =
        signAgain tried events (if null tried then 3000 else 3001) (object ["group" .= group, "head" .= addDigest]) $
            object ["t" .= ("present" :: Text)]
    signAgain :: [Text] -> [Value] -> Integer -> Value -> Value -> Value
    signAgain tried events time place payload = ask (signing tried events time place payload)
    signing :: [Text] -> [Value] -> Integer -> Value -> Value -> [(Key, Value)]
    signing tried events time place payload =
        [ ("ask", "sign")
        , ("tried", toJSON tried)
        , ("history", toJSON events)
        , ("secrets", toJSON (map secretText anna))
        , ("tag", "aa")
        , ("time", toJSON time)
        , ("place", place)
        , ("payload", payload)
        , ("histories", object [Key.fromText i .= es | place /= Null, (i, es) <- [(brunoHere, brunoEvents), (annaHere, events)]])
        , ("random", toJSON [T.replicate 64 (T.pack (show (time `mod` 10))), T.replicate 64 "a"])
        ]
    see = seeAbout []
    seeAbout = seeAt addDigest
    seeAt latest more histories now = ask (seeingAt latest histories now <> more)
    seeing = seeingAt addDigest
    seeingAt latest histories now =
        [ ("ask", "see")
        , ("group", String group)
        , ("head", String latest)
        , ("histories", object [Key.fromText i .= es | (i, es) <- histories])
        , ("now", Number now)
        , ("identity", String annaHere)
        , ("secrets", toJSON (map secretText anna))
        , ("tag", "aa")
        ]
    rules =
        object
            [ "silence" .= (86400 :: Int)
            , "wait" .= (3600 :: Int)
            , "threshold" .= object ["t" .= ("moreThan" :: Text), "num" .= (1 :: Int), "den" .= (2 :: Int)]
            , "rules" .= (2 :: Int)
            ]
    ask fields = fromJust (decode (answer (encode (KeyMap.fromList fields))))
    ok name v = maybe (error (show v)) id (field "ok" v >>= field name)
    text (String t) = t
    text v = error (show v)
    with name value = \case
        Object o -> Object (KeyMap.insert name value o)
        v -> v
    -- One digit of it is another
    altered name v = case field name v of
        Just (String t) -> with name (String (T.map (\c -> if c == '0' then '1' else c) (T.take 40 t) <> T.drop 40 t)) v
        _ -> error (show v)
    written = TE.decodeUtf8 . LB.toStrict . encode

    -- Rotate towards the newest secret, at most so many times
    replacedUpTo :: Int -> [Secret] -> Text -> MemberKel -> IO (MemberKel, Int)
    replacedUpTo most secrets tag = go 0
      where
        go n kel = case replacement secrets tag kel of
            Nothing -> fail "these secrets hold no key of this history"
            Just Nothing -> pure (kel, n)
            Just (Just e)
                | n >= most -> pure (kel, n)
                | otherwise -> either (fail . show) (go (n + 1)) (rotate kel e)
    replaced = replacedUpTo 10

field :: Key -> Value -> Maybe Value
field name = \case
    Object o -> KeyMap.lookup name o
    _ -> Nothing

isLeft' :: Either a b -> Bool
isLeft' = either (const True) (const False)

base64Url :: BS.ByteString -> Text
base64Url = TE.decodeUtf8 . convertToBase Base64URLUnpadded

secretOf :: Word8 -> Secret
secretOf n = fromJust (secretFromBytes (BS.pack (n : replicate 31 7)))

made :: Purpose -> [Secret] -> Text -> SignedEvent
made purpose secrets tag = fromJust (identityFor purpose Nothing secrets tag)

-- | The key of a server. One of small order, as a D and all As, is none.
aServer :: Text
aServer = "DIqI4910CfGV_VLbLTy6XXLKZwm_HZQSG_N0iAG0D29c"

replayed :: [SignedEvent] -> MemberKel
replayed (e : es) = either (error . show) id (replayKel e es)
replayed [] = error "no events"

prefixOf :: SignedEvent -> Text
prefixOf = eventPrefix . event

-- | One question of the page, and its answer.
pageAnswer :: [(Key.Key, Value)] -> Value
pageAnswer = fromJust . decode . answer . encode . KeyMap.fromList

wireOf :: SignedEvent -> Value
wireOf = fromJust . decode . encodingToLazyByteString . encodeSignedEvent

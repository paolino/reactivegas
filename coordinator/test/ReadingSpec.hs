module ReadingSpec (
    spec,
    aGroupAsSeen,

    -- * A world to sign in
    World,
    Person,
    anna,
    bruno,
    person,
    joining,
    idOf,
    together,
    with,
    later,
    sees,
    seesCutAt,
    seesOnce,
    anchorOf',
    record,
    put,
    signs,
    arranges,
    written,
    cheats,
    forces,
    nobody,
    withTheMill,
    fromTheMill,
    signingAt,
    lastAction,
    right,
) where

import Control.Monad (forM_)
import Data.Aeson (Value (Array, Number, Object, String), decode, encode, object, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Either (fromLeft)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import KelGroups.Address (address)
import KelGroups.App (AppRules (..))
import KelGroups.Group (Action (locking), Checkpoint (pointPeople), Config (..), Group (acceptedKey, groupRoster), Locking (keyChange), Move (..), Mutation (..), Payload (Add, App, Approve, Come, Genesis, Leave, Present, Propose), ThresholdRule (..), actionAnchor, chainActions)
import KelGroups.Group qualified as Group (admins)
import KelGroups.Group qualified as Payload (Payload (..))
import KelGroups.Kel (KelRefusal (NewerKind), MemberKel, Standing (..), appendInteraction, fromStanding, kelEvents, kelPrefix, replayKel, replayOn, tip)
import KelGroups.Kel.Codec (encodeSignedEvent)
import KelGroups.Pieces (Piece (..), decodeKeyTold, encodeKeyTold, keysTold, pieceOf)
import KelGroups.Reading (Fresh, Program (..), Reading (..), checkTag, write)
import KelGroups.Replay (From (Founding), lineOf)
import KelGroups.Said (Answer (Last), Said (saidText), say)
import KelGroups.ServerKey (ServerSigner, signerFrom, signerKey)
import KelGroups.Vote.Types (Ballot (..))
import Keri.Event (InceptionData (InceptionData, anchors))
import Keri.Event qualified as Keri
import Keri.Event.Inception (InceptionConfig (..), mkInception)
import Keri.Event.Serialize (serializeEvent)
import Keri.Kel (SignedEvent (..))
import Reactivegas.Buying (Buying)
import Reactivegas.Buying qualified as Buying
import Reactivegas.Changes
import Reactivegas.Identity
import Reactivegas.Json (encodeEvent)
import Reactivegas.Kept
import Reactivegas.Money
import Reactivegas.Move qualified as Move
import Reactivegas.Page (answer, encodeGroup)
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading
import Reactivegas.Request (Request (..), newcomer, writeRequest)
import Reactivegas.Rows (decodeRow, encodeRow, listsOf, rowsOf)
import Reactivegas.ServerWord
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson (encodeBuyingEvent)
import Reactivegas.Waiting (electionsStall)
import Reactivegas.Walk (walk, walkOn)
import Test.Hspec hiding (pending)

-- | Anna's group, with Bruno in it, as the histories a server has.
data World = World
    { kels :: Map.Map Text MemberKel
    , end :: Text
    , count :: Integer
    , program :: Program Buying
    -- ^ What its members read it with
    }

-- | The key the group accepted when it was founded, and another server.
theServer, anotherServer :: ServerSigner
theServer = either error id (signerFrom (B.replicate 32 1))
anotherServer = either error id (signerFrom (B.replicate 32 2))

data Person = Person {secret :: Secret, tag :: Text, inception' :: MemberKel}

spec :: Spec
spec = describe "a group read by its members" $ do
    it "is the same money for everybody" $ do
        let w = busy
        moneyOf anna w `shouldBe` moneyOf bruno w
        fmap (balance (idOf bruno) . accounts) (moneyOf anna w) `shouldBe` Right 400
        fmap commonFund (moneyOf anna w) `shouldBe` Right 100

    describe "what the server signs of it" $ do
        let w = busy
            seen = either (error . show) id (sees anna w)
            group = idOf anna
            actions = actionsOf seen
            (n, newest) = (length actions, fst (last actions))
            worthOf = worth (acceptedKey (latest seen)) group actions
            signs signer moment (many, latest') = say signer (Last group many latest' moment)
            here = signs theServer 9000 (n, newest)
        it "is kept when it is the group's, with the key the group accepted" $ do
            worthOf (Just here) `shouldBe` Agreed here
        it "is worth nothing with another key, another line, or none" $ do
            worthOf (Just (signs anotherServer 9000 (n, newest))) `shouldBe` OtherKey (signerKey anotherServer)
            worthOf (Just (signs theServer 9000 (n + 1, newest))) `shouldBe` Denied
            worthOf (Just (signs theServer 9000 (n, fst (head actions)))) `shouldBe` Denied
            worthOf (Just (say theServer (Last "another" n newest 9000))) `shouldBe` Denied
        it "is worth nothing when it names fewer actions than are shown, true as it is of those" $ do
            worthOf (Just (signs theServer 9000 (1, fst (head actions)))) `shouldBe` Denied
            worthOf (Just (signs theServer 9000 (n - 1, fst (actions !! (n - 2))))) `shouldBe` Denied
        it "is worth nothing when it was changed, or is not there" $ do
            worthOf (Just here{saidText = saidText (signs theServer 9001 (n, newest))}) `shouldBe` Unsigned
            worthOf Nothing `shouldBe` Unsigned
        it "is the proof, when the group shown later has not what it said" $ do
            let fewer = init actions
                said b = (\Broken{signedAt, signedCount} -> (signedAt, signedCount)) <$> b
            said (broken group (Just here) Nothing fewer) `shouldBe` Just (9000, n)
            said (broken group (Just here) Nothing (fewer <> [("another", 9100)])) `shouldBe` Just (9000, n)
            said (broken group (Just here) (Just here) actions) `shouldBe` Nothing
            said (broken group (Just here) Nothing (actions <> [("another", 9100)])) `shouldBe` Nothing
            said (broken group Nothing (Just here) fewer) `shouldBe` Nothing
        it "accuses only the server that signed it, by its key" $ do
            let fewer = init actions
                another = (\Broken{byAnother} -> byAnother) <$> broken group (Just here) (Just (signs anotherServer 9000 (n - 1, fst (last fewer)))) fewer
            another `shouldBe` Just True
            ((\Broken{byAnother} -> byAnother) <$> broken group (Just here) (Just here) fewer) `shouldBe` Just False
            ((\Broken{byAnother} -> byAnother) <$> broken group (Just here) Nothing fewer) `shouldBe` Just False

    it "meets a group made with an earlier trial version with one sentence" $ do
        let old = Config{silence = 86400, wait = 3600, threshold = MoreThan 1 2, rulesVersion = 1}
        fromLeft "read" (sees anna (put anna (Genesis old (signerKey theServer)) nobody))
            `shouldBe` "This group was made with an earlier trial version, and has to be started again."

    it "says of a group locked in a newer way to get the newer program, not to distrust the server" $ do
        let three = with [carla] together
            honest = right (anchorOf' anna (Add (idOf carla)) three)
        fromLeft "read" (sees anna (record anna (byANewerRecipe honest) three))
            `shouldBe` "This group locks its key in a newer way than this program knows. Get the newer one."

    describe "a file of a group, on the page and by recover" $ do
        let told file =
                ( fromLeft "taken" (Move.checked 100000 file)
                , asked file "error"
                , asked file "detail"
                )
            asked file name = case decode (answer (encode (question file))) of
                Just (Object o) | Just (String said) <- KeyMap.lookup name o -> said
                other -> error (show other)
            question file =
                object
                    [ "ask" .= ("copy" :: Text)
                    , "copy" .= decodeUtf8 (LB.toStrict file)
                    , "holds" .= ("" :: Text)
                    , "now" .= (100000 :: Integer)
                    ]

        it "tells one locked in a newer way as that, not as broken" $ do
            let three = with [carla] together
                honest = right (anchorOf' anna (Add (idOf carla)) three)
                newer = record anna (byANewerRecipe honest) three
                sentence = "This group locks its key in a newer way than this program knows. Get the newer one."
            told (fileOf (put anna (Add (idOf carla)) three)) `shouldSatisfy` \(said, _, _) -> said == "taken"
            told (fileOf newer) `shouldBe` (sentence, "newerRecipe", sentence)

        it "tells one from before the second key as made by an older version" $ do
            file <- LB.readFile "test/older/group.json"
            let sentence = "This group was made by an older version, which this one does not read."
            told file `shouldBe` (sentence, "groupOfBefore", sentence)

    -- A newer program made it: it may be right, and is never told as false
    describe "a kind of key this program does not know" $ do
        let sentence = "This history holds a kind of key this program does not know, so it cannot say whether it is right; a newer version may."
            asks question = case decode (answer (encode (object question))) of
                Just (Object o) -> (KeyMap.lookup "error" o, KeyMap.lookup "detail" o)
                other -> error (show other)
            told file =
                ( fromLeft "taken" (Move.checked 100000 file)
                , asks ["ask" .= ("copy" :: Text), "copy" .= decodeUtf8 (LB.toStrict file), "holds" .= ("" :: Text), "now" .= (100000 :: Integer)]
                )
            newer = (Just (String "newerKind"), Just (String sentence))
            wireOf = fromJust . decode . encodingToLazyByteString . encodeSignedEvent :: SignedEvent -> Value

        it "is made by a newer program, as kelgroups says of it" $
            either Just (const Nothing) (replayKel ofANewerKind []) `shouldBe` Just NewerKind

        -- The journeys give the page and the terminal these, as a newer
        -- program's
        it "is written where the journeys take it from" $ do
            LB.readFile "test/newer/history.json" `shouldReturn` encode [wireOf ofANewerKind]
            readFile "test/newer/request.txt" `shouldReturn` T.unpack (writeRequest (Request (idOf anna) ofANewerKind Nothing))

        it "is told as that in the history of somebody in a file" $ do
            let file = encode (object ["copy" .= ("kelgroups 1" :: Text), "group" .= idOf anna, "kels" .= [[wireOf ofANewerKind]]])
            told file `shouldBe` (sentence, newer)

        it "is told as that where an action names a server key written a newer way" $ do
            let three = with [carla] together
                honest = right (anchorOf' anna (Add (idOf carla)) three)
                old = kels three Map.! idOf anna
                later = fromJust (interaction (seedsOf anna) (byANewerKind honest) old)
                events = map wireOf (kelEvents old <> [later])
                file = encode (object ["copy" .= ("kelgroups 1" :: Text), "group" .= idOf anna, "kels" .= [events]])
            told file `shouldBe` (sentence, newer)
            asks ["ask" .= ("written" :: Text), "group" .= idOf anna, "history" .= events] `shouldBe` newer

        it "is told as that in a history that is shown" $
            asks ["ask" .= ("written" :: Text), "group" .= idOf anna, "history" .= [wireOf ofANewerKind]]
                `shouldBe` newer

        it "is told as that in a request to join, not as a damaged one" $ do
            let asked = Request (idOf anna) ofANewerKind Nothing
            newcomer (idOf anna) asked `shouldBe` Left sentence
            asks ["ask" .= ("asked" :: Text), "group" .= idOf anna, "request" .= writeRequest asked]
                `shouldBe` newer

    it "makes no copies again for a change of key whose check it kept" $ do
        let three = with [carla] together
            added = right (anchorOf' anna (Add (idOf carla)) three)
            wrong@World{kels} = record anna (spoiltFor (idOf carla) added) three
            a = last (chainActions (right (lineOf Founding kels (idOf anna) (lastAction wrong))))
            before = listToMaybe (readKeys (reading (right (sees bruno together))))
            -- the name of a wrong one, which no program keeps: it shows
            -- that the copies are not looked at
            forged = checkTag kels a before (fromJust (keyChange (locking a)))
        fmap (lastGood . reading) (sees bruno wrong) `shouldBe` Right False
        fmap (lastGood . reading) (seesWith (Set.singleton forged) bruno wrong) `shouldBe` Right True

    it "does not sign what the rules of the money refuse" $
        anchorOf anna (Withdraw (idOf bruno) 1) together `shouldSatisfy` either (T.isInfixOf "Refused") (const False)

    it "counts for nothing, alike for everybody, what an altered program signs" $ do
        let honest = signs anna (Deposit (idOf bruno) 700) together
            greedy = cheats bruno buyingProgram{version = const (Just anything)} honest
            mistaken = cheats bruno buyingProgram{version = const (Just anything), print' = const "other accounts"} honest
        forM_ [(greedy, "it breaks the rules of the money"), (mistaken, "whoever signed it saw other accounts")] $ \(w, said) -> do
            forM_ [anna, bruno] $ \who -> do
                moneyOf who w `shouldBe` moneyOf anna honest
                fmap (map (\n -> (by n, reason (why n))) . notCounted) (sees who w) `shouldBe` Right [(idOf bruno, said)]
            -- and the others go on
            fmap (balance (idOf bruno) . accounts) (moneyOf bruno (signs anna (Deposit (idOf bruno) 1) w))
                `shouldBe` Right 701

    it "has the same fingerprint on every machine" $
        fmap (\s -> fingerprint Buying.nothingYet{Buying.money = money s, Buying.supply = supply s}) (sees bruno busy) `shouldBe` Right "FNpWB978eIbTW4BO21JuaL3gKgQBr5g6qpIt_Xmsw9gj"

    it "tells a member that the buyer changed or refused their pledge, and keeps the vote" $ do
        let voted = signs anna (CastBallot "q" Assent) (signs anna (AskBound "q" (ClosePermission "oil")) pledged)
            raised = signs anna (CorrectPledge (idOf bruno) "oil" 400) voted
        fmap pledgesChanged (changed bruno raised)
            `shouldBe` Right [PledgeChange "oil" (idOf anna) 300 400 False]
        -- the buyer changed nothing of their own
        fmap pledgesChanged (changed anna raised) `shouldBe` Right []
        -- a pledge refused is said to whoever made it, and to nobody else
        let oats = signs bruno (MakePledge (idOf bruno) "oats" 5) (signs anna (OpenPurchase "oats") pledged)
            refused = signs anna (RefusePledge (idOf bruno) "oats") oats
        fmap pledgesChanged (changed bruno refused) `shouldBe` Right [PledgeChange "oats" (idOf anna) 5 0 True]
        fmap pledgesChanged (changed anna refused) `shouldBe` Right []
        -- what they sign elsewhere does not hide it, a new pledge there does
        let elsewhere = signs bruno (MakePledge (idOf bruno) "rice" 1) (signs anna (OpenPurchase "rice") refused)
        fmap pledgesChanged (changed bruno elsewhere) `shouldBe` Right [PledgeChange "oats" (idOf anna) 5 0 True]
        fmap pledgesChanged (changed bruno (signs bruno (MakePledge (idOf bruno) "oats" 4) elsewhere)) `shouldBe` Right []
        fmap pledgesChanged (changed bruno (signs anna (FailPurchase "oats") elsewhere)) `shouldBe` Right []
        -- who left meanwhile and came back is told of nothing older: that
        -- money went to the common fund
        let gone = signs anna (RefusePledge (idOf bruno) "oats") (put bruno Leave oats)
        fmap pledgesChanged (changed bruno (put anna (Add (idOf bruno)) gone)) `shouldBe` Right []
        -- and the member has seen it once they sign again
        fmap pledgesChanged (changed bruno (signs bruno (MakePledge (idOf bruno) "rice" 1) (signs anna (OpenPurchase "rice") raised)))
            `shouldBe` Right []

    it "leaves the members the silence less the wait and five minutes to approve an election" $
        for_ [(659, 360), (660, 360), (661, 360), (720, 360), (360, 360), (1209600, 259200)] $ \(silence, wait) -> do
            let settings = Config{silence, wait, threshold = MoreThan 1 2, rulesVersion = 2}
                three = put anna (Add (idOf carla)) (with [carla] (togetherWith settings))
                proposed = put bruno (Propose (Elect (idOf bruno))) (later (silence + 1) three)
                -- Carla approves this long after Bruno, who is proposed, last signed
                elected after = fmap chosen (changed anna (later (wait + 1000) approved))
                  where
                    approved = put carla (Approve (end proposed)) (later (after - 1) proposed)
                left = silence - wait - 300
            electionsStall settings `shouldBe` (left <= 0)
            if left > 0
                then (elected left, elected (left + 1)) `shouldBe` (Right [idOf bruno], Right [])
                else elected 1 `shouldBe` Right []

    it "is the same to who put it away at any action, whatever was written of the producers" $ do
        let known = Producers.Record "The mill" "Down the road" []
            better = known{Producers.recordAbout = "Up the hill"}
            notes p = put p . App . encodeBuyingEvent . Buying.OfProducer
            opens p c offer request = put p (App (encodeBuyingEvent (Buying.OpenFrom c "1" offer request (Just 90000) Nothing)))
            pasta = Supply.Good "p" "Pasta" Supply.Piece 95 1 400 Nothing
            some = [Supply.Line "p" 2]
            settings = Config{silence = 86400, wait = 3600, threshold = MoreThan 1 2, rulesVersion = 5}
            started = put anna (Add (idOf bruno)) (put anna (Genesis settings (signerKey theServer)) nobody)
            steps =
                [ notes bruno (Producers.Introduce 1 known)
                , notes anna (Producers.Think "1" (Just (True, "On time")))
                , notes bruno (Producers.ProposeRecord "1" better)
                , notes anna (Producers.VoteRecord "1" Assent)
                , notes bruno (Producers.ProposeRecord "1" known)
                , notes anna (Producers.VoteRecord "1" Dissent)
                , put anna (App (encodeEvent (Deposit (idOf bruno) 1000)))
                , arranges anna (Supply.AddOffer "spring" "1" Nothing Nothing "" Supply.noTerms [pasta])
                , arranges bruno (Supply.AskFor "bread" "1" (Just "spring") "Who joins?" (Supply.Wish "" some))
                , opens anna "bread" (Just "spring") (Just "bread")
                , arranges bruno (Supply.PlaceOrder "bread" some)
                , arranges bruno (Supply.PlaceOrder "bread" [])
                , put anna Present
                , put anna (App (encodeEvent (FailPurchase "bread")))
                , notes bruno (Producers.ProposeRecord "1" known)
                , notes anna (Producers.TakeOff "1")
                , put anna Present
                ]
            worlds = scanl (flip ($)) started steps
        for_ [(p, w) | p <- [anna, bruno], w <- worlds] $ \(p, w) ->
            first (const ()) (() <$ seesCutAt (\n -> [1 .. n]) (\n -> [1 .. n]) False Set.empty p w) `shouldBe` Right ()

    it "asks the same of who reads the group in pieces, wherever its admins brought it" $ do
        let there name = right (address (name <> ".example"))
            comes p to = put p (Come (there to) (signerKey anotherServer))
            steps =
                [ put anna (Propose (Grant (idOf bruno)))
                , \w -> put anna (Approve (end w)) w
                , comes anna "one"
                , comes bruno "one"
                , put anna Present
                , put anna (Add (idOf carla))
                , comes bruno "two"
                , put carla Present
                , comes anna "two"
                , put bruno Present
                ]
            worlds = scanl (flip ($)) (with [carla] together) steps
            reads' p w = either (const False) (const True) (seesOnce Set.empty p w)
        -- every step counts, and is read by the admins
        [(p', length (filter (reads' p) worlds)) | (p', p) <- [(1 :: Int, anna), (2, bruno), (3, carla)]] `shouldBe` [(1, 11), (2, 11), (3, 5)]
        fmap (length . actionsOf) (seesOnce Set.empty anna (last worlds)) `shouldBe` Right (3 + length steps)
        for_ [(p, w) | w <- worlds, p <- [anna, bruno, carla], reads' p w] $ \(p, w) ->
            first (const ()) (() <$ seesCutAt (const []) (\n -> [1, 2, 3, n]) True Set.empty p w) `shouldBe` Right ()

    it "tells who the members chose as an admin, until the reader signs again" $ do
        let quiet = later 90000 together
            proposed = put bruno (Propose (Elect (idOf bruno))) quiet
            chose = later 4000 (put bruno (Approve (end proposed)) proposed)
        fmap chosen (changed anna proposed) `shouldBe` Right []
        fmap chosen (changed anna chose) `shouldBe` Right [idOf bruno]
        fmap chosen (changed bruno chose) `shouldBe` Right [idOf bruno]
        -- also when others have signed since
        fmap chosen (changed anna (put bruno Present (put bruno Present chose))) `shouldBe` Right [idOf bruno]
        fmap chosen (changed bruno (signs bruno (OpenPurchase "rice") chose))
            `shouldBe` Right []

    it "tells who the admins made an admin, also the one whose approval did it" $ do
        let proposed = put anna (Propose (Grant (idOf bruno))) (put anna (Add (idOf carla)) (with [carla] together))
            made = put anna (Approve (end proposed)) proposed
        fmap chosen (changed carla proposed) `shouldBe` Right []
        for_ [anna, bruno, carla] $ \p -> fmap chosen (changed p made) `shouldBe` Right [idOf bruno]
        fmap chosen (changed anna (put anna Present made)) `shouldBe` Right []

    it "says that a proposal was withdrawn only where its proposer signed that" $ do
        let why who = fmap (map goneWhy . stopped) . changed who
            ada = idOf anna
            ben = idOf bruno
            removing = put anna (Propose (Remove (idOf dora))) fourAdmins
            it' = end removing
            withdrawn = put anna (Payload.Withdraw it')
        why bruno (withdrawn (put bruno (Approve it') removing)) `shouldBe` Right [WithdrawnBy ada]
        -- also where it could change nothing any more, or was done by another
        why bruno (withdrawn (put dora Leave removing)) `shouldBe` Right [WithdrawnBy ada]
        let again = put bruno (Propose (Remove (idOf dora))) removing
            done = put carla (Approve (end again)) (put anna (Approve (end again)) again)
        why carla (withdrawn done) `shouldBe` Right [WithdrawnBy ada]
        -- the wait ends on a choice that cannot be made any more, and its
        -- proposer is the first who signs after it
        let five = foldl (\w p -> put anna (Add (idOf p)) w) (with [carla, dora, ezio] together) [carla, dora, ezio]
            quiet = foldl (\w p -> put p Present w) (later 5000 (put carla Present (later 80000 five))) [bruno, dora, ezio]
            choosing = put bruno (Propose (Elect (idOf carla))) (later 81000 quiet)
            chosen' = foldl (\w p -> put p (Approve (end choosing)) w) choosing [dora, ezio]
            over = later 5000 (put dora Present (later 1500 chosen'))
        why dora over `shouldBe` Right [NotDone]
        why dora (put bruno Present over) `shouldBe` Right [NotDone]
        why ezio (put bruno (Payload.Withdraw (end choosing)) chosen') `shouldBe` Right [WithdrawnBy ben]
        -- the last admin gives the role up: it ends with their own yes
        let two = grant [anna] bruno (put anna (Add (idOf carla)) (with [carla] together))
            leaving = put anna (Propose (Revoke ada)) two
            last' = put anna (Approve (end leaving)) (put bruno Leave leaving)
        why carla last' `shouldBe` Right [NotDone]

    it "tells who did not count when a vote passed" $ do
        let two = put anna (Approve (end proposed)) proposed
            proposed = put anna (Propose (Grant (idOf bruno))) pledged
            asked = signs anna (AskBound "q" (ClosePermission "oil")) two
            alone = signs anna (CastBallot "q" Assent) asked{count = count asked + 90000}
            both = signs bruno (CastBallot "q" Assent) (signs anna (CastBallot "q" Assent) asked)
        fmap (Map.lookup "oil" . votedWithout) (changed anna alone) `shouldBe` Right (Just [idOf bruno])
        fmap (Map.lookup "oil" . votedWithout) (changed anna both) `shouldBe` Right Nothing

    it "tells who took a vote back, until another is asked" $ do
        let two = put anna (Approve (end proposed)) proposed
            proposed = put anna (Propose (Grant (idOf bruno))) pledged
            asked = signs anna (AskBound "q" (ClosePermission "oil")) two
            back = signs anna (RenounceQuestion "q") asked
            again = signs anna (AskBound "q2" (ClosePermission "oil")) back
            taken = fmap (Map.lookup "oil" . takenBack) . changed bruno
        taken asked `shouldBe` Right Nothing
        taken back `shouldBe` Right (Just (idOf anna))
        taken again `shouldBe` Right Nothing

    it "still tells it when the vote passed with time and somebody acted since" $ do
        let two = put anna (Approve (end proposed)) proposed
            proposed = put anna (Propose (Grant (idOf bruno))) pledged
            voted = signs anna (CastBallot "q" Assent) (signs anna (AskBound "q" (ClosePermission "oil")) two)
            meanwhile = signs anna (OpenPurchase "rice") voted{count = count voted + 50000}
            after = signs anna (OpenPurchase "salt") meanwhile{count = count meanwhile + 40000}
        fmap (Map.lookup "oil" . votedWithout) (changed anna meanwhile) `shouldBe` Right Nothing
        fmap (Map.lookup "oil" . votedWithout) (changed anna after) `shouldBe` Right (Just [idOf bruno])

    it "names who was left out of the vote that decided, whatever goes silent or signs later" $ do
        let without = fmap (Map.lookup "oil" . votedWithout) . changed anna
        for_
            [ later 85000 twoYes
            , later 90000 twoYes
            , put anna Present (later 90000 twoYes)
            ]
            $ \w -> without w `shouldBe` Right (Just [idOf carla])

    it "puts the notice of a second vote on a purchase in place of the first" $ do
        let without = fmap (Map.lookup "oil" . votedWithout) . changed anna
            threeYes = signs dora (CastBallot "q" Assent) twoYes
            again = signs anna (AskBound "q2" (ClosePermission "oil")) threeYes
            yesAgain = signs bruno (CastBallot "q2" Assent) . signs anna (CastBallot "q2" Assent) $ again
        without threeYes `shouldBe` Right Nothing
        without (later 85000 yesAgain) `shouldBe` Right (Just [idOf carla])
        -- the first answer stands until the second one does
        let passed = later 85000 twoYes
            asked2 = signs anna (AskBound "q2" (ClosePermission "oil")) passed
            -- Carla is back, and is among those who say yes the second time
            all3 =
                signs carla (CastBallot "q2" Assent)
                    . signs bruno (CastBallot "q2" Assent)
                    . signs anna (CastBallot "q2" Assent)
                    . signs anna (AskBound "q2" (ClosePermission "oil"))
                    $ put carla Present passed
        without asked2 `shouldBe` Right (Just [idOf carla])
        without all3 `shouldBe` Right Nothing

    it "counts for a question only the ballots cast on it" $ do
        let two =
                signs anna (CastBallot "other" Assent)
                    . signs bruno (CastBallot "other" Assent)
                    . put dora Present
                    . later 2000
                    . signs carla (CastBallot "q" Dissent)
                    $ signs anna (AskBound "other" (ClosePermission "oil")) askedFour
        fmap (Map.lookup "oil" . votedWithout) (changed anna (later 85000 two))
            `shouldBe` Right (Just [idOf carla])
  where
    -- four admins, a purchase they are asked about, and two who said yes
    fourAdmins =
        grant [bruno, carla] dora
            . grant [bruno] carla
            . grant [anna] bruno
            . put anna (Add (idOf dora))
            . put anna (Add (idOf carla))
            $ with [carla, dora] together
    grant yes x w =
        let proposed = put anna (Propose (Grant (idOf x))) w
         in foldl (\w' p -> put p (Approve (end proposed)) w') proposed yes
    askedFour =
        signs anna (AskBound "q" (ClosePermission "oil")) $
            signs anna (OpenPurchase "oil") fourAdmins
    twoYes =
        signs bruno (CastBallot "q" Assent)
            . signs anna (CastBallot "q" Assent)
            . put dora Present
            . later 2000
            $ put carla Present askedFour
    busy =
        signs bruno (MakePledge (idOf bruno) "oil" 300)
            . signs anna (OpenPurchase "oil")
            . signs anna (DonateCash 100)
            $ signs anna (Deposit (idOf bruno) 700) together
    moneyOf who = fmap money . sees who
    changed who = fmap (\seen -> changesOf (idOf who) (latest seen) (walk seen)) . sees who
    pledged =
        signs anna (AcceptPledge (idOf bruno) "oil")
            . signs bruno (MakePledge (idOf bruno) "oil" 300)
            . signs anna (OpenPurchase "oil")
            $ signs anna (Deposit (idOf bruno) 700) together

anna, bruno, carla, dora, ezio :: Person
anna = person 1 "aa" Found
bruno = person 2 "bb" (Join (idOf anna))
carla = person 3 "cc" (Join (idOf anna))
dora = person 4 "dd" (Join (idOf anna))
ezio = person 5 "ee" (Join (idOf anna))

person :: Int -> Text -> Purpose -> Person
person n t purpose =
    Person s t (right (replayKel (fromJust (identityFor purpose Nothing [s] t)) []))
  where
    s = fromJust (secretFromBytes (B.replicate 32 (fromIntegral n)))

idOf :: Person -> Text
idOf = kelPrefix . inception'

seedsOf :: Person -> [Seed]
seedsOf p = keysFor [secret p] (tag p)

-- | Somebody who asked to join the group of this member.
joining :: Person -> Purpose
joining = Join . idOf

-- | The same world with the histories of these people too.
with :: [Person] -> World -> World
with people w@World{kels} =
    w{kels = Map.union kels (Map.fromList [(idOf p, inception' p) | p <- people])}

-- | This many seconds pass with nobody signing.
later :: Integer -> World -> World
later seconds w@World{count} = w{count = count + seconds}

right :: (Show e) => Either e a -> a
right = either (error . show) id

together :: World
together = togetherWith Config{silence = 86400, wait = 3600, threshold = MoreThan 1 2, rulesVersion = 2}

togetherWith :: Config -> World
togetherWith settings =
    put anna (Add (idOf bruno))
        . arranges anna (Supply.ProposeProducer "mill" "")
        $ put anna (Genesis settings (signerKey theServer)) nobody

-- | No group yet, and the histories of Anna and Bruno.
nobody :: World
nobody = World (Map.fromList [(idOf p, inception' p) | p <- [anna, bruno]]) "" 1 buyingProgram

{- | No group yet, and a program that starts with the mill on the list: for a
history of the money alone, which says nothing of producers.
-}
withTheMill :: World
withTheMill = nobody{program = buyingProgram{start = Buying.nothingYet{Buying.supply = listed}}}
  where
    listed = Supply.noSupply{Supply.producers = [Supply.Producer "mill" "" True Nothing]}

-- | The same world, about to be signed at this second.
signingAt :: Integer -> World -> World
signingAt second w = w{count = second}

-- | The digest of the group's last action.
lastAction :: World -> Text
lastAction = end

sees :: Person -> World -> Either Text Seen
sees = seesWith Set.empty

-- | From its history, and no other way.
seesOnce :: Set Text -> Person -> World -> Either Text Seen
seesOnce checked p World{kels, end, count, program} =
    first unreadable (seeGroupBy program (readerOf (idOf p) (seedsOf p)) (1000 + count) kels checked (idOf anna) end)

{- | The same, by who kept these names of checks. Every group that a test looks
at is also read by somebody who had put its history away half way, and just
before the end, and a short one by somebody who reads it in pieces, and nothing
may differ.
-}
seesWith :: Set Text -> Person -> World -> Either Text Seen
seesWith = seesCutAt (\n -> Set.toList (Set.fromList [n `div` 2, n - 1, n])) (\n -> [max 1 (n `div` 3) | n <= 15]) False

{- | The same, put away after each of these numbers of actions, by how many there
are, and read in pieces of each of these. What there is to ask is compared for
everything a person may know, or for what most know.
-}
seesCutAt :: (Int -> [Int]) -> (Int -> [Int]) -> Bool -> Set Text -> Person -> World -> Either Text Seen
seesCutAt cutsOf piecesOf everyKnowing checked p w@World{kels, end, count, program} = do
    seen <- seesOnce checked p w
    let many = length (actionsOf seen)
    case [d | n <- cutsOf many, d <- goingOnFrom n seen] <> [d | n <- piecesOf many, d <- inPieces n seen] of
        [] -> Right seen
        different -> error ("not the same group to who put its history away: " <> show (take 3 different))
  where
    -- what somebody is told who reads the group for the first time so many
    -- actions at a time, each piece by itself, beside what is told of the whole:
    -- the same, whatever they had seen of it before
    inPieces most seen =
        [ (most, "in pieces, " <> what)
        | hadSeen <- Set.fromList (take (length digests `div` 2) digests) : (if everyKnowing then [Set.empty, Set.fromList digests] else [])
        , what <- pieces hadSeen Nothing [] most
        ]
      where
        digests = map fst (actionsOf seen)
        signedAll = pastOn who noPast (fst (walkOn seen))
        everything = pastOn who signedAll (snd (walkOn seen))
        told = keysTold who (chain seen)
        pieces hadSeen before rows size =
            let have = maybe Map.empty (Map.map toInteger . keptHave) before
                since' = maybe (\_ kel -> kel) since before
                after = seeGroupFrom program (keptFrom <$> before)
             in case pieceOf kels (chain seen) have size of
                    Just Piece{pieceEnd, pieceEvents} ->
                        let known = Map.mapWithKey (\w' events -> maybe (replayed' events) (\k -> goneOn k w' events) before) pieceEvents
                         in case after (readerOfPiece (idOf anna) (map toldAgain told) (readerOf who (seedsOf p))) moment (known <> standingsOf before) checked (idOf anna) pieceEnd of
                                Left why -> ["a piece cannot be read: " <> unreadable why]
                                Right part ->
                                    let past = pastOn who (resumed before part) (fst (walkOn part))
                                     in case keptOf who (Just hadSeen) (known <> standingsOf before) part past of
                                            Left _ -> pieces hadSeen before rows (2 * size)
                                            Right made -> pieces hadSeen (decodeKept (encodeKept made)) (rows <> rowsOf (history past) (notCounted part)) most
                    Nothing -> case after (readerOf who (seedsOf p)) moment (Map.mapWithKey since' kels) checked (idOf anna) end of
                        Left why -> ["the last piece cannot be read: " <> unreadable why]
                        Right part ->
                            let (signed, timed) = walkOn part
                                now = pastOn who (resumed before part) signed
                                plain it = [(k, v) | (k, v) <- KeyMap.toList (fieldsOf it), k `notElem` ["movements", "over", "notCounted"]]
                             in [Key.toText k | ((k, v), (_, v')) <- zip (plain (encodeGroup who seen everything [])) (plain (encodeGroup who part (pastOn who now timed) [])), v /= v']
                                    <> ["the rows put away" | inLists' (rows <> rowsOf (history now) (notCounted part)) /= inLists' (rowsOf (history signedAll) (notCounted seen))]
                                    <> ["what is asked" | b <- befores hadSeen, h <- Held False False : (if everyKnowing then [Held True False, Held False True, Held True True] else []), questioned (questionOn who b h part) /= questioned (questionOn who b h seen)]
                                    <> ["what is put away next" | fmap encodeKept (hush (keptOf who Nothing (Map.mapWithKey since' kels) part now)) /= fmap encodeKept (hush (keptOf who Nothing kels seen signedAll))]
        befores hadSeen =
            [ Before hadSeen gone' knew agreed admins' heard
            | gone' <- [Nothing, Just "not here"]
            , knew <- True : [False | everyKnowing]
            , agreed <- Nothing : (if everyKnowing then map (Just . fst) (take 3 (reverse (actionsOf seen))) else [])
            , admins' <- Group.admins (groupRoster (latest seen)) : (if everyKnowing then [[], [idOf anna]] else [])
            , heard <- Nothing : [Just (snd (last (actionsOf seen))) | everyKnowing]
            ]
        questioned = fmap (\Question{yesTo, askedArrival} -> (yesTo, (\Arrival{arrivedAt, arrivedTo, arrivalDigest} -> (arrivedAt, arrivedTo, arrivalDigest)) <$> askedArrival))
        toldAgain = fromJust . parseMaybe decodeKeyTold . encodeKeyTold
        inLists' rs = Map.fromListWith (flip (<>)) [(list, [fmap encodeRow (decodeRow (encodeRow r))]) | r <- rs, list <- listsOf r]
        hush = either (const Nothing) Just
        goneOn k w' = case [s | s <- pointPeople (keptPoint k), standingPrefix s == w'] of
            s : _ -> right . replayOn (right (fromStanding s))
            [] -> replayed'
        standingsOf = maybe Map.empty (\k -> Map.fromList [(standingPrefix s, right (fromStanding s)) | s <- pointPeople (keptPoint k)])
    who = idOf p
    moment = 1000 + count
    whole known digest = seeGroupBy program (readerOf who (seedsOf p)) moment known checked (idOf anna) digest
    -- what somebody is told who reads the first actions, puts them away, and
    -- reads the rest later, beside what is told of the whole
    goingOnFrom n seen
        | n > 0
        , Right early <- whole before (fst (actionsOf seen !! (n - 1)))
        , past <- pastOn who noPast (fst (walkOn early))
        , Right made <- keptOf who Nothing before early past =
            let kept = fromJust (decodeKept (encodeKept made))
                known = Map.mapWithKey (since kept) kels
             in case seeGroupFrom program (Just (keptFrom kept)) (readerOf who (seedsOf p)) moment known checked (idOf anna) end of
                    Left why -> [(n, "it cannot be read: " <> unreadable why)]
                    Right later' ->
                        let (signed, timed) = walkOn later'
                            told = pastOn who (resumed (Just kept) later') signed
                            shown = joined (encodeGroup who early past []) (encodeGroup who later' (pastOn who told timed) [])
                         in [(n, "the actions") | map fst (actionsOf later') /= [d | (d, _) <- drop n (actionsOf seen)]]
                                <> [(n, Key.toText k) | (k, v) <- KeyMap.toList (fieldsOf (encodeGroup who seen everything [])), KeyMap.lookup k shown /= Just v]
                                <> [(n, "the rows put away") | inLists (rowsOf (history past) (notCounted early) <> rowsOf (history told) (notCounted later')) /= inLists (rowsOf (history signedAll) (notCounted seen))]
                                <> [(n, "what the server's word is worth") | (word, asWhole) <- words', worthAfter (earlier later') (signerKey theServer) (idOf anna) (actionsOf later') (Just word) /= asWhole]
                                <> [(n, "what is signed next") | signedOn known (Just later') /= signedOn kels (Just seen)]
                                <> [(n, "what is put away next") | either (const Nothing) (Just . encodeKept) (keptOf who Nothing known later' told) /= either (const Nothing) (Just . encodeKept) (keptOf who Nothing kels seen signedAll)]
        | otherwise = []
      where
        signedAll = pastOn who noPast (fst (walkOn seen))
        -- each as it is read again
        inLists rows = Map.fromListWith (flip (<>)) [(list, [fmap encodeRow (decodeRow (encodeRow r))]) | r <- rows, list <- listsOf r]
        signedOn histories' here =
            [ anchorOn payload >>= \a -> pure (LB.toStrict . encodingToLazyByteString . encodeSignedEvent <$> interaction (seedsOf p) a (histories' Map.! who))
            | let anchorOn = first (T.pack . show) . signedAnchor (readerOf who (seedsOf p)) histories' ((idOf anna,) <$> here) (fresh w) moment
            , payload <- [Present, App (written (Deposit (idOf bruno) 100)), Propose (Remove (idOf bruno))]
            ]
        -- the server names the last action, or another in its place
        words' =
            [ (word, worth (signerKey theServer) (idOf anna) (actionsOf seen) (Just word))
            | named <- [fst (last (actionsOf seen)), fst (head (actionsOf seen))]
            , let word = say theServer (Last (idOf anna) (length (actionsOf seen)) named 9000)
            ]
        everything = pastOn who signedAll (snd (walkOn seen))
        late = Set.fromList (map fst (drop n (actionsOf seen)))
        before = Map.map (\kel -> replayed' (takeWhile ((`Set.notMember` late) . Keri.eventDigest . event) (kelEvents kel))) kels
    since kept who' kel = case [s | s <- pointPeople (keptPoint kept), standingPrefix s == who'] of
        s : _ -> right (replayOn (right (fromStanding s)) (filter ((> standingSn s) . Keri.eventSequenceNumber . event) (kelEvents kel)))
        [] -> kel
    replayed' = \case
        e : es -> right (replayKel e es)
        [] -> error "a history with nothing in it"
    fieldsOf = \case
        Object o -> o
        _ -> error "not an object"
    -- what grows is told once: what was put away, and then what came
    joined one other = KeyMap.mapWithKey (rowsBefore (fieldsOf one)) (fieldsOf other)
    rowsBefore put k v
        | k `elem` ["movements", "over", "notCounted"]
        , Array new <- v
        , Just (Array old) <- KeyMap.lookup k put =
            Array (old <> new)
        | otherwise = v

-- | Anna's group as she reads it, to be rewritten by who needs another.
aGroupAsSeen :: Seen
aGroupAsSeen = either (error . T.unpack) id (sees anna together)

fresh :: World -> Fresh
fresh World{count} = fromJust (freshFrom (B.replicate 56 (fromIntegral count)))

-- | What an honest program signs, or why it does not.
anchorOf' :: Person -> Payload -> World -> Either Text Value
anchorOf' p payload w@World{kels, end, count} = do
    here <- if end == "" then pure Nothing else Just . (idOf anna,) <$> seesOnce Set.empty p w
    first (T.pack . show) $
        signedAnchor (readerOf (idOf p) (seedsOf p)) kels here (fresh w) (1000 + count) payload

anchorOf :: Person -> Event -> World -> Either Text Value
anchorOf p = anchorOf' p . App . written

-- | Nothing here refuses it: the histories are taken as a server gives them.
record :: Person -> Value -> World -> World
record p anchor w@World{kels, count} =
    w{kels = Map.insert (idOf p) kel kels, end = tip kel, count = count + 1}
  where
    old = kels Map.! idOf p
    kel = right (appendInteraction old (fromJust (interaction (seedsOf p) anchor old)))

put :: Person -> Payload -> World -> World
put p payload w = record p (right (anchorOf' p payload w)) w

signs :: Person -> Event -> World -> World
signs p = put p . App . written

-- | An event about producers, offers, requests or orders.
arranges :: Person -> Supply.Event -> World -> World
arranges p = put p . App . encodeBuyingEvent . Buying.OfSupply

-- | An event as it is signed: every purchase here is from the mill.
written :: Event -> Value
written = fromTheMill . encodeEvent

-- | The file of the group, as a member downloads it.
fileOf :: World -> LB.ByteString
fileOf World{kels} =
    encode $
        object
            [ "copy" .= ("kelgroups 1" :: Text)
            , "group" .= idOf anna
            , "kels" .= [map wire (kelEvents k) | k <- Map.elems kels]
            ]
  where
    wire :: SignedEvent -> Maybe Value
    wire = decode . encodingToLazyByteString . encodeSignedEvent

-- | The same change of key, with this member's copy wrong.
spoiltFor :: Text -> Value -> Value
spoiltFor who = inside "key" (inside "copies" each)
  where
    inside name f = \case
        Object o | Just v <- KeyMap.lookup name o -> Object (KeyMap.insert name (f v) o)
        v -> error ("no " <> show name <> " in " <> show v)
    each = \case
        Array copies -> Array (fmap spoil copies)
        v -> error ("no copies in " <> show v)
    spoil = \case
        Object o | KeyMap.lookup "for" o == Just (String who) -> Object (KeyMap.insert "copy" (String (T.replicate 1558 "A")) o)
        v -> v

{- | The first event of somebody whose next key is promised in a way of a
newer program: all that this program can check of it holds.
-}
ofANewerKind :: SignedEvent
ofANewerKind =
    SignedEvent{event = first', signatures = [(0, signWith current (serializeEvent first'))]}
  where
    secrets = [fromJust (secretFromBytes (B.replicate 32 9))]
    current = fromJust (listToMaybe (keysFor secrets "aa"))
    anchored = case event <$> identityFor Found Nothing secrets "aa" of
        Just (Keri.Inception InceptionData{anchors}) -> anchors
        _ -> error "no first event"
    first' =
        mkInception
            InceptionConfig
                { icKeys = [publicKeyText current]
                , icSigningThreshold = 1
                , icNextKeys = ["E" <> T.replicate 43 "A"]
                , icNextThreshold = 1
                , icConfig = []
                , icAnchors = anchored
                }

-- | An action that names a server's key as a newer program writes one.
byANewerKind :: Value -> Value
byANewerKind = \case
    Object o
        | Just (Object payload) <- KeyMap.lookup "payload" o ->
            Object (KeyMap.insert "payload" (Object (KeyMap.insert "server" (String ("1AAB" <> T.replicate 44 "A")) payload)) o)
    v -> error ("no payload in " <> show v)

-- | The same change of key, said to be made by the recipe after this one.
byANewerRecipe :: Value -> Value
byANewerRecipe = inside "key" (inside "recipe" (into "number" (Number 2)))
  where
    inside name f = \case
        Object o | Just v <- KeyMap.lookup name o -> Object (KeyMap.insert name (f v) o)
        v -> error ("no " <> show name <> " in " <> show v)
    into name new = \case
        Object o -> Object (KeyMap.insert name new o)
        v -> error ("not an object: " <> show v)

-- | The opening of a purchase, which the money rules alone know no producer of.
fromTheMill :: Value -> Value
fromTheMill = \case
    Object o | KeyMap.lookup "t" o == Just "openPurchase" -> Object (KeyMap.insert "producer" "mill" o)
    v -> v

-- | Bruno's program takes 90 from the group.
cheats :: Person -> Program Buying -> World -> World
cheats p altered = offers p altered (written (Withdraw (idOf p) 9000))

-- | Signed by a program that refuses nothing of the money.
forces :: Person -> Value -> World -> World
forces p = offers p buyingProgram{version = const (Just anything)}

anything :: AppRules Buying
anything = (fromJust (version buyingProgram 2)){appJudge = \_ _ _ _ _ s -> Right s}

-- | What is signed for the money with this program, whatever an honest one says.
offers :: Person -> Program Buying -> Value -> World -> World
offers p altered given w@World{kels, end, count} = record p (actionAnchor time (Just (idOf anna, end)) Present locking) w
  where
    time = 1000 + count
    Seen{chain, reading} = right (sees p w)
    locking =
        right $
            write
                altered
                (readerOf (idOf p) (seedsOf p))
                kels
                chain
                reading
                (fresh w)
                (Move "" (idOf p) time Present)
                (Just given)

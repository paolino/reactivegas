{- |
Module      : JourneySpec
Description : Three people and a server, from election to refund
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Runs the real program: one server process and the command line of three
people, each with their own keys.
-}
module Main (main) where

import Control.Concurrent (forkIO, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, swapMVar, takeMVar, threadDelay)
import Control.Exception (IOException, finally, try)
import Control.Monad (when)
import Data.Aeson (Value, decode)
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Lazy.Char8 qualified as LB
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Database.SQLite.Simple (execute_, withConnection)
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types (Status, status200, status409, status503, statusCode)
import Network.Socket
import Network.Wai (Request, rawPathInfo, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import System.Directory (copyFile, createDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import Test.Hspec

main :: IO ()
main = hspec $
    describe "a buying group" $ do
        it "elects, collects, pledges, votes, buys and refunds" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]

            -- election
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "bruno" ["group", "make-admin", "carla"] "make carla an admin"
            proposal <- proposalOf w "make carla an admin"
            says w "anna" ["group", "approve", proposal] "Approved."

            -- collection
            says w "anna" ["money", "deposit", "bruno", "50"] "50.00 deposited"
            says w "anna" ["money", "deposit", "carla", "100.50"] "100.50 deposited"

            -- pledge
            says w "anna" ["purchase", "open", "oil"] "open for pledges"
            refuses w "bruno" ["purchase", "pledge", "oil", "900"] "balanceTooLow"
            says w "bruno" ["purchase", "pledge", "oil", "20"] "20.00 pledged"
            says w "carla" ["purchase", "pledge", "oil", "30"] "30.00 pledged"
            refuses w "bruno" ["purchase", "accept", "oil", "carla"] "signerNotReferente"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "accepted"
            says w "anna" ["purchase", "accept", "oil", "carla"] "accepted"

            -- the admins' assent
            refuses w "anna" ["purchase", "pay", "oil"] "noAuthorization"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "still open"
            refuses w "anna" ["purchase", "pay", "oil"] "noAuthorization"
            says w "carla" ["purchase", "vote", "oil", "yes"] "said yes"

            -- purchase
            says w "anna" ["purchase", "pay", "oil"] "paid"

            -- refund
            says w "bruno" ["purchase", "open", "wine"] "open for pledges"
            says w "carla" ["purchase", "pledge", "wine", "10"] "10.00 pledged"
            says w "bruno" ["purchase", "accept", "wine", "carla"] "accepted"
            says w "bruno" ["purchase", "ask", "wine"] "can vote now"
            says w "anna" ["purchase", "vote", "wine", "no"] "still open"
            says w "carla" ["purchase", "vote", "wine", "no"] "said no"
            says w "bruno" ["purchase", "cancel", "wine"] "every pledge returned"

            shown <- output w "carla" ["group", "show"]
            words shown `shouldContain` ["me", "70.50"]
            words shown `shouldContain` ["bruno", "30.00"]
            words shown `shouldContain` ["holds", "cash", "100.50"]

        it "removes a member only with the approval of another admin" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "remove", "carla"] "Proposed."
            shownBefore <- output w "carla" ["group", "show"]
            words shownBefore `shouldContain` ["me", "0.00"]
            proposal <- proposalOf w "remove carla"
            says w "bruno" ["group", "approve", proposal] "Approved."
            refuses w "carla" ["group", "present"] ""

        it "decides a removal among the other admins, whatever the one concerned says" $ withServer $ \w -> do
            [anna, bruno, carla, dora] <- mapM (member w) ["anna", "bruno", "carla", "dora"]
            start w anna [bruno, carla, dora]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            let promote who = do
                    says w "anna" ["group", "make-admin", who] "Proposed."
                    proposal <- proposalOf w ("make " <> who)
                    says w "bruno" ["group", "approve", proposal] "Approved."
                removing who = do
                    says w "anna" ["group", "remove", who] "Proposed."
                    proposalOf w ("remove " <> who)
            promote "carla"
            says w "anna" ["group", "make-admin", "dora"] "Proposed."
            fourth <- proposalOf w "make dora"
            mapM_ (\who -> says w who ["group", "approve", fourth] "Approved.") ["bruno", "carla"]
            -- Four admins: Dora's own approval is not one of the two needed
            dorasEnd <- removing "dora"
            mapM_ (\who -> says w who ["group", "approve", dorasEnd] "Approved.") ["dora", "bruno"]
            says w "dora" ["group", "present"] ""
            says w "carla" ["group", "approve", dorasEnd] "Approved."
            refuses w "dora" ["group", "present"] ""
            -- Three: the one other admin is enough
            carlasEnd <- removing "carla"
            says w "bruno" ["group", "approve", carlasEnd] "Approved."
            refuses w "carla" ["group", "present"] ""

        it "says what is wrong and what can be done when it refuses" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]
            -- by the group rules and by the money rules
            refuses w "bruno" ["group", "add", snd carla] "Only an admin can do this. Ask one. (notAnAdmin)"
            refuses w "bruno" ["money", "donate", "1"] "Only an admin can do this. Ask one. (signerNotAdmin)"
            says w "anna" ["money", "deposit", "bruno", "50"] "50.00 deposited"
            says w "anna" ["purchase", "open", "oil"] "open for pledges"
            refuses w "bruno" ["purchase", "pledge", "oil", "900"] "Use a smaller amount"
            says w "bruno" ["purchase", "pledge", "oil", "20"] "20.00 pledged"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "accepted"
            refuses w "bruno" ["purchase", "change", "oil", "10"] "Your pledge is accepted: only anna can change it."

        it "tells the answer that counts after a second vote" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            says w "anna" ["purchase", "open", "oil"] "open for pledges"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "no"] "said no"
            says w "anna" ["group", "show"] "oil, opened by me: the vote said no"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["group", "show"] "oil, opened by me: voting"
            says w "anna" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "anna" ["group", "show"] "oil, opened by me: the vote said yes"

        it "says where the money goes when somebody leaves" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "bruno", "30"] "30.00 deposited"
            says w "anna" ["money", "deposit", "carla", "5"] "5.00 deposited"
            says w "bruno" ["money", "deposit", "carla", "20"] "20.00 deposited"
            says w "carla" ["group", "leave"] "25.00 from your account went to the common fund."
            left <- output w "bruno" ["group", "leave"]
            left `shouldSatisfy` ("30.00 from your account went to the common fund." `isInfixOf`)
            left `shouldSatisfy` ("The 20.00 of the group's cash you held" `isInfixOf`)

        it "says what else leaving does to an admin" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "carla", "10"] "10.00 deposited"
            -- Bruno pays for a purchase with no cash of the group in hand
            says w "bruno" ["purchase", "open", "oil"] "open for pledges"
            says w "carla" ["purchase", "pledge", "oil", "10"] "10.00 pledged"
            says w "bruno" ["purchase", "accept", "oil", "carla"] "accepted"
            says w "bruno" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "still open"
            says w "bruno" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "bruno" ["purchase", "pay", "oil"] "paid"
            says w "bruno" ["purchase", "open", "wine"] "open for pledges"
            left <- output w "bruno" ["group", "leave"]
            left
                `shouldSatisfy` ("The group owed you 10.00, which you had paid from your own pocket: it stays in the common fund." `isInfixOf`)
            left
                `shouldSatisfy` ("The purchases you opened are cancelled and their pledges returned: wine." `isInfixOf`)

        it "reports what its own leaving did, not what else happened meanwhile" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]
            says w "anna" ["money", "deposit", "bruno", "12.50"] "12.50 deposited"
            says w "anna" ["money", "deposit", "carla", "3"] "3.00 deposited"
            -- A donation is recorded just before the leaving is received, and
            -- just after
            for_ [(True, "bruno", "12.50"), (False, "carla", "3.00")] $ \(early, who, own) ->
                beside w "/actions" early (says w "anna" ["money", "donate", "7.25"] "7.25 added") $ \there ->
                    movedTo w who there $
                        says w who ["group", "leave"] (own <> " from your account went to the common fund.")

        it "keeps signing after a key is replaced" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            says w "anna" ["new-key"] "replaced"
            says w "anna" ["money", "deposit", "bruno", "1"] "1.00 deposited"
            says w "anna" ["new-key"] "replaced"
            says w "anna" ["money", "donate", "2"] "2.00 added"

        it "follows its owner to another computer, and back after a new key" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            let typed who password args = commandWith (unlines [password, password]) w who args
                done r want = do
                    (code, out, err) <- r
                    (code, err) `shouldBe` (ExitSuccess, "")
                    out `shouldSatisfy` (want `isInfixOf`)
                stopped r want = do
                    (code, _, err) <- r
                    code `shouldBe` ExitFailure 1
                    err `shouldSatisfy` (want `isInfixOf`)
                at = ["--server", address w]
                here = "Your identity is here"
            done (typed "anna" "a b c" ["identity", "upload", "Anna"]) "on the server"
            stopped (typed "phone" "a b d" (["identity", "download", "anna"] <> at)) "no copy for this name and password"
            done (typed "phone" "a b c" (["identity", "download", "anna"] <> at)) here
            -- The group is not in the copy; the names are
            group <- (!! 1) . words <$> output w "anna" ["group", "show"]
            says w "phone" ["group", "use", group] ""
            says w "phone" ["money", "deposit", "bruno", "1"] "1.00 deposited by bruno"
            says w "anna" ["money", "deposit", "bruno", "2"] "2.00 deposited by bruno"
            -- A key replaced on one is brought to the other
            stopped (typed "phone" "a b c" ["new-key"]) "your key was not replaced"
            says w "phone" ["money", "deposit", "bruno", "3"] "3.00 deposited by bruno"
            done (commandWith "anna\na b c\n" w "phone" ["new-key"]) "replaced"
            refuses w "anna" ["money", "donate", "2"] "replaced on another computer"
            done (typed "anna" "a b c" (["identity", "download", "anna"] <> at)) here
            says w "anna" ["money", "donate", "2"] "2.00 added"
            -- Another password: the old one opens nothing, and is not put back
            done (typed "anna" "d e f" ["identity", "upload", "anna"]) "on the server"
            stopped (typed "tablet" "a b c" (["identity", "download", "anna"] <> at)) "no copy"
            done (typed "tablet" "d e f" (["identity", "download", "anna"] <> at)) here
            -- Nobody else takes the same name and password, or her place
            stopped (typed "bruno" "d e f" ["identity", "upload", "anna"]) "another name"
            stopped (typed "bruno" "d e f" (["identity", "download", "anna"] <> at)) "another identity"
            says w "anna" ["identity", "delete-copy"] "is deleted"
            stopped (typed "desk" "d e f" (["identity", "download", "anna"] <> at)) "no copy"
            -- By file
            let file = folderOf w </> "anna.identity"
            done (typed "anna" "g" ["identity", "save", file]) "signs as you"
            stopped (typed "anna" "g" ["identity", "save", file]) "already there"
            stopped (typed "desk" "h" (["identity", "load", file] <> at)) "does not open"
            done (typed "desk" "g" (["identity", "load", file] <> at)) here
            says w "desk" ["whoami"] (snd anna)
            -- Two ways of typing the same letter are one password
            done (typed "anna" "caff\232" ["identity", "upload", "Niccol\242"]) "on the server"
            done (typed "sofa" "caffe\768" (["identity", "download", "niccolo\768"] <> at)) here
            says w "anna" ["identity", "delete-copy"] "is deleted"
            says w "anna" ["new-key"] "replaced"
            stopped (typed "sofa" "g" (["identity", "load", file] <> at)) "no longer works"

        it "keeps in the copy what two devices put there at once" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            let typed who password args = commandWith (unlines [password, password]) w who args
                done r want = do
                    (code, out, err) <- r
                    (code, err) `shouldBe` (ExitSuccess, "")
                    out `shouldSatisfy` (want `isInfixOf`)
                download who from = typed who "a b c" ["identity", "download", "anna", "--server", from]
                upload who = done (typed who "a b c" ["identity", "upload", "anna"]) "on the server"
            upload "anna"
            -- While the phone replaces the key, the desk updates the copy, just
            -- before the phone's is received and just after
            for_ [True, False] $ \early -> do
                let phone = if early then "phone" else "tablet"
                done (download "desk" (address w)) "here"
                beside w "/copies" early (upload "desk") $ \there -> do
                    done (download phone there) "here"
                    done (commandWith "anna\na b c\n" w phone ["new-key"]) "replaced"
                let new = if early then "sofa" else "train"
                done (download new (address w)) "here"
                done (commandWith "anna\na b c\n" w new ["new-key"]) "replaced"
            -- There is no copy, and the bench leaves the first one while the
            -- lamp replaces the key: the lamp says it has not the new key
            for_ [True, False] $ \early -> do
                let at who = who <> if early then "1" else "2"
                    file = folderOf w </> at "file"
                    from = if early then "train" else "rug1"
                    load who there = done (typed who "f" ["identity", "load", file, "--server", there]) "here"
                says w from ["identity", "delete-copy"] "is deleted"
                done (typed from "f" ["identity", "save", file]) "signs as you"
                load (at "bench") (address w)
                beside w "/kel" early (upload (at "bench")) $ \there -> do
                    load (at "lamp") there
                    (code, out, err) <- command w (at "lamp") ["new-key"]
                    code `shouldBe` ExitFailure 1
                    out `shouldSatisfy` ("replaced" `isInfixOf`)
                    err `shouldSatisfy` ("leave it again" `isInfixOf`)
                    upload (at "lamp")
                done (download (at "rug") (address w)) "here"
                done (commandWith "anna\na b c\n" w (at "rug") ["new-key"]) "replaced"

        it "says when it cannot know whether the copy has the new key" $ withServer $ \w -> do
            _ <- member w "anna"
            let file = folderOf w </> "file"
            (saved, _, _) <- commandWith "f\nf\n" w "anna" ["identity", "save", file]
            saved `shouldBe` ExitSuccess
            asked <- newMVar (0 :: Int)
            -- The server says there is no copy, and later says nothing
            let quiet req
                    | "/copies/of/" `B.isPrefixOf` rawPathInfo req = modifyMVar asked (\n -> pure (n + 1, n > 0))
                    | otherwise = pure False
            through w quiet (const (pure ())) (const (pure ())) $ \there -> do
                (loaded, _, _) <- commandWith "f\n" w "phone" ["identity", "load", file, "--server", there]
                loaded `shouldBe` ExitSuccess
                (code, out, err) <- command w "phone" ["new-key"]
                code `shouldBe` ExitFailure 1
                out `shouldSatisfy` ("replaced" `isInfixOf`)
                err `shouldSatisfy` ("leave it again" `isInfixOf`)

        it "keeps a limited number of copies for people who take part in nothing" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            let upload who = commandWith "a b c\na b c\n" w who ["identity", "upload", who]
            withConnection (folderOf w </> "group.db.copies") $ \c ->
                execute_ c "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 1000) INSERT INTO copies SELECT 'stranger ' || i, 1, 'place ' || i, 'copy', 1 FROM n"
            (code, _, err) <- upload "bruno"
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` ("no more copies" `isInfixOf`)
            (code', _, _) <- upload "anna"
            code' `shouldBe` ExitSuccess

        it "stops a lost device when its key is replaced" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            createDirectory (folderOf w </> "lost")
            copyFile (folderOf w </> "anna" </> "identity.json") (folderOf w </> "lost" </> "identity.json")
            says w "lost" ["money", "deposit", "bruno", "1"] "1.00 deposited"
            says w "anna" ["new-key"] "replaced"
            refuses w "lost" ["money", "deposit", "bruno", "1"] "replaced on another computer"
            refuses w "lost" ["new-key"] "replaced on another computer"
            says w "anna" ["money", "deposit", "bruno", "1"] "1.00 deposited"

        it "believes the signed history, not the server's answer" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            let deposit = ["money", "deposit", "bruno", "7"]
                balance n = do
                    shown <- output w "bruno" ["group", "show"]
                    words shown `shouldContain` ["me", n]
                conflict = (status409, "{\"error\":\"prevNotHead\",\"detail\":\"no\"}")
                fine = (status200, "{}")
            -- Recorded, though the server says it was not: once is enough
            lying w True conflict $ \liar -> says liar "anna" deposit "7.00 deposited"
            balance "7.00"
            -- Not recorded, though the server says it was
            lying w False fine $ \liar -> refuses liar "anna" deposit "not in the group's history"
            balance "7.00"
            -- Recorded, with an answer nobody can read
            lying w True (status200, "what?") $ \liar -> says liar "anna" deposit "7.00 deposited"
            balance "14.00"
            -- Recorded, called a conflict, and then the group cannot be read once
            lyingThen Fails w True conflict $ \liar -> says liar "anna" deposit "7.00 deposited"
            balance "21.00"
            -- The same, and then everything is shown once as it was before
            lyingThen Stale w True conflict $ \liar -> says liar "anna" deposit "7.00 deposited"
            balance "28.00"

        it "approves its own proposal and no other" $ withServer $ \w -> do
            [anna, bruno, carla] <- mapM (member w) ["anna", "bruno", "carla"]
            start w anna [bruno, carla]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "remove", "carla"] "Proposed."
            says w "bruno" ["group", "leave"] "You left the group."
            says w "anna" ["group", "change-rules", "--majority", "more-than-1/2", "--silence", "20d", "--wait", "3d"] "Proposed and approved."
            shown <- output w "carla" ["group", "show"]
            words shown `shouldContain` ["me", "0.00"]

        it "keeps every change when commands run at once" $ withServer $ \w -> do
            [anna, bruno] <- mapM (member w) ["anna", "bruno"]
            start w anna [bruno]
            done <- newEmptyMVar
            let atOnce =
                    [["new-key"]]
                        <> [["name", snd bruno, "bruno" <> show n] | n <- [1 .. 6 :: Int]]
            mapM_ (\args -> forkIO (command w "anna" args >>= putMVar done)) atOnce
            results <- mapM (const (takeMVar done)) atOnce
            [err | (code, _, err) <- results, code /= ExitSuccess] `shouldBe` []
            says w "anna" ["new-key"] "replaced"
            says w "anna" ["money", "donate", "1"] "1.00 added"

        it "finishes a join that did not reach the server" $ withServer $ \w -> do
            port <- freePort
            refuses w{address = "http://127.0.0.1:" <> show port} "anna" ["join", "--server", "http://127.0.0.1:" <> show port] "nobody listens there"
            mine <- output w "anna" ["whoami"]
            says w "anna" ["join", "--server", address w] mine
            says w "anna" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"] ""
            refuses w "anna" ["join", "--server", address w] "already an identity"

        it "refuses a request that is too large, and goes on" $ withServer $ \w -> do
            manager <- Http.newManager Http.defaultManagerSettings
            let answered body = do
                    req <- Http.parseRequest (address w <> "/kel")
                    res <- Http.httpLbs req{Http.method = "POST", Http.requestBody = body} manager
                    pure (statusCode (Http.responseStatus res), Http.responseBody res)
                of' n = LB.replicate n 'x'
                -- without saying how long it is
                unsaid b = Http.RequestBodyStreamChunked $ \give -> do
                    left <- newMVar (LB.toChunks b)
                    give . modifyMVar left $ \case
                        [] -> pure ([], "")
                        c : cs -> pure (cs, c)
            for_ [Http.RequestBodyLBS, unsaid] $ \send -> do
                (large, said) <- answered (send (of' 65_537))
                (large, "tooLarge" `isInfixOf` LB.unpack said) `shouldBe` (413, True)
                -- at the limit it is read, and is no signed action
                (read', _) <- answered (send (of' 65_536))
                read' `shouldBe` 400
            anna <- member w "anna"
            start w anna []

        it "lets only allowed people create a group, one each" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let public = servingWith ["--ask-at", "ada@example.org"] port folder
                    create = ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
                    refused w who = refuses w who create "by email"
                    founder w args = readProcess "reactivegas" (["founder"] <> args <> ["--data", folderOf w </> "group.db"]) ""
                (anna, group) <- public $ \w -> do
                    (_, anna) <- member w "anna"
                    _ <- member w "bruno"
                    refused w "anna"
                    founder w ["allow", anna] >>= (`shouldContain` "can create one group")
                    -- a yes to anna is not one to bruno
                    refused w "bruno"
                    group <- last . lines <$> output w "anna" create
                    refused w "anna"
                    founder w ["allow", anna] >>= (`shouldContain` "already")
                    refused w "anna"
                    pure (anna, group)
                -- the same after the server starts again
                public $ \w -> do
                    refused w "anna"
                    refused w "bruno"
                    founder w ["list"] >>= (`shouldBe` (anna <> "  created " <> group <> "\n"))
                    _ <- output w "anna" ["group", "show"]
                    bruno <- concat . lines <$> output w "bruno" ["whoami"]
                    founder w ["allow", bruno] >>= (`shouldContain` "can create one group")
                    -- the rules refuse it: the yes still holds
                    refuses w "bruno" ["group", "create", "--majority", "more-than-1/2", "--silence", "1m", "--wait", "1m"] ""
                    founder w ["list"] >>= (`shouldContain` (bruno <> "  can create a group"))
                -- the server stopped after writing a creation down and before doing it
                withConnection (folder </> "group.db.founders") $ \c ->
                    execute_ c "UPDATE founders SET created = 'FNeverCreated' WHERE created IS NULL"
                public $ \w -> do
                    bruno <- concat . lines <$> output w "bruno" ["whoami"]
                    founder w ["list"] >>= (`shouldContain` (bruno <> "  can create a group"))
                    founder w ["disallow", bruno] >>= (`shouldContain` "no longer")
                    refused w "bruno"

        it "keeps the group when the server starts again" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                shown <- serving port folder $ \w -> do
                    [anna, bruno] <- mapM (member w) ["anna", "bruno"]
                    start w anna [bruno]
                    says w "anna" ["money", "deposit", "bruno", "7"] "7.00 deposited"
                    output w "anna" ["group", "show", "--json"]
                again <- serving port folder $ \w -> output w "anna" ["group", "show", "--json"]
                money again `shouldBe` money shown
                money shown `shouldNotBe` Nothing
                (code, _, err) <- command (World folder ("http://127.0.0.1:" <> show port)) "anna" ["group", "show"]
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` ("nobody listens there" `isInfixOf`)
  where
    money shown = Map.lookup "money" =<< (decode (LB.pack shown) :: Maybe (Map.Map String Value))

data World = World {folderOf :: FilePath, address :: String}

withServer :: (World -> IO a) -> IO a
withServer use =
    withSystemTempDirectory "reactivegas" $ \folder -> do
        port <- freePort
        serving port folder use

-- | A server that answers before the action starts.
serving :: PortNumber -> FilePath -> (World -> IO a) -> IO a
serving = servingWith []

-- | The same, with more settings.
servingWith :: [String] -> PortNumber -> FilePath -> (World -> IO a) -> IO a
servingWith more port folder use = do
    let server =
            (proc "reactivegas" (["serve", "--port", show port, "--data", folder </> "group.db", "--web", folder] <> more))
                { std_out = CreatePipe
                }
    withCreateProcess server $ \_ _ _ running -> do
        answering (100 :: Int)
        use (World folder ("http://127.0.0.1:" <> show port))
            `finally` (terminateProcess running *> waitForProcess running)
  where
    answering n = do
        r <- try connected :: IO (Either IOException ())
        case r of
            Right () -> pure ()
            Left e
                | n == 0 -> ioError e
                | otherwise -> threadDelay 50_000 *> answering (n - 1)
    connected = do
        s <- socket AF_INET Stream defaultProtocol
        connect s (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))
        close s

{- | The same people, talking through somebody who passes everything on but
answers signed actions as told, forwarding them or not.
-}
lying :: World -> Bool -> (Status, ByteString) -> (World -> IO a) -> IO a
lying = lyingThen Fresh

-- | How the first reading of a group after an action goes.
data Reading = Fresh | Fails | Stale
    deriving stock (Eq)

lyingThen :: Reading -> World -> Bool -> (Status, ByteString) -> (World -> IO a) -> IO a
lyingThen reading w forward (status, body) use = do
    readings <- newMVar (1 :: Int)
    old <- newMVar Map.empty
    manager <- Http.newManager Http.defaultManagerSettings
    let app req respond = do
            sent <- strictRequestBody req
            let passed = B.unpack (rawPathInfo req)
                onward = do
                    r <- Http.parseRequest (address w <> passed)
                    Http.httpLbs r{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = []} manager
                answerOf r = responseLBS (Http.responseStatus r) [] (Http.responseBody r)
            if passed == "/actions"
                then do
                    _ <- if forward then Just <$> onward else pure Nothing
                    _ <- swapMVar readings 0
                    respond (responseLBS status [] body)
                else do
                    -- A reading starts with the group and goes on with the
                    -- members' histories
                    when ("/groups/" `isPrefixOf` passed) $ modifyMVar_ readings (pure . (+ 1))
                    n <- readMVar readings
                    earlier <- Map.lookup passed <$> readMVar old
                    case (if n == 1 then reading else Fresh, earlier) of
                        (Fails, _) -> respond (responseLBS status503 [] "")
                        (Stale, Just r) -> respond (answerOf r)
                        _ -> do
                            r <- onward
                            modifyMVar_ old (pure . Map.insert passed r)
                            respond (answerOf r)
    testWithApplication (pure app) $ \port -> do
        let there = "http://127.0.0.1:" <> show port
        moved (address w) there *> use w{address = there} <* moved there (address w)
  where
    moved old new =
        T.readFile file >>= T.writeFile file . T.replace (T.pack old) (T.pack new)
    file = folderOf w </> "anna" </> "identity.json"

-- | Run a member's commands against another address of the server.
movedTo :: World -> String -> String -> IO a -> IO a
movedTo w who there use = moved (address w) there *> use <* moved there (address w)
  where
    moved old new =
        T.readFile file >>= T.writeFile file . T.replace (T.pack old) (T.pack new)
    file = folderOf w </> who </> "identity.json"

{- | The server seen through somebody who does something the first time something
is posted to the path, before passing it on or after.
-}
beside :: World -> B.ByteString -> Bool -> IO () -> (String -> IO a) -> IO a
beside w path early act use = do
    first' <- newMVar True
    let once now req
            | now && requestMethod req == "POST" && rawPathInfo req == path = do
                yes <- swapMVar first' False
                when yes act
            | otherwise = pure ()
    through w (const (pure False)) (once early) (once (not early)) use

-- | The server behind somebody who answers some requests with nothing.
through :: World -> (Request -> IO Bool) -> (Request -> IO ()) -> (Request -> IO ()) -> (String -> IO a) -> IO a
through w quiet before' after' use = do
    manager <- Http.newManager Http.defaultManagerSettings
    let app req respond = do
            body <- strictRequestBody req
            to <- Http.parseRequest (address w <> B.unpack (rawPathInfo req))
            silent <- quiet req
            if silent
                then respond (responseLBS status503 [] "")
                else do
                    before' req
                    r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS body} manager
                    after' req
                    respond (responseLBS (Http.responseStatus r) [] (Http.responseBody r))
    testWithApplication (pure app) $ \port -> use ("http://127.0.0.1:" <> show port)

freePort :: IO PortNumber
freePort = do
    s <- socket AF_INET Stream defaultProtocol
    bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
    p <- socketPort s
    close s
    pure p

command :: World -> String -> [String] -> IO (ExitCode, String, String)
command = commandWith ""

-- | The same, with something typed.
commandWith :: String -> World -> String -> [String] -> IO (ExitCode, String, String)
commandWith typed w who args =
    readProcessWithExitCode "reactivegas" (["--home", folderOf w </> who] <> args) typed

output :: World -> String -> [String] -> IO String
output w who args = do
    (code, out, err) <- command w who args
    (code, err) `shouldBe` (ExitSuccess, "")
    pure out

says, refuses :: World -> String -> [String] -> String -> Expectation
says w who args want = do
    out <- output w who args
    out `shouldSatisfy` (want `isInfixOf`)
refuses w who args want = do
    (code, _, err) <- command w who args
    code `shouldBe` ExitFailure 1
    err `shouldSatisfy` (want `isInfixOf`)

-- | Join, and give back the name and the identifier.
member :: World -> String -> IO (String, String)
member w name = do
    _ <- output w name ["join", "--server", address w]
    i <- output w name ["whoami"]
    pure (name, concat (lines i))

-- | The first creates a group, adds the others, and everybody names everybody.
start :: World -> (String, String) -> [(String, String)] -> IO ()
start w first@(founder, _) others = do
    out <- output w founder ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
    let group = last (lines out)
    mapM_ (\(_, i) -> output w founder ["group", "add", i]) others
    mapM_ (\(o, _) -> output w o ["group", "use", group]) others
    sequence_
        [ output w who ["name", i, name]
        | (who, _) <- first : others
        , (name, i) <- first : others
        , name /= who
        ]

proposalOf :: World -> String -> IO String
proposalOf w what = do
    shown <- output w "anna" ["group", "show"]
    case [p | line <- lines shown, what `isInfixOf` line, p : _ <- [words line]] of
        [p] -> pure p
        found -> fail ("proposals to " <> what <> ": " <> show found)

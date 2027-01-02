{- |
Module      : JourneySpec
Description : Three people and a server, from election to refund
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Runs the real program: one server process and the command line of three
people, each with their own keys.
-}
module Main (main) where

import Control.Concurrent (forkIO, isEmptyMVar, killThread, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, swapMVar, takeMVar, threadDelay)
import Control.Exception (IOException, bracket, bracketOnError, finally, try)
import Control.Monad (replicateM, replicateM_, void, when)
import Data.Aeson (Key, Value (..), decode, decodeFileStrict, encode, encodeFile, object, toJSON, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither, parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B
import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Lazy.Char8 qualified as LB
import Data.Foldable (for_, toList)
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO qualified as T
import Data.Traversable (for)
import Data.Word (Word8)
import Database.SQLite.Simple (Only (..), execute, execute_, query, query_, withConnection)
import KelGroups.Kel (kelEvents, kelPrefix)
import Keri.Event (eventPrefix)
import Keri.Kel qualified
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types (RequestHeaders, Status, mkStatus, status200, status400, status409, status410, status413, status429, status500, status503, statusCode)
import Network.Socket
import Network.Wai (Application, Request, rawPathInfo, requestHeaders, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp qualified as Warp
import Reactivegas.Identity (Purpose (..), newSecret, publicKeyText, readSecret, secretFromBytes, secretText)
import Reactivegas.Locked qualified as Locked
import Reactivegas.Owner qualified as Owner
import Reactivegas.Request (readRequest, requestEvent)
import Reactivegas.Short qualified as Short
import Stranger
import System.Directory (copyFile, createDirectory, createDirectoryIfMissing, findExecutable, getModificationTime, listDirectory, makeAbsolute, removeDirectoryRecursive, removeFile, setModificationTime)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (dropExtension, takeDirectory, (</>))
import System.IO (hGetLine)
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (accessModes, fileMode, getFileStatus, intersectFileModes, ownerModes, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Process
import System.Timeout (timeout)
import Test.Hspec

main :: IO ()
main = hspec $ do
    earlierGroups
    arrivals
    describe "a buying group" $ do
        it "elects, collects, pledges, votes, buys and refunds" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]

            -- election
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "bruno" ["group", "make-admin", "carla"] "make carla an admin"
            proposal <- proposalOf w "make carla an admin"
            says w "anna" ["group", "approve", proposal] "Approved."

            -- collection
            says w "anna" ["money", "deposit", "bruno", "50"] "50.00 € deposited"
            says w "anna" ["money", "deposit", "carla", "100.50"] "100.50 € deposited"

            -- pledge
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            refuses w "bruno" ["purchase", "pledge", "oil", "900"] "balanceTooLow"
            says w "bruno" ["purchase", "pledge", "oil", "20"] "20.00 € pledged"
            says w "carla" ["purchase", "pledge", "oil", "30"] "30.00 € pledged"
            refuses w "bruno" ["purchase", "accept", "oil", "carla"] "signerNotReferente"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "accepted"
            says w "anna" ["purchase", "accept", "oil", "carla"] "accepted"

            -- the admins' assent
            refuses w "anna" ["purchase", "pay", "oil", "--as-pledged"] "noAuthorization"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "still open"
            refuses w "anna" ["purchase", "pay", "oil", "--as-pledged"] "noAuthorization"
            says w "carla" ["purchase", "vote", "oil", "yes"] "said yes"

            -- purchase
            -- what each part came to is said, and the rest goes back
            refuses w "anna" ["purchase", "pay", "oil"] "bruno pledged 20.00 €"
            refuses w "anna" ["purchase", "pay", "oil", "bruno=13.40"] "Nothing is said of the part of carla."
            refuses w "anna" ["purchase", "pay", "oil", "bruno=20.01", "carla=30"] "moreThanPledged"
            says w "anna" ["purchase", "pay", "oil", "bruno=13.40", "carla=30"] "paid"

            -- refund
            says w "bruno" ["purchase", "open", "wine", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "carla" ["purchase", "pledge", "wine", "10"] "10.00 € pledged"
            says w "bruno" ["purchase", "accept", "wine", "carla"] "accepted"
            says w "bruno" ["purchase", "ask", "wine"] "can vote now"
            -- whoever asked takes the vote back, and nobody cancels on it
            refuses w "anna" ["purchase", "take-back", "wine"] "Only the admin who asked for this vote can take it back."
            says w "bruno" ["purchase", "take-back", "wine"] "it decides nothing"
            refuses w "anna" ["purchase", "cancel", "wine"] "signerNotReferente"
            says w "bruno" ["purchase", "ask", "wine"] "can vote now"
            says w "anna" ["purchase", "vote", "wine", "no"] "still open"
            says w "carla" ["purchase", "vote", "wine", "no"] "said no"
            says w "bruno" ["purchase", "cancel", "wine"] "every pledge returned"

            shown <- output w "carla" ["group", "show"]
            words shown `shouldContain` ["me", "70.50"]
            words shown `shouldContain` ["bruno", "36.60"]
            words shown `shouldContain` ["holds", "cash", "107.10"]
            says w "bruno" ["money", "history"] "not spent on oil"
            says w "anna" ["money", "history", "--cash"] "The cash of the group you hold: 107.10 €"
            says w "anna" ["money", "history", "--cash"] "paid for oil"
            says w "carla" ["money", "history", "--cash"] "Nothing has moved the cash you hold yet."
            says w "bruno" ["purchase", "history"] "13.40 € of 20.00 € pledged, 6.60 € back"

            -- the common fund goes back whole, by what each member spent
            refuses w "anna" ["share", "ask"] "There is nothing to share out"
            says w "carla" ["money", "donate", "4.34"] "given to the common fund"
            says w "bruno" ["share", "show"] "me 1.34 €, having spent 13.40 €"
            says w "bruno" ["share", "show"] "carla 3.00 €, having spent 30.00 €"
            refuses w "anna" ["share", "pay"] "No vote about sharing out the common fund has said yes."
            says w "anna" ["share", "ask"] "can vote now"
            refuses w "bruno" ["share", "ask"] "already voting"
            says w "carla" ["group", "show"] "all of it, by what each member spent: voting"
            says w "anna" ["share", "take-back"] "it decides nothing"
            says w "anna" ["share", "ask"] "can vote now"
            says w "anna" ["share", "vote", "yes"] "still open"
            says w "carla" ["share", "vote", "yes"] "said yes"
            says w "bruno" ["share", "pay"] "carla 3.00 €"
            says w "bruno" ["money", "history"] "share of the common fund"
            says w "bruno" ["money", "history"] "Your account: 37.94 €"
            says w "bruno" ["money", "history", "--fund"] "The common fund: 0.00 €"
            refuses w "bruno" ["share", "pay"] "No vote about sharing out the common fund has said yes."

        it "lets members say what they think of a producer, and the admins change what is written of it" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            refuses w "anna" ["purchase", "open", "eggs", "--from", "farm", "--until", "2099-12-31"] "noSuchProducer"
            says w "bruno" ["producer", "propose", "farm", "Eggs from the hill"] "Say what you think of it with: reactivegas producer think farm"
            says w "carla" ["producer", "think", "farm", "no", "They came late"] "You said what you think of farm."
            says w "bruno" ["producer", "think", "farm", "yes", "Fresh eggs"] "You said what you think of farm."
            says w "anna" ["producer", "list"] "carla: would rather not: They came late"
            says w "bruno" ["producer", "list"] "you: would buy: Fresh eggs"
            -- what is thought forbids nothing
            says w "anna" ["purchase", "open", "eggs", "--from", "farm", "--until", "2099-12-31"] "open for pledges"
            refuses w "bruno" ["producer", "change", "farm"] "Say what should change"
            says w "bruno" ["producer", "change", "farm", "--name", "Hill farm", "--line", "delivery=on Thursdays"] "The admins can vote on the change to farm now."
            says w "anna" ["group", "show"] "Change proposed by bruno"
            refuses w "carla" ["producer", "vote", "farm", "yes"] "signerNotAdmin"
            refuses w "carla" ["producer", "withdraw", "farm"] "notYourProposal"
            says w "anna" ["producer", "vote", "farm", "yes"] "You voted, and the vote is over."
            says w "carla" ["producer", "list"] "delivery: on Thursdays"
            says w "carla" ["producer", "list"] "(said before what is written here changed)"
            says w "carla" ["group", "show"] "from Hill farm"
            says w "carla" ["producer", "unsay", "Hill farm"] "You took back what you said of Hill farm."
            says w "bruno" ["say", "The boxes were heavy", "--producer", "Hill farm"] ""
            says w "carla" ["producer", "list"] "The boxes were heavy"
            -- not while a purchase from it is open, and by an admin alone
            refuses w "anna" ["producer", "remove", "Hill farm"] "stillBuying"
            says w "anna" ["purchase", "cancel", "eggs"] "cancelled"
            refuses w "bruno" ["producer", "remove", "Hill farm"] "signerNotAdmin"
            says w "anna" ["producer", "remove", "Hill farm"] "Hill farm is taken off"
            refuses w "anna" ["purchase", "open", "eggs", "--from", "Hill farm", "--until", "2099-12-31"] "noSuchProducer"
            refuses w "anna" ["producer", "remove", "Hill farm"] "noSuchProducer"

        it "takes a request from a member to a purchase, and frees it when that is cancelled" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "bruno" ["request", "make", "bread", "--from", "mill", "Flour for the winter"] "Your request bread is made."
            says w "carla" ["request", "join", "bread", "Two kilos for me"] "You joined the request bread."
            says w "anna" ["request", "list"] "bread, from mill: open"
            says w "anna" ["request", "list"] "Asked by bruno: Flour for the winter"
            says w "anna" ["request", "list"] "carla: Two kilos for me"
            says w "bruno" ["request", "list"] "Asked by you: Flour for the winter"
            says w "anna" ["group", "show"] "bread, from mill, asked by bruno: 2 members take part."
            refuses w "bruno" ["request", "leave", "bread"] "Next: reactivegas request take-back bread"
            refuses w "carla" ["request", "take-back", "bread"] "notYourRequest"
            says w "carla" ["request", "leave", "bread"] "You left the request bread."
            says w "carla" ["request", "join", "bread", "One kilo"] "You joined"

            says w "anna" ["purchase", "open", "flour", "--from", "mill", "--until", "2099-12-31", "--for", "bread"] "open for pledges"
            says w "carla" ["request", "list"] "bread, from mill: answered by the purchase flour"
            says w "carla" ["group", "show"] "from mill, for the request bread"
            refuses w "carla" ["request", "leave", "bread"] "requestTaken"
            says w "anna" ["purchase", "cancel", "flour"] "every pledge returned"
            says w "carla" ["request", "list"] "bread, from mill: open"
            says w "bruno" ["request", "take-back", "bread"] "The request bread is taken back."
            says w "carla" ["request", "list"] "Nothing is asked for."

        it "writes and reads its text in UTF-8 where the terminal names no locale" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            around <- getEnvironment
            let bare = ("LC_ALL", "C") : [(k, v) | (k, v) <- around, k /= "LANG", not ("LC_" `isPrefixOf` k)]
                said args = do
                    let asked = (proc "reactivegas" (["--home", folderOf w </> "anna"] <> args)){env = Just bare}
                    (code, out, err) <- readCreateProcessWithExitCode asked ""
                    (code, err) `shouldBe` (ExitSuccess, "")
                    pure out
            said ["money", "deposit", "bruno", "12.50"] >>= (`shouldSatisfy` isInfixOf "12.50 € deposited")
            said ["producer", "propose", "Caffè Nò", "Coffee"] >>= (`shouldSatisfy` isInfixOf "Caffè Nò")
            said ["producer", "list"] >>= (`shouldSatisfy` isInfixOf "Caffè Nò")

        it "shows a price that had its tax in it as it was written, and charges it" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            let jars = folderOf w </> "jars.json"
                priced code measure price per =
                    "{\"code\": \""
                        <> code
                        <> "\", \"title\": \""
                        <> code
                        <> "\", \"measure\": \""
                        <> measure
                        <> "\", \"price\": "
                        <> price
                        <> ", \"per\": "
                        <> per
                        <> ", \"tax\": 400}"
            -- 9.99 a kilo, 0.01 and 10.00 a piece, each with 4% in it
            writeFile jars (offerOf [priced "miele" "gram" "999" "1040", priced "noci" "piece" "25" "26", priced "olio" "piece" "12500" "13"])
            says w "bruno" ["offer", "check", jars] "miele  miele  9.99 € per kg with 4% tax"
            says w "bruno" ["offer", "check", jars] "noci  noci  0.01 € each with 4% tax"
            says w "bruno" ["offer", "check", jars] "olio  olio  10.00 € each with 4% tax"
            says w "bruno" ["offer", "add", "jars", "--from", "mill", jars] "The offer jars is added."
            says w "anna" ["money", "deposit", "bruno", "300"] "deposited"
            says w "anna" ["purchase", "open", "jars", "--from", "mill", "--until", "2099-12-31", "--by", "jars"] "open for orders"
            says w "bruno" ["purchase", "order", "jars", "miele=1.5kg", "noci=15000", "olio=10"] "264.99 €"

        it "orders from an offer read from a file, stops the orders and pays" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            let spring = folderOf w </> "spring.json"
                twice = folderOf w </> "twice.json"
            writeFile spring (offerOf [flour, eggs])
            writeFile twice (offerOf [eggs, eggs])
            says w "bruno" ["offer", "check", spring] "farina  Flour type 0  1.20 € per kg plus 4% tax, boxes of 10kg"
            says w "bruno" ["offer", "check", spring] "Nothing was signed."
            refuses w "bruno" ["offer", "check", twice] "The code eggs is there twice."
            refuses w "bruno" ["offer", "add", "spring", "--from", "mill", twice] "The code eggs is there twice."
            says w "bruno" ["offer", "add", "spring", "--from", "mill", spring] "The offer spring is added."
            says w "carla" ["offer", "list"] "spring, of mill, by bruno: 2 goods, from 2026-01-01"
            says w "carla" ["say", "Good flour", "--offer", "spring"] "You said it."
            says w "anna" ["offer", "show", "spring"] "carla: Good flour"
            says w "carla" ["say", "Shall we try eggs too?"] "You said it."
            says w "anna" ["group", "show"] "carla: Shall we try eggs too?"

            says w "anna" ["money", "deposit", "bruno", "10"] "deposited"
            says w "anna" ["money", "deposit", "carla", "10"] "deposited"
            says w "anna" ["purchase", "open", "flour", "--from", "mill", "--until", "2099-12-31", "--by", "spring"] "open for orders"
            -- written down for somebody else to sign, it changes nothing; what
            -- the rules refuse is not written down
            written <- output w "bruno" ["--draft", "purchase", "order", "flour", "farina=1.5kg", "eggs=6"]
            written `shouldSatisfy` ("{\"data\":{\"lines\":[" `isInfixOf`)
            written `shouldSatisfy` ("\"purchase\":\"flour\"" `isInfixOf`)
            written `shouldSatisfy` ("&draft=%7B%22" `isInfixOf`)
            says w "bruno" ["purchase", "orders", "flour"] "Nobody has ordered yet."
            refuses w "bruno" ["--draft", "purchase", "order", "flour", "farina=999kg"] "The account does not hold enough"
            refuses w "bruno" ["--draft", "group", "leave"] "This command has no draft"
            says w "bruno" ["purchase", "order", "flour", "farina=1.5kg", "eggs=6"] "farina 1.5kg, eggs 6, 3.85 €."
            -- the purchase is talked about, also once it is over, and who
            -- reads it finds how to reach who opened it
            says w "bruno" ["say", "Is it stone ground?", "--purchase", "flour"] "You said it."
            says w "carla" ["purchase", "orders", "flour"] "bruno: Is it stone ground?"
            refuses w "bruno" ["say", "And this?", "--purchase", "rice"] "rice"
            says w "anna" ["contact", "set", "phone", "+39 000 0000000"] ""
            says w "anna" ["contact", "set", "Telegram", "@anna"] ""
            says w "carla" ["contact", "list"] "+39 000 0000000"
            says w "anna" ["contact", "remove", "phone"] ""
            output w "carla" ["contact", "list"] >>= (`shouldSatisfy` \t -> "@anna" `isInfixOf` t && not ("+39 000" `isInfixOf` t))
            refuses w "bruno" ["purchase", "order", "flour", "eggs=1kg"] "eggs is counted in pieces"
            refuses w "bruno" ["purchase", "order", "flour", "milk=1l"] "Next: reactivegas offer show spring"
            says w "bruno" ["money", "history"] "6.15 €"
            refuses w "bruno" ["purchase", "order", "flour", "farina=1.5kg", "eggs=6"] "sameOrder"
            says w "carla" ["purchase", "order", "flour", "farina=500g"] "This money is pledged now, and anna accepts it with your order."
            says w "anna" ["purchase", "orders", "flour"] "Nothing to ask the producer for yet."
            says w "anna" ["purchase", "orders", "flour"] "bruno  3.85 €  (waits to be accepted)"
            -- the money and the order are not signed apart
            refuses w "carla" ["purchase", "pledge", "flour", "1"] "orderInstead"
            refuses w "carla" ["purchase", "change", "flour", "0"] "orderInstead"
            -- nobody orders more than their account holds
            refuses w "carla" ["purchase", "order", "flour", "farina=100kg"] "balanceTooLow"
            says w "anna" ["purchase", "orders", "flour"] "carla  0.62 €"
            refuses w "bruno" ["purchase", "stop-orders", "flour"] "signerNotReferente"
            says w "anna" ["purchase", "stop-orders", "flour"] "No more changes"
            refuses w "bruno" ["purchase", "order", "flour", "eggs=1"] "ordersStopped"
            says w "anna" ["purchase", "take-orders", "flour"] "are taken again"
            -- the last day only moves later, and the goods arrive when they do
            refuses w "anna" ["purchase", "until", "flour", "2099-12-30"] "dayNotLater"
            refuses w "bruno" ["purchase", "until", "flour", "2100-01-31"] "signerNotReferente"
            says w "anna" ["purchase", "until", "flour", "2100-01-31"] "is now 2100-01-31"
            says w "carla" ["group", "show"] "2100-01-31"
            says w "anna" ["purchase", "arrives", "flour", "2100-02-10"] "arrive on 2100-02-10"
            refuses w "anna" ["purchase", "arrives", "flour", "2100-02-10"] "sameArrival"
            says w "carla" ["group", "show"] "2100-02-10"
            says w "anna" ["purchase", "arrives", "flour", "--not-known"] "not known when"
            refuses w "anna" ["purchase", "open", "late", "--from", "mill", "--until", "2020-01-01"] "dayPassed"
            says w "carla" ["purchase", "order", "flour", "--none"] "What it came to is on your account again."
            says w "carla" ["money", "history"] "10.00 €"
            says w "carla" ["purchase", "order", "flour", "farina=500g"] "0.62 €"
            says w "anna" ["purchase", "accept", "flour", "bruno"] "accepted"
            -- only what was accepted is asked of the producer
            says w "anna" ["purchase", "orders", "flour"] "To ask the producer for: farina 1.5kg, eggs 6"
            says w "anna" ["purchase", "orders", "flour"] "Total: 3.85 €"
            says w "anna" ["purchase", "orders", "flour"] "Left out, because no accepted pledge covers it: carla"
            says w "anna" ["purchase", "accept", "flour", "carla"] "accepted"
            -- an order changed after it was accepted is accepted again
            says w "carla" ["purchase", "order", "flour", "farina=1kg"] "accepts it with your order"
            says w "anna" ["purchase", "orders", "flour"] "carla  1.25 €  (waits to be accepted)"
            says w "anna" ["purchase", "accept", "flour", "carla"] "accepted"
            -- only who ordered takes the order away, and the money comes back
            refuses w "anna" ["purchase", "change", "flour", "0", "--member", "bruno"] "Only bruno changes their pledge."
            says w "bruno" ["purchase", "order", "flour", "--none"] "flour"
            says w "bruno" ["money", "history"] "10.00 €"
            says w "anna" ["purchase", "ask", "flour"] "can vote now"
            says w "anna" ["purchase", "vote", "flour", "yes"] "said yes"
            says w "anna" ["purchase", "orders", "flour"] "To ask the producer for: farina 1kg"
            says w "anna" ["purchase", "pay", "flour", "--as-pledged"] "paid"
            says w "carla" ["money", "history"] "8.75 €"

        it "reads an offer as it was answered, and says when its days are over" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            let answered = folderOf w </> "answered.txt"
                old = folderOf w </> "old.json"
            writeFile answered ("Here is the offer.\n\n```json\n" <> offerOf [flour] <> "\n```\nTell me if something is off.\n")
            writeFile old ("{\"from\": \"1999-01-01\", \"until\": \"2000-01-31\", \"note\": \"\", \"terms\": {}, \"goods\": [" <> eggs <> "]}")
            says w "bruno" ["offer", "check", answered] "farina  Flour type 0"
            says w "bruno" ["offer", "add", "spring", "--from", "mill", answered] "The offer spring is added."
            says w "bruno" ["offer", "check", old] "Its days are over"
            says w "bruno" ["offer", "add", "gone by", "--from", "mill", old] "Its days are over"
            says w "anna" ["offer", "show", "gone by"] "Its days are over"
            out <- output w "anna" ["offer", "show", "spring"]
            out `shouldNotSatisfy` isInfixOf "Its days are over"

        it "suggests commands that can be pasted as they are" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["producer", "propose", "O'Brien farm", "Apples"] "reactivegas producer think 'O'\\''Brien farm' yes|no"
            says w "anna" ["purchase", "open", "spring flour", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "anna" ["purchase", "stop-orders", "spring flour"] "No more changes"
            refuses w "bruno" ["purchase", "order", "spring flour", "--none"] "reactivegas purchase orders 'spring flour'"

        it "shows a member by what they said, unless the reader gave them a name" $ withServer $ \w -> do
            [anna, bruno, carla, dora] <- gathered w "anna" ["bruno", "carla", "dora"]
            says w "bruno" ["name", "me", "Bruno B"] "You are now called Bruno B"
            says w "carla" ["group", "show"] "Bruno B"
            says w "carla" ["money", "history", "Bruno B"] "The account of Bruno B"
            _ <- output w "anna" ["name", bruno, "brunello"]
            mine <- output w "anna" ["group", "show"]
            mine `shouldSatisfy` isInfixOf "brunello (Bruno B)"
            says w "anna" ["official-names", "hide"] "hidden"
            alone <- output w "anna" ["group", "show"]
            alone `shouldSatisfy` isInfixOf "brunello"
            alone `shouldNotSatisfy` isInfixOf "Bruno B"
            says w "anna" ["official-names", "show"] "in brackets"
            says w "anna" ["money", "deposit", "brunello", "5"] "deposited"

            says w "carla" ["name", "me", "Ann"] "You are now called Ann"
            says w "dora" ["name", "me", "ann"] "You are now called ann"
            says w "bruno" ["group", "show"] ("Ann (" <> take 6 carla <> ")")
            says w "bruno" ["group", "show"] ("ann (" <> take 6 dora <> ")")
            refuses w "anna" ["money", "deposit", "Ann", "1"] "Two members here are called Ann"
            refuses w "anna" ["money", "deposit", "Ann", "1"] ("'Ann (" <> take 6 carla <> ")'")
            refuses w "anna" ["money", "deposit", "Ann", "1"] ("'ann (" <> take 6 dora <> ")'")
            says w "anna" ["money", "deposit", "Ann (" <> take 6 carla <> ")", "1"] "deposited"

            says w "dora" ["name", "me", "you"] "You are now called you"
            says w "bruno" ["group", "show"] ("you (" <> take 6 dora <> ")")
            says w "bruno" ["money", "history", "you"] ("The account of you (" <> take 6 dora <> ")")
            refuses w "bruno" ["name", "me", replicate 81 'x'] "80 letters"
            anna `shouldNotBe` carla

        it "calls the group what an admin says" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["name", "group", "The choir"] "The group is now called The choir"
            says w "bruno" ["group", "show"] "The choir"
            says w "bruno" ["group", "list"] "The choir"
            refuses w "bruno" ["name", "group", "Mine"] "signerNotAdmin"
            says w "bruno" ["group", "name", "Singers"] "Singers"
            says w "bruno" ["group", "show"] "Singers (The choir)"
            says w "anna" ["name", "group", "The great choir"] "The group is now called The great choir"
            _ <- output w "bruno" ["group", "show"]
            says w "bruno" ["group", "list"] "Singers (The great choir)"
            -- its official name takes his away, and he hears of the next
            says w "bruno" ["group", "name", "The great choir"] "The great choir"
            says w "anna" ["name", "group", "The choir of May"] "The group is now called The choir of May"
            again <- output w "bruno" ["group", "show"]
            again `shouldSatisfy` isInfixOf "called The choir of May"

        it "keeps out a stranger and a removed member" $ withServer $ \w -> do
            [_, _, _] <- start w "anna" ["bruno", "carla"]
            group <- groupOf w "anna"
            _ <- member w "dora"
            _ <- request w "dora" group []
            refuses w "dora" ["group", "show"] "notAMember"
            refuses w "dora" ["money", "deposit", "bruno", "1"] "notAMember"
            says w "dora" ["group", "list"] "you are not a member"
            says w "anna" ["group", "remove", "carla"] "Proposed and approved."
            refuses w "carla" ["group", "show"] "notAMember"
            refuses w "carla" ["group", "present"] "notAMember"
            says w "carla" ["group", "list"] "you are not a member"
            says w "bruno" ["group", "list"] "you are a member"

        it "keeps from the server what members write" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["money", "deposit", "bruno", "73.19"] "73.19 € deposited"
            says w "anna" ["purchase", "open", "strawberries", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "bruno" ["purchase", "pledge", "strawberries", "41.07"] "41.07 € pledged"
            stored <- readable (folderOf w)
            -- The file is the right one: it says who the members are
            carla <- identifier w "carla"
            stored `shouldSatisfy` (T.pack carla `T.isInfixOf`)
            for_ ["strawberries", "amount", "deposit", "pledge"] $ \word ->
                (word, word `T.isInfixOf` stored) `shouldBe` (word, False)
            -- Bruno is removed and hears nothing more; the others go on alike
            says w "anna" ["group", "remove", "bruno", "--yes"] "Proposed and approved."
            says w "anna" ["money", "deposit", "carla", "5"] "5.00 € deposited"
            refuses w "bruno" ["group", "show"] "notAMember"
            one <- output w "anna" ["group", "show", "--json"]
            two <- output w "carla" ["group", "show", "--json"]
            money one `shouldBe` money two

        it "tells a newcomer how many admins have signed for the keys, until more than half have" $ withServer $ \w -> do
            people <- start w "anna" ["bruno", "dora"]
            let shownAs who = maybe "" (take 10) (lookup who people)
            -- with one admin, that admin is the majority
            alone <- output w "bruno" ["group", "show"]
            alone `shouldNotSatisfy` ("confirmed what you see" `isInfixOf`)
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            _ <- member w "carla"
            group <- groupOf w "anna"
            asked <- request w "carla" group []
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            says w "carla" ["group", "show"] ("1 of 2 admins has confirmed what you see. " <> shownAs "anna" <> " let you in")
            says w "carla" ["group", "show"] ("Still missing: " <> shownAs "bruno" <> ".")
            -- neither the same admin again nor a member who is none
            says w "anna" ["group", "present"] "taking part"
            says w "dora" ["group", "present"] "taking part"
            says w "carla" ["group", "show"] "1 of 2 admins has confirmed what you see."
            says w "bruno" ["group", "present"] "taking part"
            now' <- output w "carla" ["group", "show"]
            now' `shouldNotSatisfy` ("confirmed what you see" `isInfixOf`)

        it "lets in who replaced their key after asking" $ withServer $ \w -> do
            _ <- start w "anna" []
            _ <- member w "bruno"
            group <- groupOf w "anna"
            asked <- request w "bruno" group []
            refuses w "anna" ["group", "add", "nobody", "--yes"] "has asked to join this group"
            says w "bruno" ["new-key"] "replaced"
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            says w "bruno" ["group", "show"] "Members"

        it "keeps nothing of a request for what is no group" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            -- cut short, too long, and not written as an identifier is
            for_ [init group, group <> "A", 'x' : drop 1 group] $ \typo ->
                refuses w "bruno" ["join", "--server", address w, "--group", typo] "44 letters and numbers"
            -- nothing was set up for it
            refuses w "bruno" ["group", "list"] "no identity here"
            member w "bruno"
            -- kept for later while the server has no room
            full w $ \there -> do
                refuses w "bruno" ["join", "--server", there, "--group", group] "tooManyWaiting"
                says w "bruno" ["group", "list"] "has not reached the server"
            -- and then the server refuses it for a group that moved away
            refusingKel w status410 "{\"error\":\"movedAway\",\"detail\":\"https://gas.example.org\"}" $ \there -> do
                refuses w "bruno" ["join", "--server", there, "--group", group] "Ask to join it there: reactivegas join --server https://gas.example.org --group"
                says w "bruno" ["group", "list"] "You are in no group yet"

        it "leaves the group in use as it is until another is chosen" $ withServer $ \w -> do
            _ <- start w "anna" []
            first <- groupOf w "anna"
            member w "bruno"
            garden <- create w "bruno"
            _ <- request w "anna" garden []
            says w "anna" ["group", "show"] ("Group " <> first)
            says w "anna" ["group", "list"] ("* " <> first)
            -- with no other, the one asked for is the one in use
            member w "carla"
            _ <- request w "carla" garden []
            says w "carla" ["group", "list"] ("* " <> garden)

        it "says that no group is in use after leaving one of several" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            member w "carla"
            garden <- create w "carla"
            asked <- request w "bruno" garden []
            says w "carla" ["group", "add", asked, "--yes"] "is a member"
            _ <- output w "bruno" ["group", "leave"]
            refuses w "bruno" ["group", "show"] "No group is in use"
            refuses w "bruno" ["group", "show"] "reactivegas group use GROUP"

        it "says what was not done when there is nothing to read an answer from" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            asked <- request w "bruno" group []
            (code, _, err) <- command w "anna" ["group", "add", asked]
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` ("Not added." `isInfixOf`)
            err `shouldSatisfy` ("--yes" `isInfixOf`)
            err `shouldSatisfy` (not . ("hGetLine" `isInfixOf`))
            (code', _, err') <- command w "anna" ["identity", "save", folderOf w </> "file"]
            code' `shouldBe` ExitFailure 1
            err' `shouldSatisfy` ("No password" `isInfixOf`)
            err' `shouldSatisfy` (not . ("hGetLine" `isInfixOf`))

        it "has an identity for each group, and finds them all with the secret" $ withServer $ \w -> do
            [anna, _] <- start w "anna" ["bruno"]
            choir <- groupOf w "anna"
            done (typed w "anna" "a b c" ["identity", "upload", "anna"]) "on the server"
            done (typed w "tablet" "a b c" (["identity", "download", "anna"] <> serverOf w)) "here"
            -- After the copy was left: the list on the server has it
            _ <- member w "carla"
            club <- create w "carla"
            asked <- request w "anna" club []
            says w "carla" ["group", "add", asked, "--yes"] "is a member"
            says w "anna" ["group", "use", club] "You are a member"
            inClub <- identifier w "anna"
            inClub `shouldNotBe` snd anna
            says w "anna" ["group", "use", choir] "You are a member"
            identifier w "anna" >>= (`shouldBe` snd anna)
            shown <- output w "tablet" ["group", "list"]
            [l | l <- lines shown, choir `isInfixOf` l, "you are a member" `isInfixOf` l] `shouldNotBe` []
            [l | l <- lines shown, club `isInfixOf` l, "you are a member" `isInfixOf` l] `shouldNotBe` []
            says w "tablet" ["group", "use", club] "You are a member"
            identifier w "tablet" >>= (`shouldBe` inClub)

        it "shows an admin who asks, when the introduction can be checked" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            choir <- groupOf w "anna"
            club <- create w "anna"
            says w "anna" ["group", "use", choir] "You are a member"
            says w "anna" ["group", "name", "choir"] "choir"
            says w "anna" ["group", "use", club] "You are a member"
            asked <- request w "bruno" club ["--introduce", choir]
            (code, out, _) <- commandWith "no\n" w "anna" ["group", "add", asked]
            code `shouldBe` ExitFailure 1
            out `shouldSatisfy` ("This is bruno, as you know them in the group choir (checked)." `isInfixOf`)
            says w "anna" ["group", "add", asked, "--yes"] "bruno is a member."
            says w "anna" ["group", "show"] "bruno"
            -- Somebody who is not in the choir cannot check it
            _ <- member w "carla"
            garden <- create w "carla"
            unknown <- request w "bruno" garden ["--introduce", choir]
            says w "carla" ["group", "add", unknown, "--yes"] "could not be checked: you are not in the group it comes from"
            _ <- member w "dora"
            plain <- request w "dora" garden []
            says w "carla" ["group", "add", plain, "--yes"] "Nothing in this request says who it is from."
            refuses w "anna" ["group", "add", plain, "--yes"] "another group"
            refuses w "carla" ["group", "add", "reactivegas-request:nonsense", "--yes"] "not a request"

        it "names a group apart from its founder" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            choir <- groupOf w "anna"
            let line who = concat . filter (choir `isInfixOf`) . lines <$> output w who ["group", "list"]
            line "bruno" >>= (`shouldNotSatisfy` ("anna" `isInfixOf`))
            line "anna" >>= (`shouldNotSatisfy` (" me " `isInfixOf`))
            says w "anna" ["group", "name", "choir"] "choir"
            line "anna" >>= (`shouldSatisfy` ("choir" `isInfixOf`))
            says w "anna" ["group", "use", "choir"] "You are a member"
            says w "anna" ["group", "show"] "me"
            line "bruno" >>= (`shouldNotSatisfy` ("choir" `isInfixOf`))

        it "takes an address with and without its last slash for one server" $ withServer $ \w -> do
            _ <- start w "anna" []
            choir <- groupOf w "anna"
            _ <- member w "bruno"
            asked <- request w "bruno" choir []
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            _ <- output w "anna" ["join", "--server", address w <> "/"]
            club <- create w "anna"
            second <- request w "bruno" club ["--introduce", choir]
            says w "anna" ["group", "add", second, "--yes"] "(checked)"

        it "replaces the key in every group, and says where it could not" $ withServer $ \w ->
            withSystemTempDirectory "reactivegas" $ \elsewhere -> do
                port <- freePort
                _ <- start w "anna" []
                here <- groupOf w "anna"
                there <- serving port elsewhere $ \v -> do
                    _ <- member v "bruno"
                    g <- create v "bruno"
                    -- Anna's home is with the first server's
                    let both = w{address = address v}
                    asked <- request both "anna" g []
                    says v "bruno" ["group", "add", asked, "--yes"] "is a member"
                    says w "anna" ["group", "use", here] ""
                    pure g
                (code, out, err) <- command w "anna" ["new-key"]
                code `shouldBe` ExitFailure 1
                out `shouldSatisfy` ("not in every group" `isInfixOf`)
                err `shouldSatisfy` (("In group " <> take 10 there <> " it could not be replaced") `isInfixOf`)
                serving port elsewhere $ \_ -> do
                    says w "anna" ["new-key"] "replaced in every group"
                    says w "anna" ["group", "use", there] "You are a member"
                    says w "anna" ["group", "present"] ""
                says w "anna" ["group", "use", here] "You are a member"
                says w "anna" ["group", "present"] ""

        it "signs at the server's time where the clock here is a little ahead" $ withServer $ \w -> do
            _ <- start w "anna" []
            says w{later = "+200s"} "anna" ["group", "present"] "You signed that you are taking part."
            says w "anna" ["group", "present"] "You signed that you are taking part."
            -- a new group too, and a clock that is far ahead has to be put right
            _ <- output w{later = "+200s"} "anna" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
            refuses w{later = "+2000s"} "anna" ["group", "present"] "The clock of this computer is ahead."

        it "says what to do when the server has no room, and sends the request later" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            full w $ \there -> do
                refuses w "bruno" ["join", "--server", there, "--group", group] "Try again another day"
                says w "bruno" ["group", "list"] "has not reached the server"
            asked <- request w "bruno" group []
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            says w "bruno" ["group", "list"] "you are a member"

        it "does not call a key replaced in a group where the server refuses it" $ withServer $ \w ->
            withSystemTempDirectory "reactivegas" $ \elsewhere -> do
                port <- freePort
                _ <- start w "bruno" []
                here <- groupOf w "bruno"
                member w "anna"
                asked <- request w "anna" here []
                says w "bruno" ["group", "add", asked, "--yes"] "is a member"
                serving port elsewhere $ \v -> do
                    _ <- output w "anna" ["join", "--server", address v]
                    _ <- create w{address = address v} "anna"
                    pure ()
                createDirectory (folderOf w </> "old")
                copyFile (folderOf w </> "anna" </> "identity.json") (folderOf w </> "old" </> "identity.json")
                (partly, _, _) <- command w "anna" ["new-key"]
                partly `shouldBe` ExitFailure 1
                serving port elsewhere $ \_ -> do
                    (code, _, err) <- command w "old" ["new-key"]
                    code `shouldBe` ExitFailure 1
                    err `shouldSatisfy` (("In group " <> take 10 here <> " it could not be replaced") `isInfixOf`)

        it "takes only the names it is reached under" $ withServer $ \w -> do
            _ <- start w "anna" []
            unnamed w $ \other -> do
                _ <- output w "bruno" ["join", "--server", other]
                refuses w "bruno" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"] "wrongServerName"

        it "says whose approval a proposal waits for" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla", "dora"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "make-admin", "carla"] "Proposed."
            third <- proposalOf w "make carla an admin"
            says w "anna" ["group", "show"] "Waits for the approval of bruno."
            says w "bruno" ["group", "show"] "Waits for your approval."
            says w "dora" ["group", "show"] "Waits for the approval of bruno."
            says w "bruno" ["group", "approve", third] "Approved."
            says w "anna" ["group", "make-admin", "dora"] "Proposed."
            says w "anna" ["group", "show"] "Waits for the approval of carla, bruno."
            says w "anna" ["group", "show"] "Needs 2 more approvals."
            says w "bruno" ["group", "show"] "Waits for your approval and that of carla."

        it "lets whoever proposed withdraw it, also when approved, and nobody else" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla", "dora", "ezio"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            for_ ["carla", "dora"] $ \who -> do
                says w "anna" ["group", "make-admin", who] "Proposed."
                proposalOf w ("make " <> who <> " an admin") >>= \p -> do
                    says w "bruno" ["group", "approve", p] "Approved."
                    when (who == "dora") $ says w "carla" ["group", "approve", p] "Approved."
            says w "anna" ["group", "make-admin", "ezio"] "Proposed."
            mistake <- proposalOf w "make ezio an admin"
            says w "bruno" ["group", "approve", mistake] "Approved."
            refuses w "bruno" ["group", "withdraw", mistake] "Only whoever made this proposal can withdraw it."
            refuses w "ezio" ["group", "withdraw", mistake] "Only whoever made this proposal can withdraw it."
            says w "anna" ["group", "withdraw", mistake] "Withdrawn: it changes nothing."
            says w "carla" ["group", "show"] "Stopped: make ezio an admin, proposed by anna. anna withdrew it."
            says w "anna" ["group", "show"] "You withdrew it."
            refuses w "carla" ["group", "approve", mistake] ""
            -- proposed again it starts with no approval: one is not enough
            says w "anna" ["group", "make-admin", "ezio"] "Proposed."
            again <- proposalOf w "make ezio an admin"
            again `shouldNotBe` mistake
            says w "carla" ["group", "approve", again] "Approved."
            says w "carla" ["group", "show"] "Waits for the approval of"

        it "waits for nobody's approval in a group that has moved" $ withServer $ \w -> withServer $ \other -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "remove", "carla"] "Proposed."
            says w "anna" ["group", "move", address other] "Proposed."
            proposal <- proposalOf w "move the group to"
            says w "bruno" ["group", "approve", proposal] "has moved to"
            shown <- output w "bruno" ["group", "show"]
            shown `shouldSatisfy` ("remove carla" `isInfixOf`)
            shown `shouldNotSatisfy` ("Waits for" `isInfixOf`)

        it "removes a member only with the approval of another admin" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "remove", "carla"] "Proposed."
            shownBefore <- output w "carla" ["group", "show"]
            words shownBefore `shouldContain` ["me", "0.00"]
            proposal <- proposalOf w "remove carla"
            says w "bruno" ["group", "approve", proposal] "Approved."
            refuses w "carla" ["group", "present"] ""

        it "decides a removal among the other admins, whatever the one concerned says" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla", "dora"]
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
            refuses w "dora" ["group", "approve", dorasEnd] "This is about you: the others decide."
            says w "bruno" ["group", "approve", dorasEnd] "Approved."
            says w "dora" ["group", "present"] ""
            says w "carla" ["group", "approve", dorasEnd] "Approved."
            refuses w "dora" ["group", "present"] ""
            -- Three: the one other admin is enough
            carlasEnd <- removing "carla"
            says w "bruno" ["group", "approve", carlasEnd] "Approved."
            refuses w "carla" ["group", "present"] ""

        -- A purchase that needs all three admins, their ballots, and then no
        -- signature for so long that all three are silent
        describe "does not turn the ballots already cast into a yes by silence" $ do
            it "after anna no, bruno no, elena yes" $
                staysOpen [("anna", "no"), ("bruno", "no"), ("elena", "yes")]
            it "after elena no, anna yes, bruno yes" $
                staysOpen [("elena", "no"), ("anna", "yes"), ("bruno", "yes")]
            it "after anna yes, bruno no, elena no" $
                staysOpen [("anna", "yes"), ("bruno", "no"), ("elena", "no")]
            it "after anna yes, bruno yes, elena no" $
                staysOpen [("anna", "yes"), ("bruno", "yes"), ("elena", "no")]

        it "says who a vote passed without: never who had voted in it" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let after hence = servingLater hence [] port folder
                after "" allOfThemOnOil
                after "+1h" $ \w -> says w "elena" ["purchase", "vote", "oil", "yes"] "still open"
                after "+2h" $ \w -> says w "bruno" ["group", "present"] "You signed that you are taking part."
                after "+3h" $ \w -> says w "anna" ["purchase", "vote", "oil", "yes"] "still open"
                after "+20d" $ \w -> do
                    says w "anna" ["group", "present"] "You signed that you are taking part."
                    says w "anna" ["group", "show"] "The vote passed without bruno, silent for too long to count."

        it "warns the only admin before a removal that loses money, and asks" $ withServer $ \w -> do
            _ <- start w "anna" ["carla"]
            says w "anna" ["money", "deposit", "carla", "20"] "deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "carla" ["purchase", "pledge", "oil", "5"] "pledged"
            says w "anna" ["purchase", "accept", "oil", "carla"] "accepted"
            (code, warned, refused) <- command w "anna" ["group", "remove", "carla"]
            code `shouldBe` ExitFailure 1
            refused `shouldSatisfy` ("Not removed. There is nothing to read your yes from" `isInfixOf`)
            for_ ["15.00 € from their account go to the common fund", "oil 5.00 €"] $ \part ->
                warned `shouldSatisfy` (part `isInfixOf`)
            -- nothing was signed
            shown <- output w "anna" ["group", "show"]
            shown `shouldSatisfy` (not . ("remove carla" `isInfixOf`))
            says w "carla" ["group", "present"] "You signed that you are taking part."
            says w "anna" ["group", "remove", "carla", "--yes"] "Proposed and approved."
            refuses w "carla" ["group", "show"] "notAMember"

        it "warns the admin whose approval decides, and nobody before" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla", "dora"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "make-admin", "carla"] "Proposed."
            third <- proposalOf w "make carla"
            says w "bruno" ["group", "approve", third] "Approved."
            says w "anna" ["money", "deposit", "dora", "20"] "deposited"
            (_, proposed, _) <- command w "anna" ["group", "remove", "dora"]
            proposed `shouldSatisfy` ("Proposed." `isInfixOf`)
            removal <- proposalOf w "remove dora"
            first <- output w "bruno" ["group", "approve", removal]
            first `shouldSatisfy` (not . ("go to the common fund" `isInfixOf`))
            (code, warned, refused) <- command w "carla" ["group", "approve", removal]
            code `shouldBe` ExitFailure 1
            refused `shouldSatisfy` ("Not approved." `isInfixOf`)
            warned `shouldSatisfy` ("20.00 € from their account go to the common fund" `isInfixOf`)
            says w "carla" ["group", "approve", removal, "--yes"] "Approved."
            refuses w "dora" ["group", "show"] "notAMember"

        it "warns before an admin role ends with the group's cash in their hands" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "bruno" ["money", "deposit", "carla", "10"] "deposited"
            says w "bruno" ["group", "make-admin", "carla"] "Proposed."
            says w "anna" ["group", "unmake-admin", "bruno"] "Proposed."
            ending <- proposalOf w "end the admin role of bruno"
            (code, warned, refused) <- command w "bruno" ["group", "approve", ending]
            code `shouldBe` ExitFailure 1
            refused `shouldSatisfy` ("Not approved." `isInfixOf`)
            warned `shouldSatisfy` ("You hold 10.00 € of the group's cash" `isInfixOf`)
            warned `shouldSatisfy` ("What you have proposed ends without effect: make carla an admin." `isInfixOf`)
            says w "bruno" ["group", "approve", ending, "--yes"] "Approved."

        it "gives a pledge back to the common fund once its owner has left" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["money", "deposit", "carla", "20"] "deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "anna" ["purchase", "open", "flour", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "carla" ["purchase", "pledge", "oil", "5"] "pledged"
            says w "anna" ["purchase", "accept", "oil", "carla"] "accepted"
            says w "carla" ["purchase", "pledge", "flour", "8"] "pledged"
            -- before leaving: what stays behind, and where it would go
            (code, warned, refused) <- command w "carla" ["group", "leave"]
            code `shouldBe` ExitFailure 1
            refused `shouldSatisfy` ("Not left." `isInfixOf`)
            for_ ["oil 5.00 €", "flour 8.00 €", "it goes to the common fund"] $ \part ->
                warned `shouldSatisfy` (part `isInfixOf`)
            says w "carla" ["group", "leave", "--yes"] "You left the group."
            says w "anna" ["purchase", "cancel", "oil"] "common fund"
            -- a waiting pledge can go back with its purchase after a no
            says w "anna" ["purchase", "ask", "flour"] "can vote now"
            says w "anna" ["purchase", "vote", "flour", "no"] "said no"
            says w "anna" ["purchase", "cancel", "flour"] "common fund"
            fund <- output w "bruno" ["money", "history", "--fund"]
            take 1 (lines fund) `shouldBe` ["The common fund: 20.00 €"]
            rows fund
                `shouldBe` [ "+8.00 € 20.00 € pledge of carla back: flour was cancelled, the vote said no; carla was not a member then"
                           , "+5.00 € 12.00 € pledge of carla back: oil was cancelled by anna; carla was not a member then"
                           , "+7.00 € 7.00 € the account of carla, who left the group"
                           ]
            over <- output w "bruno" ["purchase", "history"]
            for_ ["carla 5.00 €, to the common fund", "carla 8.00 €, to the common fund"] $ \part ->
                over `shouldSatisfy` (part `isInfixOf`)

        it "says where the pledges of whoever is removed go, and takes them there" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "carla", "20"] "deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "anna" ["purchase", "open", "flour", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "carla" ["purchase", "pledge", "oil", "5"] "pledged"
            says w "anna" ["purchase", "accept", "oil", "carla"] "accepted"
            says w "carla" ["purchase", "pledge", "flour", "8"] "pledged"
            says w "anna" ["group", "remove", "carla"] "Proposed."
            shown <- output w "bruno" ["group", "show"]
            shown `shouldSatisfy` ("If one comes back while carla is not a member, it goes to the common fund." `isInfixOf`)
            proposal <- proposalOf w "remove carla"
            says w "bruno" ["group", "approve", proposal, "--yes"] "Approved."
            refuses w "anna" ["purchase", "change", "oil", "3", "--member", "carla"] "changes their pledge"
            says w "anna" ["purchase", "refuse", "flour", "carla"] "common fund"
            fund <- output w "bruno" ["money", "history", "--fund"]
            rows fund
                `shouldBe` [ "+8.00 € 15.00 € pledge of carla back: refused for flour by anna; carla was not a member then"
                           , "+7.00 € 7.00 € the account of carla, who was removed from the group"
                           ]

        it "says what is wrong and what can be done when it refuses" $ withServer $ \w -> do
            [_, _, (_, carla)] <- start w "anna" ["bruno", "carla"]
            -- by the group rules and by the money rules
            refuses w "bruno" ["group", "add", carla, "--yes"] "Only an admin can do this. Ask one. (notAnAdmin)"
            refuses w "bruno" ["money", "withdraw", carla, "1"] "Only an admin can do this. Ask one. (signerNotAdmin)"
            refuses w "bruno" ["money", "donate", "1"] "(balanceTooLow)"
            says w "anna" ["money", "deposit", "bruno", "50"] "50.00 € deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            refuses w "bruno" ["purchase", "pledge", "oil", "900"] "Use a smaller amount"
            says w "bruno" ["purchase", "pledge", "oil", "20"] "20.00 € pledged"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "accepted"
            refuses w "anna" ["purchase", "change", "oil", "10", "--member", "bruno"] "Only bruno changes their pledge."
            says w "bruno" ["purchase", "change", "oil", "10"] "is now 10.00 €. anna has to accept it again."

        it "says what it accepted, and answers from what the group says now" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["money", "deposit", "bruno", "50"] "50.00 € deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "bruno" ["purchase", "pledge", "oil", "7.05"] "7.05 € pledged"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "The pledge of bruno, 7.05 €, is accepted."
            refuses w "anna" ["purchase", "accept", "oil", "bruno"] "The pledge of bruno is already accepted, at 7.05 €."
            refuses w "anna" ["purchase", "refuse", "oil", "carla"] "No pledge of carla is waiting."
            says w "anna" ["purchase", "cancel", "oil"] "cancelled"
            for_
                [ ["purchase", "cancel", "oil"]
                , ["purchase", "pay", "oil"]
                , ["purchase", "vote", "oil", "yes"]
                , ["purchase", "accept", "oil", "bruno"]
                ]
                $ \args -> refuses w "anna" args "oil has already been closed by you."
            refuses w "bruno" ["purchase", "pledge", "oil", "1"] "oil has already been closed by "

        it "says why a vote cannot pass, and a share of the common fund when there is nothing to share out" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "bruno", "10"] "10.00 € deposited"
            says w "bruno" ["money", "deposit", "anna", "5"] "5.00 € deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "bruno" ["purchase", "vote", "oil", "no"] "still open"
            says w "bruno" ["group", "show"] "With the admins there are now, it can pass only if a no is changed. Said no: you."
            says w "bruno" ["group", "show"] "anna, who opened it, can cancel the purchase."
            says w "anna" ["group", "show"] "You can cancel the purchase."
            says w "anna" ["money", "deposit", "bruno", "1"] "1.00 € deposited"
            says w "bruno" ["money", "donate", "1"] "1.00 € given to the common fund from your account."
            refuses w "anna" ["share", "ask"] "There is nothing to share out"
            refuses w "anna" ["share", "ask", "--each", "3"] "leave --each out."
            -- how a former admin's notes come back, before anybody approves
            says w "anna" ["group", "make-admin", "carla"] "Proposed."
            proposal <- proposalOf w "make carla an admin"
            says w "bruno" ["group", "approve", proposal] "Approved."
            -- who approves periods without an election reads it first
            says w "anna" ["group", "change-rules", "--majority", "more-than-1/2", "--silence", "7d", "--wait", "7d"] "Proposed."
            periods <- proposalOf w "change the rules"
            refuses w "bruno" ["group", "approve", periods] "Not approved."
            says w "bruno" ["group", "approve", periods, "--yes"] "With these periods, if one day every admin is silent, the members cannot choose a new one"
            says w "anna" ["group", "remove", "bruno"] "Proposed."
            says w "anna" ["group", "show"] "If the cash is handed back afterwards, an admin records it on a member's account, and that member gives it to the common fund."

        it "says how long members have to approve an election, or that they have none, once a group is made or its rules changed" $ withServer $ \w -> do
            let never = "With these periods, if one day every admin is silent, the members cannot choose a new one"
                rules command silence = ["group", command, "--majority", "more-than-1/2", "--silence", silence, "--wait", "6m"]
            member w "anna"
            member w "bruno"
            says w "anna" (rules "create" "10m") never
            -- and when the wait of such a decision starts
            says w "anna" ["group", "show"] "from the first signature after the silence"
            says w "anna" (rules "change-rules" "6m") never
            -- nothing left, zero included
            says w "anna" (rules "change-rules" "11m") never
            let has time = "If every admin goes silent, members have " <> time <> " to approve an election."
            out <- output w "anna" (rules "change-rules" "12m")
            out `shouldSatisfy` (has "1 minute" `isInfixOf`)
            out `shouldNotSatisfy` (never `isInfixOf`)
            says w "anna" ["group", "change-rules", "--majority", "more-than-1/2", "--silence", "30d", "--wait", "3d"] (has "26 days and 23 hours")
            says w "bruno" (rules "create" "12m") (has "1 minute")
            -- nothing of it for rules that were not taken
            group <- groupOf w "anna"
            _ <- member w "carla"
            asked <- request w "carla" group []
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            (code, refused, _) <- command w "carla" (rules "change-rules" "12m")
            code `shouldBe` ExitFailure 1
            refused `shouldNotSatisfy` ("election" `isInfixOf`)
            -- nor of rules that still wait for another admin, unless no
            -- election could take effect under them
            carla <- identifier w "carla"
            says w "anna" ["group", "make-admin", carla] "Proposed and approved."
            waiting <- output w "anna" (rules "change-rules" "14m")
            waiting `shouldSatisfy` ("Proposed." `isInfixOf`)
            waiting `shouldNotSatisfy` ("election" `isInfixOf`)
            says w "anna" (rules "change-rules" "9m") never

        it "tells the answer that counts after a second vote" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "no"] "said no"
            says w "anna" ["group", "show"] "oil, opened by you: the vote said no"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["group", "show"] "oil, opened by you: voting"
            says w "anna" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "anna" ["group", "show"] "oil, opened by you: the vote said yes"

        it "keeps only the answer of the last closed vote" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "still open"
            says w "bruno" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "no"] "You voted. The vote is still open."
            says w "anna" ["group", "show"] "oil, opened by you: the vote said yes, asked again: voting"
            says w "bruno" ["purchase", "vote", "oil", "no"] "You voted, and the vote said no."
            says w "anna" ["group", "show"] "oil, opened by you: the vote said no"
            refuses w "anna" ["purchase", "pay", "oil", "--as-pledged"] "noAuthorization"

        it "waits for whoever reads the file, so that it can be copied while members sign" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            done <- newEmptyMVar
            withConnection (folderOf w </> "group.db") $ \c -> do
                execute_ c "BEGIN"
                _ <- query c "SELECT count(*) FROM member_kel_events WHERE sn >= ?" (Only (0 :: Int)) :: IO [Only Int]
                _ <- forkIO $ command w "anna" ["money", "deposit", "bruno", "1"] >>= putMVar done
                threadDelay 2_000_000
                waiting <- isEmptyMVar done
                execute_ c "COMMIT"
                waiting `shouldBe` True
            (code, _, err) <- takeMVar done
            (code, err) `shouldBe` (ExitSuccess, "")

        it "backs up everything while members sign, and each backup serves the group" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let copy to = readProcessWithExitCode "reactivegas" ["backup", "--data", folder </> "group.db", "--to", to] ""
                    numbered n = folder </> "backup-" <> show (n :: Int)
                serving port folder $ \w -> do
                    _ <- start w "anna" ["bruno"]
                    signed <- newEmptyMVar
                    _ <- forkIO $ replicateM 15 (command w "anna" ["money", "deposit", "bruno", "1"]) >>= putMVar signed
                    for_ [1 .. 5] $ \n -> do
                        (code, _, err) <- copy (numbered n)
                        (code, err) `shouldBe` (ExitSuccess, "")
                    results <- takeMVar signed
                    [(code, err) | (code, _, err) <- results] `shouldBe` replicate 15 (ExitSuccess, "")
                    (code, out, err) <- copy (folder </> "last")
                    (code, err) `shouldBe` (ExitSuccess, "")
                    lines out
                        `shouldBe` [ "Copied to " <> folder </> "last" <> ":"
                                   , "  group.db           the groups and everything signed"
                                   , "  group.db.copies    the locked copies of identities"
                                   , "  group.db.founders  who may create a group"
                                   , "Each copy was opened and checked. What is signed from now on is not in them."
                                   ]
                    -- never over an earlier one
                    (again, _, why) <- copy (folder </> "last")
                    again `shouldBe` ExitFailure 1
                    why `shouldSatisfy` ("already holds group.db" `isInfixOf`)
                    (missing, _, none) <- readProcessWithExitCode "reactivegas" ["backup", "--data", folder </> "no.db", "--to", folder </> "none"] ""
                    missing `shouldBe` ExitFailure 1
                    none `shouldSatisfy` ("There is no server file" `isInfixOf`)
                -- every one opens
                for_ [1 .. 5] $ \n -> do
                    other <- freePort
                    serving other (numbered n) (const (pure ()))
                -- and the last one is the group as it was
                serving port (folder </> "last") $ \w ->
                    says w{folderOf = folder} "bruno" ["group", "show"] "15.00"

        it "keeps a backup for its owner alone, whatever the computer's settings" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                serving port folder $ \w -> () <$ start w "anna" []
                let to = folder </> "kept"
                    modeOf path = (`intersectFileModes` accessModes) . fileMode <$> getFileStatus path
                    open = "umask 022 && exec reactivegas backup --data \"$0\" --to \"$1\""
                (code, _, err) <- readProcessWithExitCode "sh" ["-c", open, folder </> "group.db", to] ""
                (code, err) `shouldBe` (ExitSuccess, "")
                modeOf to >>= (`shouldBe` ownerModes)
                files <- sort <$> listDirectory to
                files `shouldBe` ["group.db", "group.db.copies", "group.db.founders"]
                for_ files $ \file ->
                    modeOf (to </> file) >>= (`shouldBe` unionFileModes ownerReadMode ownerWriteMode)

        it "stands at a port again as soon as it has left it" $ do
            port <- freePort
            let empty _ respond = respond (responseLBS status200 [] "")
            ended <- timeout 60000000 $ replicateM_ 500 $ standing port empty (const (pure ()))
            ended `shouldBe` Just ()

        it "says which server did not start, instead of waiting for ever" $ do
            port <- freePort
            let empty _ respond = respond (responseLBS status200 [] "")
                again = standing port empty (const (pure ()))
            said <- timeout 60000000 $ standing port empty $ \_ -> either (show @IOException) (const "it started") <$> try again
            said `shouldSatisfy` maybe False (("The passer-on at port " <> show port <> " did not start") `isInfixOf`)

        it "takes for itself ports the system hands to nobody" $ do
            -- One the system hands out can be taken by a connection before
            -- anybody listens there, and then nobody can
            [lowest, _] <- map read . words <$> readFile "/proc/sys/net/ipv4/ip_local_port_range"
            ours <- freePort
            ours `shouldSatisfy` (< lowest)

        it "says where the file is, and that a new one holds no group" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let shown = announced folder ["serve", "--port", show port, "--data", "group.db"]
                    path = "Listening on port " <> show port <> ", keeping the group in " <> folder </> "group.db"
                    new = "This file is new: the server starts with no group. If there should be some, stop it and give --data the file that holds them."
                first <- shown
                take 2 first `shouldBe` [path, new]
                second <- shown
                take 1 second `shouldBe` [path]
                second `shouldSatisfy` notElem new

        it "gives a browser the new page after the program is updated" $
            withServer $ \w -> do
                manager <- Http.newManager Http.defaultManagerSettings
                let file = folderOf w </> "index.html"
                    ask headers = do
                        to <- Http.parseRequest (address w <> "/")
                        Http.httpLbs to{Http.requestHeaders = headers} manager
                    status = statusCode . Http.responseStatus
                    said name = lookup name . Http.responseHeaders
                writeFile file "the old page"
                built <- getModificationTime file
                first <- ask []
                -- A browser is to ask each time whether what it has still holds
                said "Cache-Control" first `shouldBe` Just "no-cache"
                let holding =
                        [("If-None-Match", v) | Just v <- [said "ETag" first]]
                            <> [("If-Modified-Since", v) | Just v <- [said "Last-Modified" first]]
                (status <$> ask holding) >>= (`shouldBe` 304)
                -- Two builds of the program date their files alike
                writeFile file "the new page"
                setModificationTime file built
                later <- ask holding
                (status later, Http.responseBody later) `shouldBe` (200, "the new page")

        it "sends the files of the page as they were packed, to whoever can unpack them" $
            withServer $ \w -> do
                manager <- Http.newManager Http.defaultManagerSettings
                writeFile (folderOf w </> "rules.js") "the rules"
                writeFile (folderOf w </> "rules.js.gz") "the rules, packed"
                let ask takes = do
                        to <- Http.parseRequest (address w <> "/rules.js")
                        r <- Http.httpLbs to{Http.requestHeaders = [("Accept-Encoding", takes)], Http.decompress = const False} manager
                        let said name = lookup name (Http.responseHeaders r)
                        pure (Http.responseBody r, said "Content-Encoding", said "Content-Type", said "Cache-Control")
                packed <- ask "gzip, br"
                packed `shouldBe` ("the rules, packed", Just "gzip", Just "text/javascript", Just "no-cache")
                plain <- ask "identity"
                plain `shouldBe` ("the rules", Nothing, Just "text/javascript", Just "no-cache")

        it "sends a file of the page whole to a browser that has half of it" $
            withServer $ \w -> do
                manager <- Http.newManager Http.defaultManagerSettings
                writeFile (folderOf w </> "rules.js") "the rules"
                writeFile (folderOf w </> "rules.js.gz") "the rules, packed"
                let ask headers = do
                        to <- Http.parseRequest (address w <> "/rules.js")
                        Http.httpLbs to{Http.requestHeaders = headers, Http.decompress = const False} manager
                    status = statusCode . Http.responseStatus
                for_ [("identity", "the rules"), ("gzip", "the rules, packed")] $ \(takes, body) -> do
                    first <- ask [("Accept-Encoding", takes)]
                    let tag = fromMaybe "" (lookup "ETag" (Http.responseHeaders first))
                    tag `shouldNotBe` ""
                    rest <- ask [("Accept-Encoding", takes), ("Range", "bytes=4-"), ("If-Range", tag)]
                    (status rest, Http.responseBody rest) `shouldBe` (200, body)
                    lookup "Content-Range" (Http.responseHeaders rest) `shouldBe` Nothing
                    -- a half that is longer than the whole packed file
                    beyond <- ask [("Accept-Encoding", takes), ("Range", "bytes=400-"), ("If-Range", tag)]
                    (status beyond, Http.responseBody beyond) `shouldBe` (200, body)
                    -- what it has whole is not sent again
                    again <- ask [("Accept-Encoding", takes), ("If-None-Match", tag)]
                    status again `shouldBe` 304

        it "listens only where it is told to" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let reaches host =
                        bracket (socket AF_INET Stream defaultProtocol) close $ \s ->
                            either (const False) (const True)
                                <$> (try (connect s (SockAddrInet port (tupleToHostAddress host))) :: IO (Either IOException ()))
                    args more = ["serve", "--port", show port, "--data", folder </> "group.db"] <> more
                _ <- announcedWith folder (args []) $ reaches (127, 0, 0, 2) >>= (`shouldBe` True)
                said <- announcedWith folder (args ["--listen", "127.0.0.1"]) $ do
                    reaches (127, 0, 0, 1) >>= (`shouldBe` True)
                    reaches (127, 0, 0, 2) >>= (`shouldBe` False)
                take 1 said `shouldSatisfy` all (("on port " <> show port <> " of 127.0.0.1 only") `isInfixOf`)
                (code, _, err) <- readProcessWithExitCode "reactivegas" (args ["--listen", "203.0.113.7"]) ""
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` ("Cannot listen on 203.0.113.7" `isInfixOf`)

        for_ [status500, mkStatus 507 "Insufficient Storage"] $ \status ->
            it ("does not call a server that fails with " <> show (statusCode status) <> " one that lies") $
                withServer $ \w ->
                    standing (spare w) (\_ respond -> respond (responseLBS status [] "<html>no</html>")) $ \there -> do
                        (code, _, err) <- command w "anna" ["join", "--server", there]
                        code `shouldBe` ExitFailure 1
                        err `shouldSatisfy` ("The server could not do it. Try again later." `isInfixOf`)
                        err `shouldSatisfy` (not . ("hold together" `isInfixOf`))

        for_
            [ (status429, "The server is busy or limits how often it is asked: wait a minute and try again.")
            , (status503, "The server is busy or limits how often it is asked: wait a minute and try again.")
            , (status413, "This is too large for the server, or for the web server in front of it.")
            ]
            $ \(status, sentence) ->
                it ("says what a web server in front means by " <> show (statusCode status)) $ withServer $ \w ->
                    standing (spare w) (\_ respond -> respond (responseLBS status [] "<html>no</html>")) $ \there -> do
                        (code, _, err) <- command w "anna" ["join", "--server", there]
                        code `shouldBe` ExitFailure 1
                        err `shouldSatisfy` (sentence `isInfixOf`)
                        err `shouldSatisfy` (not . ("hold together" `isInfixOf`))

        it "says what became of a group the server did not take under its name" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let w = World folder ("http://127.0.0.1:" <> show port) port ""
                    args more = ["serve", "--port", show port, "--data", folder </> "group.db"] <> more
                    make = command w "anna" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
                _ <- announcedWith folder (args ["--name", "elsewhere.example"]) $ do
                    member w "anna"
                    (code, _, err) <- make
                    code `shouldBe` ExitFailure 1
                    err `shouldSatisfy` ("The group is not created" `isInfixOf`)
                    err `shouldSatisfy` ("wrongServerName" `isInfixOf`)
                    err `shouldSatisfy` ("run group create again" `isInfixOf`)
                    says w "anna" ["group", "list"] "not created yet: The server does not answer to this address"
                _ <- announcedWith folder (args []) $ do
                    (code, _, err) <- make
                    (code, err) `shouldBe` (ExitSuccess, "")
                    says w "anna" ["group", "list"] "you are a member"
                pure ()

        it "says, to who had seen them, that the server lost actions, until it has them again" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let backedUp = folder </> "backup"
                    whole = folder </> "whole"
                    lost = "The server no longer has actions you have seen"
                    quiet w who = do
                        out <- output w who ["group", "show"]
                        out `shouldSatisfy` ("Members" `isInfixOf`)
                serving port folder $ \w -> do
                    _ <- start w "anna" ["bruno", "carla"]
                    () <$ output w "anna" ["money", "deposit", "bruno", "12"]
                    mapM_ (quiet w) ["anna", "bruno", "carla"]
                    (code, _, err) <- readProcessWithExitCode "reactivegas" ["backup", "--data", folder </> "group.db", "--to", backedUp] ""
                    (code, err) `shouldBe` (ExitSuccess, "")
                    -- signed after the copy: seen by anna and bruno, not by carla
                    () <$ output w "anna" ["money", "deposit", "bruno", "2"]
                    member w "dora"
                    shown <- output w "anna" ["group", "show"]
                    let gid = concatMap (drop 6) (take 1 (lines shown))
                    asked <- request w "dora" gid []
                    () <$ output w "anna" ["group", "add", asked, "--yes"]
                    () <$ output w "dora" ["group", "show"]
                    says w "bruno" ["group", "show"] "14.00"
                    says w "bruno" ["group", "download", whole] "The whole group is in"
                serving port backedUp $ \restored -> do
                    let w = restored{folderOf = folder}
                        warned who args = do
                            (code, out, err) <- command w who args
                            (code, err) `shouldSatisfy` (\(c, e) -> c == ExitSuccess && lost `isInfixOf` e)
                            pure (out, err)
                    -- a damaged list of checked changes costs time only:
                    -- the group opens, and the loss is still told
                    [name] <- inSeen w "bruno"
                    for_ [Number 5, String "x", toJSON [5 :: Int], object [], Null] $ \damaged -> do
                        withConnection name $ \c -> do
                            [Only kept] <- query_ c "SELECT value FROM about"
                            about <- maybe (fail "no record") pure (decode kept)
                            execute c "UPDATE about SET value = ?" (Only (encode (KeyMap.insert "checked" damaged about)))
                        (shown, _) <- warned "bruno" ["group", "show"]
                        shown `shouldSatisfy` ("12.00" `isInfixOf`)
                    -- reading goes on, and says so
                    (out, err) <- warned "bruno" ["group", "show"]
                    out `shouldSatisfy` ("12.00" `isInfixOf`)
                    err `shouldSatisfy` ("2 actions, the first signed on " `isInfixOf`)
                    err `shouldSatisfy` ("reactivegas recover" `isInfixOf`)
                    err `shouldSatisfy` ("Only more than half of the admins can choose" `isInfixOf`)
                    -- the server had signed what it lost: the proof is in a file
                    err `shouldSatisfy` ("the server had signed that the group had " `isInfixOf`)
                    let proof = last (words err)
                    written <- readFile proof
                    written `shouldSatisfy` (\t -> all (`isInfixOf` t) ["signedBefore", "kelgroups last", "actionsShownNow"])
                    _ <- warned "bruno" ["money", "history"]
                    says w "bruno" ["group", "list"] "you had seen actions it no longer has"
                    -- who had not seen them is not alarmed
                    quiet w "carla"
                    -- nothing is signed until it has them again
                    refuses w "anna" ["money", "deposit", "bruno", "1"] "Nothing was signed"
                    refuses w "anna" ["money", "deposit", "bruno", "1"] lost
                    (_, after) <- warned "bruno" ["group", "show"]
                    after `shouldSatisfy` ("2 actions" `isInfixOf`)
                    -- who was added meanwhile is not told more than is known
                    refuses w "dora" ["group", "show"] "no admin has added you yet, or you are no longer in it"
                    refuses w "dora" ["group", "show"] "if nobody removed you, the server has lost actions you had seen"
                    -- the copy of one of them gives it back all that it lost
                    _ <- readProcess "reactivegas" (["recover", whole, "--data", backedUp </> "group.db"] <> serverOf w) ""
                    mapM_ (quiet w) ["anna", "bruno", "carla", "dora"]
                    () <$ output w "anna" ["money", "deposit", "bruno", "1"]
                    says w "bruno" ["group", "show"] "15.00"

        it "does not take for lost what another reading of one's own saw meanwhile" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            () <$ output w "anna" ["money", "deposit", "bruno", "12"]
            () <$ output w "bruno" ["group", "show"]
            armed <- newMVar True
            held <- newEmptyMVar
            release <- newEmptyMVar
            -- the group is answered late, the first time: the one who reads
            -- holds it as it was before what comes meanwhile
            let late req = do
                    now <-
                        if "/news" `B.isSuffixOf` rawPathInfo req
                            then swapMVar armed False
                            else pure False
                    when now $ putMVar held () *> takeMVar release
            through w (const (pure False)) (const (pure ())) late $ \there ->
                movedTo w "bruno" there $ do
                    crossed <- newEmptyMVar
                    _ <- forkIO $ command w "bruno" ["group", "show"] >>= putMVar crossed
                    takeMVar held
                    () <$ output w "anna" ["money", "deposit", "bruno", "2"]
                    says w "bruno" ["group", "show"] "14.00"
                    putMVar release ()
                    (code, out, err) <- takeMVar crossed
                    (code, err) `shouldBe` (ExitSuccess, "")
                    out `shouldSatisfy` ("Members" `isInfixOf`)

        it "reads a second time before saying that something is missing" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            () <$ output w "anna" ["money", "deposit", "bruno", "12"]
            firsts <- newMVar Map.empty
            stale <- newMVar Map.empty
            manager <- Http.newManager Http.defaultManagerSettings
            -- gives the first reading of the group once more, when told
            let app req respond = do
                    sent <- strictRequestBody req
                    let path = rawPathInfo req
                        read' = "/news" `B.isSuffixOf` path
                    to <- Http.parseRequest (address w <> B.unpack path)
                    r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = kept req} manager
                    when read' . modifyMVar_ firsts $ pure . Map.insertWith (\_ first' -> first') path (Http.responseBody r)
                    old <- modifyMVar stale $ \pending -> pure (Map.delete path pending, Map.lookup path pending)
                    respond (responseLBS (Http.responseStatus r) [] (fromMaybe (Http.responseBody r) old))
            standing (spare w) app $ \there ->
                movedTo w "bruno" there $ do
                    says w "bruno" ["group", "show"] "12.00"
                    () <$ output w "anna" ["money", "deposit", "bruno", "2"]
                    says w "bruno" ["group", "show"] "14.00"
                    readMVar firsts >>= swapMVar stale >>= (`shouldBe` Map.empty)
                    says w "bruno" ["group", "show"] "14.00"
                    readMVar stale >>= (`shouldBe` Map.empty)

        it "keeps the word of a server that signs an action and does not show it" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            shown <- newMVar Map.empty
            hiding <- newMVar False
            manager <- Http.newManager Http.defaultManagerSettings
            -- shows the group as it was before the first action it took
            let app req respond = do
                    sent <- strictRequestBody req
                    let path = rawPathInfo req
                        read' = "/news" `B.isSuffixOf` path
                    to <- Http.parseRequest (address w <> B.unpack path)
                    r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = kept req} manager
                    when (path == "/actions") . void $ swapMVar hiding True
                    hidden <- readMVar hiding
                    when (read' && not hidden) $ do
                        whole <- wholly to req sent manager
                        modifyMVar_ shown $ pure . Map.insert path whole
                    old <- if hidden && read' then fmap (whatFollows sent) . Map.lookup path <$> readMVar shown else pure Nothing
                    respond (responseLBS (Http.responseStatus r) [] (fromMaybe (Http.responseBody r) old))
            standing (spare w) app $ \there ->
                movedTo w "anna" there $ do
                    () <$ output w "anna" ["group", "show"]
                    (code, _, err) <- command w "anna" ["money", "deposit", "bruno", "12"]
                    code `shouldBe` ExitFailure 1
                    err `shouldSatisfy` ("The server signed that it recorded this, and shows the group without it." `isInfixOf`)
                    written <- readFile (T.unpack (T.takeWhile (/= '\n') (snd (T.breakOnEnd "is in " (T.pack err)))))
                    written `shouldSatisfy` ("kelgroups last" `isInfixOf`)
                    -- it is still missing for the next command
                    refuses w "anna" ["money", "deposit", "bruno", "1"] "The server no longer has actions you have seen"
            -- and is there again once the server shows it
            says w "anna" ["group", "show"] "12.00"

        it "forgets what was seen of a group one leaves" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            group <- groupOf w "anna"
            () <$ output w "anna" ["money", "deposit", "bruno", "12"]
            says w "bruno" ["group", "show"] "12.00"
            says w "bruno" ["group", "leave"] "You left the group."
            _ <- request w "bruno" group []
            -- asking to come back, nothing says the server lost anything
            (code, _, err) <- command w "bruno" ["group", "show"]
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` ("no admin has added you yet" `isInfixOf`)
            err `shouldNotSatisfy` ("lost actions" `isInfixOf`)

        it "says the same from what it kept as from the first action" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            let asks who = traverse (output w who) [["group", "show"], ["money", "history"], ["money", "history", "--fund"], ["money", "history", if who == "bruno" then "carla" else "bruno"], ["purchase", "history"]]
                same who = do
                    fromKept <- asks who
                    removeDirectoryRecursive (folderOf w </> who </> "seen")
                    asks who `shouldReturn` fromKept
                did who args = () <$ output w who args
            did "anna" ["money", "deposit", "bruno", "50"]
            did "anna" ["money", "deposit", "carla", "20"]
            did "bruno" ["money", "donate", "3"]
            same "carla"
            did "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"]
            did "bruno" ["purchase", "pledge", "oil", "10"]
            did "anna" ["purchase", "accept", "oil", "bruno"]
            did "carla" ["purchase", "pledge", "oil", "5"]
            same "bruno"
            did "anna" ["purchase", "accept", "oil", "carla"]
            did "anna" ["purchase", "cancel", "oil"]
            did "bruno" ["group", "leave", "--yes"]
            did "carla" ["group", "present"]
            for_ ["anna", "carla"] same
            -- it kept what the group had come to, and reads nothing before it
            [name] <- inSeen w "anna"
            kept <- withConnection name (`query_` "SELECT count, (SELECT count(*) FROM actions) FROM kept") :: IO [(Int, Int)]
            kept `shouldSatisfy` \case
                [(settled, all')] -> settled > 0 && settled <= all'
                _ -> False

        it "reads a long history some actions at a time, and comes to the same group" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            let did who args = () <$ output w who args
            did "anna" ["money", "deposit", "bruno", "50"]
            did "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"]
            did "bruno" ["purchase", "pledge", "oil", "10"]
            group <- groupOf w "anna"
            -- who comes later finds the keys there were before
            for_ ["carla", "dora"] $ \who -> do
                member w who
                asked <- request w who group []
                says w "anna" ["group", "add", asked, "--yes"] "is a member"
                identifier w who >>= \i -> did "anna" ["name", i, who]
                did "anna" ["money", "deposit", who, "5"]
            did "anna" ["purchase", "accept", "oil", "bruno"]
            did "anna" ["group", "make-admin", "bruno"]
            did "anna" ["purchase", "cancel", "oil"]
            did "carla" ["group", "leave", "--yes"]
            did "anna" ["money", "deposit", "dora", "1"]
            manager <- Http.newManager Http.defaultManagerSettings
            asked <- newMVar []
            atOnce <- newMVar (Just 2)
            left <- newMVar (-1 :: Int)
            -- gives only so many actions at a time, or as a server that does not
            -- know how, and stops answering after so many times
            let app req respond = do
                    sent <- strictRequestBody req
                    to <- Http.parseRequest (address w <> B.unpack (rawPathInfo req))
                    most <- readMVar atOnce
                    let pass body = do
                            r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS body, Http.requestHeaders = kept req} manager
                            respond (responseLBS (Http.responseStatus r) [] (Http.responseBody r))
                        refused status body = respond (responseLBS status [] body)
                    case decode sent of
                        Just (Object o) | "/news" `B.isSuffixOf` rawPathInfo req -> do
                            before <- readMVar asked
                            modifyMVar_ asked (pure . (o :))
                            -- where nothing can be put away so soon, it asks
                            -- for more after the same
                            let same = length (takeWhile ((== KeyMap.lookup "have" o) . KeyMap.lookup "have") before)
                            more <- modifyMVar left (\n -> pure (n - 1, n))
                            case (KeyMap.lookup "most" o, most) of
                                _ | more == 0 -> refused status500 ""
                                (Just _, Nothing) -> refused status400 "{\"error\":\"notDecodable\",\"detail\":\"no such field\"}"
                                (Just _, Just n) -> pass (encode (KeyMap.insert "most" (toJSON (n * 2 ^ same :: Int)) o))
                                _ -> pass sent
                        _ -> pass sent
                asks who = traverse (output w who) [["group", "show"], ["money", "history"], ["purchase", "history"]]
                nothingKept who = removeDirectoryRecursive (folderOf w </> who </> "seen")
                askedNow = swapMVar asked [] <&> reverse
            standing (spare w) app $ \there ->
                for_ [("anna", [1, 2, 5]), ("dora", [3])] $ \(who, sizes) -> do
                    atOnceFirst <- asks who
                    movedTo w who there $ do
                        let same = asks who >>= \now' -> map (filter (not . (there `isInfixOf`)) . lines) now' `shouldBe` map (filter (not . (address w `isInfixOf`)) . lines) atOnceFirst
                        for_ sizes $ \n -> do
                            _ <- swapMVar atOnce (Just n)
                            nothingKept who
                            _ <- askedNow
                            same
                            pieces <- askedNow
                            length (filter (KeyMap.member "most") pieces) `shouldSatisfy` (> 1)
                            -- the next ones go on from the end
                            length (nub (map (KeyMap.lookup "have") (drop (length pieces - 2) pieces))) `shouldBe` 1
                        -- cut short after two pieces, it goes on from there
                        nothingKept who
                        _ <- swapMVar atOnce (Just 2)
                        _ <- swapMVar left 2
                        (code, _, _) <- command w who ["group", "show"]
                        code `shouldBe` ExitFailure 1
                        _ <- askedNow
                        same
                        fmap (KeyMap.lookup "have") . listToMaybe <$> askedNow >>= (`shouldNotBe` Just (Just (object [])))
                        -- a server that does not know how gives all of it
                        _ <- swapMVar atOnce Nothing
                        nothingKept who
                        same
            -- who comes back after a while reads what they missed so, and each
            -- piece is theirs as soon as it is read
            member w "elsa"
            askedIn <- request w "elsa" group []
            says w "anna" ["group", "add", askedIn, "--yes"] "is a member"
            identifier w "elsa" >>= \i -> did "anna" ["name", i, "elsa"]
            for_ [1 :: Int .. 4] $ \n -> did "anna" ["money", "deposit", "dora", show n]
            -- the key changes, and then somebody comes in again
            did "elsa" ["group", "leave", "--yes"]
            for_ [5 :: Int .. 8] $ \n -> did "anna" ["money", "deposit", "dora", show n]
            standing (spare w) app $ \there -> movedTo w "dora" there $ do
                let haves = map (KeyMap.lookup "have") <$> askedNow
                    plain = map (filter (\l -> not (there `isInfixOf` l || address w `isInfixOf` l)) . lines)
                _ <- askedNow
                _ <- swapMVar atOnce (Just 1)
                _ <- swapMVar left 4
                (code, _, _) <- command w "dora" ["group", "show"]
                code `shouldBe` ExitFailure 1
                stopped <- haves
                length (nub stopped) `shouldSatisfy` (> 2)
                -- cut short, it goes on from where it was
                back <- asks "dora"
                again <- haves
                take 1 again `shouldBe` drop (length stopped - 1) stopped
                length (nub again) `shouldSatisfy` (> 3)
                _ <- swapMVar atOnce Nothing
                nothingKept "dora"
                whole <- asks "dora"
                plain back `shouldBe` plain whole

        it "takes many commands of the same person at the same moment, and keeps one group" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            () <$ output w "anna" ["money", "deposit", "bruno", "50"]
            -- from nothing kept, and then from what the first ones kept
            for_ [1 :: Int, 2] $ \time -> do
                when (time == 1) $ removeDirectoryRecursive (folderOf w </> "anna" </> "seen")
                answers <- for ([1 .. 8] :: [Int]) $ \n -> do
                    done' <- newEmptyMVar
                    _ <- forkIO (command w "anna" (if even n then ["money", "deposit", "bruno", "1"] else ["group", "show"]) >>= putMVar done')
                    pure done'
                for_ answers $ \done' -> do
                    (code, _, err) <- takeMVar done'
                    (code, err) `shouldBe` (ExitSuccess, "")
            fromKept <- traverse (output w "anna") [["group", "show"], ["money", "history", "bruno"]]
            fromKept `shouldSatisfy` any ("58.00" `isInfixOf`)
            removeDirectoryRecursive (folderOf w </> "anna" </> "seen")
            traverse (output w "anna") [["group", "show"], ["money", "history", "bruno"]] `shouldReturn` fromKept

        it "reads the group again where what it kept is damaged, and says so" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            () <$ output w "anna" ["money", "deposit", "bruno", "12"]
            before <- output w "anna" ["group", "show"]
            [name] <- inSeen w "anna"
            writeFile name (replicate 5000 'x')
            (code, shown, err) <- command w "anna" ["group", "show"]
            (code, shown) `shouldBe` (ExitSuccess, before)
            err `shouldSatisfy` ("What was kept here of the group is damaged" `isInfixOf`)
            command w "anna" ["group", "show"] `shouldReturn` (ExitSuccess, before, "")

        it "goes back with no server that answers as it did before" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            let deposit n = () <$ output w "anna" ["money", "deposit", "bruno", n]
            answers <- newMVar Map.empty
            older <- newMVar Map.empty
            manager <- Http.newManager Http.defaultManagerSettings
            -- answers as it did before, where told to, and keeps what it answers
            let app req respond = do
                    sent <- strictRequestBody req
                    let path = rawPathInfo req
                    to <- Http.parseRequest (address w <> B.unpack path)
                    r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = kept req} manager
                    was <- readMVar older
                    let reads = requestMethod req == "GET" || "/news" `B.isSuffixOf` path
                        old = if reads then whatFollows sent <$> Map.lookup path was else Nothing
                    when reads $ do
                        whole <- if "/news" `B.isSuffixOf` path then wholly to req sent manager else pure (Http.responseBody r)
                        modifyMVar_ answers $ pure . Map.insert path whole
                    respond (responseLBS (Http.responseStatus r) [] (fromMaybe (Http.responseBody r) old))
            standing (spare w) app $ \there ->
                movedTo w "bruno" there $ do
                    let now' = () <$ swapMVar older Map.empty
                        before = (() <$) . swapMVar older
                        show' = output w "bruno" ["group", "show"]
                        warned = do
                            (code, _, err) <- command w "bruno" ["group", "show"]
                            code `shouldBe` ExitSuccess
                            err `shouldSatisfy` ("no longer has actions" `isInfixOf`)
                    deposit "12"
                    _ <- show'
                    first' <- readMVar answers
                    deposit "2"
                    _ <- show'
                    second' <- readMVar answers
                    deposit "3"
                    _ <- show'
                    for_ [first', second'] $ \then' -> do
                        before then' >> warned
                        refuses w "bruno" ["group", "present"] "Nothing was signed"
                        now' >> show'
                    says w "bruno" ["group", "present"] "taking part"
                    says w "bruno" ["group", "show"] "17.00"

        it "remembers nothing of an action the server never had" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            lying w False (status200, "{}") $ \there ->
                refuses there "anna" ["money", "deposit", "bruno", "12"] "not in the group's history"
            () <$ output w "anna" ["group", "show"]

        it "lists what moved each account, and the purchases that are over" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "bruno" ["money", "history"] "Nothing has moved your account yet."
            says w "bruno" ["purchase", "history"] "No purchase is over yet."
            says w "anna" ["money", "deposit", "bruno", "30"] "deposited"
            says w "anna" ["money", "deposit", "carla", "10"] "deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "bruno" ["purchase", "pledge", "oil", "25"] "pledged"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "accepted"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "anna" ["purchase", "pay", "oil", "--as-pledged"] "paid"
            says w "anna" ["purchase", "open", "flour", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "bruno" ["purchase", "pledge", "flour", "2"] "pledged"
            says w "anna" ["purchase", "accept", "flour", "bruno"] "accepted"
            says w "bruno" ["purchase", "change", "flour", "3"] "3.00"
            says w "anna" ["purchase", "accept", "flour", "bruno"] "accepted"
            says w "anna" ["purchase", "cancel", "flour"] "every pledge returned"
            says w "anna" ["money", "withdraw", "bruno", "1"] "given back"
            says w "carla" ["money", "donate", "7"] "common fund"
            says w "anna" ["group", "remove", "carla", "--yes"] "Proposed and approved."

            -- latest first, without the day, and they add up to the account
            own <- output w "bruno" ["money", "history"]
            take 1 (lines own) `shouldBe` ["Your account: 4.00 €"]
            rows own
                `shouldBe` [ "-1.00 € 4.00 € cash given back, recorded by anna"
                           , "+3.00 € 5.00 € pledge back: flour was cancelled by anna"
                           , "-1.00 € 2.00 € pledge to flour changed by you"
                           , "-2.00 € 3.00 € pledge to flour"
                           , "-25.00 € 5.00 € pledge to oil"
                           , "+30.00 € 30.00 € deposit, recorded by anna"
                           ]
            other <- output w "anna" ["money", "history", "bruno"]
            take 1 (lines other) `shouldBe` ["The account of bruno: 4.00 €"]
            -- the same, with who asks spoken to
            let turned = \case "anna" -> "you"; "you" -> "bruno"; x -> x
            rows other `shouldBe` map (unwords . map turned . words) (rows own)
            fund <- output w "bruno" ["money", "history", "--fund"]
            take 1 (lines fund) `shouldBe` ["The common fund: 10.00 €"]
            rows fund
                `shouldBe` [ "+3.00 € 10.00 € the account of carla, who was removed from the group"
                           , "+7.00 € 7.00 € given to the common fund by carla"
                           ]
            over <- output w "bruno" ["purchase", "history"]
            map (unwords . words . withoutDay) (lines over)
                `shouldBe` [ "flour, opened by anna: cancelled by anna on"
                           , "me 3.00 €, returned"
                           , "oil, bought by anna: paid 25.00 € on"
                           , "me 25.00 €"
                           ]
            -- who is gone can still be asked about, by the others
            gone <- output w "anna" ["money", "history", "carla"]
            take 1 (lines gone) `shouldBe` ["The account of carla: 0.00 €"]
            rows gone
                `shouldBe` [ "-3.00 € 0.00 € to the common fund, on being removed from the group"
                           , "-7.00 € 3.00 € given to the common fund by carla"
                           , "+10.00 € 10.00 € deposit, recorded by you"
                           ]

        it "says who changed a pledge, and nothing of the vote for it" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["money", "deposit", "bruno", "30"] "deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "bruno" ["purchase", "pledge", "oil", "20"] "pledged"
            says w "anna" ["purchase", "accept", "oil", "bruno"] "accepted"
            says w "anna" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "bruno" ["purchase", "change", "oil", "23"] "23.00"
            says w "anna" ["group", "show"] "oil, opened by you: the vote said yes"
            other <- output w "anna" ["group", "show"]
            other `shouldNotSatisfy` ("changed your pledge" `isInfixOf`)

        it "sends nobody to another admin for an account they record cash for" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            bruno <- identifier w "bruno"
            says w "anna" ["money", "deposit", bruno, "5"] "5.00"
            refuses w "anna" ["money", "withdraw", bruno, "50"] "record more of their cash"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "bruno" ["purchase", "pledge", "oil", "2"] "2.00 € pledged"
            says w "anna" ["purchase", "accept", "oil", bruno] "accepted"
            refuses w "bruno" ["purchase", "change", "oil", "50"] "balanceTooLow"

        it "tells an only admin who records her cash, and says nothing of nothing" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            anna <- identifier w "anna"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            refuses w "anna" ["purchase", "pledge", "oil", "5"] "an admin other than yourself"
            refuses w "anna" ["purchase", "pledge", "oil", "5"] "group make-admin"
            refuses w "anna" ["money", "deposit", anna, "5"] "group make-admin"
            says w "bruno" ["group", "leave"] "Your account was empty: nothing went to the common fund."

        it "says where the money goes when somebody leaves" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "bruno", "30"] "30.00 € deposited"
            says w "anna" ["money", "deposit", "carla", "5"] "5.00 € deposited"
            says w "bruno" ["money", "deposit", "carla", "20"] "20.00 € deposited"
            says w "carla" ["group", "leave"] "25.00 € from your account went to the common fund."
            left <- output w "bruno" ["group", "leave"]
            left `shouldSatisfy` ("30.00 € from your account went to the common fund." `isInfixOf`)
            left `shouldSatisfy` ("The 20.00 € of the group's cash you held" `isInfixOf`)

        it "says what else leaving does to an admin" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "carla", "10"] "10.00 € deposited"
            -- Bruno pays for a purchase with no cash of the group in hand
            says w "bruno" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "carla" ["purchase", "pledge", "oil", "10"] "10.00 € pledged"
            says w "bruno" ["purchase", "accept", "oil", "carla"] "accepted"
            says w "bruno" ["purchase", "ask", "oil"] "can vote now"
            says w "anna" ["purchase", "vote", "oil", "yes"] "still open"
            says w "bruno" ["purchase", "vote", "oil", "yes"] "said yes"
            says w "bruno" ["purchase", "pay", "oil", "--as-pledged"] "paid"
            says w "bruno" ["purchase", "open", "wine", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            left <- output w "bruno" ["group", "leave"]
            left
                `shouldSatisfy` ("The group owed you 10.00 €, which you had paid from your own pocket: it stays in the common fund." `isInfixOf`)
            left
                `shouldSatisfy` ("The purchases you opened are cancelled and their pledges returned: wine." `isInfixOf`)

        it "reports what its own leaving did, not what else happened meanwhile" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla", "dora"]
            says w "anna" ["money", "deposit", "bruno", "12.50"] "12.50 € deposited"
            says w "anna" ["money", "deposit", "carla", "3"] "3.00 € deposited"
            says w "anna" ["money", "deposit", "dora", "14.50"] "14.50 € deposited"
            -- A donation is recorded just before the leaving is received, and
            -- just after
            for_ [(True, "bruno", "12.50"), (False, "carla", "3.00")] $ \(early, who, own) ->
                beside w "/actions" early (says w "dora" ["money", "donate", "7.25"] "7.25 € given") $ \there ->
                    movedTo w who there $
                        says w who ["group", "leave"] (own <> " € from your account went to the common fund.")

        it "takes a euro sign before or after a sum, and nowhere inside it" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["money", "deposit", "bruno", "12,50 €"] "12.50 € deposited"
            says w "anna" ["money", "deposit", "bruno", "€3"] "3.00 € deposited"
            (code, _, err) <- command w "anna" ["money", "deposit", "bruno", "12€50"]
            code `shouldBe` ExitFailure 2
            err `shouldSatisfy` ("not an amount: \"12€50\"" `isInfixOf`)

        it "keeps signing after a key is replaced" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["new-key"] "replaced"
            says w "anna" ["money", "deposit", "bruno", "1"] "1.00 € deposited"
            says w "anna" ["new-key"] "replaced"
            says w "anna" ["say", "Hello"] "You said it."

        it "keeps a short link for who made it, unread, and the command line opens the request it stands for" $ withServer $ \w -> do
            _ <- start w "anna" []
            member w "bruno"
            member w "carla"
            group <- groupOf w "anna"
            asked <- request w "bruno" group []
            manager <- Http.newManager Http.defaultManagerSettings
            let code = "Gas7kPq2mWxZ4hTn"
                at = Short.place code
                long = "group=" <> T.pack group <> "&request=" <> T.replace ":" "%3A" (T.pack asked) <> "&who=Bruno&end=1"
                asks how path body from = do
                    to <- Http.parseRequest (address w <> path)
                    answer <- Http.httpLbs to{Http.method = how, Http.requestBody = Http.RequestBodyLBS body, Http.requestHeaders = [("X-Forwarded-For", from)]} manager
                    pure (statusCode (Http.responseStatus answer), Http.responseBody answer)
                leave place content = asks "POST" "/links" (encode (object ["place" .= (place :: Text), "content" .= (content :: Text)]))
                locked = fromJust (Short.locked "twelve bytes" code long)
            fst <$> leave at locked "203.0.113.1" `shouldReturn` 200
            -- what is there stays: nobody puts another thing under it
            fst <$> leave at (fromJust (Short.locked "twelve bytes" code "group=another")) "203.0.113.2" `shouldReturn` 200
            (status, kept) <- asks "GET" ("/links/" <> T.unpack at) "" "203.0.113.3"
            status `shouldBe` 200
            (decode kept >>= parseMaybe (.: "content") >>= Short.unlocked code) `shouldBe` Just long
            (decode kept >>= parseMaybe (.: "content") >>= Short.unlocked "Gas7kPq2mWxZ4hTm") `shouldBe` Nothing
            fst <$> asks "GET" ("/links/" <> replicate 64 'a') "" "203.0.113.3" `shouldReturn` 404
            -- only what is a place, and what is locked, and not too much of it
            for_ [(T.take 63 at, locked), (T.toUpper at, locked), (at, ""), (at, "not locked!"), (at, T.replicate 8001 "a")] $ \(place, content) ->
                fst <$> leave place content "203.0.113.4" `shouldReturn` 400
            -- one address leaves so many in an hour, and another goes on
            many <- for [1 .. 302 :: Int] $ \n -> fst <$> leave (T.justifyRight 64 '0' (T.pack (show n))) locked "203.0.113.5"
            many `shouldBe` replicate 300 200 <> replicate 2 429
            fst <$> leave (T.replicate 64 "b") locked "203.0.113.6" `shouldReturn` 200
            -- the link as it was sent, and a long one
            refuses w "anna" ["group", "add", "https://gas.example.org/#Gas7kPq2mWxZ4hTm", "--yes"] "too old"
            refuses w "anna" ["group", "add", "https://gas.example.org/#group=" <> group <> "&by=Anna&end=1", "--yes"] "asks for nobody"
            says w "anna" ["group", "add", "https://gas.example.org/#" <> T.unpack code, "--yes"] "is a member"
            other <- request w "carla" group []
            says w "anna" ["group", "add", "https://gas.example.org/#group=" <> group <> "&request=" <> T.unpack (T.replace ":" "%3A" (T.pack other)) <> "&end=1", "--yes"] "is a member"

        it "answers one address only so many wrong names and passwords in an hour, wherever it says it is" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            manager <- Http.newManager Http.defaultManagerSettings
            let asks from place = do
                    to <- Http.parseRequest (address w <> "/copies/" <> place)
                    statusCode . Http.responseStatus <$> Http.httpLbs to{Http.requestHeaders = [("X-Forwarded-For", from)]} manager
                opens who = typed w who "a b c" (["identity", "download", "anna"] <> serverOf w)
            done (typed w "anna" "a b c" ["identity", "upload", "anna"]) "on the server"
            -- the web server in front writes last who asks; what came before is theirs
            answers <- for [1 .. 25 :: Int] $ \n -> asks (B.pack ("198.51.100." <> show n <> ", 203.0.113.7")) (show n)
            answers `shouldBe` replicate 20 404 <> replicate 5 429
            -- a home has a whole range of the long addresses
            long <- for [1 .. 25 :: Int] $ \n -> asks (B.pack ("2001:db8:1:2::" <> show n)) (show n)
            long `shouldBe` replicate 20 404 <> replicate 5 429
            -- from elsewhere the copy opens
            done (opens "phone") "here"
            -- also this computer has only so many, and then not even the right one
            -- opens; who asks at once is counted as who asks in turn
            asked <- newMVar []
            waits <- for [1 .. 30 :: Int] $ \n -> do
                over <- newEmptyMVar
                _ <- forkIO ((asks "" (show n) >>= \s -> modifyMVar_ asked (pure . (s :))) `finally` putMVar over ())
                pure over
            for_ waits takeMVar
            readMVar asked >>= (`shouldBe` replicate 20 404 <> replicate 10 429) . sort
            stopped (opens "tablet") "Too many wrong names or passwords"
            -- a first copy is left all the same; moving one to another name is a try
            done (typed w "bruno" "a b c" ["identity", "upload", "bruno"]) "on the server"
            stopped (typed w "bruno" "a b c" ["identity", "upload", "carla"]) "Too many wrong names or passwords"

        it "follows its owner to another computer, and back after a new key" $ withServer $ \w -> do
            [anna, _] <- start w "anna" ["bruno"]
            let here = "Your identity is here"
            done (typed w "anna" "a b c" ["identity", "upload", "Anna"]) "on the server"
            stopped (typed w "phone" "a b d" (["identity", "download", "anna"] <> serverOf w)) "no copy for this name and password"
            done (typed w "phone" "a b c" (["identity", "download", "anna"] <> serverOf w)) here
            -- The group and the names are in the copy
            group <- groupOf w "anna"
            says w "phone" ["group", "use", group] ""
            says w "phone" ["money", "deposit", "bruno", "1"] "1.00 € deposited by bruno"
            says w "anna" ["money", "deposit", "bruno", "2"] "2.00 € deposited by bruno"
            -- A key replaced on one is brought to the other
            stopped (typed w "phone" "a b c" ["new-key"]) "your key was not replaced"
            says w "phone" ["money", "deposit", "bruno", "3"] "3.00 € deposited by bruno"
            done (commandWith "anna\na b c\n" w "phone" ["new-key"]) "replaced"
            refuses w "anna" ["say", "Hello"] "replaced on another computer"
            done (typed w "anna" "a b c" (["identity", "download", "anna"] <> serverOf w)) here
            says w "anna" ["say", "Hello"] "You said it."
            -- Another password: the old one opens nothing, and is not put back
            done (typed w "anna" "d e f" ["identity", "upload", "anna"]) "on the server"
            stopped (typed w "tablet" "a b c" (["identity", "download", "anna"] <> serverOf w)) "no copy"
            done (typed w "tablet" "d e f" (["identity", "download", "anna"] <> serverOf w)) here
            -- Nobody else takes the same name and password, or her place
            stopped (typed w "bruno" "d e f" ["identity", "upload", "anna"]) "another name"
            stopped (typed w "bruno" "d e f" (["identity", "download", "anna"] <> serverOf w)) "another identity"
            says w "anna" ["identity", "delete-copy"] "is deleted"
            stopped (typed w "desk" "d e f" (["identity", "download", "anna"] <> serverOf w)) "no copy"
            -- By file
            let file = folderOf w </> "anna.identity"
            done (typed w "anna" "g" ["identity", "save", file]) "signs as you"
            stopped (typed w "anna" "g" ["identity", "save", file]) "already there"
            stopped (typed w "desk" "h" (["identity", "load", file] <> serverOf w)) "does not open"
            done (typed w "desk" "g" (["identity", "load", file] <> serverOf w)) here
            says w "desk" ["whoami"] (snd anna)
            -- Two ways of typing the same letter are one password
            done (typed w "anna" "caff\232" ["identity", "upload", "Niccol\242"]) "on the server"
            done (typed w "sofa" "caffe\768" (["identity", "download", "niccolo\768"] <> serverOf w)) here
            says w "anna" ["identity", "delete-copy"] "is deleted"
            says w "anna" ["new-key"] "replaced"
            stopped (typed w "sofa" "g" (["identity", "load", file] <> serverOf w)) "no longer works"

        it "keeps in the copy what two devices put there at once" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            let download who from = typed w who "a b c" ["identity", "download", "anna", "--server", from]
                upload who = done (typed w who "a b c" ["identity", "upload", "anna"]) "on the server"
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
                    load who there = done (typed w who "f" ["identity", "load", file, "--server", there]) "here"
                says w from ["identity", "delete-copy"] "is deleted"
                done (typed w from "f" ["identity", "save", file]) "signs as you"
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
            _ <- start w "anna" []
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
            _ <- start w "anna" ["bruno"]
            let upload who = commandWith "a b c\na b c\n" w who ["identity", "upload", who]
            withConnection (folderOf w </> "group.db.copies") $ \c ->
                execute_ c "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i + 1 FROM n WHERE i < 1000) INSERT INTO copies SELECT 'stranger ' || i, 1, 'place ' || i, 'copy', 1 FROM n"
            (code, _, err) <- upload "bruno"
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` ("no more copies" `isInfixOf`)
            (code', _, _) <- upload "anna"
            code' `shouldBe` ExitSuccess

        it "says in one sentence that an identity is from an older version" $ withServer $ \w -> do
            createDirectory (folderOf w </> "before")
            writeFile (folderOf w </> "before" </> "identity.json") "{\"server\":\"http://localhost:8080\"}"
            (code, _, err) <- command w "before" ["group", "show"]
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` ("cannot be read: it is from an older version" `isInfixOf`)

        -- Everybody whose group was on a server that started again with no data
        for_ [["group", "show"], ["money", "history"], ["group", "list"], ["new-key"]] $ \args ->
            it ("says of " <> unwords args <> " that the server has no trace of the identity, not that its key was replaced") $
                withServer $ \w -> withServer $ \other -> do
                    _ <- start w "anna" []
                    movedTo w "anna" (address other) $ do
                        (_, out, err) <- command w "anna" args
                        (out <> err) `shouldSatisfy` (noTrace `isInfixOf`)
                        (out <> err) `shouldSatisfy` (not . ("was replaced" `isInfixOf`))

        it "says of join that the server has no trace of the identity of who founded the group" $
            withServer $ \w -> withServer $ \other -> do
                _ <- start w "anna" []
                group <- groupOf w "anna"
                (code, _, err) <- command w "anna" ["join", "--server", address other, "--group", group]
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` (noTrace `isInfixOf`)
                err `shouldSatisfy` (not . ("was replaced" `isInfixOf`))

        it "does not call a saved identity old where the server has no trace of it" $
            withServer $ \w -> withServer $ \other -> do
                _ <- start w "anna" []
                let file = folderOf w </> "anna.file"
                done (typed w "anna" "a b c" ["identity", "save", file]) "Your identity is in"
                (code, _, err) <- typed w "desk" "a b c" (["identity", "load", file] <> serverOf other)
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` (noTrace `isInfixOf`)
                err `shouldSatisfy` (not . ("was replaced" `isInfixOf`))

        it "does not say a key was replaced where the server only does not take it" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            -- keys the server never saw for this identity
            let file who = folderOf w </> who </> "identity.json"
                secretsOf = T.takeWhile (/= ']') . snd . T.breakOn "\"secrets\":["
            theirs <- secretsOf <$> T.readFile (file "bruno")
            mine <- T.readFile (file "anna")
            T.writeFile (file "anna") (T.replace (secretsOf mine) theirs mine)
            (code, _, err) <- command w "anna" ["group", "show"]
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` ("The server does not take the key kept here" `isInfixOf`)
            err `shouldSatisfy` (not . ("it was replaced" `isInfixOf`))

        it "says of a history with a newer kind of key that it cannot be judged, not that it is false" $
            withServer $ \w -> do
                member w "anna"
                _ <- create w "anna"
                anna <- identifier w "anna"
                newer <- LB.readFile "test/newer/history.json"
                let shown req
                        | "/news" `isSuffixOf` B.unpack (rawPathInfo req) = Just (status200, withHistories [(anna, newer)])
                        | otherwise = Nothing
                meddling w shown $ \there -> movedTo w "anna" (address there) $ do
                    (code, _, err) <- command there "anna" ["group", "show"]
                    code `shouldBe` ExitFailure 1
                    err `shouldSatisfy` (newerKindSentence `isInfixOf`)

        it "tells a false history before one of a newer kind, whatever their order" $
            withServer $ \w -> do
                _ <- start w "anna" ["bruno"]
                anna <- identifier w "anna"
                bruno <- identifier w "bruno"
                newer <- LB.readFile "test/newer/history.json"
                for_ [(anna, bruno), (bruno, anna)] $ \(ahead, false) -> do
                    let shown req
                            | "/news" `isSuffixOf` B.unpack (rawPathInfo req) = Just (status200, withHistories [(ahead, newer), (false, "[]")])
                            | otherwise = Nothing
                    meddling w shown $ \there -> movedTo w "anna" (address there) $ do
                        (code, _, err) <- command there "anna" ["group", "show"]
                        code `shouldBe` ExitFailure 1
                        err `shouldSatisfy` ("an empty history" `isInfixOf`)
                        err `shouldSatisfy` (not . (newerKindSentence `isInfixOf`))

        it "keeps an identity a server refuses for a kind of key it does not know" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            let refusing req
                    | requestMethod req == "POST" && rawPathInfo req == "/kel" =
                        Just (mkStatus 422 "Unprocessable Entity", "{\"error\":\"newerKind\",\"detail\":\"\"}")
                    | otherwise = Nothing
            meddling w refusing $ \there -> do
                (code, _, err) <- command there "bruno" ["join", "--server", address there, "--group", group]
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` (newerKindSentence `isInfixOf`)
                listed <- output there "bruno" ["group", "list"]
                listed `shouldSatisfy` (take 10 group `isInfixOf`)

        it "stops a lost device when its key is replaced" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            createDirectory (folderOf w </> "lost")
            copyFile (folderOf w </> "anna" </> "identity.json") (folderOf w </> "lost" </> "identity.json")
            says w "lost" ["money", "deposit", "bruno", "1"] "1.00 € deposited"
            says w "anna" ["new-key"] "replaced"
            refuses w "lost" ["money", "deposit", "bruno", "1"] "replaced on another computer"
            refuses w "lost" ["new-key"] "replaced on another computer"
            says w "anna" ["money", "deposit", "bruno", "1"] "1.00 € deposited"

        it "believes the signed history, not the server's answer" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            let deposit = ["money", "deposit", "bruno", "7"]
                balance n = do
                    shown <- output w "bruno" ["group", "show"]
                    words shown `shouldContain` ["me", n]
                conflict = (status409, "{\"error\":\"prevNotHead\",\"detail\":\"no\"}")
                fine = (status200, "{}")
            -- Recorded, though the server says it was not: once is enough
            lying w True conflict $ \liar -> says liar "anna" deposit "7.00 € deposited"
            balance "7.00"
            -- Not recorded, though the server says it was
            lying w False fine $ \liar -> refuses liar "anna" deposit "not in the group's history"
            balance "7.00"
            -- Recorded, with an answer nobody can read
            lying w True (status200, "what?") $ \liar -> says liar "anna" deposit "7.00 € deposited"
            balance "14.00"
            -- Recorded, called a conflict, and then the group cannot be read once
            lyingThen Fails w True conflict $ \liar -> says liar "anna" deposit "7.00 € deposited"
            balance "21.00"
            -- The same, and then everything is shown once as it was before
            lyingThen Stale w True conflict $ \liar -> says liar "anna" deposit "7.00 € deposited"
            balance "28.00"

        it "approves its own proposal and no other" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "remove", "carla"] "Proposed."
            says w "bruno" ["group", "leave"] "You left the group."
            says w "anna" ["group", "change-rules", "--majority", "more-than-1/2", "--silence", "20d", "--wait", "3d"] "Proposed and approved."
            shown <- output w "carla" ["group", "show"]
            words shown `shouldContain` ["me", "0.00"]

        it "takes nothing blank for a name, or for the first letters of one" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            -- one proposal is open, and Bruno could approve it
            says w "anna" ["group", "remove", "bruno"] "Proposed."
            for_ ["", "  "] $ \blank -> do
                let not' who args = do
                        (code, _, err) <- command w who args
                        (args, code) `shouldBe` (args, ExitFailure 2)
                        err `shouldSatisfy` ("this is blank" `isInfixOf`)
                not' "bruno" ["group", "approve", blank]
                mapM_
                    (not' "anna")
                    [ ["group", "remove", blank]
                    , ["group", "make-admin", blank]
                    , ["group", "unmake-admin", blank]
                    , ["group", "choose-admin", blank]
                    , ["group", "add", blank]
                    , ["group", "use", blank]
                    , ["group", "name", blank]
                    , ["name", blank, "carla"]
                    , ["name", "bruno", blank]
                    , ["money", "deposit", blank, "1"]
                    , ["money", "withdraw", blank, "1"]
                    , ["money", "collect", blank, "1"]
                    , ["money", "history", blank]
                    , ["purchase", "open", blank, "--from", "mill", "--until", "2099-12-31"]
                    , ["purchase", "open", "oil", "--from", blank, "--until", "2099-12-31"]
                    , ["purchase", "order", blank, "farina=1kg"]
                    , ["purchase", "orders", blank]
                    , ["producer", "propose", blank, "text"]
                    , ["producer", "vote", blank, "yes"]
                    , ["offer", "show", blank]
                    , ["request", "make", blank, "--from", "mill", "text"]
                    , ["request", "join", blank, "text"]
                    , ["say", blank]
                    , ["purchase", "pledge", blank, "1"]
                    , ["purchase", "change", blank, "1"]
                    , ["purchase", "change", "oil", "1", "--member", blank]
                    , ["purchase", "accept", blank, "bruno"]
                    , ["purchase", "accept", "oil", blank]
                    , ["purchase", "refuse", "oil", blank]
                    , ["purchase", "ask", blank]
                    , ["purchase", "vote", blank, "yes"]
                    , ["purchase", "pay", blank]
                    , ["purchase", "cancel", blank]
                    , ["join", "--server", address w, "--group", blank]
                    , ["join", "--server", address w, "--introduce", blank]
                    , ["identity", "upload", blank]
                    , ["identity", "download", blank, "--server", address w]
                    ]
            -- nothing was done: the proposal still waits
            says w "anna" ["group", "show"] "approved by nobody"

        it "counts one member as one when a group starts again" $ withServer $ \w -> do
            let copy = folderOf w </> "alone"
            withServer $ \gone -> do
                _ <- start gone{folderOf = folderOf w} "anna" []
                says w "anna" ["group", "download", copy] "The whole group is in"
            out <- readProcess "reactivegas" (["recover", copy, "--data", folderOf w </> "group.db"] <> serverOf w) ""
            out `shouldSatisfy` ("with 1 member." `isInfixOf`)

        it "keeps every change when commands run at once" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            bruno <- identifier w "bruno"
            finished <- newEmptyMVar
            let atOnce =
                    [["new-key"]]
                        <> [["name", bruno, "bruno" <> show n] | n <- [1 .. 6 :: Int]]
            mapM_ (\args -> forkIO (command w "anna" args >>= putMVar finished)) atOnce
            results <- mapM (const (takeMVar finished)) atOnce
            [err | (code, _, err) <- results, code /= ExitSuccess] `shouldBe` []
            says w "anna" ["new-key"] "replaced"
            says w "anna" ["say", "Hello"] "You said it."

        it "finishes a join that did not reach the server" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            port <- freePort
            let nowhere = "http://127.0.0.1:" <> show port
            refuses w "bruno" ["join", "--server", nowhere, "--group", group] "nobody listens there"
            asked <- request w "bruno" group []
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            shown <- output w "bruno" ["group", "list"]
            length (filter (group `isInfixOf`) (lines shown)) `shouldBe` 1
            says w "bruno" ["group", "show"] group

        -- what a program from before the second key made, see test/older
        it "asks anew for who asked with an older version, taken by it or not" $
            for_ [True, False] $ \unsent -> withServer $ \w -> do
                _ <- start w "anna" []
                group <- groupOf w "anna"
                (identity, asked) <- olderIdentity "joining"
                olderHome w "bruno" 2 group identity (Just asked) False unsent
                out <- output w "bruno" ["join", "--server", address w, "--group", group]
                out `shouldSatisfy` ("was made by an older version, so a new one was made" `isInfixOf`)
                let again = last (lines out)
                again `shouldNotBe` asked
                says w "anna" ["group", "add", again, "--yes"] "is a member"
                says w "bruno" ["group", "show"] group

        it "founds with a new identity where an older version made the one kept" $ withServer $ \w -> do
            (identity, _) <- olderIdentity "founder"
            olderHome w "anna" 1 identity identity Nothing True True
            out <- output w "anna" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
            out `shouldSatisfy` ("was made by an older version, so a new one was made" `isInfixOf`)
            out `shouldSatisfy` ("The group exists and you are its admin." `isInfixOf`)
            last (lines out) `shouldNotBe` identity
            says w "anna" ["group", "show"] (last (lines out))

        it "keeps the names of the checks of what it has read" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            asked <- request w "bruno" group []
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            _ <- output w "bruno" ["group", "show"]
            [Only about] <- withConnection (folderOf w </> "bruno" </> "seen" </> group <> ".db") (`query_` "SELECT value FROM about")
            let names = decode about >>= parseMaybe (withObject "about" (.: "checked"))
            names `shouldSatisfy` maybe False (not . null @[] @String)

        it "asks before adding somebody, named by their request or by their identifier" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            _ <- request w "bruno" group []
            bruno <- identifier w "bruno"
            (code, out, err) <- commandWith "no\n" w "anna" ["group", "add", bruno]
            code `shouldBe` ExitFailure 1
            out `shouldSatisfy` (("Identifier: " <> bruno) `isInfixOf`)
            err `shouldSatisfy` ("Not added." `isInfixOf`)
            refuses w "anna" ["group", "add", bruno] "--yes"
            says w "bruno" ["group", "list"] "you are not a member"
            done (commandWith "yes\n" w "anna" ["group", "add", bruno]) "is a member."
            says w "bruno" ["group", "list"] "you are a member"
            refuses w "anna" ["group", "add", "zorro"] "Nobody with this identifier has asked"

        it "finishes a group whose creation was stopped after the server had recorded it" $ withServer $ \w -> do
            member w "anna"
            createStopped w "anna"
            -- Asked with other rules, which are not the group's
            shown <- output w "anna" ["group", "create", "--majority", "more-than-2/3", "--silence", "20d", "--wait", "5d"]
            shown `shouldSatisfy` ("This group exists already" `isInfixOf`)
            shown `shouldSatisfy` ("a purchase needs more than 1/2 of the admins who are active or have already voted" `isInfixOf`)
            shown `shouldSatisfy` ("silent after 14 days" `isInfixOf`)
            shown `shouldSatisfy` (not . ("2/3" `isInfixOf`))
            shown `shouldSatisfy` (not . ("20 days" `isInfixOf`))
            shown `shouldSatisfy` (not . ("If every admin goes silent" `isInfixOf`))
            first' <- groupOf w "anna"
            last (lines shown) `shouldBe` first'
            says w "anna" ["group", "list"] "you are a member"
            second <- create w "anna"
            second `shouldNotBe` first'

        it "lets a founder who is out of a group they had not finished creating start another" $ withServer $ \w -> do
            member w "anna"
            createStopped w "anna"
            group <- groupOf w "anna"
            anna <- identifier w "anna"
            [bruno, carla] <- for ["bruno", "carla"] $ \name -> do
                member w name
                asked <- request w name group []
                says w "anna" ["group", "add", asked, "--yes"] "is a member"
                identifier w name
            -- Two more admins: one of them can put her out, the other agreeing
            says w "anna" ["group", "make-admin", bruno] "Proposed and approved."
            says w "anna" ["group", "make-admin", carla] "Proposed."
            promotion <- proposalOf w ("make " <> take 10 carla)
            says w "bruno" ["group", "approve", promotion] "Approved."
            says w "bruno" ["group", "remove", anna] "Proposed."
            removal <- proposalOf w "remove you"
            says w "carla" ["group", "approve", removal] "Approved."
            says w "anna" ["group", "use", group] "no admin has added you yet, or you are no longer in it"
            let joining = ["join", "--server", address w, "--group", group]
            refuses w "anna" joining "reactivegas group create"
            refuses w "anna" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"] "you are not a member of it"
            refuses w "anna" joining ("reactivegas group add " <> anna)
            second <- create w "anna"
            second `shouldNotBe` group

        it "writes the request again for who restored their identity while waiting" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "carla"
            asked <- request w "carla" group []
            let file = folderOf w </> "carla.file"
                again = ["join", "--server", address w, "--group", group]
            done (typed w "carla" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "phone" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            written <- request w "phone" group []
            written `shouldBe` asked
            says w "anna" ["group", "add", written, "--yes"] "is a member"
            -- Who was let in has nothing to send, on either computer
            for_ ["phone", "carla"] $ \home -> do
                shown <- output w home again
                shown `shouldSatisfy` ("You are a member of this group already" `isInfixOf`)
                shown `shouldSatisfy` (not . ("reactivegas-request:" `isInfixOf`))

        it "never makes a second identity for a group, whatever join finds" $ withServer $ \w -> do
            _ <- start w "anna" ["carla", "dora"]
            choir <- groupOf w "anna"
            club <- create w "anna"
            doraInChoir <- identifier w "dora"
            plain <- request w "carla" club []
            introduced <- request w "dora" club ["--introduce", choir]
            carla <- asker plain
            dora <- asker introduced
            let joining = ["join", "--server", address w, "--group", club]
                saved who = do
                    let file = folderOf w </> (who <> ".file")
                    done (typed w who "a b c" ["identity", "save", file]) "Your identity is in"
                restored who home = do
                    let file = folderOf w </> (who <> ".file")
                    done (typed w home "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
                one home = placesIn w home club `shouldReturn` 1
                -- the request of this identity, and it is the only one kept
                writes home who = do
                    shown <- output w home joining
                    asker (last (lines shown)) >>= (`shouldBe` who)
                    one home
                    pure shown
                cannot home = do
                    (code, out, err) <- command w home joining
                    code `shouldBe` ExitFailure 1
                    for_ ["cannot be written again", "where you asked", "reactivegas --home"] $ \said ->
                        err `shouldSatisfy` (said `isInfixOf`)
                    out `shouldSatisfy` (not . ("reactivegas-request:" `isInfixOf`))
                    one home
            saved "carla"
            saved "dora"
            _ <- writes "carla" carla
            _ <- writes "dora" dora
            restored "carla" "phone"
            _ <- writes "phone" carla
            restored "dora" "desk"
            written <- writes "desk" dora
            written `shouldSatisfy` ("It no longer says who you are in another group" `isInfixOf`)
            -- The server gives the places of who waits to others
            at <- reach (address w)
            replicateM_ 250 (made (somebody at (Join (T.pack club))))
            eventsOf w carla `shouldReturn` 0
            eventsOf w dora `shouldReturn` 0
            -- The request with an introduction is only where it was made
            restored "dora" "tablet"
            -- A busy server says nothing about her keys
            busyFor w doraInChoir $ \there -> movedTo w "tablet" there $ do
                (code, _, err) <- command w "tablet" ["join", "--server", there, "--group", club]
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` ("The server is busy" `isInfixOf`)
                err `shouldSatisfy` (not . ("replaced" `isInfixOf`))
            cannot "tablet"
            eventsOf w dora `shouldReturn` 0
            _ <- writes "dora" dora
            _ <- writes "tablet" dora
            -- Without one, the identity writes it again, on two computers
            restored "carla" "lamp"
            restored "carla" "stick"
            _ <- writes "lamp" carla
            _ <- writes "stick" carla
            says w "anna" ["group", "add", plain, "--yes"] "is a member"
            says w "anna" ["group", "add", introduced, "--yes"] "is a member"
            for_ ["carla", "phone", "lamp", "stick", "dora", "desk", "tablet"] $ \home -> do
                says w home joining "You are a member of this group already"
                one home
            restored "carla" "later"
            says w "later" joining "You are a member of this group already"
            one "later"

        it "goes on with the identity that is a member, where two are held for a group" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
                joining = ["join", "--server", address w, "--group", group]
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "phone" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            -- his request from the computer does not reach the server
            cutting w $ \there -> movedTo w "bruno" there $ do
                (code, _, _) <- command w "bruno" ["join", "--server", there, "--group", group]
                code `shouldBe` ExitFailure 1
            placesIn w "bruno" group `shouldReturn` 1
            asked <- request w "phone" group []
            waits <- asker asked
            -- the computer now holds both: it writes the one that waits
            written <- request w "bruno" group []
            asker written >>= (`shouldBe` waits)
            waiting <- output w "bruno" ["group", "list"]
            length (filter (group `isInfixOf`) (lines waiting)) `shouldBe` 1
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            shown <- output w "bruno" joining
            shown `shouldSatisfy` ("You are a member of this group already" `isInfixOf`)
            shown `shouldSatisfy` (not . ("reactivegas-request:" `isInfixOf`))
            listed <- output w "bruno" ["group", "list"]
            length (filter (group `isInfixOf`) (lines listed)) `shouldBe` 1
            listed `shouldSatisfy` ("you are a member" `isInfixOf`)
            says w "bruno" ["group", "use", group] "You are a member of this group."
            says w "bruno" ["group", "show"] group
            identifier w "bruno" >>= (`shouldBe` waits)

        it "says so where a person is twice in a group, and goes on" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
                joining = ["join", "--server", address w, "--group", group]
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "phone" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            one <- request w "bruno" group []
            -- the phone asks without having had the list
            other <- listless w $ \there -> movedTo w "phone" there $ do
                (code, out, _) <- command w "phone" ["join", "--server", there, "--group", group]
                code `shouldBe` ExitSuccess
                pure (last (lines out))
            first' <- asker one
            second <- asker other
            second `shouldNotBe` first'
            _ <- output w "phone" joining
            for_ [one, other] $ \asked -> says w "anna" ["group", "add", asked, "--yes"] "is a member"
            for_ [joining, ["group", "use", group], ["group", "show"]] $ \args -> do
                (code, _, err) <- command w "bruno" args
                code `shouldBe` ExitSuccess
                for_ ["You are in this group twice", first', second, "reactivegas group remove"] $ \said ->
                    err `shouldSatisfy` (said `isInfixOf`)
                -- A removal sends the account to the common fund
                for_ ["goes to the common fund", "reactivegas money withdraw", "reactivegas money deposit"] $ \said ->
                    err `shouldSatisfy` (said `isInfixOf`)
                -- nor is what is pledged on the account
                for_ ["Money in a pledge is not on the account", "paid or cancelled", "brought to zero"] $ \said ->
                    err `shouldSatisfy` (said `isInfixOf`)
            -- which whoever opened the purchase does while it waits, and then whoever pledged
            says w "anna" ["money", "deposit", first', "10"] "deposited"
            for_ ["oil", "wine"] $ \purchase -> do
                says w "anna" ["purchase", "open", purchase, "--from", "mill", "--until", "2099-12-31"] "open for pledges"
                (_, pledged, _) <- command w "bruno" ["purchase", "pledge", purchase, "4"]
                pledged `shouldSatisfy` ("pledged" `isInfixOf`)
            says w "anna" ["purchase", "accept", "wine", first'] "accepted"
            says w "anna" ["purchase", "refuse", "oil", first'] "refused"
            (_, changed, _) <- command w "bruno" ["purchase", "change", "wine", "0"]
            changed `shouldSatisfy` ("0.00" `isInfixOf`)
            says w "anna" ["money", "withdraw", first', "10"] "given back"

        it "says how many times, where a person is in a group more than twice" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            for_ ["phone", "tablet"] $ \there ->
                done (typed w there "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            one <- request w "bruno" group []
            -- the others ask without having had the list
            others <- for ["phone", "tablet"] $ \who -> listless w $ \there -> movedTo w who there $ do
                (code, out, _) <- command w who ["join", "--server", there, "--group", group]
                code `shouldBe` ExitSuccess
                pure (last (lines out))
            all' <- for (one : others) $ \asked -> do
                says w "anna" ["group", "add", asked, "--yes"] "is a member"
                asker asked
            let joining = ["join", "--server", address w, "--group", group]
            -- each of the others tells the list what it holds
            for_ ["phone", "tablet"] $ \there -> command w there joining
            (code, _, err) <- command w "bruno" joining
            code `shouldBe` ExitSuccess
            for_ (["You are in this group 3 times", "take all but one out", "reactivegas group remove"] <> all') $ \said ->
                err `shouldSatisfy` (said `isInfixOf`)
            err `shouldSatisfy` (not . ("twice" `isInfixOf`))

        it "says the key was replaced elsewhere, where one of two identities has an old one" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
                joining = ["join", "--server", address w, "--group", group]
                elsewhere = "replaced on another computer"
                unlisted who args = listless w $ \there -> movedTo w who there $ do
                    (code, out, _) <- command w who (map (\a -> if a == address w then there else a) args)
                    code `shouldBe` ExitSuccess
                    pure out
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "phone" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            -- asked on the computer, which cannot write its list, and again on
            -- the phone, whose identity is the one added
            _ <- unlisted "bruno" joining
            asked <- last . lines <$> unlisted "phone" joining
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            _ <- output w "phone" ["group", "list"]
            _ <- output w "bruno" ["group", "list"]
            -- the key is replaced on the phone, which has not had the
            -- computer's identity
            _ <- unlisted "phone" ["new-key"]
            for_ [["group", "show"], ["group", "use", group], ["whoami"], joining] $ \args -> do
                (code, out, err) <- command w "bruno" args
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` (elsewhere `isInfixOf`)
                out `shouldBe` ""
            (_, listed, _) <- command w "bruno" ["group", "list"]
            listed `shouldSatisfy` (elsewhere `isInfixOf`)
            listed `shouldSatisfy` (not . ("you are not a member" `isInfixOf`))
            (code, out, err) <- command w "bruno" ["new-key"]
            code `shouldBe` ExitFailure 1
            out `shouldSatisfy` ("but not for every identity" `isInfixOf`)
            for_ ["In group " <> take 10 group <> " your identity ", "could not be replaced", elsewhere] $ \said ->
                err `shouldSatisfy` (said `isInfixOf`)

        it "names the identity whose old key stays, beside one removed and one that got the new key" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
                joining = ["join", "--server", address w, "--group", group]
                unlisted who args = listless w $ \there -> movedTo w who there $ do
                    (code, out, _) <- command w who (map (\a -> if a == address w then there else a) args)
                    code `shouldBe` ExitSuccess
                    pure out
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "phone" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            onComputer <- last . lines <$> unlisted "bruno" joining
            onPhone <- last . lines <$> unlisted "phone" joining
            computer <- asker onComputer
            phone <- asker onPhone
            says w "anna" ["group", "add", onPhone, "--yes"] "is a member"
            _ <- output w "phone" ["group", "list"]
            _ <- output w "bruno" ["group", "list"]
            _ <- unlisted "phone" ["new-key"]
            -- the phone's identity is taken out, and the computer's added
            says w "anna" ["group", "remove", phone] "approved"
            says w "anna" ["group", "add", onComputer, "--yes"] "is a member"
            (code, out, err) <- command w "bruno" ["new-key"]
            code `shouldBe` ExitFailure 1
            out `shouldSatisfy` ("but not for every identity" `isInfixOf`)
            for_
                [ "In group " <> take 10 group <> " your identity " <> phone <> " could not be replaced"
                , "replaced on another computer"
                , "Your other identity there, " <> computer <> ", got its new key"
                , "tell an admin"
                ]
                $ \said -> err `shouldSatisfy` (said `isInfixOf`)
            err `shouldSatisfy` (not . ("Run new-key again" `isInfixOf`))
            says w "bruno" ["group", "show"] group

        it "speaks of two that got the new key as two" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
                joining = ["join", "--server", address w, "--group", group]
                unlisted who args = listless w $ \there -> movedTo w who there $ do
                    (code, out, _) <- command w who (map (\a -> if a == address w then there else a) args)
                    code `shouldBe` ExitSuccess
                    pure out
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            for_ ["phone", "tablet"] $ \there ->
                done (typed w there "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            onComputer <- last . lines <$> unlisted "bruno" joining
            onPhone <- last . lines <$> unlisted "phone" joining
            onTablet <- last . lines <$> unlisted "tablet" joining
            computer <- asker onComputer
            phone <- asker onPhone
            tablet <- asker onTablet
            says w "anna" ["group", "add", onPhone, "--yes"] "is a member"
            says w "anna" ["group", "add", onTablet, "--yes"] "is a member"
            for_ ["phone", "tablet", "bruno"] $ \who -> command w who ["group", "list"]
            _ <- unlisted "phone" ["new-key"]
            says w "anna" ["group", "remove", phone] "approved"
            says w "anna" ["group", "add", onComputer, "--yes"] "is a member"
            (code, _, err) <- command w "bruno" ["new-key"]
            code `shouldBe` ExitFailure 1
            for_ ["Your other identities there, ", computer, tablet, ", got their new key"] $ \said ->
                err `shouldSatisfy` (said `isInfixOf`)

        it "takes the identity the server knows from a file that holds one never sent" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file name = folderOf w </> (name <> ".file")
                opened name home = do
                    (code, out, err) <- typed w home "a b c" (["identity", "load", file name] <> serverOf w)
                    (code, err) `shouldBe` (ExitSuccess, "")
                    pure out
            done (typed w "bruno" "a b c" ["identity", "save", file "bruno"]) "Your identity is in"
            _ <- opened "bruno" "phone"
            cutting w $ \there -> movedTo w "bruno" there $ do
                (code, _, _) <- command w "bruno" ["join", "--server", there, "--group", group]
                code `shouldBe` ExitFailure 1
            asked <- request w "phone" group []
            waits <- asker asked
            _ <- output w "bruno" ["group", "list"]
            -- saved on the computer, which holds both, and opened on a laptop
            done (typed w "bruno" "a b c" ["identity", "save", file "both"]) "Your identity is in"
            listed <- opened "both" "laptop"
            length (filter (take 10 group `isInfixOf`) (lines listed)) `shouldBe` 1
            listed `shouldSatisfy` (waits `isInfixOf`)
            request w "laptop" group [] >>= asker >>= (`shouldBe` waits)
            -- and the copy on the server, which is made the same way
            done (typed w "bruno" "a b c" ["identity", "upload", "bruno"]) "A locked copy"
            done (typed w "tablet" "a b c" (["identity", "download", "bruno"] <> serverOf w)) "Your identity is here."
            request w "tablet" group [] >>= asker >>= (`shouldBe` waits)
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            done (typed w "laptop" "d e f" ["identity", "upload", "laptop"]) "A locked copy"
            -- a new key: the one never sent is no group left behind, and the
            -- list is written as the one the server knows
            writers <- newIORef []
            let writing req =
                    when (requestMethod req == "POST" && rawPathInfo req == "/lists") $
                        atomicModifyIORef' writers (\seen -> (isJust (lookup "Authorization" (requestHeaders req)) : seen, ()))
            through w (const (pure False)) writing (const (pure ())) $ \there -> movedTo w "laptop" there $ do
                (code, out, err) <- commandWith "laptop\nd e f\n" w "laptop" ["new-key"]
                (code, err) `shouldBe` (ExitSuccess, "")
                out `shouldSatisfy` ("Your key was replaced in every group." `isInfixOf`)
            signed <- readIORef writers
            signed `shouldSatisfy` (\seen -> not (null seen) && and seen)

        it "says busy, not that one is not a member, where it cannot tell which identity is" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            member w "bruno"
            let file = folderOf w </> "bruno.file"
                joining = ["join", "--server", address w, "--group", group]
            done (typed w "bruno" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "phone" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            _ <- request w "bruno" group []
            other <- listless w $ \there -> movedTo w "phone" there $ do
                (_, out, _) <- command w "phone" ["join", "--server", there, "--group", group]
                pure (last (lines out))
            second <- asker other
            _ <- output w "phone" joining
            says w "anna" ["group", "add", other, "--yes"] "is a member"
            says w "bruno" ["group", "list"] "you are a member"
            says w "bruno" ["group", "use", group] "You are a member of this group."
            busyFor w second $ \there -> movedTo w "bruno" there $ do
                -- following there, or on the server said, is no different
                for_ [["group", "show"], ["group", "use", group], ["whoami"], ["group", "follow"], ["group", "follow", "--server", there]] $ \args -> do
                    (code, out, err) <- command w "bruno" args
                    code `shouldBe` ExitFailure 1
                    err `shouldSatisfy` ("The server is busy" `isInfixOf`)
                    out `shouldBe` ""
                (_, listed, _) <- command w "bruno" ["group", "list"]
                listed `shouldSatisfy` ("The server is busy" `isInfixOf`)
                listed `shouldSatisfy` (not . ("you are not a member" `isInfixOf`))

        it "follows with the identity the new server knows, where the old one is gone" $ withServer $ \w -> do
            let copy = folderOf w </> "choir"
                file name = folderOf w </> (name <> ".file")
            group <- withServer $ \gone' -> do
                let gone = gone'{folderOf = folderOf w}
                _ <- start gone "anna" []
                group <- groupOf gone "anna"
                member gone "bruno"
                done (typed gone "bruno" "a b c" ["identity", "save", file "bruno"]) "Your identity is in"
                done (typed gone "phone" "a b c" (["identity", "load", file "bruno"] <> serverOf gone)) "Your identity is here."
                cutting gone $ \there -> movedTo gone "bruno" there $ do
                    (code, _, _) <- command gone "bruno" ["join", "--server", there, "--group", group]
                    code `shouldBe` ExitFailure 1
                asked <- request gone "phone" group []
                says gone "anna" ["group", "add", asked, "--yes"] "is a member"
                _ <- output gone "bruno" ["group", "list"]
                done (typed gone "bruno" "a b c" ["identity", "save", file "both"]) "Your identity is in"
                done (typed gone "laptop" "a b c" (["identity", "load", file "both"] <> serverOf gone)) "Your identity is here."
                says gone "anna" ["group", "move", address w] "Proposed and approved."
                says gone "anna" ["group", "download", copy] "The whole group is in"
                says gone "anna" ["group", "follow"] ("You go on with this group on " <> address w)
                pure group
            says w "laptop" ["group", "follow", "--copy", copy] ("You go on with this group on " <> address w)
            says w "laptop" ["group", "show"] group

        it "keeps a founder on the server they followed the group to" $ withServer $ \w -> withServer $ \other -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            says w "anna" ["group", "move", address other] "Proposed and approved."
            says w "anna" ["group", "follow"] ("You go on with this group on " <> address other)
            shown <- output w "anna" ["join", "--server", address w, "--group", group]
            shown `shouldSatisfy` ("You are a member of this group already" `isInfixOf`)
            shown `shouldSatisfy` (("This group has moved to " <> address other) `isInfixOf`)
            there <- output w "anna" ["group", "show"]
            there `shouldSatisfy` (not . ("reactivegas group follow" `isInfixOf`))

        it "makes no new request with keys that were replaced on another computer" $ withServer $ \w -> do
            _ <- start w "anna" ["carla"]
            choir <- groupOf w "anna"
            club <- create w "anna"
            _ <- request w "carla" club ["--introduce", choir]
            let file = folderOf w </> "carla.file"
            done (typed w "carla" "a b c" ["identity", "save", file]) "Your identity is in"
            done (typed w "stale" "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
            says w "carla" ["new-key"] "replaced"
            refuses w "stale" ["join", "--server", address w, "--group", club] "it was replaced on another computer"
            placesIn w "stale" club `shouldReturn` 1

        it "keeps the identifier of a creation until it has told of the group" $ withServer $ \w -> do
            member w "anna"
            let asking = ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
            -- stopped once the group is made and read, and then once more
            createUntold w "anna"
            createUntold w "anna"
            shown <- output w "anna" asking
            shown `shouldSatisfy` ("This group exists already" `isInfixOf`)
            first' <- groupOf w "anna"
            last (lines shown) `shouldBe` first'
            listed <- output w "anna" ["group", "list"]
            length (lines listed) `shouldBe` 1
            second <- create w "anna"
            second `shouldNotBe` first'

        it "takes a whole identifier typed by the person for that identifier, before any name" $ withServer $ \w -> do
            _ <- start w "anna" []
            group <- groupOf w "anna"
            [first', second] <- for ["bruno", "carla"] $ \name -> do
                member w name
                _ <- request w name group []
                identifier w name
            refuses w "anna" ["name", first', second] "looks like an identifier"
            refuses w "anna" ["group", "name", first'] "looks like an identifier"
            -- a name that came from a file or from another device
            let file = folderOf w </> "anna" </> "identity.json"
            kept <- T.readFile file
            let named = T.pack ("\"names\":{\"" <> first' <> "\":\"" <> second <> "\",")
            T.length (T.replace "\"names\":{" named kept) `shouldSatisfy` (> T.length kept)
            T.writeFile file (T.replace "\"names\":{}" (T.replace ",\"" "\"" named <> "}") kept)
            _ <- output w "anna" ["group", "add", second, "--yes"]
            says w "carla" ["group", "list"] "you are a member"
            says w "bruno" ["group", "list"] "you are not a member"

        it "says that the key was replaced, not that one is not in a group" $ withServer $ \w -> do
            member w "anna"
            club <- create w "anna"
            member w "carla"
            _ <- request w "carla" club []
            member w "dora"
            createStopped w "dora"
            theirs <- groupOf w "dora"
            let joining group = ["join", "--server", address w, "--group", group]
                loaded who home = do
                    let file = folderOf w </> (home <> ".file")
                    done (typed w who "a b c" ["identity", "save", file]) "Your identity is in"
                    done (typed w home "a b c" (["identity", "load", file] <> serverOf w)) "Your identity is here."
                replaced home args = do
                    (code, out, err) <- command w home args
                    (code, out <> err) `shouldSatisfy` \(c, said) ->
                        c == ExitFailure 1 && "it was replaced on another computer" `isInfixOf` said
                    err `shouldSatisfy` (not . ("not in it" `isInfixOf`))
                    err `shouldSatisfy` (not . ("is not created" `isInfixOf`))
            loaded "anna" "phone"
            loaded "carla" "laptop"
            loaded "carla" "bare"
            _ <- request w "laptop" club []
            loaded "dora" "other"
            says w "anna" ["new-key"] "replaced"
            says w "carla" ["new-key"] "replaced"
            says w "other" ["new-key"] "replaced"
            replaced "phone" (joining club)
            replaced "laptop" (joining club)
            replaced "bare" (joining club)
            replaced "dora" ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
            replaced "dora" (joining theirs)
            listed <- output w "dora" ["group", "list"]
            listed `shouldSatisfy` (not . ("not created" `isInfixOf`))

        it "writes the periods of the rules in full" $ withServer $ \w -> do
            member w "anna"
            says w "anna" ["group", "create", "--majority", "more-than-1/2", "--silence", "1501m", "--wait", "1441m"] "The group exists"
            says w "anna" ["group", "show"] "silent after 1 day 1 hour 1 minute without signing"
            says w "anna" ["group", "show"] "waits 1 day 1 minute from the first signature"

        it "refuses a request that is too large, or of a program that reads less, and goes on" $ withServer $ \w -> do
            manager <- Http.newManager Http.defaultManagerSettings
            let answeredTo says' path body = do
                    req <- Http.parseRequest (address w <> path)
                    let headers = [("Reactivegas-Reads", said) | said <- says']
                    res <- Http.httpLbs req{Http.method = "POST", Http.requestBody = body, Http.requestHeaders = headers} manager
                    pure (statusCode (Http.responseStatus res), Http.responseBody res)
                answered = answeredTo ["9"]
                of' n = LB.replicate n 'x'
                -- without saying how long it is
                unsaid b = Http.RequestBodyStreamChunked $ \give -> do
                    left <- newMVar (LB.toChunks b)
                    give . modifyMVar left $ \case
                        [] -> pure ([], "")
                        c : cs -> pure (cs, c)
            for_ [(p, most, s) | (p, most) <- [("/actions", 262_144), ("/kel", 8192)], s <- [Http.RequestBodyLBS, unsaid]] $ \(path, most, send) -> do
                (large, said) <- answered path (send (of' (most + 1)))
                (large, "tooLarge" `isInfixOf` LB.unpack said) `shouldBe` (413, True)
                -- at the limit it is read, and is no signed action
                (read', why) <- answered path (send (of' most))
                (read', "notDecodable" `isInfixOf` LB.unpack why) `shouldBe` (400, True)
            -- Who reads less than the server signs nothing there and opens
            -- nothing: it is told with a refusal its own version has words for
            for_ [("/actions", "notAGroupAction"), ("/sessions", "badQuery")] $ \(path, before) ->
                for_ [([], before), (["1"], "olderProgram"), (["3"], "olderProgram"), (["x"], before)] $ \(says', refusal) -> do
                    (code, why) <- answeredTo says' path (Http.RequestBodyLBS "{}")
                    (code, ("\"" <> refusal <> "\"") `isInfixOf` LB.unpack why) `shouldBe` (400, True)
            _ <- start w "anna" []
            pure ()

        it "signs nothing on a server that reads less than the program" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            () <$ output w "anna" ["money", "deposit", "bruno", "12"]
            manager <- Http.newManager Http.defaultManagerSettings
            said <- newIORef Nothing
            -- the same server, as if it were of another release
            let app req respond = do
                    sent <- strictRequestBody req
                    r <- Http.parseRequest (address w <> B.unpack (rawPathInfo req))
                    answered <- Http.httpLbs r{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = kept req} manager
                    lookup "Reactivegas-Reads" (Http.responseHeaders answered) `shouldBe` Just "9"
                    reads' <- readIORef said
                    respond (responseLBS (Http.responseStatus answered) [("Reactivegas-Reads", n) | Just n <- [reads']] (Http.responseBody answered))
            standing (spare w) app $ \there ->
                movedTo w "anna" there $ do
                    let deposits = ["money", "deposit", "bruno", "1"]
                    atomicModifyIORef' said (const (Just "8", ()))
                    refuses w "anna" deposits "This program is newer than the server, so nothing was signed"
                    -- what is there can still be read
                    says w "anna" ["group", "show"] "12.00"
                    -- one that reads as much or more takes it, and so does one from before this was said
                    for_ (zip [Just "9", Just "10", Nothing] ["13.00", "14.00", "15.00"]) $ \(reads', now) -> do
                        atomicModifyIORef' said (const (reads', ()))
                        () <$ output w "anna" deposits
                        says w "anna" ["group", "show"] now

        it "says when a producer with that name is already written down" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            once <- output w "bruno" ["producer", "propose", "Farm", "Eggs from the hill"]
            once `shouldNotSatisfy` ("already" `isInfixOf`)
            twice <- output w "bruno" ["producer", "propose", "farm", "Eggs"]
            twice `shouldSatisfy` ("There was one with this name already, number 2. If it is the same, an admin takes this one off with: reactivegas producer remove 3" `isInfixOf`)
            twice `shouldSatisfy` ("reactivegas producer think 3 yes|no WHY" `isInfixOf`)
            () <$ output w "anna" ["producer", "remove", "3"]
            says w "anna" ["producer", "list"] "Farm"

        it "lets only allowed people create a group, one each" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let public = servingWith ["--ask-at", "ada@example.org"] port folder
                    creating = ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
                    refused w who = refuses w who creating "by email, at ada@example.org."
                    -- A creation not allowed says whom to ask, and which identifier to send
                    asking w who = do
                        (code, out, err) <- command w who creating
                        code `shouldBe` ExitFailure 1
                        err `shouldSatisfy` ("by email, at ada@example.org." `isInfixOf`)
                        -- no group was made: nothing is said of its elections
                        out `shouldNotSatisfy` ("election" `isInfixOf`)
                        -- the identifier comes just before the refusal's name
                        pure (concat (take 1 (drop 1 (reverse (words err)))))
                    founder w args = readProcess "reactivegas" (["founder"] <> args <> ["--data", folderOf w </> "group.db"]) ""
                (anna, group) <- public $ \w -> do
                    member w "anna"
                    member w "bruno"
                    anna <- asking w "anna"
                    founder w ["allow", anna] >>= (`shouldContain` "can create one group")
                    -- a yes to anna is not one to bruno
                    other <- asking w "bruno"
                    other `shouldNotBe` anna
                    group <- last . lines <$> output w "anna" creating
                    refused w "anna"
                    founder w ["allow", anna] >>= (`shouldContain` "already")
                    refused w "anna"
                    pure (anna, group)
                -- the same after the server starts again
                public $ \w -> do
                    refused w "anna"
                    refused w "bruno"
                    founder w ["list"] >>= (`shouldContain` (anna <> "  created " <> group <> "\n"))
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

        it "listens to who had its PIN, once, and to nobody else" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                manager <- Http.newManager Http.defaultManagerSettings
                let public pin = servingWith (["--ask-at", "ada@example.org"] <> pin) port folder
                    at = "127.0.0.1:" <> T.pack (show port)
                    keyOf n password = fromJust (Owner.ownerKey (fromJust (secretFromBytes (BS.replicate 32 n))) password at)
                    (first, second, stranger) = (keyOf 1 "six words", keyOf 2 "other words", keyOf 1 "six word")
                    anna = "F" <> T.replicate 43 "a"
                    asking body w = do
                        req <- Http.parseRequest (address w <> "/owner")
                        res <- Http.httpLbs (body req) manager
                        pure (statusCode (Http.responseStatus res), LB.unpack (Http.responseBody res))
                    sent body = asking (\req -> req{Http.method = "POST", Http.requestBody = Http.RequestBodyLBS (encode body)})
                    signed key act = do
                        now <- milliseconds
                        pure (Owner.say key (Owner.Said at now act))
                    says' w key act wanted = do
                        said <- signed key act >>= (`sent` w)
                        said `shouldSatisfy` \(code, answer) -> (code, wanted `isInfixOf` answer) == (200, True)
                    refuses' w key act name = do
                        said <- signed key act >>= (`sent` w)
                        said `shouldSatisfy` \(code, answer) -> (code >= 400, name `isInfixOf` answer) == (True, True)
                    -- the same, with a part of it written otherwise
                    spelled name text = \case
                        Object o -> Object (KeyMap.insert name (String text) o)
                        other -> other
                    -- whose key speaks here, and what is said of a PIN
                    stands w key (pin :: String) = do
                        (code, answer) <- asking id w
                        code `shouldBe` 200
                        (decode (LB.pack answer) :: Maybe Value)
                            `shouldBe` Just (object ["key" .= fmap publicKeyText key, "open" .= (pin == "open"), "worn" .= (pin == "worn"), "onRequest" .= True])
                    (noOne, by) = (Nothing, Just)
                    takes = Owner.TakeOver
                -- started without a PIN, or with nothing for one, it has no
                -- owner and takes none
                public ["--owner-pin", ""] $ \w -> stands w noOne "none"
                public [] $ \w -> do
                    stands w noOne "none"
                    refuses' w first (takes "482913") "noPinTaken"
                    refuses' w first (Owner.Allow anna) "notTheOwner"
                public ["--owner-pin", "482913"] $ \w -> do
                    stands w noOne "open"
                    refuses' w stranger (takes "000000") "wrongPin"
                    says' w first (takes "482913") "\"founders\":[]"
                    stands w (by first) "none"
                    -- the PIN is spent, but who did not hear the yes hears it
                    refuses' w stranger (takes "482913") "noPinTaken"
                    says' w first (takes "482913") "\"changed\":true"
                    refuses' w first (takes "482914") "noPinTaken"
                    refuses' w stranger (Owner.Allow anna) "notTheOwner"
                    refuses' w first (Owner.Allow "anna") "notAnIdentifier"
                    once <- signed first (Owner.Allow anna)
                    sent once w >>= \(code, _) -> code `shouldBe` 200
                    says' w first (Owner.Disallow anna) "\"founders\":[]"
                    -- what was said counts once, and here only, and now
                    for_ [once, spelled "server" (" " <> at) once, spelled "server" (at <> " ") once] $ \again ->
                        sent again w >>= (`shouldSatisfy` ("olderChange" `isInfixOf`) . snd)
                    now <- milliseconds
                    sent (Owner.say first (Owner.Said "gas.example.org" now (Owner.Allow anna))) w >>= (`shouldSatisfy` ("notTheOwner" `isInfixOf`) . snd)
                    sent (Owner.say first (Owner.Said at (now - 600_000) (Owner.Allow anna))) w >>= (`shouldSatisfy` ("wrongTime" `isInfixOf`) . snd)
                    says' w first Owner.List "\"founders\":[]"
                    -- a clock that is ahead does not stop one that is right
                    sent (Owner.say first (Owner.Said at (now + 120_000) Owner.List)) w >>= \(code, _) -> code `shouldBe` 200
                    says' w first Owner.List "\"founders\":[]"
                    -- the terminal and the page allow the same people
                    says' w first (Owner.Allow anna) "\"changed\":true"
                    says' w first (Owner.Allow anna) "\"changed\":false"
                    readProcess "reactivegas" ["founder", "list", "--data", folder </> "group.db"] ""
                        >>= (`shouldContain` (T.unpack anna <> "  can create a group"))
                -- the same PIN opens nothing again, and the owner stays
                public ["--owner-pin", "482913"] $ \w -> do
                    stands w (by first) "none"
                    says' w first Owner.List (T.unpack anna)
                -- a new one takes no more than twenty wrong ones
                public ["--owner-pin", "731_594"] $ \w -> do
                    replicateM_ 20 (refuses' w second (takes "731594") "wrongPin")
                    refuses' w second (takes "731_594") "noPinTaken"
                    stands w (by first) "worn"
                    says' w first Owner.List (T.unpack anna)
                public ["--owner-pin", "731_594"] $ \w -> do
                    says' w second (takes "731_594") (T.unpack anna)
                    refuses' w first Owner.List "notTheOwner"
                    says' w second (Owner.Disallow anna) "\"founders\":[]"
                -- nor does one that was used before the last
                public ["--owner-pin", "482913"] $ \w -> do
                    stands w (by second) "none"
                    refuses' w first (takes "482913") "noPinTaken"
                -- one too short is none, and one that would decide nothing
                for_ [(["--ask-at", "ada@example.org", "--owner-pin", "12345"], "too short"), (["--owner-pin", "482913"], "--ask-at")] $ \(more, why) -> do
                    (code, _, err) <- readProcessWithExitCode "reactivegas" (["serve", "--data", folder </> "group.db"] <> more) ""
                    (code == ExitSuccess, why `isInfixOf` err) `shouldBe` (False, True)

        it "moves to another server by the admins' vote, whole" $ withServer $ \w -> withServer $ \other -> do
            _ <- start w "anna" ["bruno", "carla"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "carla", "30"] "30.00 € deposited"
            says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
            says w "carla" ["purchase", "pledge", "oil", "10"] "10.00 € pledged"
            was <- output w "carla" ["group", "show", "--json"]
            refuses w "carla" ["group", "follow"] "have not moved this group"
            -- one admin alone does not move it, and before the vote it starts nowhere
            says w "anna" ["group", "move", address other] "Proposed."
            says w "carla" ["group", "download", folderOf w </> "early"] "The whole group is in"
            -- there it only waits for its admins, and she stays where she was
            says w "carla" (["group", "follow", "--copy", folderOf w </> "early"] <> serverOf other) "waits on"
            says w "carla" ["group", "show"] "move the group to"
            -- and who approves reads whose key they approve
            says w "bruno" ["group", "show"] "whose server signs with the key"
            proposal <- proposalOf w "move the group to"
            says w "bruno" ["group", "approve", proposal] "has moved to"
            -- the old server takes nothing more, and says where
            refuses w "anna" ["money", "deposit", "carla", "1"] "has moved to"
            says w "carla" ["group", "show"] "Go on there with: reactivegas group follow"
            -- whoever comes first takes it there, no admin needed
            for_ ["carla", "anna", "bruno"] $ \who ->
                says w who ["group", "follow"] ("You go on with this group on " <> address other)
            is <- output w "carla" ["group", "show", "--json"]
            money is `shouldBe` money was
            says w "anna" ["purchase", "accept", "oil", "carla"] "accepted"
            says w "bruno" ["group", "show"] "10.00"
            says w "bruno" ["group", "list"] "you are a member"
            -- who is there already is told so
            says w "bruno" ["group", "follow"] ("You go on with this group on " <> address other)
            -- the server it left has less than was seen since, and rightly
            says w "carla" ["group", "show"] "10.00"
            movedTo w{address = address other} "carla" (address w) $ do
                there <- output w "carla" ["group", "show"]
                there `shouldSatisfy` ("reactivegas group follow" `isInfixOf`)

        it "moves by a decision that waited, recorded by who signs next" $
            withSystemTempDirectory "reactivegas" $ \old -> withSystemTempDirectory "reactivegas" $ \new -> do
                here <- freePort
                there <- freePort
                let after hence use =
                        servingLater hence [] here old $ \w -> servingLater hence [] there new $ \other -> use w other
                after "" $ \w _ -> do
                    _ <- start w "anna" ["bruno", "carla"]
                    says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
                -- Bruno has not signed for so long that Anna decides without him, after a wait
                after "+31d" $ \w other -> do
                    says w "anna" ["group", "present"] "You signed that you are taking part."
                    says w "anna" ["group", "move", address other] "Proposed and approved."
                    says w "anna" ["group", "show"] "takes effect in"
                    refuses w "anna" ["group", "follow"] "have not moved this group"
                after "+40d" $ \w other -> do
                    says w "anna" ["group", "present"] "has moved to"
                    for_ ["carla", "anna"] $ \who ->
                        says w who ["group", "follow"] ("You go on with this group on " <> address other)
                    says w "anna" ["money", "deposit", "carla", "1"] "1.00 € deposited"
        it "goes on at a new server once more than half of its admins have said so" $ withServer $ \w -> do
            let copy = folderOf w </> "choir"
                there = serverOf w
                following who = says w who (["group", "follow"] <> there)
            withServer $ \gone -> threeAdmins gone{folderOf = folderOf w} $ \g -> do
                says g "anna" ["money", "deposit", "dora", "7"] "7.00 € deposited"
                says g "dora" ["group", "download", copy] "The whole group is in"
            -- anybody who has the file starts it: it opens to nobody yet
            says w "erin" (["group", "start", copy] <> there) "waits on"
            following "anna" "0 of its 3 admins have said so"
            says w "anna" ["group", "show"] "2 more must"
            says w "anna" ["group", "come"] "1 of its 3 admins has said so"
            refuses w "anna" ["group", "come"] "You have signed this already"
            following "dora" "1 of its 3 admins has said so"
            refuses w "dora" ["group", "present"] "The group is not here yet"
            refuses w "dora" ["group", "come"] "admin"
            following "bruno" "1 of its 3 admins has said so"
            says w "bruno" ["group", "come"] ("The group is on " <> address w <> " now")
            -- carla stayed silent. Dora has seen the group elsewhere, and is
            -- asked before going on where its admins brought it by themselves
            (code, shown, why) <- command w "dora" (["group", "follow"] <> there)
            code `shouldBe` ExitFailure 1
            shown `shouldSatisfy` ("by its admins' own signatures" `isInfixOf`)
            why `shouldSatisfy` ("nothing to read your yes from" `isInfixOf`)
            says w "dora" (["group", "follow", "--yes"] <> there) ("You go on with this group on " <> address w)
            says w "dora" ["group", "present"] "taking part"
            says w "dora" ["group", "show"] "7.00"
            says w "anna" ["money", "deposit", "dora", "1"] "1.00 € deposited"
            refuses w "anna" ["group", "come"] "is served here"
            kept <- listDirectory (folderOf w </> "dora" </> "copies")
            kept `shouldSatisfy` ((== 1) . length)

        it "goes on without an action that is not there only where more than half of the admins chose it" $ withServer $ \w -> do
            let copy = folderOf w </> "choir"
                there = serverOf w
                following = ["group", "follow"] <> there
            withServer $ \gone -> threeAdmins gone{folderOf = folderOf w} $ \g -> do
                says g "bruno" ["group", "download", copy] "The whole group is in"
                says g "anna" ["money", "deposit", "dora", "7"] "7.00 € deposited"
                says g "dora" ["group", "show"] "7.00"
            says w "bruno" (["group", "start", copy] <> there) "waits on"
            says w "bruno" following "0 of its 3 admins"
            says w "bruno" ["group", "come"] "1 of its 3 admins has said so"
            -- it waits for them, and says what it has not
            says w "dora" following "What waits there lacks actions you have seen: 1 action, signed on "
            says w "carla" following "1 of its 3 admins"
            says w "carla" ["group", "come"] "now"
            (code, shown, why) <- command w "dora" following
            code `shouldBe` ExitFailure 1
            shown `shouldSatisfy` ("Actions you have seen are not there: 1 action, signed on " `isInfixOf`)
            shown `shouldSatisfy` ("The admins chose to go on without them" `isInfixOf`)
            why `shouldSatisfy` ("nothing to read your yes from" `isInfixOf`)
            refuses w "dora" ["group", "present"] "The admins chose that"
            says w "dora" (following <> ["--yes"]) ("You go on with this group on " <> address w)
            shows <- output w "dora" ["group", "show"]
            shows `shouldSatisfy` ("Members" `isInfixOf`)
            shows `shouldNotSatisfy` ("7.00" `isInfixOf`)
            says w "dora" ["group", "present"] "taking part"
            -- the admin who had signed what is not there is asked as well
            refuses w "anna" following "nothing to read your yes from"
            says w "anna" (following <> ["--yes"]) "You go on with this group"
            says w "anna" ["money", "deposit", "dora", "3"] "3.00 € deposited"
            says w "dora" ["group", "show"] "3.00"

        it "starts a forked group over from the copy the admins chose, and keeps what was there" $ withServer $ \w -> do
            let early = folderOf w </> "early"
                before = folderOf w </> "before"
                old = folderOf w </> "old"
                there = serverOf w
                recover file more = ["recover", file, "--data", folderOf w </> "group.db"] <> there <> more
                run args = readProcessWithExitCode "reactivegas" args ""
            _ <- start w "anna" ["bruno", "dora"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["money", "deposit", "dora", "5"] "deposited"
            says w "bruno" ["group", "download", early] "The whole group is in"
            says w "anna" ["money", "deposit", "dora", "2"] "deposited"
            says w "dora" ["group", "show"] "7.00"
            says w "anna" ["group", "download", before] "The whole group is in"
            -- less than the server has is not given back: the admins choose it
            (plain, _, why) <- run (recover early [])
            plain `shouldBe` ExitFailure 1
            why `shouldSatisfy` ("add --over FILE" `isInfixOf`)
            says w "dora" ["group", "show"] "7.00"
            (over, said, wrong) <- run (recover early ["--over", old])
            (over, wrong) `shouldBe` (ExitSuccess, "")
            said `shouldSatisfy` (("What the server had of the group is in " <> old) `isInfixOf`)
            said `shouldSatisfy` ("2 of its 2 admins must" `isInfixOf`)
            -- all that was there is in the file
            (==) <$> (decodeFileStrict old :: IO (Maybe Value)) <*> decodeFileStrict before >>= (`shouldBe` True)
            -- the same file is not written over
            (again, _, no) <- run (recover early ["--over", old])
            again `shouldBe` ExitFailure 1
            no `shouldSatisfy` ("is already there" `isInfixOf`)
            refuses w "anna" ["money", "deposit", "dora", "1"] "waits"
            says w "bruno" ["group", "come"] "1 of its 2 admins has said so"
            knowingly w "anna" ["group", "come", "--yes"] "now"
            -- bruno had seen nothing that is not here
            says w "bruno" ["group", "present"] "taking part"
            for_ ["anna", "dora"] $ \who -> do
                refuses w who ["group", "present"] "the group goes on"
                says w who ["group", "follow", "--yes"] "You go on with this group"
                says w who ["group", "present"] "taking part"
            says w "dora" ["group", "show"] "5.00"
            says w "anna" ["money", "deposit", "dora", "1"] "deposited"
            says w "dora" ["group", "show"] "6.00"

        it "names the admins a member knew who are not there, where the admins brought the group" $ withServer $ \w -> do
            let copy = folderOf w </> "choir"
                there = serverOf w
                following = ["group", "follow"] <> there
            withServer $ \gone -> do
                let g = gone{folderOf = folderOf w}
                _ <- start g "anna" ["bruno", "dora"]
                says g "anna" ["group", "download", copy] "The whole group is in"
                says g "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
                says g "dora" ["group", "show"] "bruno"
            -- the copy from before bruno was made an admin
            says w "anna" (["group", "start", copy] <> there) "waits on"
            says w "anna" following "0 of its 1 admin"
            knowingly w "anna" ["group", "come", "--yes"] "now"
            -- dora knew two admins, and one of them alone chose this
            refuses w "dora" following "actions you have seen are not there"
            refuses w "dora" following "Nothing here was changed"
            -- the other is no admin here, and stands by it by signing on
            says w "bruno" (following <> ["--yes"]) "You go on with this group"
            says w "bruno" ["group", "present"] "taking part"
            (_, asked, _) <- command w "dora" following
            asked `shouldSatisfy` ("Admins you knew who are not among them: " `isInfixOf`)

        it "asks the founder's permission for a copy that waits, and takes a longer one in its place" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                let public = servingWith ["--ask-at", "ada@example.org"] port folder
                    founder w args = readProcess "reactivegas" (["founder"] <> args <> ["--data", folderOf w </> "group.db"]) ""
                withServer $ \gone -> do
                    let short = folderOf gone </> "short"
                        long = folderOf gone </> "long"
                        other = folderOf gone </> "other"
                    _ <- start gone "anna" ["bruno"]
                    group <- groupOf gone "anna"
                    says gone "anna" ["group", "download", short] "The whole group is in"
                    says gone "anna" ["money", "deposit", "bruno", "7"] "7.00 € deposited"
                    says gone "anna" ["group", "download", long] "The whole group is in"
                    second <- create gone "anna"
                    second `shouldNotBe` group
                    says gone "anna" ["group", "download", other] "The whole group is in"
                    public $ \w -> do
                        let starting file = ["group", "start", file] <> serverOf w
                        refuses gone "anna" (starting short) "asking by email"
                        founder w ["allow", group] >>= (`shouldContain` "can create one group")
                        says gone "anna" (starting short) "waits on"
                        says gone "anna" (starting long) "waits on"
                        -- a yes to one group is not one to another
                        refuses gone "anna" (starting other) "asking by email"
                        manager <- Http.newManager Http.defaultManagerSettings
                        req <- Http.parseRequest (address w <> "/groups?group=" <> group)
                        res <- Http.httpLbs req{Http.method = "POST", Http.requestBody = Http.RequestBodyLBS (LB.replicate 67_108_865 'x')} manager
                        statusCode (Http.responseStatus res) `shouldBe` 413

        it "starts again from a copy when its server is gone" $ withServer $ \w -> do
            let copy = folderOf w </> "choir"
                on db args = readProcessWithExitCode "reactivegas" (["recover"] <> args <> ["--data", folderOf db </> "group.db"] <> serverOf db) ""
            withServer $ \gone -> do
                _ <- start gone{folderOf = folderOf w} "anna" ["bruno"]
                says w "anna" ["money", "deposit", "bruno", "7"] "7.00 € deposited"
                says w "bruno" ["group", "download", copy] "The whole group is in"
                refuses w "bruno" ["group", "download", copy] "already there"
            refuses w "bruno" ["group", "follow"] "nobody listens there"

            -- a copy with something changed or missing is refused, with the reason
            whole <- LB.readFile copy
            for_ (damaged whole) $ \(what, bytes) -> do
                LB.writeFile (copy <> what) bytes
                (code, _, err) <- on w [copy <> what]
                (what, code) `shouldBe` (what, ExitFailure 1)
                err `shouldSatisfy` ("This " `isInfixOf`)
            (code, out, err) <- on w [copy]
            (code, err) `shouldBe` (ExitSuccess, "")
            out `shouldSatisfy` ("with 2 members" `isInfixOf`)
            -- the same copy again gives it nothing, and does no harm
            (again, _, twice) <- on w [copy]
            (again, twice) `shouldBe` (ExitSuccess, "")
            for_ ["bruno", "anna"] $ \who ->
                says w who (["group", "follow"] <> serverOf w) "You go on with this group"
            says w "anna" ["money", "deposit", "bruno", "1"] "1.00 € deposited"
            says w "bruno" ["group", "show"] "8.00"
            -- it signs with a key of its own, until the admins accept it
            says w "bruno" ["group", "show"] "This server signs with a key the group has not accepted"
            says w "anna" ["group", "accept-server"] "Proposed and approved."
            after <- output w "bruno" ["group", "show"]
            after `shouldNotSatisfy` ("This server signs" `isInfixOf`)
            says w "anna" ["group", "accept-server"] "accepts the key of this server already"
            -- who moves it to a server that does not answer gives its key
            refuses w "anna" ["group", "move", "http://127.0.0.1:1"] "give it with --key KEY"
            refuses w "anna" ["group", "move", "http://127.0.0.1:1", "--key", "D"] "44 characters"

        it "goes back to a server it had left, and on from server to server" $
            withServer $ \w -> withServer $ \second -> withServer $ \third -> do
                let moved to from = do
                        says w "anna" ["group", "move", address to] "Proposed and approved."
                        _ <- output w "anna" ["group", "download", folderOf w </> from]
                        pure ()
                    deposit n = says w "anna" ["money", "deposit", "bruno", n] "deposited"
                _ <- start w "anna" ["bruno", "carla"]
                moved second "first"
                for_ ["anna", "bruno"] $ \who -> says w who ["group", "follow"] ("on " <> address second)
                deposit "30"
                -- back to the first server, which had closed it
                moved w "second"
                says w "anna" ["group", "follow"] ("on " <> address w)
                deposit "7"
                says w "bruno" ["group", "follow"] ("on " <> address w)
                says w "bruno" ["group", "show"] "37.00"
                -- Carla slept through all of it, and through one more
                moved third "third"
                says w "anna" ["group", "follow"] ("on " <> address third)
                deposit "1"
                says w "carla" ["group", "follow"] ("on " <> address third)
                says w "carla" ["group", "show"] "38.00"

        it "says when what the new server has is older than the member's copy" $ withServer $ \w -> withServer $ \new -> do
            let early = folderOf w </> "early"
                late = folderOf w </> "late"
            _ <- start w "anna" ["bruno"]
            says w "bruno" ["group", "download", early] "The whole group is in"
            says w "anna" ["money", "deposit", "bruno", "20"] "deposited"
            says w "bruno" ["group", "download", late] "The whole group is in"
            _ <- readProcess "reactivegas" (["recover", early, "--data", folderOf new </> "group.db"] <> serverOf new) ""
            refuses w "bruno" (["group", "follow", "--copy", late] <> serverOf new) "actions you have seen are not there"
            says w "bruno" ["group", "show"] "20.00"
            refuses w "bruno" (["group", "follow"] <> serverOf new) "actions you have seen are not there"
            -- until whoever runs it has the later copy
            _ <- readProcess "reactivegas" (["recover", late, "--data", folderOf new </> "group.db"] <> serverOf new) ""
            says w "bruno" (["group", "follow"] <> serverOf new) ("on " <> address new)
            says w "bruno" ["group", "show"] "20.00"

        it "finds the new address in a copy when the old server is gone" $ withServer $ \new -> do
            let copy = folderOf new </> "copy"
            withServer $ \gone -> do
                _ <- start gone{folderOf = folderOf new} "anna" ["bruno"]
                says new "anna" ["group", "move", address new] "Proposed and approved."
                says new "bruno" ["group", "download", copy] "The whole group is in"
            refuses new "bruno" ["group", "follow"] "nobody listens there"
            says new "bruno" ["group", "follow", "--copy", copy] ("on " <> address new)
            says new "anna" ["group", "follow", "--copy", copy] ("on " <> address new)

        it "stays where the members went on, whatever was voted before" $ withServer $ \w -> withServer $ \new -> withServer $ \rescue -> do
            let copy = folderOf w </> "copy"
            _ <- start w "anna" ["bruno"]
            says w "anna" ["group", "move", address new] "Proposed and approved."
            says w "anna" ["group", "follow"] ("on " <> address new)
            says w "anna" ["money", "deposit", "bruno", "30"] "deposited"
            says w "anna" ["group", "download", copy] "The whole group is in"
            _ <- readProcess "reactivegas" (["recover", copy, "--data", folderOf rescue </> "group.db"] <> serverOf rescue) ""
            says w "anna" (["group", "follow"] <> serverOf rescue) ("on " <> address rescue)
            says w "anna" ["money", "deposit", "bruno", "7"] "deposited"
            says w "anna" ["group", "follow"] ("on " <> address rescue)
            -- nor does a copy with actions that are not here, and no other vote
            -- following says what was seen and is not there, and goes nowhere
            refuses w "anna" (["group", "follow"] <> serverOf new) "not there: 1 action, signed on "
            says w "anna" ["group", "show"] "37.00"

        it "goes straight to the last address in a copy" $ withServer $ \w -> withServer $ \last' -> do
            let copy = folderOf w </> "copy"
            _ <- start w "anna" ["bruno"]
            withServer $ \between -> do
                says w "anna" ["group", "move", address between] "Proposed and approved."
                says w "anna" ["group", "follow"] ("on " <> address between)
                says w "anna" ["money", "deposit", "bruno", "30"] "deposited"
                says w "anna" ["group", "move", address last'] "Proposed and approved."
                says w "anna" ["group", "download", copy] "The whole group is in"
            -- the first server still answers, and knows only of the second
            says w "bruno" ["group", "follow", "--copy", copy] ("on " <> address last')
            says w "bruno" ["group", "show"] "30.00"

        it "goes on where the group came back to, by a copy" $ withServer $ \w -> withServer $ \rescue -> do
            let early = folderOf w </> "early"
                late = folderOf w </> "late"
            _ <- start w "anna" ["bruno"]
            says w "anna" ["group", "download", early] "The whole group is in"
            -- Bruno goes on elsewhere, before anything else is signed
            _ <- readProcess "reactivegas" (["recover", early, "--data", folderOf rescue </> "group.db"] <> serverOf rescue) ""
            says w "bruno" (["group", "follow"] <> serverOf rescue) ("on " <> address rescue)
            withServer $ \away -> do
                says w "anna" ["group", "move", address away] "Proposed and approved."
                says w "anna" ["group", "follow"] ("on " <> address away)
                says w "anna" ["money", "deposit", "bruno", "30"] "deposited"
                says w "anna" ["group", "move", address w] "Proposed and approved."
                says w "anna" ["group", "download", late] "The whole group is in"
                says w "anna" ["group", "follow"] ("on " <> address w)
            says w "bruno" ["group", "follow", "--copy", late] ("on " <> address w)
            says w "bruno" ["group", "show"] "30.00"
            -- who has seen that is not taken back to where it is not
            refuses w "bruno" (["group", "follow"] <> serverOf rescue) "actions you have seen are not there"

        it "finishes a move that was stopped half way" $ withServer $ \w -> withServer $ \new -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
            says w "anna" ["group", "move", address new] "Proposed."
            -- the same again opens no second vote
            refuses w "anna" ["group", "move", address new] "another admin has to approve it"
            proposal <- proposalOf w "move the group to"
            says w "bruno" ["group", "approve", proposal] "has moved to"
            says w "bruno" ["group", "follow"] ("on " <> address new)
            -- the same again finds it done
            says w "bruno" ["group", "follow"] ("on " <> address new)
            says w "anna" ["group", "follow"] ("on " <> address new)
            -- a download writes nothing but what was asked
            writeFile (folderOf w </> "copy.part") "mine"
            says w "bruno" ["group", "download", folderOf w </> "copy"] "The whole group is in"
            readFile (folderOf w </> "copy.part") >>= (`shouldBe` "mine")

        it "starts again where it is, when the admins move it there" $ withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            says w "anna" ["money", "deposit", "bruno", "3"] "deposited"
            says w "anna" ["group", "move", address w] "Proposed and approved."
            refuses w "bruno" ["group", "present"] "has moved to"
            says w "bruno" ["group", "follow"] ("on " <> address w)
            says w "anna" ["group", "present"] "taking part"
            says w "bruno" ["group", "show"] "3.00"

        it "does not lose a member's later copy on the way" $ withServer $ \w -> withServer $ \new -> do
            let early = folderOf w </> "early"
                late = folderOf w </> "late"
            _ <- start w "anna" ["bruno"]
            says w "anna" ["group", "move", address new] "Proposed and approved."
            says w "bruno" ["group", "download", early] "The whole group is in"
            withServer $ \lost -> do
                _ <- readProcess "reactivegas" (["recover", early, "--data", folderOf lost </> "group.db"] <> serverOf lost) ""
                says w "anna" (["group", "follow"] <> serverOf lost) "You go on"
                says w "anna" ["money", "deposit", "bruno", "20"] "deposited"
                says w "anna" ["group", "download", late] "The whole group is in"
            says w "bruno" ["group", "follow"] ("on " <> address new)
            -- a file older than what the server in use has adds nothing to it
            refuses w "anna" (["group", "follow"] <> serverOf w) "actions you have seen are not there"
            refuses w "anna" (["group", "follow", "--copy", early] <> serverOf w) "actions you have seen are not there"
            -- through the old server, whose history is shorter than the copy
            refuses w "bruno" (["group", "follow", "--copy", late] <> serverOf w) "the last actions are missing"
            -- the new one takes in what was done elsewhere, and all go on there
            _ <- readProcess "reactivegas" (["recover", late, "--data", folderOf new </> "group.db"] <> serverOf new) ""
            says w "anna" (["group", "follow"] <> serverOf new) ("on " <> address new)
            says w "bruno" ["group", "show"] "20.00"

        it "takes in a group only when whoever runs the server allows it" $ withServer $ \w ->
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                servingWith ["--ask-at", "friend@example.org"] port folder $ \other -> do
                    _ <- start w "anna" ["bruno"]
                    group <- groupOf w "anna"
                    says w "anna" ["group", "move", address other] "Proposed and approved."
                    refuses w "bruno" ["group", "follow"] "by email, at friend@example.org."
                    refuses w "bruno" ["group", "follow"] ("The group: " <> group)
                    _ <- readProcess "reactivegas" ["founder", "allow", group, "--data", folder </> "group.db"] ""
                    says w "bruno" ["group", "follow"] "You go on with this group"
                    says w "anna" ["group", "follow"] "You go on with this group"
                    says w "anna" ["money", "deposit", "bruno", "1"] "1.00 € deposited"

        it "keeps the group when the server starts again" $
            withSystemTempDirectory "reactivegas" $ \folder -> do
                port <- freePort
                shown <- serving port folder $ \w -> do
                    _ <- start w "anna" ["bruno"]
                    says w "anna" ["money", "deposit", "bruno", "7"] "7.00 € deposited"
                    output w "anna" ["group", "show", "--json"]
                again <- serving port folder $ \w -> output w "anna" ["group", "show", "--json"]
                money again `shouldBe` money shown
                money shown `shouldNotBe` Nothing
                (code, _, err) <- command (World folder ("http://127.0.0.1:" <> show port) 0 "") "anna" ["group", "show"]
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` ("nobody listens there" `isInfixOf`)

        filled
  where
    damaged whole =
        [ ("cut", LB.take (LB.length whole - 1) whole)
        , ("money", altered)
        , ("other", LB.pack "{}")
        ]
      where
        -- One letter of what the last action has locked
        altered = LB.fromStrict (T.encodeUtf8 (upTo <> letter (T.take 1 rest) <> T.drop 1 rest))
        (upTo, rest) = T.breakOnEnd "\"locked\":\"" (T.decodeUtf8 (LB.toStrict whole))
        letter a = if a == "A" then "B" else "A"
    money shown = Map.lookup "money" =<< (decode (LB.pack shown) :: Maybe (Map.Map String Value))

{- | What a stranger can make a server keep, filled to its limit: the group
that is there goes on. Where it does not, the test says so.
-}

{- | A group whose admins bring it to another server by their signatures: the
question is about that arrival. Whoever has seen the group before, by whatever
record there is of it, is asked once.
-}
arrivals :: Spec
arrivals = describe "a group its admins brought to another server" $ do
    it "takes nothing a server shows before the group there is theirs for what was seen" $
        withServer $ \w -> withServer $ \other -> do
            file <- broughtFrom w
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            says w "anna" (there other ["group", "follow"]) "0 of its 2 admins have said so"
            says w "anna" (there other ["group", "come"]) "1 of its 2 admins has said so"
            -- on the server that still serves the group nothing is said lost
            _ <- output w "anna" ["group", "show"]
            says w "dora" (there other ["group", "follow"]) "1 of its 2 admins has said so"
            _ <- output w "dora" ["group", "show"]
            _ <- signedThere w other "bruno"
            (code, _, _) <- command w "dora" (there other ["group", "follow"])
            code `shouldBe` ExitFailure 1
            _ <- output w "dora" ["group", "show"]
            says w "dora" ["group", "present"] "taking part"

    it "asks whoever has a folder of the release before" $
        gone (\w -> rewritten w "dora" (without ["admins", "agreed", "server"]))

    it "asks also where the names of the admins it knew cannot be read" $
        gone $ \w ->
            rewritten w "dora" $
                KeyMap.insert "agreed" (toJSON (5 :: Int))
                    . KeyMap.insert "admins" (toJSON (5 :: Int))

    it "asks who brings their identity in a file, with what the file says they had seen" $
        withServer $ \w -> withServer $ \other -> do
            file <- broughtFrom w
            let saved = folderOf w </> "dora.file"
                bare = folderOf w </> "bare.file"
            done (typed w "dora" "a b c" ["identity", "save", saved]) "Your identity is in"
            -- the file as it was saved says what was seen; one of the release
            -- before says only where the group was
            Just locked <- decodeFileStrict saved
            Just kept' <- pure (Locked.unlock "a b c" locked)
            Map.size (Locked.had kept') `shouldBe` 1
            Just again <- pure (Locked.lock (BS.replicate 16 1) (BS.replicate 24 2) "a b c" kept'{Locked.had = mempty})
            encodeFile bare again
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            _ <- signedThere w other "anna"
            _ <- signedThere w other "bruno"
            for_ [("phone", saved), ("tablet", bare)] $ \(device, from) -> do
                done (typed w device "a b c" (["identity", "load", from] <> serverOf other)) "Your identity is here."
                refuses w device ["group", "present"] "by its admins' own signatures"
                (code, out, _) <- command w device ["group", "follow"]
                code `shouldBe` ExitFailure 1
                out `shouldSatisfy` (("by its admins' own signatures, from " <> address w) `isInfixOf`)
                says w device ["group", "follow", "--yes"] "You go on with this group"
                says w device ["group", "present"] "taking part"

    it "says a server lost actions only of the server where they were seen" $
        withServer $ \w -> withServer $ \other -> do
            file <- broughtFrom w
            let old = folderOf w </> "dora.old"
                newer = folderOf w </> "dora.newer"
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            _ <- signedThere w other "anna"
            _ <- signedThere w other "bruno"
            -- dora's other device went on there and signed
            done (typed w "dora" "a b c" ["identity", "save", old]) "Your identity is in"
            done (typed w "tablet" "a b c" (["identity", "load", old] <> serverOf other)) "Your identity is here."
            says w "tablet" ["group", "follow", "--yes"] "You go on with this group"
            says w "tablet" ["group", "present"] "taking part"
            done (typed w "tablet" "a b c" ["identity", "save", newer]) "Your identity is in"
            done (typed w "dora" "a b c" (["identity", "load", newer] <> serverOf other)) "Your identity is here."
            -- this folder is still on the first server, which never had it
            (code, _, err) <- command w "dora" ["group", "present"]
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` (("What is on " <> address w <> " does not have everything you had seen") `isInfixOf`)
            err `shouldNotSatisfy` ("no longer has" `isInfixOf`)
            says w "dora" ["group", "list"] "does not have everything you had seen"
            -- the file says that dora has said yes to it there
            says w "dora" (there other ["group", "follow"]) "You go on with this group"
            says w "dora" ["group", "present"] "taking part"

    it "lets an admin who had seen more than the file given go on, and sign there" $
        withServer $ \w -> withServer $ \other -> do
            file <- broughtFrom w
            says w "anna" ["group", "present"] "taking part"
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            (code, _, err) <- command w "anna" (there other ["group", "come"])
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` (("What waits on " <> address other <> " lacks actions you have seen: 1 action, signed on ") `isInfixOf`)
            err `shouldSatisfy` ("nothing to read your yes from" `isInfixOf`)
            -- following from where the group is gives the one that waits what it
            -- had not, while nobody has signed there
            says w "anna" (there other ["group", "follow"]) "0 of its 2 admins have said so"
            says w "anna" (there other ["group", "come"]) "1 of its 2 admins has said so"
            -- until the others agree, theirs is the group as they saw it
            says w "anna" ["group", "present"] "taking part"
            -- what is signed there meanwhile is not where the group waits
            says w "bruno" (there other ["group", "follow"]) "What waits there lacks actions you have seen: 1 action, signed on "
            knowingly w "bruno" (there other ["group", "come", "--yes"]) "now"
            refuses w "anna" (there other ["group", "follow"]) "nothing to read your yes from"
            says w "anna" (there other ["group", "follow", "--yes"]) "You go on with this group"
            says w "anna" ["group", "present"] "taking part"

    it "goes on without what was seen by no vote of admins who were not known" $
        withSystemTempDirectory "reactivegas" $ \folder -> withServer $ \other -> withServer $ \further -> do
            port <- freePort
            let early = folder </> "early"
                later = folder </> "later"
            (w, eve) <- serving port folder $ \w -> do
                _ <- start w "anna" ["bruno", "dora", "eve"]
                _ <- output w "anna" ["group", "download", early]
                -- another device of anna, that sees nothing of what follows
                done (typed w "anna" "a b c" ["identity", "save", folder </> "anna.file"]) "Your identity is in"
                bruno <- identifier w "bruno"
                says w "anna" ["group", "make-admin", bruno] "Proposed and approved."
                _ <- output w "dora" ["group", "show"]
                (w,) <$> identifier w "eve"
            _ <- output w "erin" ["group", "start", early, "--server", address other]
            says w "dora" (there other ["group", "follow"]) "waits on"
            -- another server, from the older copy, where eve becomes an admin
            -- and the admins move the group to where it waits
            _ <- readProcess "reactivegas" (["recover", early, "--data", folderOf further </> "group.db"] <> serverOf further) ""
            done (typed w "tablet" "a b c" (["identity", "load", folder </> "anna.file"] <> serverOf further)) "Your identity is here."
            says w "tablet" ["group", "make-admin", eve] "Proposed and approved."
            says w "tablet" ["group", "move", address other] "Proposed."
            says w "eve" (there further ["group", "follow"]) "You go on with this group"
            shows <- output w "tablet" ["group", "show"]
            [proposal] <- pure [p | line <- lines shows, "move the group to" `isInfixOf` line, p : _ <- [words line]]
            says w "eve" ["group", "approve", proposal] "has moved to"
            says w "tablet" ["group", "download", later] "The whole group is in"
            _ <- output w "erin" ["group", "start", later, "--server", address other]
            -- it is open there now, by a vote: nobody dora knew chose to go on
            -- without what she saw
            refuses w "dora" ["group", "present"] ("What is on " <> address other <> " does not have everything you had seen")
            (code, _, err) <- command w "dora" ["group", "follow"]
            code `shouldBe` ExitFailure 1
            err `shouldSatisfy` (\said -> any ((`isInfixOf` said) . ("The admins there: " <>)) ["eve, anna.", "anna, eve."])
            err `shouldSatisfy` ("Nothing here was changed" `isInfixOf`)

    it "does not ask who was let in after the group arrived" $
        withServer $ \w -> withServer $ \other -> do
            file <- broughtFrom w
            gid <- groupOf w "anna"
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            _ <- signedThere w other "anna"
            _ <- signedThere w other "bruno"
            says w "anna" (there other ["group", "follow"]) "You go on with this group"
            asked <- request w{address = address other} "fred" gid []
            let early = folderOf w </> "fred.early"
            done (typed w "fred" "a b c" ["identity", "save", early]) "Your identity is in"
            says w "anna" ["group", "add", asked, "--yes"] "is a member"
            done (typed w "phone" "a b c" (["identity", "load", early] <> serverOf other)) "Your identity is here."
            says w "phone" ["group", "present"] "taking part"

    it "does not say a new server lost what a folder of the release before had seen elsewhere" $
        withServer $ \w -> withServer $ \other -> do
            -- the server they had the group on is gone: nobody listens there
            lost <- freePort
            let dead = "http://127.0.0.1:" <> show lost
            for_ ["anna", "bruno", "carla"] $ \who -> releasedFolder w who dead
            file <- releasedCopy
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            -- anna had seen one action more than the file holds
            let elsewhere (_, _, err) = do
                    err `shouldSatisfy` (("What is on " <> address other <> " does not have everything you had seen") `isInfixOf`)
                    err `shouldNotSatisfy` ("no longer has" `isInfixOf`)
            refuses w "anna" (there other ["group", "come"]) ("What waits on " <> address other <> " lacks actions you have seen")
            says w "anna" (there other ["group", "follow"]) "0 of its 3 admins have said so"
            _ <- signedThere w other "bruno"
            _ <- signedThere w other "carla"
            command w "anna" ["group", "show"] >>= elsewhere

    it "still says a server lost actions to a folder of the release before that saw them there" $
        withSystemTempDirectory "reactivegas" $ \folder -> do
            port <- freePort
            let url = "http://127.0.0.1:" <> show port
            file <- releasedCopy
            serving port folder $ \w -> do
                -- the server restored from the older file
                _ <- readProcess "reactivegas" ["recover", file, "--data", folder </> "group.db", "--server", url] ""
                releasedFolder w "anna" url
                (_, _, err) <- command w "anna" ["group", "show"]
                err `shouldSatisfy` ("The server no longer has actions you have seen" `isInfixOf`)

    it "takes no server that has again a key somebody replaced, until it has the change too" $
        withSystemTempDirectory "reactivegas" $ \folder -> do
            port <- freePort
            let url = "http://127.0.0.1:" <> show port
                histories = folder </> "group.db"
                older = folder </> "older.db"
                whole = folder </> "whole.json"
                -- the server is stopped: nothing is beside the file
                restored from = do
                    beside <- filter (`elem` ["group.db-wal", "group.db-shm"]) <$> listDirectory folder
                    for_ beside (removeFile . (folder </>))
                    copyFile from histories
            serving port folder $ \w -> do
                _ <- start w "anna" ["bruno", "carla"]
                () <$ output w "anna" ["money", "deposit", "bruno", "12"]
            copyFile histories older
            serving port folder $ \w -> do
                says w "bruno" ["new-key"] "replaced in every group"
                -- anna reads it; carla does not
                _ <- output w "anna" ["group", "show"]
                () <$ output w "anna" ["group", "download", whole]
            restored older
            serving port folder $ \w -> do
                (_, _, err) <- command w "anna" ["group", "show"]
                err `shouldSatisfy` ("The server no longer has actions you have seen: the change of key of bruno" `isInfixOf`)
                refuses w "anna" ["money", "deposit", "bruno", "1"] "Nothing is signed there until it has them"
                (_, _, nothing) <- command w "carla" ["group", "show"]
                nothing `shouldBe` ""
                (code, _, why) <- readProcessWithExitCode "reactivegas" ["recover", whole, "--data", histories, "--server", url] ""
                (code, why) `shouldBe` (ExitSuccess, "")
                command w "anna" ["group", "show"] >>= \(_, _, err) -> err `shouldBe` ""
                says w "anna" ["money", "deposit", "bruno", "1"] "deposited"
                says w "bruno" ["group", "present"] "taking part"

    it "asks also where a vote has moved the group since it arrived" $
        withServer $ \w -> withServer $ \other -> withServer $ \further -> do
            file <- broughtFrom w
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            _ <- signedThere w other "anna"
            _ <- signedThere w other "bruno"
            says w "anna" (there other ["group", "follow"]) "You go on with this group"
            says w "anna" ["group", "move", address further] "Proposed."
            proposal <- proposalOf w "move the group to"
            says w "bruno" ["group", "approve", proposal] "has moved to"
            says w "anna" (there further ["group", "follow"]) "You go on with this group"
            (code, out, _) <- command w "dora" (there further ["group", "follow"])
            code `shouldBe` ExitFailure 1
            out `shouldSatisfy` (("This group came to " <> address other) `isInfixOf`)
            out `shouldSatisfy` (("moved since, to " <> address further) `isInfixOf`)
            says w "dora" (there further ["group", "follow", "--yes"]) "You go on with this group"
  where
    there server command' = command' <> ["--server", address server]
    signedThere w server who = do
        _ <- output w who (there server ["group", "follow"])
        output w who (there server ["group", "come"])
    -- anna and bruno are its admins, dora a member who has read it, and the
    -- file is what dora has of it
    broughtFrom w = do
        _ <- start w "anna" ["bruno", "dora"]
        says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
        for_ ["anna", "bruno", "dora"] $ \who -> output w who ["group", "show"]
        let file = folderOf w </> "group.copy"
        _ <- output w "dora" ["group", "download", file]
        pure file
    -- the file of the group that the release before made
    releasedCopy = makeAbsolute "test/released/group.json"
    -- the folder of one of its members as that release left it, for a group on
    -- this server
    releasedFolder w who server = do
        Just (Object made) <- decodeFileStrict "test/released/made.json"
        Just (String at) <- pure (KeyMap.lookup "at" made)
        Just (String group) <- pure (KeyMap.lookup "group" made)
        Just (Object homes) <- pure (KeyMap.lookup "homes" made)
        Just (Object home) <- pure (KeyMap.lookup (Key.fromString who) homes)
        let folder = folderOf w </> who
            written name = T.writeFile name . T.replace at (T.pack server) . T.decodeUtf8 . LB.toStrict . encode
        createDirectoryIfMissing True (folder </> "seen")
        for_ (KeyMap.lookup "identity" home) $ written (folder </> "identity.json")
        for_ (KeyMap.lookup "seen" home) $ \seen ->
            when (seen /= Null) $ written (folder </> "seen" </> T.unpack group <> ".json") seen
    -- what a terminal remembers of the group, changed, as a release before kept
    -- it: this one takes it over
    rewritten w who change = do
        [name] <- inSeen w who
        kept' <- withConnection name $ \c -> do
            actions <- query_ c "SELECT digest, time FROM actions ORDER BY n" :: IO [(Text, Integer)]
            shown <- query_ c "SELECT server, digest FROM shown" :: IO [(Text, Text)]
            [Only value] <- query_ c "SELECT value FROM about"
            about <- maybe (fail "nothing is known of the group") pure (decode value)
            pure (KeyMap.insert "seen" (toJSON actions) (KeyMap.insert "on" (toJSON (Map.fromListWith (<>) [(server, [d]) | (server, d) <- shown])) about))
        removeFile name
        encodeFile (dropExtension name <> ".json") (Object (change kept'))
    without keys o = foldr KeyMap.delete o keys
    -- the old server gone, and dora's memory of the group changed so
    gone change =
        withSystemTempDirectory "reactivegas" $ \folder -> withServer $ \other -> do
            port <- freePort
            (w, file) <- serving port folder $ \w -> (w,) <$> broughtFrom w
            _ <- change w
            _ <- output w "erin" ["group", "start", file, "--server", address other]
            says w "dora" (there other ["group", "follow"]) "waits on"
            _ <- signedThere w other "anna"
            _ <- signedThere w other "bruno"
            refuses w "dora" ["group", "present"] "by its admins' own signatures"
            (code, out, _) <- command w "dora" ["group", "follow"]
            code `shouldBe` ExitFailure 1
            out `shouldSatisfy` (("by its admins' own signatures, from " <> address w) `isInfixOf`)
            says w "dora" ["group", "follow", "--yes"] "You go on with this group"
            says w "dora" ["group", "present"] "taking part"

{- | Groups that earlier versions made. What a member signs counts only where
the state comes out as they saw it, so one name changed in what tells a state
from another takes from a group everything it holds. Such a folder is written
once, by the version it is of, and never written again: where its test fails,
it is the program that is wrong.
-}
earlierGroups :: Spec
earlierGroups = describe "a group made by an earlier version" $ do
    versions <- runIO (sort <$> listDirectory "test/kept")
    for_ versions $ \of' -> it ("is read as " <> of' <> " read it") $
        withSystemTempDirectory "reactivegas" $ \folder -> do
            let recorded = "test/kept" </> of'
            Just (Object made) <- decodeFileStrict (recorded </> "made.json")
            Just (String at) <- pure (KeyMap.lookup "at" made)
            Just (String group) <- pure (KeyMap.lookup "group" made)
            Just (Object homes) <- pure (KeyMap.lookup "homes" made)
            copyFile (recorded </> "server.data") (folder </> "group.db")
            port <- freePort
            for_ (KeyMap.toList homes) $ \(who, home) -> do
                Object parts <- pure home
                let written name = T.writeFile name . T.replace at (T.pack ("http://127.0.0.1:" <> show port)) . T.decodeUtf8 . LB.toStrict . encode
                    own = folder </> Key.toString who
                createDirectoryIfMissing True (own </> "seen")
                for_ (KeyMap.lookup "identity" parts) $ written (own </> "identity.json")
                for_ (KeyMap.lookup "seen" parts) $ written (own </> "seen" </> T.unpack group <> ".json")
            reads' <- lines <$> readFile (recorded </> "reads.txt")
            -- soon after it was made: with time its admins would be silent
            Just (String day) <- pure (KeyMap.lookup "day" made)
            servingLater ("@" <> T.unpack day <> " 12:00:00") [] port folder $ \w ->
                for_ (pieces reads') $ \(who, asked, said) ->
                    (asked,) . lines <$> output w who (words asked) `shouldReturn` (asked, said)
  where
    -- == anna: group show, and then what it said
    pieces = \case
        [] -> []
        l : more ->
            let (said, others) = break ("== " `isPrefixOf`) more
                (who, asked) = break (== ':') (drop 3 l)
             in (who, drop 2 asked, said) : pieces others

filled :: Spec
filled = describe "with a limit that a stranger has filled" $ do
    it "sign-in challenges: none is lost for how many others ask for" $ withServer $ \w -> do
        _ <- start w "anna" ["bruno"]
        at <- reach (address w)
        eve <- made (somebody at Found)
        let me = kelPrefix (history eve)
            answered asked = do
                opened <- mapM (\key -> open at me key asked) (take 1 (keys eve))
                pure (any isJust opened)
        (challenge at >>= answered) `shouldReturn` True
        waiting <- challenge at
        replicateM_ 1024 (challenge at)
        answered waiting `shouldReturn` True
        -- and it opens one session
        answered waiting `shouldReturn` False
        goesOn w "dora"

    it "sessions: the oldest makes room, and members go on" $ withServer $ \w -> do
        _ <- start w "anna" ["bruno"]
        at <- reach (address w)
        eve <- made (somebody at Found)
        others <- replicateM 256 (made (somebody at Found))
        first <- session at eve
        let read' = fst <$> readOwn at (kelPrefix (history eve)) first
        read' `shouldReturn` (200, "")
        -- sixteen each is all one identity can hold
        for_ others $ \other -> replicateM_ 16 (session at other)
        read' `shouldReturn` (401, "notSignedIn")
        again <- session at eve
        (fst <$> readOwn at (kelPrefix (history eve)) again) `shouldReturn` (200, "")
        goesOn w "dora"

    -- The limits of who waits are in kelgroups
    it "requests to join a group: the longest waiting gives way, and is added all the same" $
        withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            group <- groupOf w "anna"
            member w "carla"
            early <- request w "carla" group []
            carla <- asker early
            at <- reach (address w)
            eventsOf w carla `shouldReturn` 1
            -- more than the server keeps for one group
            replicateM_ 250 (made (somebody at (Join (T.pack group))))
            eventsOf w carla `shouldReturn` 0
            readsAndSigns w
            says w "bruno" ["new-key"] "replaced"
            says w "anna" ["group", "add", early, "--yes"] "is a member"
            _ <- output w "carla" ["group", "present"]
            -- and a newcomer asks and is added while strangers have the room
            member w "erin"
            late <- request w "erin" group []
            says w "anna" ["group", "add", late, "--yes"] "is a member"

    -- The request holds the first event alone: who replaced their key while
    -- waiting has to send the replacement again
    it "who replaced their key while waiting, and lost the place, goes on with the new one" $
        withServer $ \w -> do
            (carla, early) <- rekeyedAndForgotten w
            says w "anna" ["group", "add", early, "--yes"] "is a member"
            eventsOf w carla `shouldReturn` 1
            (code, _, err) <- command w "carla" ["group", "present"]
            (code, "older key" `isInfixOf` err) `shouldBe` (ExitSuccess, True)
            -- the two changes that move to the new key, and what was signed
            eventsOf w carla `shouldReturn` 4
            says w "carla" ["group", "present"] "taking part"

    it "who lost the place before being added asks again by using the program" $
        withServer $ \w -> do
            (carla, early) <- rekeyedAndForgotten w
            (_, _, err) <- command w "carla" ["group", "show"]
            err `shouldSatisfy` ("no admin has added you yet" `isInfixOf`)
            err `shouldSatisfy` (not . ("another computer" `isInfixOf`))
            says w "anna" ["group", "add", early, "--yes"] "is a member"
            (code, _, _) <- command w "carla" ["group", "present"]
            code `shouldBe` ExitSuccess
            eventsOf w carla `shouldReturn` 4

    it "identities of no group here: the longest waiting gives way, and founding goes on" $
        withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            at <- reach (address w)
            eve <- made (somebody at Found)
            let first = T.unpack (kelPrefix (history eve))
            replicateM_ 2000 (made (somebody at Found))
            eventsOf w first `shouldReturn` 0
            goesOn w "dora"
            member w "erin"
            _ <- create w "erin"
            says w "erin" ["group", "present"] "taking part"

    -- Nothing is deleted: a copy may be somebody's only backup, also when
    -- the server has forgotten the identity
    it "locked copies of newcomers: members go on, and who took part is no newcomer and the room stays full" $
        withServer $ \w -> do
            _ <- start w "anna" ["bruno", "carla", "dora"]
            let upload who = typed w who "a b c" ["identity", "upload", who]
            -- left before she took any part, which she then did
            done (upload "carla") "on the server"
            _ <- output w "carla" ["group", "present"]
            at <- reach (address w)
            let stranger = made (somebody at Found) >>= leaveCopy at
            filling stranger `shouldReturn` (1000, (409, "tooManyCopies"))
            done (upload "anna") "on the server"
            stopped (upload "bruno") "tooManyCopies"
            done (typed w "bruno" "a b c" ["identity", "save", folderOf w </> "file"]) "Your identity is in"
            goesOn w "erin"
            _ <- output w "bruno" ["group", "present"]
            done (upload "bruno") "on the server"
            -- thirty-one days later the strangers are forgotten, their copies not
            withConnection (folderOf w </> "group.db") $ \c ->
                execute_ c "UPDATE waiting_since SET time = time - 2678400"
            _ <- made (somebody at Found)
            stopped (upload "dora") "tooManyCopies"

    -- Nothing is deleted: the server cannot tell which of the lists left by
    -- newcomers are still anybody's
    it "lists of groups of newcomers: they join all the same, and keep theirs once they take part" $
        withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            group <- groupOf w "anna"
            at <- reach (address w)
            -- bruno's, left when they asked to join, is one of the thousand
            filling (leaveList at Nothing) `shouldReturn` (999, (409, "tooManyLists"))
            readsAndSigns w
            member w "dora"
            (code, out, err) <- command w "dora" ["join", "--server", address w, "--group", group]
            code `shouldBe` ExitSuccess
            err `shouldSatisfy` ("tooManyLists" `isInfixOf`)
            says w "anna" ["group", "add", last (lines out), "--yes"] "is a member"
            (shown, _, _) <- command w "dora" ["group", "show"]
            shown `shouldBe` ExitSuccess
            _ <- output w "dora" ["group", "present"]
            says w "dora" ["group", "list"] group

    it "lists of one identity: fifty, each of which can be written again" $
        withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            at <- reach (address w)
            eve <- made (somebody at Found) >>= session at
            first <- newSecret
            ((200, ""), written) <- writeList at (Just eve) first 0
            filling (leaveList at (Just eve)) `shouldReturn` (49, (409, "tooManyOwnLists"))
            (fst <$> writeList at (Just eve) first written) `shouldReturn` (200, "")
            -- who else writes has their own fifty, and so has who has none
            other <- made (somebody at Found) >>= session at
            leaveList at (Just other) `shouldReturn` (200, "")
            leaveList at Nothing `shouldReturn` (200, "")
            goesOn w "dora"

    it "lists written by who was removed: no more than by anybody" $ withServer $ \w -> do
        _ <- start w "anna" ["bruno"]
        _ <- output w "bruno" ["group", "present"]
        at <- reach (address w)
        bruno <- keptBy w at "bruno" >>= session at
        says w "anna" ["group", "remove", "bruno"] "Proposed and approved."
        (taken', refused) <- filling (leaveList at (Just bruno))
        refused `shouldBe` (409, "tooManyOwnLists")
        taken' `shouldSatisfy` (<= 50)
        says w "anna" ["say", "Hello"] "You said it."

    it "the history of who was removed takes a hundred changes more, until added again" $
        withServer $ \w -> do
            _ <- start w "anna" ["bruno"]
            at <- reach (address w)
            bruno <- keptBy w at "bruno"
            let theirs = T.unpack (kelPrefix (history bruno))
                again who n
                    | n == (0 :: Int) = pure who
                    | otherwise = do
                        (answer, who') <- replaceKey at who
                        answer `shouldBe` (200, "")
                        again who' (n - 1)
            says w "anna" ["group", "remove", "bruno"] "Proposed and approved."
            later <- again bruno 100
            (fst <$> replaceKey at later) `shouldReturn` (409, "tooManyAfterRemoval")
            says w "anna" ["say", "Hello"] "You said it."
            says w "anna" ["group", "add", theirs, "--yes"] "is a member"
            _ <- again later 101
            pure ()

    it "a member writes so much in a day, whoever sends it, and who administers ten times that" $ withServer $ \w -> do
        _ <- start w "anna" ["bruno"]
        at <- reach (address w)
        says w "anna" ["say", "Hello"] "You said it."
        anna <- keptBy w at "anna"
        -- what is in Anna's history already, sent again by somebody else
        let old = last (kelEvents (history anna))
            times = 2_100_000 `div` LB.length (encode (wire old))
        repeated <- replicateM (fromIntegral times) (fst <$> post at "/actions" Nothing (wire old))
        nub repeated `shouldBe` [(200, "")]
        says w "anna" ["say", "Still here"] "You said it."
        -- who was only added, and signed nothing yet
        bruno <- keptBy w at "bruno"
        (some, refused) <- changes at (1200 :: Int) bruno
        refused `shouldBe` Just (409, "wroteTooMuch")
        some `shouldSatisfy` (> 500)
        anna' <- keptBy w at "anna"
        (_, stopped) <- changes at 1200 anna'
        stopped `shouldBe` Nothing

    it "who was removed reads why their key is not replaced" $ withServer $ \w -> do
        _ <- start w "anna" ["bruno"]
        says w "anna" ["group", "remove", "bruno"] "Proposed and approved."
        says w "bruno" ["new-key"] "replaced"
        -- as if the other ninety-nine had been made too
        withConnection (folderOf w </> "group.db") $ \c ->
            execute_ c "UPDATE removed_history SET events = events - 99"
        refuses w "bruno" ["new-key"] "takes no more changes"

    it "the page is drawn inside no other" $ withServer $ \w -> do
        manager <- Http.newManager Http.defaultManagerSettings
        page <- flip Http.httpLbs manager =<< Http.parseRequest (address w <> "/")
        lookup "X-Frame-Options" (Http.responseHeaders page) `shouldBe` Just "DENY"
        lookup "Content-Security-Policy" (Http.responseHeaders page) `shouldSatisfy` maybe False ("frame-ancestors 'none'" `B.isInfixOf`)

    it "a group's file that is too large is refused, and the group goes on" $ withServer $ \w -> do
        _ <- start w "anna" ["bruno"]
        group <- groupOf w "anna"
        at <- reach (address w)
        sendWhole at "/groups" 67_108_865 `shouldReturn` (413, "tooLarge")
        -- a group that is served here is not read again, whatever its size
        sendWhole at ("/groups?group=" <> group) 67_108_865 `shouldReturn` (409, "stillServed")
        sendWhole at ("/groups?group=" <> group) 10 `shouldReturn` (409, "stillServed")
        -- small, and of so many parts that reading it would fill the memory
        manager <- Http.newManager Http.defaultManagerSettings
        req <- Http.parseRequest (address w <> "/groups")
        let parts n = "[" <> LB.concat (replicate n "0,") <> "0]"
            answerTo body = statusCode . Http.responseStatus <$> Http.httpLbs req{Http.method = "POST", Http.requestBody = Http.RequestBodyLBS body, Http.requestHeaders = [("Reactivegas-Reads", "6")]} manager
        answerTo (parts 1_500_000) `shouldReturn` 413
        answerTo (parts 1000) `shouldReturn` 400
        -- one number of a great many digits, which takes a minute to read
        answerTo ("[" <> LB.replicate 60_000_000 '1' <> "]") `shouldReturn` 413
        answerTo ("[" <> LB.replicate 900 '1' <> "]") `shouldReturn` 400
        goesOn w "dora"
  where
    -- Replace a key again and again: how many were taken, and the refusal if any
    changes at most = go 0
      where
        go n who
            | n == most = pure (n, Nothing)
            | otherwise =
                replaceKey at who >>= \case
                    ((200, _), who') -> go (n + 1) who'
                    (answer, _) -> pure (n, Just answer)
    -- Ask until refused: how many were taken, and the refusal
    filling :: IO Answer -> IO (Int, Answer)
    filling one = go 0
      where
        go n =
            one >>= \case
                (200, _) | n < 5000 -> go (n + 1)
                refused -> pure (n, refused)
    -- Carla asks, replaces their key while waiting, and loses the place to
    -- strangers
    rekeyedAndForgotten w = do
        _ <- start w "anna" ["bruno"]
        group <- groupOf w "anna"
        member w "carla"
        early <- request w "carla" group []
        carla <- asker early
        says w "carla" ["new-key"] "replaced"
        at <- reach (address w)
        replicateM_ 250 (made (somebody at (Join (T.pack group))))
        eventsOf w carla `shouldReturn` 0
        pure (carla, early)
    session at who =
        signIn at (kelPrefix (history who)) (keys who) >>= maybe (fail "not signed in") pure
    readsAndSigns w = do
        says w "bruno" ["group", "show"] "me"
        says w "anna" ["money", "deposit", "bruno", "1"] "1.00 € deposited"
    -- A member reads and signs, and somebody new is added and reads
    goesOn w newcomer = do
        readsAndSigns w
        group <- groupOf w "anna"
        member w newcomer
        asked <- request w newcomer group []
        says w "anna" ["group", "add", asked, "--yes"] "is a member"
        says w newcomer ["group", "show"] "me"

-- | How many identities somebody keeps for a group.
placesIn :: World -> String -> String -> IO Int
placesIn w who group = do
    saved <- decodeFileStrict (folderOf w </> who </> "identity.json") >>= maybe (fail "no identity") pure
    let groups = withObject "identity" $ \o ->
            o .: "identities" >>= traverse (withObject "identity in a group" (.: "group"))
    either fail (pure . length . filter (== group)) (parseEither groups saved)

-- | The identity somebody uses from their folder.
keptBy :: World -> There -> String -> IO Somebody
keptBy w at who = do
    saved <- decodeFileStrict (folderOf w </> who </> "identity.json") >>= maybe (fail "no identity") pure
    let one = withObject "identity" $ \o -> do
            secret' : _ <- o .: "secrets"
            identity' : _ <- o .: "identities"
            (,,) secret' <$> identity' .: "tag" <*> identity' .: "identity"
    (text, tag, prefix) <- either fail pure (parseEither one saved)
    mine <- maybe (fail "a damaged secret") pure (readSecret text)
    withKeys at mine tag prefix

data World = World
    { folderOf :: FilePath
    , address :: String
    , spare :: PortNumber
    {- ^ Where somebody can stand between the people and the server, under a
    name the server takes
    -}
    , later :: String
    -- ^ How long after now they all are, as faketime reads it; nothing for now
    }

-- | An identity and the request of who asked, made by an older version.
olderIdentity :: Key -> IO (String, String)
olderIdentity who = do
    made <- decodeFileStrict "test/older/identities.json"
    let read' = withObject "made" $ \o ->
            o .: who >>= withObject "one" (\one -> (,) <$> one .: "identity" <*> one .:? "request" .!= "")
    either fail pure (maybe (Left "no identities") (parseEither read') (made :: Maybe Value))

{- | A home as that version left it, with the secret it made the identity
from: its bytes are this one and then sevens.
-}
olderHome :: World -> String -> Word8 -> String -> String -> Maybe String -> Bool -> Bool -> IO ()
olderHome w who first group identity asked founding unsent = do
    let secret = secretText (fromJust (secretFromBytes (BS.pack (first : replicate 31 7))))
    createDirectoryIfMissing True (folderOf w </> who)
    encodeFile (folderOf w </> who </> "identity.json") $
        object
            [ "version" .= (2 :: Int)
            , "server" .= address w
            , "secrets" .= [secret]
            , "identities"
                .= [ object
                        [ "server" .= address w
                        , "group" .= group
                        , "identity" .= identity
                        , "tag" .= ("aa" :: String)
                        , "request" .= asked
                        , "founding" .= founding
                        , "unsent" .= unsent
                        ]
                   ]
            , "group" .= (Nothing :: Maybe String)
            , "names" .= object []
            ]

newerKindSentence :: String
newerKindSentence = "This history holds a kind of key this program does not know, so it cannot say whether it is right; a newer version may."

-- | A group with these histories, as a server gives it.
withHistories :: [(String, ByteString)] -> ByteString
withHistories kels =
    encode $
        object
            [ "head" .= ("" :: String)
            , "kels" .= [object ["prefix" .= who, "tip" .= ("" :: String)] | (who, _) <- kels]
            , "news" .= Map.fromList [(who, decode history :: Maybe Value) | (who, history) <- kels]
            ]

-- | The same server, through somebody who answers some requests in its place.
meddling :: World -> (Request -> Maybe (Status, ByteString)) -> (World -> IO a) -> IO a
meddling w instead use = do
    manager <- Http.newManager Http.defaultManagerSettings
    let app req respond = case instead req of
            Just (status, body) -> respond (responseLBS status [] body)
            Nothing -> do
                sent <- strictRequestBody req
                r <- Http.parseRequest (address w <> B.unpack (rawPathInfo req))
                answered <- Http.httpLbs r{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = kept req} manager
                respond (responseLBS (Http.responseStatus answered) [] (Http.responseBody answered))
    standing (spare w) app $ \there -> use w{address = there}

-- | What is said of an identity the server has no history of.
noTrace :: String
noTrace = "This server has no trace of your identity"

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
servingWith = servingLater ""

-- | The same, some time after now.
servingLater :: String -> [String] -> PortNumber -> FilePath -> (World -> IO a) -> IO a
servingLater hence more port folder use = do
    other <- freePort
    let named p = ["--name", "127.0.0.1:" <> show p]
    program <- programAt hence (["serve", "--port", show port, "--data", folder </> "group.db", "--web", folder] <> named port <> named other <> more)
    let server = program{std_out = CreatePipe}
    withCreateProcess server $ \_ _ _ running -> do
        starting ("The server at port " <> show port) (answering (100 :: Int))
        use (World folder ("http://127.0.0.1:" <> show port) other hence)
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
    readings <- newMVar (2 :: Int)
    old <- newMVar Map.empty
    manager <- Http.newManager Http.defaultManagerSettings
    let app req respond = do
            sent <- strictRequestBody req
            let passed = B.unpack (rawPathInfo req)
                onward = do
                    r <- Http.parseRequest (address w <> passed)
                    Http.httpLbs r{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS sent, Http.requestHeaders = kept req} manager
                answerOf r = responseLBS (Http.responseStatus r) [] (Http.responseBody r)
            if passed == "/actions"
                then do
                    _ <- if forward then Just <$> onward else pure Nothing
                    _ <- swapMVar readings 0
                    respond (responseLBS status [] body)
                else do
                    when ("/news" `isSuffixOf` passed) $ modifyMVar_ readings (pure . (+ 1))
                    n <- readMVar readings
                    earlier <- Map.lookup passed <$> readMVar old
                    case (if n == 1 then reading else Fresh, earlier) of
                        (Fails, _) -> respond (responseLBS status503 [] "")
                        (Stale, Just r) -> respond (answerOf r)
                        _ -> do
                            r <- onward
                            modifyMVar_ old (pure . Map.insert passed r)
                            respond (answerOf r)
    standing (spare w) app $ \there ->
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

-- | How many signed events the server holds of somebody.
eventsOf :: World -> String -> IO Int
eventsOf w who =
    withConnection (folderOf w </> "group.db") $ \c -> do
        [Only n] <- query c "SELECT count(*) FROM member_kel_events WHERE prefix = ?" (Only who)
        pure n

made :: (Show e) => IO (Either e a) -> IO a
made = (>>= either (fail . show) pure)

-- | Who sent this request.
asker :: String -> IO String
asker =
    either (fail . T.unpack) (pure . T.unpack . eventPrefix . Keri.Kel.event . requestEvent)
        . readRequest
        . T.pack

{- | Ask for a group, and stop the program once the server has recorded its
first action and before the answer comes back.
-}
createStopped :: World -> String -> IO ()
createStopped w who = do
    recorded <- newEmptyMVar
    release <- newEmptyMVar
    beside w "/actions" False (putMVar recorded () *> takeMVar release) $ \there ->
        movedTo w who there $ do
            program <- programAt (later w) ["--home", folderOf w </> who, "group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
            withCreateProcess program{std_out = CreatePipe, std_err = CreatePipe} $ \_ _ _ running -> do
                timeout 60000000 (takeMVar recorded) >>= maybe (fail "the group was never sent") pure
                terminateProcess running
                _ <- waitForProcess running
                putMVar release ()

{- | Ask for a group, and stop the program at the first reading of its list that
comes after it asked about the group: it has not told of it yet.
-}
createUntold :: World -> String -> IO ()
createUntold w who = do
    reached <- newEmptyMVar
    release <- newEmptyMVar
    asked <- newMVar False
    let seen req = do
            let path = rawPathInfo req
            when (path == "/actions" || "/groups" `B.isPrefixOf` path) $ () <$ swapMVar asked True
            after <- readMVar asked
            when (after && "/lists" `B.isPrefixOf` path) $ putMVar reached () *> takeMVar release
    through w (const (pure False)) seen (const (pure ())) $ \there ->
        movedTo w who there $ do
            program <- programAt (later w) ["--home", folderOf w </> who, "group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
            withCreateProcess program{std_out = CreatePipe, std_err = CreatePipe} $ \_ _ _ running -> do
                timeout 60000000 (takeMVar reached) >>= maybe (fail "the list was never read") pure
                terminateProcess running
                _ <- waitForProcess running
                putMVar release ()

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
                    r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS body, Http.requestHeaders = kept req} manager
                    after' req
                    respond (responseLBS (Http.responseStatus r) [] (Http.responseBody r))
    standing (spare w) app use

-- | The server behind somebody who loses every new identity on the way.
cutting :: World -> (String -> IO a) -> IO a
cutting w = through w (\req -> pure (requestMethod req == "POST" && rawPathInfo req == "/kel")) (const (pure ())) (const (pure ()))

-- | The server behind somebody who does not give the list of one's groups.
listless :: World -> (String -> IO a) -> IO a
listless w = through w (pure . ("/lists" `B.isPrefixOf`) . rawPathInfo) (const (pure ())) (const (pure ()))

-- | The server, too busy to sign in one identity.
busyFor :: World -> String -> (String -> IO a) -> IO a
busyFor w who use = do
    manager <- Http.newManager Http.defaultManagerSettings
    let app req respond = do
            body <- strictRequestBody req
            if rawPathInfo req == "/sessions" && B.pack who `B.isInfixOf` LB.toStrict body
                then respond (responseLBS status429 [] "")
                else do
                    to <- Http.parseRequest (address w <> B.unpack (rawPathInfo req))
                    r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS body, Http.requestHeaders = kept req} manager
                    respond (responseLBS (Http.responseStatus r) [] (Http.responseBody r))
    standing (spare w) app use

-- | The server behind a name it was not given.
unnamed :: World -> (String -> IO a) -> IO a
unnamed w use = do
    port <- freePort
    through w{spare = port} (const (pure False)) (const (pure ())) (const (pure ())) use

-- | The server behind somebody who answers new identities as a full one does.
full :: World -> (String -> IO a) -> IO a
full w = refusingKel w status429 "{\"error\":\"tooManyWaiting\",\"detail\":\"full\"}"

-- | A server that refuses, in this way, what is sent to the histories.
refusingKel :: World -> Status -> ByteString -> (String -> IO a) -> IO a
refusingKel w status refusal use = do
    manager <- Http.newManager Http.defaultManagerSettings
    let app req respond
            | requestMethod req == "POST" && rawPathInfo req == "/kel" =
                respond (responseLBS status [] refusal)
            | otherwise = do
                body <- strictRequestBody req
                to <- Http.parseRequest (address w <> B.unpack (rawPathInfo req))
                r <- Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS body, Http.requestHeaders = kept req} manager
                respond (responseLBS (Http.responseStatus r) [] (Http.responseBody r))
    standing (spare w) app use

-- | Somebody standing at a port, while the action runs.
standing :: PortNumber -> Application -> (String -> IO a) -> IO a
standing port app use =
    -- Listening before anybody runs, so that a port not to be had is said
    -- here; and closed here, so that the next one can stand at it at once
    bracket (starting ("The passer-on at port " <> show port) listening) close $ \s ->
        bracket (forkIO (Warp.runSettingsSocket Warp.defaultSettings s app)) killThread $ \_ ->
            use ("http://127.0.0.1:" <> show port)
  where
    listening =
        bracketOnError (socket AF_INET Stream defaultProtocol) close $ \s -> do
            setSocketOption s ReuseAddr 1
            bind s (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))
            listen s 128
            pure s

{- | A server's start, ended in a limited time and, if it fails, by a sentence
that names it.
-}
starting :: String -> IO a -> IO a
starting what act =
    timeout 60000000 (try act) >>= \case
        Nothing -> fail (what <> " did not start within 60 s")
        Just (Left (e :: IOException)) -> fail (what <> " did not start: " <> show e)
        Just (Right a) -> pure a

{- | Run the server in this folder while the action runs, and give back what
it said on starting.
-}
announcedWith :: FilePath -> [String] -> IO a -> IO [String]
announcedWith folder args act =
    withCreateProcess (proc "reactivegas" args){cwd = Just folder, std_out = CreatePipe} $ \_ out _ running -> do
        handle <- maybe (fail "no output") pure out
        let upTo = do
                line <- hGetLine handle
                if "Members reach it as" `isPrefixOf` line
                    then pure [line]
                    else (line :) <$> upTo
        said <- starting ("The server in " <> folder) upTo
        _ <- act `finally` (terminateProcess running *> waitForProcess running)
        pure said

announced :: FilePath -> [String] -> IO [String]
announced folder args = announcedWith folder args (pure ())

-- | The headers a passer-on keeps.
kept :: Request -> RequestHeaders
kept = filter ((`notElem` ["Content-Length", "Transfer-Encoding"]) . fst) . requestHeaders

{- | A port nobody holds and none given before, below those the system hands
to connections of its own: one of those can be taken by a connection before
the test listens there.
-}
freePort :: IO PortNumber
freePort = do
    p <- atomicModifyIORef' nextPort (\n -> (n + 1, n))
    let bound s = bind s (SockAddrInet p (tupleToHostAddress (127, 0, 0, 1)))
    held <- try (bracket (socket AF_INET Stream defaultProtocol) close bound)
    either (\(_ :: IOException) -> freePort) (\() -> pure p) held

-- | The next port to try.
nextPort :: IORef PortNumber
nextPort = unsafePerformIO (newIORef 20000)
{-# NOINLINE nextPort #-}

-- | The lines of a history under its heading, without the day.
rows :: String -> [String]
rows = map (unwords . drop 1 . words) . drop 3 . lines

-- | A line without the day in it, which is today's.
withoutDay :: String -> String
withoutDay = unwords . filter (not . isDay) . words
  where
    isDay x = length x == 10 && x !! 4 == '-' && x !! 7 == '-'

command :: World -> String -> [String] -> IO (ExitCode, String, String)
command = commandWith ""

-- | The same, with something typed.
commandWith :: String -> World -> String -> [String] -> IO (ExitCode, String, String)
commandWith input w who args =
    programAt (later w) (["--home", folderOf w </> who] <> args) >>= (`readCreateProcessWithExitCode` input)

-- | The program, with its clock put forward.
programAt :: String -> [String] -> IO CreateProcess
programAt "" args = pure (proc "reactivegas" args)
programAt hence args = do
    -- Not through faketime itself, which is all that would be stopped
    library <- maybe (fail "faketime is not here") (pure . (</> "../lib/libfaketimeMT.so.1") . takeDirectory) =<< findExecutable "faketime"
    already <- getEnvironment
    pure (proc "reactivegas" args){env = Just ([("LD_PRELOAD", library), ("FAKETIME", hence)] <> already)}

output :: World -> String -> [String] -> IO String
output w who args = do
    (code, out, err) <- command w who args
    (code, err) `shouldBe` (ExitSuccess, "")
    pure out

-- | As 'says', where they are told as well what they had seen and is not there.
knowingly :: World -> String -> [String] -> String -> Expectation
knowingly w who args part = do
    (code, out, err) <- command w who args
    code `shouldBe` ExitSuccess
    out `shouldSatisfy` (part `isInfixOf`)
    err `shouldSatisfy` ("lacks actions you have seen" `isInfixOf`)

says, refuses :: World -> String -> [String] -> String -> Expectation
says w who args want = do
    out <- output w who args
    out `shouldSatisfy` (want `isInfixOf`)
refuses w who args want = do
    (code, _, err) <- command w who args
    code `shouldBe` ExitFailure 1
    err `shouldSatisfy` (want `isInfixOf`)

{- | Three admins and a purchase that needs all of them. These vote, in this
order and an hour apart, and then nobody signs for so long that all three are
silent. They go silent one at a time, so somewhere between only the last one
is heard. The vote is open all the same, and nothing is paid.
-}
staysOpen :: [(String, String)] -> Expectation
staysOpen ballots =
    withSystemTempDirectory "reactivegas" $ \folder -> do
        port <- freePort
        let after hence = servingLater hence [] port folder
        after "" allOfThemOnOil
        for_ (zip ["+1h", "+2h", "+3h"] ballots) $ \(hence, (who, answer)) ->
            after hence $ \w -> says w who ["purchase", "vote", "oil", answer] "still open"
        after "+20d" $ \w -> do
            says w "anna" ["group", "present"] "You signed that you are taking part."
            shown <- output w "anna" ["group", "show"]
            shown `shouldSatisfy` ("oil, opened by you: voting" `isInfixOf`)
            shown `shouldSatisfy` ("Silent, counted because they voted: " `isInfixOf`)
            shown `shouldSatisfy` (not . ("the vote said" `isInfixOf`))
            refuses w "anna" ["purchase", "pay", "oil", "--as-pledged"] "noAuthorization"

{- | Three admins, anna, bruno and elena, a purchase of oil that needs all of
them, and its question just asked.
-}
allOfThemOnOil :: World -> IO ()
allOfThemOnOil w = do
    _ <- start w "anna" ["bruno", "elena"]
    says w "anna" ["group", "change-rules", "--majority", "at-least-1/1", "--silence", "14d", "--wait", "3d"] "Proposed and approved."
    says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
    says w "anna" ["group", "make-admin", "elena"] "Proposed."
    third <- proposalOf w "make elena"
    says w "bruno" ["group", "approve", third] "Approved."
    says w "anna" ["money", "deposit", "elena", "30"] "deposited"
    says w "anna" ["purchase", "open", "oil", "--from", "mill", "--until", "2099-12-31"] "open for pledges"
    says w "elena" ["purchase", "pledge", "oil", "20"] "pledged"
    says w "anna" ["purchase", "accept", "oil", "elena"] "accepted"
    says w "anna" ["purchase", "ask", "oil"] "can vote now"

-- | Set up on the server of this world.
member :: World -> String -> IO ()
member w name = () <$ output w name ["join", "--server", address w]

-- | Create a group, and give back its identifier.
create :: World -> String -> IO String
create w who = do
    group <- last . lines <$> output w who ["group", "create", "--majority", "more-than-1/2", "--silence", "14d", "--wait", "3d"]
    -- a purchase is from a producer the group knows
    says w who ["producer", "propose", "mill", "The mill by the river"] "is written down"
    pure group

-- | Ask to join a group, and give back the request.
request :: World -> String -> String -> [String] -> IO String
request w who group more =
    last . lines <$> output w who (["join", "--server", address w, "--group", group] <> more)

-- | One's identifier in the group in use.
identifier :: World -> String -> IO String
identifier w who = concat . lines <$> output w who ["whoami"]

groupOf :: World -> String -> IO String
groupOf w who = (!! 1) . words <$> output w who ["group", "show"]

{- | The first creates a group and adds the others, and nobody names anybody.
Gives back their identifiers in the group, the founder's first.
-}
gathered :: World -> String -> [String] -> IO [String]
gathered w founder others = do
    member w founder
    group <- create w founder
    for_ others $ \o -> do
        member w o
        asked <- request w o group []
        says w founder ["group", "add", asked, "--yes"] "is a member"
    mapM (identifier w) (founder : others)

{- | The first creates a group, adds the others, and everybody names
everybody. Gives back each name with its identifier in the group.
-}
start :: World -> String -> [String] -> IO [(String, String)]
start w founder others = do
    people <- zip (founder : others) <$> gathered w founder others
    sequence_
        [ output w who ["name", i, name]
        | (who, _) <- people
        , (name, i) <- people
        , name /= who
        ]
    pure people

-- | Where a terminal keeps what each group has come to.
inSeen :: World -> String -> IO [FilePath]
inSeen w who = map (seen </>) . filter (".db" `isSuffixOf`) <$> listDirectory seen
  where
    seen = folderOf w </> who </> "seen"

-- | What a server says is new in a group to who has nothing of it.
wholly :: Http.Request -> Request -> ByteString -> Http.Manager -> IO ByteString
wholly to req _ manager =
    Http.responseBody <$> Http.httpLbs to{Http.method = requestMethod req, Http.requestBody = Http.RequestBodyLBS "{\"have\":{}}", Http.requestHeaders = kept req} manager

{- | That answer, to who asks for what comes after so many of each history. Any
other answer is as it is.
-}
whatFollows :: ByteString -> ByteString -> ByteString
whatFollows sent whole = fromMaybe whole $ do
    have <- decode sent >>= parseMaybe (withObject "asked" (.: "have")) :: Maybe (Map.Map Key Int)
    Object said <- decode whole
    Object news <- KeyMap.lookup "news" said
    let since who (Array events) = Array (foldMap pure (drop (maybe 0 (+ 1) (Map.lookup who have)) (toList events)))
        since _ other = other
    pure (encode (Object (KeyMap.insert "news" (Object (KeyMap.mapWithKey since news)) said)))

-- | Everything the server keeps, as text.
readable :: FilePath -> IO T.Text
readable folder = do
    files <- filter ("group.db" `isPrefixOf`) <$> listDirectory folder
    T.concat <$> mapM (fmap T.decodeLatin1 . B.readFile . (folder </>)) files

{- | Anna, bruno and carla are the admins of a group that dora is a member
of; the action runs while its server does.
-}
threeAdmins :: World -> (World -> IO ()) -> IO ()
threeAdmins w use = do
    _ <- start w "anna" ["bruno", "carla", "dora"]
    says w "anna" ["group", "make-admin", "bruno"] "Proposed and approved."
    says w "anna" ["group", "make-admin", "carla"] "Proposed."
    proposalOf w "make carla" >>= \p -> says w "bruno" ["group", "approve", p] "Approved."
    use w

proposalOf :: World -> String -> IO String
proposalOf w what = do
    shown <- output w "anna" ["group", "show"]
    case [p | line <- lines shown, what `isInfixOf` line, p : _ <- [words line]] of
        [p] -> pure p
        found -> fail ("proposals to " <> what <> ": " <> show found)

-- | Something done with a password typed twice.
typed :: World -> String -> String -> [String] -> IO (ExitCode, String, String)
typed w who password = commandWith (unlines [password, password]) w who

done, stopped :: IO (ExitCode, String, String) -> String -> Expectation
done r want = do
    (code, out, err) <- r
    (code, err) `shouldBe` (ExitSuccess, "")
    out `shouldSatisfy` (want `isInfixOf`)
stopped r want = do
    (code, _, err) <- r
    code `shouldBe` ExitFailure 1
    err `shouldSatisfy` (want `isInfixOf`)

serverOf :: World -> [String]
serverOf w = ["--server", address w]

-- | An offer as a file has it, of these goods.
offerOf :: [String] -> String
offerOf goods =
    "{\"note\": \"Spring prices\", \"from\": \"2026-01-01\", \"terms\": {\"minAmount\": 5000}, \"goods\": ["
        <> intercalate ", " goods
        <> "]}"

flour, eggs :: String
flour = "{\"code\": \"farina\", \"title\": \"Flour type 0\", \"measure\": \"gram\", \"price\": 120, \"per\": 1000, \"tax\": 400, \"box\": 10000}"
eggs = "{\"code\": \"eggs\", \"title\": \"Eggs\", \"measure\": \"piece\", \"price\": 30, \"per\": 1, \"tax\": 1000}"

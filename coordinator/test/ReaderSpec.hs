{- |
No sentence names its own reader. A group is written out for a reader who is
in every place a sentence puts somebody, under a name no sentence holds by
chance: no line may hold that name, but for the rows of a list.
-}
module ReaderSpec (spec) where

import Data.Char (isDigit)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Group (
    Config (..),
    Group (..),
    Mutation (..),
    Proposal (..),
    Roster (..),
    ThresholdRule (..),
    emptyGroup,
 )
import KelGroups.Vote.State (Question (..), VoteState (..))
import KelGroups.Vote.Types (QuestionKind (..))
import Reactivegas.Changes (Changes (..), Gone (..), PledgeChange (..), Why (..))
import Reactivegas.Money
import Reactivegas.Movements (CancelledBy (..), Cause (..), History (..), Line (..), Lost (..), Movement (..), Outcome (..), Over (..))
import Reactivegas.Reading (NotCounted (..), Seen (..))
import Reactivegas.Reading qualified as Reading
import Reactivegas.Report (AboutMember (..), aboutMember, accountHistory, cashHistory, purchaseHistory, report, vouched)
import Reactivegas.Report qualified as Report
import Reactivegas.Waiting (Moot (..))
import ReadingSpec (aGroupAsSeen)
import Test.Hspec

me, reader, bruno, carla :: Text
me = "Qwreader"
reader = "R"
bruno = "B"
carla = "C"

name :: Text -> Text
name x = Map.findWithDefault x x (Map.fromList [(reader, me), (bruno, "bruno"), (carla, "carla")])

-- | Each said of the reader, and of somebody else.
either' :: [Text]
either' = [reader, bruno]

{- | The lines that hold the reader's name and are no row of a list, each
said once, without the number a proposal starts with: a list puts the name
first, with a number after it.
-}
naming :: [Text] -> [Text]
naming said =
    Set.toList (Set.fromList [plain l | each <- said, l <- T.lines each, me `T.isInfixOf` l, not (row (T.words l))])
  where
    plain = T.strip . T.dropWhile isDigit . T.strip
    row (first : second : _) = first == me && T.all (\c -> isDigit c || c `elem` ("-.," :: String)) second
    row _ = False

rules' :: Config
rules' = Config{silence = 600, wait = 400, threshold = MoreThan 1 2, rulesVersion = 0}

mutations :: [Mutation]
mutations =
    [m x | m <- [Remove, Grant, Revoke, Elect], x <- [reader, bruno, carla]]
        <> [Configure rules']

{- | The group with these members and admins, these of them there, and every
change proposed by the reader and by another.
-}
groupOf :: [Text] -> [Text] -> [Text] -> Group
groupOf members' admins' there =
    emptyGroup
        { groupRoster = Roster members' admins'
        , here = Set.fromList there
        , config = rules'
        , proposals =
            [ Proposal (T.pack (show n)) by m [reader, bruno] due'
            | (n, (by, m)) <- zip [1 :: Int ..] [(by, m) | by <- either', m <- mutations]
            , due' <- [Nothing, Just 1000]
            ]
        }

-- | With the reader an admin, a member, gone, and silent.
groups :: [Group]
groups =
    [ groupOf [reader, bruno, carla] [reader, bruno] [reader, bruno, carla]
    , groupOf [reader, bruno, carla] [bruno] [reader, bruno, carla]
    , groupOf [bruno, carla] [bruno] [bruno, carla]
    , groupOf [reader, bruno, carla] [reader, bruno] [bruno, carla]
    , groupOf [reader, bruno, carla] [reader, bruno, carla] [reader, bruno, carla]
    ]

-- | Purchases each of the two opened, with every way its vote can stand.
money' :: Money
money' =
    noMoney
        { accounts = Map.fromList [(reader, 500), (bruno, -500), (carla, 0)]
        , cashBoxes = Map.fromList [(reader, 100), (bruno, -100)]
        , purchases =
            [ Purchase p buyer False [Pledge reader 100, Pledge bruno 100] [Pledge reader 100, Pledge carla 100] True
            | (p, buyer, _, _) <- questions
            ]
        , votes = (votes noMoney){openQuestions = [(p, Question Collective buyer yes no) | (p, buyer, yes, no) <- questions]}
        , bindings = [(p, ClosePermission p) | (p, _, _, _) <- questions] <> [("share", EqualShare 10)]
        }
  where
    ballots = [([], []), ([reader], []), ([], [reader]), ([bruno], [reader]), ([reader], [bruno]), ([], [bruno])]
    questions =
        [ (T.pack (show n), buyer, yes, no)
        | (n, (buyer, (yes, no))) <- zip [1 :: Int ..] [(b, v) | b <- either', v <- ballots]
        ]

changes :: Changes
changes =
    Changes
        { votedWithout = Map.fromList [("1", [reader, bruno]), ("2", [reader])]
        , takenBack = Map.fromList [("1", reader), ("2", bruno)]
        , pledgesChanged = [PledgeChange "1" by 100 200 False | by <- either']
        , stopped =
            [ Gone m by why'
            | x <- either'
            , by <- either'
            , m <- [Remove x, Grant x, Revoke x, Elect x]
            , why' <-
                [ProposerGone x, ProposerNotAdmin x, AdminCounts x, WithdrawnBy x, NotDone]
                    <> map Pointless [NotAMemberAnyMore x, NotAnAdminAnyMore x, AnAdminAlready x]
            ]
        , chosen = either'
        , rulesChanged = True
        }

seenAs :: Group -> Seen
seenAs g =
    aGroupAsSeen
        { latest = g
        , money = money'
        , time = 100
        , notCounted = [NotCounted by 40 Reading.SawOther | by <- either']
        }

lost :: [Lost]
lost = [LeftGroup, RemovedFromGroup, NotAdminAnyMore]

past :: History
past =
    History
        { movements =
            [ Movement 0 (Just x) cause' [Line k 100 100 | k <- [reader, bruno, "comune"]] [Line k v v | k <- [reader, bruno], v <- [100, -100]] who
            | x <- either'
            , who <- [[], [x], [reader, bruno]]
            , cause' <-
                [Deposited, Withdrawn, Donated, Shared, Pledged "wine", PledgeChanged "wine", PledgeRefused "wine", RestBack "wine", Handed x]
                    <> map (PurchaseCancelled "wine") (ByBuyer : ByVote : map BuyerGone lost)
                    <> map (CashTaken x) lost
                    <> map (AccountToFund x) lost
            ]
        , over =
            [ Over "oil" x [Pledge x 100] [Pledge x most] 0 (Just x) outcome' toTheFund Nothing [] 1
            | x <- either'
            , toTheFund <- [[], [x]]
            , outcome' <- Paid : map Cancelled (ByBuyer : ByVote : map BuyerGone lost)
            , most <- [100, 150]
            ]
        , fixed = []
        , replayed = noMoney
        , endings = []
        , decidedRecords = []
        , timesOver = mempty
        }

spec :: Spec
spec = describe "what is said to the reader never names them" $ do
    it "the group as a page of text" $
        naming (concat [report (const "") reader name changes gone [] (seenAs g) | g <- groups, gone <- [False, True]])
            `shouldBe` []

    it "the history of an account and of the common fund" $
        naming (cashHistory reader name (const "today") reader past <> concat [accountHistory reader name (const "today") k past | k <- [reader, bruno, "comune"]])
            `shouldBe` []

    it "the purchases that are over" $
        naming (purchaseHistory reader name (const "today") (\_ _ -> []) past) `shouldBe` []

    it "speaks to the reader of what they signed, and not then about them" $ do
        let mine = filter ("You, " `T.isPrefixOf`) (map T.strip (concatMap T.lines (report (const "") reader name changes False [] (seenAs (head groups)))))
        map (snd . T.breakOn ": ") mine `shouldBe` [": you saw other accounts"]
        vouched True me "choir" `shouldBe` "This is you, from the group choir (checked)."

    it "what a command says of a member" $
        naming
            ( map (aboutMember True me) [TellsAccepted 500, TellsRefused, TellsAcceptedBefore 500, TellsNoneWaits, TellsMember]
                <> [Report.notOpen reader name "oil" paid (Just reader) | paid <- [False, True]]
                <> map (Report.describe reader name) mutations
                <> [vouched True me "choir"]
            )
            `shouldBe` []

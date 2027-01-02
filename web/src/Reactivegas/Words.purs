-- | Everything the page says, as a type: a language that lacks a sentence does
-- | not compile. A new language is a new module with one value of 'Words',
-- | and its place in the list of languages.
module Reactivegas.Words
  ( Words
  , Refusals
  , refused
  ) where

import Prelude

import Data.Maybe (fromMaybe)
import Data.String as String
import Foreign.Object as Object
import Reactivegas.Past.Words as Past
import Reactivegas.Rules (Trouble)
import Reactivegas.Assistant.Words as Assistant
import Reactivegas.Days.Words as Days
import Reactivegas.Opinions.Words as Opinions
import Reactivegas.Supply.Words as Supply

type Words =
  { code :: String
  , own :: String
  , language :: String
  , talk ::
      { title :: String
      , none :: String
      , write :: String
      , tooLong :: String
      , stays :: String
      , send :: String
      , done :: String
      , fromHere :: String
      , new :: Int -> String
      , waiting :: Int -> String
      , over :: String -> String
      , reachBuyer :: String -> String
      }
  , reach ::
      { tooLong :: String
      , notSaid :: String
      , title :: String
      , what :: String
      , none :: String
      , choose :: String
      , phone :: String
      , email :: String
      , other :: String
      , which :: String
      , number :: String
      , address :: String
      , name :: String
      , write :: String
      , add :: String
      , remove :: String -> String
      , takeAway :: String
      , stays :: String
      , told :: String
      , taken :: String
      }
  , help ::
      { title :: String
      , open :: String
      , close :: String
      , pages :: String
      , servers :: String
      , next :: String
      , reading :: String
      , unread :: String
      , what :: String
      , explained :: String
      , explainedWhat :: String
      , on :: String
      , off :: String
      , show :: String
      , hide :: String
      }
  -- | Being told on this device that something waits
  , alerts ::
      { title :: String
      , what :: String
      , says :: String
      , start :: String
      , stop :: String
      , on :: String
      , off :: String
      , denied :: String
      , unable :: String
      , install :: String
      , installFirst :: String
      , installThen :: String
      , installLast :: String
      , started :: String
      , stopped :: String
      , notStarted :: String
      , notAllowed :: String
      , notStopped :: String
      , waits :: String
      , waitsIn :: String -> String
      }
  , past :: Past.Words
  , supply :: Supply.Words
  , days :: Days.Words
  , assistant :: Assistant.Words
  , opinions :: Opinions.Words
  , working :: String
  , choose :: String
  , amount :: Number -> String
  -- | The reader, where a sentence would hold another's name: after a word
  -- | such as "by", and in a list after a colon
  , you :: { them :: String, listed :: String }
  , nobody :: String
  , day :: Int -> String
  , hour :: Int -> String
  , minute :: Int -> String
  , noTime :: String
  , and :: String
  , join ::
      { title :: String
      , explain :: String
      , button :: String
      , already :: String
      , alreadyWhy :: String
      -- what all this is for, and the other way in
      , what :: String
      , invited :: String
      , secret :: String
      , openIt :: String
      , link :: String
      , openLink :: String
      -- where an identity that is not here may be
      , elsewhere :: String
      }
  -- joining by a link: what the link says is the word of who made it
  , invite ::
      { somebody :: String
      , forAll :: String
      , whoAdds :: String -> String
      , invited :: String
      , invitedTo :: String -> String
      , invitedBy :: String -> String
      , explain :: String
      , yourName :: String
      , ask :: String
      , askOne :: String -> String
      , member :: String
      , send :: String
      , copyAgain :: String
      , sendAgain :: String
      , waiting :: String
      , waitingFor :: String -> String
      , waitingHow :: String
      , waitingFrom :: String -> String
      , invitationText :: String
      , requestText :: String -> String
      , claims :: String -> String
      -- the name, and the first characters of who goes by it already
      , namesake :: String -> String -> String
      , sent :: String
      , copied :: String
      , select :: String
      , notWhole :: String
      , notARequest :: String
      , unheardTitle :: String
      , unheard :: String
      , tryAgain :: String
      , leaveLink :: String
      , openingTitle :: String
      , opening :: String
      , onlyAdmin :: String
      , elsewhere :: String
      , unproven :: String
      , already :: String
      , byHandAdd :: String
      , byHandSend :: String
      , recognised :: String
      , noName :: String
      , oneStep :: String
      , sendFirst :: String -> String
      , sendFirstAny :: String
      , pasteTo :: String -> String
      , pasteToAny :: String
      , alone :: String
      , aloneWhy :: String
      }
  -- the first card of who has just come in
  , welcome ::
      { title :: String
      , youAreIn :: String -> String
      , giveCash :: String -> String
      , lookAround :: String
      }
  -- the screen of who has just made their identity, before anything of a group
  , first ::
      { title :: String
      , what :: String
      , how :: String
      , file :: String
      , copy :: String
      , here :: String
      , locked :: String
      , fileWhat :: String
      , copyWhat :: String
      , risk :: String
      , goOn :: String
      }
  -- starting a group: one question to a screen, then what was answered
  , start ::
      { yes :: String
      , left :: String
      , begin :: String
      , next :: String
      , back :: String
      , nameAsk :: String
      , nameWhy :: String
      , nameExample :: String
      , chosen :: String
      , named :: String -> String
      , noName :: String
      , later :: String
      }
  , newAdmin ::
      { ended :: String
      , stays :: String
      , became :: String
      , can :: String
      , understood :: String
      }
  , identity ::
      { title :: String
      , secret :: String
      , whereIt :: String
      , copyThere :: String
      , copyNotThere :: String
      , copyUnknown :: String
      , mayLose :: String
      , lockedHow :: String
      , onlyHere :: String
      -- the same, on the card's one line when it is shut
      , onlyHereShort :: String
      , adminWhy :: String
      , about :: String
      , password :: String
      , again :: String
      , writeDown :: String
      , show :: String
      , hide :: String
      , showIt :: String
      , hideIt :: String
      , safe :: String
      , fileSaved :: String
      , fileNotSaved :: String
      , suggest :: String
      , saveFile :: String
      , copyName :: String
      , updateCopy :: String
      , leaveCopy :: String
      , deleteCopy :: String
      , lost :: String
      , replaceHow :: String
      , replaceCopy :: String
      , passwordSeen :: String
      , replaceMaybeCopy :: String
      , replace :: String
      , replaceNow :: String
      , replaced :: String
      , bring :: String
      , itsPassword :: String
      , nameOfCopy :: String
      , openCopy :: String
      , file :: String
      , chooseFile :: String
      , fileWord :: String
      , noFile :: String
      , openFile :: String
      , passwordOfFile :: String
      }
  , entrance ::
      { name :: String
      , groupIdentifier :: String
      , startTitle :: String
      , firstAdmin :: String
      , create :: String
      }
  , called ::
      { title :: String
      , now :: String -> String
      , letters :: String -> String
      , name :: String
      , save :: String
      , proves :: String
      , officialTitle :: String
      , officialWhat :: String
      , officialOn :: String
      , officialOff :: String
      , officialShow :: String
      , officialHide :: String
      }
  , groups ::
      { title :: String
      , nameForAll :: String
      , whoNames :: String
      , nowCalled :: String -> String
      , sayName :: String
      , none :: String
      , askTitle :: String
      , askExplain :: String
      , ask :: String
      , introduceBy :: String
      , introduceNone :: String
      , introduceNote :: String
      , change :: String
      , member :: String
      -- the address of the other server
      , elsewhere :: String -> String
      , cameHere :: String
      , openHere :: String -> String
      , notMember :: String
      , putAway :: String
      , putBack :: String
      , unsent :: String
      , name :: String
      , yourIdentifier :: String
      , sendRequest :: String
      , willBeAsked :: String
      , copyRequest :: String
      , notAdded :: String
      , noMore :: String
      , notRemoved :: String
      , askAgain :: String
      , preparing :: String
      , notSentTitle :: String
      , notSent :: String
      , sendAgain :: String
      }
  , adding ::
      { who :: String
      , noIntroduction :: String
      -- the name of who introduces, and of the group
      , checked :: String -> String -> String
      , checkedYou :: String -> String
      , unchecked :: String -> String
      , notInThatGroup :: String
      , notOfThisRequest :: String
      , notAMemberThere :: String
      , notSignedByThem :: String
      , add :: String
      , notNow :: String
      , bare :: String
      }
  , letter ::
      { title :: String
      , explain :: String
      -- what is to come, said before anything is written
      , road :: Array String
      -- the yes is for one identity
      , keepHere :: String
      -- before the address of the page, in the email
      , comeBack :: String
      , name :: String
      , who :: String
      , history :: String
      , place :: String
      , why :: String
      , fillIn :: String
      , write :: String
      , copy :: String
      , otherwise :: String -> String
      , identifier :: String
      , lookAgain :: String
      , notYet :: String
      , also :: String
      , ownServer :: String
      , ownServerAt :: String
      , theGroup :: String
      , whoWeAre :: String
      , itsHistory :: String
      , whereItIs :: String
      , whySwitch :: String
      , toAllow :: String
      , firstAdmin :: String
      , subject :: String -> String
      }
  , owner ::
      { title :: String
      , explain :: String
      , anybody :: String
      , elsewhere :: String
      , bring :: String
      , worn :: String
      , terminal :: String
      , noOwner :: String
      , takeOverTitle :: String
      , takeOverExplain :: String
      , again :: String
      , againTitle :: String
      , againExplain :: String
      , pin :: String
      , choose :: String
      , takeOver :: String
      , ifLost :: String
      , asksTitle :: String
      , asksExplain :: String
      , password :: String
      , allow :: String
      , notNow :: String
      , show :: String
      , byHand :: String
      , identifier :: String
      , nobody :: String
      , created :: String
      , waiting :: String
      , disallow :: String
      , toGroups :: String
      , ownGroup :: String
      , writePin :: String
      , writePassword :: String
      , writeIdentifier :: String
      , wrongPassword :: String
      , tookOver :: String
      , allowed :: String
      , allowedAlready :: String
      , disallowed :: String
      , usedAlready :: String
      }
  , settings ::
      { needsWhy :: String
      , needsExample :: String
      , needsUnsure :: String
      , silenceWhy :: String
      , silenceExample :: String
      , silenceUnsure :: String
      , waitWhy :: String
      , waitExample :: String
      , waitUnsure :: String
      , needs :: String
      , moreThanHalf :: String
      , twoThirds :: String
      , everyone :: String
      , silence :: String
      , wait :: String
      , needsHelp :: String
      , electionNever :: String
      , bothPeriods :: String -> String -> String
      , electionTime :: String -> String
      , needsShort :: String
      -- the lines that open what a rule screen does not say outright
      , counted :: String
      , allStop :: String
      , silenceShort :: String
      , waitShort :: String
      , other :: String
      , days :: String
      , now :: String -> String
      , silenceHelp :: String
      , waitHelp :: String
      -- a threshold: more than, or at least, this fraction
      , threshold :: Boolean -> String -> String
      , before :: String -> String
      , aPurchaseNeeds :: String -> String
      , peopleNeed :: String
      , silentAfter :: String -> String
      , silentWaits :: String -> String
      , silentStops :: String -> String
      , mostPaid :: String
      , bySpending :: String
      , notHere :: Int -> String
      }
  , account ::
      { title :: String
      , stalled :: String -> String
      , outside :: String
      , setAside :: String -> String
      , youHold :: String -> String
      , youOwed :: String -> String
      -- once there is some: how more gets there, and how it comes back
      , moreOrBack :: String
      , putMoney :: String
      , recordedBy :: String -> String
      , anotherRecords :: String
      , secondAdmin :: String
      , silent :: String
      , present :: String
      , presentTitle :: String
      , chooseAdmin :: String
      }
  , purchase ::
      { openTitle :: String
      , name :: String
      , open :: String
      , openedBy :: String -> String -> String
      , votedYes :: String
      , voting :: String
      , whatVoted :: String
      , meanwhile :: String
      , votedNo :: String
      , collecting :: String
      , voteTaken :: String -> String
      , voteTakenYou :: String
      , waiting :: String -> String -> String
      , amount :: String
      , newAmount :: String
      , pledge :: String
      , changeMine :: String
      , changeThis :: String
      , onlyBuyer :: String -> String
      -- where a pledge is the most a member pays
      , mostYouPay :: String
      , acceptedAgain :: String -> String
      -- closing: what each part came to
      , toClose :: String
      -- a payment is for good: the prices can still be others than the offer's
      , billInHand :: String
      -- to another admin, who would look for the buttons
      , onlyOpener :: String -> String
      -- what it is paid from, and what if it is not enough
      , fromYourCash :: String -> String
      , closeWhy :: String
      -- whose, and how much they pledged
      , part :: String -> String -> String
      , allAsPledged :: String
      , otherPrices :: String
      , realPrices :: String
      , workOut :: String
      , spentSoFar :: String -> String -> String
      , closeNow :: String
      -- a pledge accepted at nothing: the buyer gave it back
      , gaveBack :: String -> String
      , gaveBackOwn :: String
      , accept :: String
      , refuse :: String
      , ask :: String
      -- the total it takes
      , pay :: String -> String
      , close :: String
      , cancel :: String
      , stopping :: String
      -- who changed it, from what, to what
      , changedYours :: String -> String -> String -> String
      , changedOwn :: String -> String -> String
      , refusedYours :: String -> String -> String
      -- the admins who did not count
      , votedWithout :: String -> String
      -- the reader among them, and the others if any
      , votedWithoutYou :: String -> String
      }
  , vote ::
      { tally :: String -> String -> String
      , noMoreAdmin :: String -> String
      -- to an admin who has not voted and finds no buttons any more
      , decidedAlready :: String
      , yes :: String
      , no :: String
      , missing :: Int -> String
      , stillToVote :: String -> String
      , quiet :: String -> String -> String
      , notCounted :: String -> String
      , countedSilent :: String -> String
      , removeSilent :: String -> String
      -- who said no, when the yes it needs cannot be had without them
      , onlyIfChanged :: String -> String
      -- the silent admins who can still make it pass
      , silentCanReturn :: String -> String
      , takeBack :: String
      , whatTakingBack :: String
      , youCanCancel :: String
      , buyerCanCancel :: String -> String
      }
  , members ::
      { title :: String
      -- the reader, where the others go by their names
      , you :: String
      , newMember :: String
      , find :: String
      , notFound :: String
      , add :: String
      , admin :: String
      , holds :: String -> String
      , pledged :: String -> String
      , silent :: String
      , name :: String
      , save :: String
      , official :: String -> String
      , useOfficial :: String
      , remove :: String
      , removing :: String
      , revoking :: String
      , adminsPropose :: String -> String
      , revoke :: String
      , grant :: String
      , elect :: String
      , already :: String
      , alreadyChosen :: String
      }
  , cash ::
      { title :: String
      , member :: String
      , deposit :: String
      , withdraw :: String
      , collect :: String
      -- who hands it over, what they hold, and what is being recorded
      , over :: String -> String -> String -> String
      , anyway :: String
      -- an admin is chosen: whose money it is, and where the group's cash is
      , theirOwn :: String -> String -> String
      , mistaken :: String
      , putRight :: String
      }
  -- the group's cash, from one admin to another
  , between ::
      { title :: String
      , what :: String
      , from :: String
      , byReceiver :: String
      , gave :: String
      , onlyYou :: String
      , pocket :: String -> String
      , madeOf :: { all :: String, accounts :: String, aside :: String, fund :: String } -> String
      }
  , fund ::
      { title :: String
      , donate :: String
      , fromYours :: String -> String
      , each :: String
      , voteOn :: String -> String
      , saidYes :: String -> String
      , returnIt :: String
      , whose :: String
      -- what the share comes to in all, and what the fund holds
      , tooMuch :: String -> String -> String
      -- where it goes back whole, by what each member spent
      , bySpending :: String
      , sharedNow :: String
      , youNotIn :: String
      , stays :: String -> String
      -- who, what they get, and what they spent
      , partOf :: String -> String -> String -> String
      , partFor :: String -> String -> String
      , nothingBought :: String -> String
      , nothingToShare :: String
      , belowZero :: String
      , tooLittle :: String -> String
      , adminsAsk :: String
      , askSharing :: String
      , voteSharing :: String
      , saidYesSharing :: String
      , shareOut :: String
      }
  -- why a button signed nothing: what the group says now
  , changed ::
      -- whose pledge, what the button showed, and what it is now
      { pledge :: String -> String -> String -> String
      , accepted :: String -> String -> String
      , notWaiting :: String -> String
      -- one's own pledge: what the button showed, and what it is now
      , yours :: String -> String -> String
      -- who accepted it, and at what
      , acceptedYours :: String -> String -> String
      , acceptedMeanwhile :: String -> String -> String
      , acceptedOwn :: String -> String
      , yoursAccepted :: String -> String
      , yoursGone :: String
      -- whose order, what it came to on the button, and what it does now
      , order :: String -> String -> String -> String
      , yourOrder :: String -> String -> String
      -- the goods of an order are others than those read
      , orderNow :: String -> String
      , yourOrderNow :: String
      -- the accepted pledges now, and what the button showed
      , total :: String -> String -> String
      -- who holds the cash, what the button showed, and what they hold now
      , holds :: String -> String -> String -> String
      -- the purchase, and who
      , paidBy :: String -> String -> String
      , closedBy :: String -> String -> String
      , gone :: String
      -- a purchase that ended while one was writing an order in it
      , overMeanwhile :: String -> String
      , requestOpened :: String -> String
      , openedMeanwhile :: String -> String -> String
      , openedMeanwhileYou :: String -> String
      , requestGone :: String -> String
      , voteOver :: Boolean -> String
      , voteTakenBack :: String
      , voting :: String
      , returned :: String
      , partsNow :: String
      , rules :: String
      }
  , proposals ::
      { title :: String
      , none :: String
      , by :: String -> String -> String
      , takesEffect :: String -> String
      -- the wait of a decision that has not begun, and the button that begins it
      , waitToStart :: String -> String
      , startWait :: String
      , approve :: String
      , yoursCounts :: String
      , yoursNotCounted :: String
      , proposerNotCounted :: String -> String
      , proposerApart :: String
      , sayingNo :: String
      , endWith :: String -> String -> String
      , endWithYou :: String -> String
      , oneMore :: String
      , waitsFor :: Int -> String -> String
      , quiet :: String -> String -> String -> String
      , thenYours :: String -> String
      -- before the names of the parts where something else is voted on
      , elsewhere :: String
      , remove :: String -> String
      , grant :: String -> String
      , revoke :: String -> String
      , elect :: String -> String
      , removeYou :: String
      , grantYou :: String
      , revokeYou :: String
      , electYou :: String
      , configure :: String -> String
      , unknown :: String
      , move :: String -> String
      , signsWith :: String -> String
      , compareKey :: String
      -- what removing somebody else does to the money
      , removing ::
          { account :: String -> String -> String
          , nothing :: String -> String
          , cash :: String -> String -> String
          , owed :: String -> String -> String
          , purchases :: String -> String -> String
          , pledged :: String -> String -> String
          }
      -- the same, to the one who would be removed
      , removingYou ::
          { account :: String -> String
          , nothing :: String
          , cash :: String -> String
          , owed :: String -> String
          , purchases :: String -> String
          , pledged :: String -> String
          }
      -- the same of the cash, when only the admin role would end: the account
      -- and the pledges stay theirs
      , nothingHeld :: String -> String
      , nothingHeldYou :: String
      , adminsDecide :: String
      , ballotsStay :: String -> String -> String
      , ballotsStayYou :: String -> String
      , revoking :: { cash :: String -> String -> String, owed :: String -> String -> String }
      , revokingYou :: { cash :: String -> String, owed :: String -> String }
      , aboutYou :: String
      , oneAboutYou :: String
      , mootGone :: String -> String
      , mootGoneYou :: String
      , mootNotAdmin :: String -> String
      , mootNotAdminYou :: String
      , mootAdmin :: String -> String
      , mootAdminYou :: String
      , overtaken :: String
      , overtakenYours :: String
      , stopped :: String -> String -> String -> String
      , nothingChanged :: String -> String -> String
      , notMember :: String -> String
      , notMemberYou :: String
      , notAdmin :: String -> String
      , notAdminYou :: String
      , adminCounts :: String -> String
      , adminCountsYou :: String
      , alreadyAdmin :: String -> String
      , alreadyAdminYou :: String
      , withdrawn :: String -> String
      , withdrawnYou :: String
      , notDone :: String
      , byDonation :: String
      , chosen :: String -> String
      , chosenYou :: String
      }
  , rules ::
      { title :: String
      , changed :: String
      , change :: String
      , adminsChange :: String -> String
      , voted :: String
      , pending :: String
      , pendingYours :: String
      , propose :: String
      -- the newer rules for the money, while the group is on older ones
      , newer :: String
      -- what a pledge becomes, for a group that has not that yet
      , newerPledges :: Array String
      , newerSharing :: String
      , newerProducers :: String
      , newerKept :: String
      , newerAdmins :: String
      , newerPropose :: String
      , newerProposed :: String
      }
  , unproven ::
      -- how many admins have signed for what a newcomer sees, of how many
      { confirmed :: Int -> Int -> String
      -- who let this person in, and the admins who have not signed since
      , confirming :: String -> Array String -> String
      , title :: String
      , explain :: String
      -- who signed it, how long ago, and why it does not count
      , signed :: String -> String -> String -> String
      , signedYou :: String -> String -> String
      , notReadable :: String
      , sawOther :: String
      -- the same of what the reader signed, and when nothing else is listed
      , sawOtherYou :: String
      , explainYou :: String
      , againstTheRules :: String
      }
  , group ::
      { title :: String
      -- said where reading a group this browser never read takes long
      , opening :: String
      , share :: String
      , copyIdentifier :: String
      , readAgain :: String
      , twice :: Array String -> String
      , leave :: String
      , leaveTitle :: String
      -- what the reader is in the group; the admins, for who is not one
      , youAdmin :: String
      , youOnlyAdmin :: String
      , youMember :: String -> String
      , leaveFirst :: String
      , leaveWhy :: String
      , leaving :: String -> String
      , leavingCash :: String -> String
      , leavingOwed :: String -> String
      , leavingPurchases :: String -> String
      , leavingPledged :: String -> String
      , leavingPledgedHow :: String -> String
      , leaveChanged :: String
      , leaveNow :: String
      , stay :: String
      , leavingStale :: String
      , leavingReread :: String
      , leavingAfter :: String
      , leavingOpinions :: String -> String
      , leavingNothing :: String
      , leavingBack :: String -> String
      , sameIdentifier :: String
      }
  , missing ::
      { pledgesWaiting :: String
      , cancelWaiting :: String
      , fundNegative :: String
      , fundShort :: String -> String
      , lastAdmin :: String
      , emptyAccount :: String
      , emptyAccountAdmin :: String
      , emptyAccountOnlyAdmin :: String
      , nobodyElse :: String
      , nothingHeld :: String
      }
  , done ::
      { identifierCopied :: String
      , emailCopied :: String
      , groupCopied :: String
      , called :: String
      , groupNamed :: String
      , groupStarted :: String
      , savedToFile :: String
      , savedToFileToo :: String
      , copyLeft :: String
      , copyUpdated :: String
      , copyDeleted :: String
      , keyReplaced :: String
      , copyHasKey :: String
      , identityHere :: String
      , groupThere :: String
      , groupUnnamed :: String
      , memberThere :: String
      , introductionLost :: String
      , identityOld :: String
      , canVote :: String
      , voteTakenBack :: String
      , paid :: String -> String
      -- what was spent, and what went back
      , closed :: String -> String -> String
      -- what was pledged, and whose: one's own is said apart
      , pledgeAccepted :: String -> String -> String
      , yoursAccepted :: String -> String
      , pledgeRefused :: String -> String -> String
      , yoursRefused :: String -> String
      , pledged :: String -> String
      , pledgeChanged :: String -> String -> String
      , yoursChanged :: String -> String
      , cancelled :: String
      , opened :: String
      , votedYes :: String
      , votedNo :: String
      , added :: String
      , proposed :: String
      , proposedThis :: String -> String
      , canVoteToo :: String
      , deposited :: String -> String -> String
      , withdrawn :: String -> String -> String
      , collected :: String -> String -> String
      , donated :: String -> String
      , shared :: String
      , waitStarted :: String
      , returned :: String
      , approved :: String
      , present :: String
      , left :: String
      , leftFund :: String -> String
      , leftCash :: String -> String
      , leftPurchases :: String -> String
      , putAway :: String
      , requestReady :: String
      , olderRequest :: String
      , olderFounder :: String
      , requestCopied :: String
      , downloaded :: String
      , started :: String
      , alreadyHere :: String
      , waits :: String
      , comeSigned :: String
      , identityWaiting :: String
      , olderSent :: String
      }
  -- a group's copy, and a group taken to another server
  , moved ::
      { download :: String
      , downloadNote :: String
      , moveTitle :: String
      , address :: String
      , propose :: String
      , before :: String -> String
      , confirm :: String
      , notNow :: String
      , title :: String
      , gone :: String -> String
      , openThere :: String
      , takeIdentity :: String
      , notThereYet :: String
      , wereIn :: String
      , wereInWhy :: String
      , already :: String
      , theirKey :: String -> String
      , startTitle :: String
      , startExplain :: String
      , file :: String
      , start :: String
      , askFirst :: String -> String
      , subject :: String
      , memberAlready :: String
      , untakenTitle :: String
      , untaken :: String
      , notHereTitle :: String
      , notHereWaiting :: String
      , notHere :: String
      , knownAt :: String -> String
      , keyReplaced :: String
      }
  -- a group that waits for its admins on a server, or that came by them
  , elsewhere ::
      { waitingTitle :: String
      , waits :: String -> String
      , knownAt :: String -> String
      , fromFile :: String
      , signedUpTo :: String -> String -> String
      , admins :: String -> String
      , noneSaid :: String
      , haveSaid :: String -> String
      , more :: Int -> String
      , youSaid :: String
      , firstSign :: String
      , youSign :: String
      , sign :: String
      , questionTitle :: String
      , came :: String -> String
      -- the day, and the address it came from
      , cameFrom :: String -> String -> String
      -- the address it came to, which is not this one, and the day
      , cameThere :: String -> String -> String
      , lacks :: String
      , nothingLost :: String
      -- how many actions, and the day of the first
      -- which actions are missing, where it is known, or nothing
      , which :: Int -> String -> String -> String
      , waitsWithout :: String -> String
      , chosen :: String -> String
      , dropped :: String
      , stillHere :: String
      , adminsThen :: String -> String
      , gone :: String -> String
      , nothingReplaced :: String
      , goOn :: String
      , notThisOne :: String
      , nothingSigned :: String
      }
  -- what is said of a server that no longer has what was seen
  , server ::
      { title :: String
      , otherKey :: String -> String
      , accept :: String
      , adminsAccept :: String
      , acceptKey :: String -> String
      , unsigned :: String
      , hadSigned :: Int -> String -> String
      , anotherHadSigned :: Int -> String -> String
      , saveSigned :: String
      , saveProof :: String
      , proofSaved :: String
      , keyNotKnown :: String -> String
      , itsKey :: String
      }
  , aged :: { title :: String, why :: String, open :: String, slow :: String }
  , kept ::
      { title :: String
      , shown :: String -> String
      , goesOn :: String
      , adminsNext :: String
      , talkTo :: String -> String
      , save :: String
      , saved :: String
      , nothingSigned :: String
      , cardTitle :: String
      , here :: String
      , hereWhole :: String
      , inAFile :: String
      , remove :: String
      , removed :: String
      , none :: String
      , allow :: String
      , keptNow :: String
      , cannot :: String
      , notThere :: String
      , held :: String -> String
      , notYet :: String
      , hasMissing :: String
      , hasSome :: String
      , lastOne :: String
      , removeAnyway :: String
      , leaveIt :: String
      }
  , lost ::
      { title :: String
      , keyTitle :: String
      , keys :: String -> String
      , missing :: Int -> String -> String
      , withheld :: String
      , withheldByAnother :: String
      , who :: String
      , kept :: String
      , notKept :: String
      , nothingSigned :: String
      , before :: String -> String
      }
  , parts ::
      { title :: String
      , assistant :: String
      , purchases :: String
      , producers :: String
      , money :: String
      , group :: String
      , you :: String
      , waiting :: Int -> String
      , needsYou :: String
      , yourMoney :: String
      , nothingOpen :: String
      , whoOpens :: String -> String
      , openNow :: String
      , more :: String
      , close :: String
      , pick :: String
      }
  -- why something is in a list, or how it stands
  , why ::
      { vote :: String
      , shareOut :: String
      , orders :: Int -> String
      , pledges :: Int -> String
      , uneven :: String
      , pay :: String
      , wished :: String
      , producerVote :: String
      , producerVoted :: String
      , nameless :: String
      , asks :: String
      , openedBy :: String -> String
      , ordered :: String -> String
      , notOrdered :: String
      , haveOrdered :: String
      , pledged :: String -> String
      , notPledged :: String
      , yourPledge :: String
      , pledgesTitle :: String
      , people :: Int -> String
      , stop :: String
      }
  , problem ::
      { copyName :: String
      , purchaseName :: String
      , whoseCash :: String
      , chooseFile :: String
      , chooseFirst :: String
      -- closing a purchase: whose figure is missing
      , figureMissing :: String -> String
      , writeDays :: String
      , writePassword :: String
      , differentPasswords :: String
      , repeatPassword :: String
      , openerOfCopy :: String
      , passwordOfFile :: String
      , groupNotYours :: String
      , tooLong :: String
      , cannotWrite :: String
      , amount :: String
      , somebodyElse :: String
      , cannotCopy :: String
      , nothingSent :: String -> String
      , notPaid :: String -> String
      , purchaseClosed :: String
      , cannotPay :: String
      , ordersChanged :: String
      , identifierNeeded :: String
      , copyNeedsKey :: String
      , copyWithoutKey :: String
      , other :: String -> String
      , groupNeeded :: String
      , notSynced :: String -> String
      , unanswered :: String
      -- the group, and why
      , notReplaced :: String -> String -> String
      , notReplacedYet :: String -> String
      , notReplacedOne :: String -> String -> String -> String
      , oldKeyStays :: String -> String -> String
      , newBeside :: String -> String
      , newBesides :: String -> String
      , tellAdmin :: String
      , olderKept :: String -> String
      , keepsOld :: String -> String
      , pressAgain :: String
      , movedTo :: String -> String
      , movedElsewhere :: String -> String
      }
  , refusals :: Refusals
  }

-- | A sentence for every name a refusal can have, from the server or from the
-- | rules: what is wrong, and what can be done.
type Refusals =
  { notAGroupAction :: String
  , noSuchGroup :: String
  , notAMember :: String
  , prevNotHead :: String
  , groupExists :: String
  , timeBeforeLast :: String
  , timeAhead :: String
  , timeTooOld :: String
  , invalidConfig :: String
  , notAnAdmin :: String
  , memberNotHosted :: String
  , alreadyMember :: String
  , targetNotMember :: String
  , alreadyAdmin :: String
  , targetNotAdmin :: String
  , lastAdmin :: String
  , noSuchProposal :: String
  , alreadyApproved :: String
  , notADraft :: String
  , ownProposal :: String
  , notProposer :: String
  , adminPresent :: String
  , candidateSilent :: String
  , unexpectedEventKind :: String
  , saidMismatch :: String
  , prefixNotSaid :: String
  , inceptionNotFirst :: String
  , missingNextCommitment :: String
  , thresholdOutOfRange :: String
  , witnessesPresent :: String
  , foreignPrefix :: String
  , notTipSuccessor :: String
  , commitmentNotRevealed :: String
  , invalidSignatures :: String
  , alreadyHosted :: String
  , unhosted :: String
  , notDecodable :: String
  , badRequest :: String
  , badQuery :: String
  , tooLarge :: String
  , wroteTooMuch :: String
  , status413 :: String
  , status429 :: String
  , status500 :: String
  , status502 :: String
  , status503 :: String
  , status504 :: String
  , notAllowed :: String
  , notTheOwner :: String
  , wrongPin :: String
  , noPinTaken :: String
  , noCopy :: String
  , notAChange :: String
  , notYours :: String
  , wrongTime :: String
  , nameTaken :: String
  , olderChange :: String
  , tooManyCopies :: String
  , tooManyTries :: String
  , signerNotAdmin :: String
  , signerNotReferente :: String
  , signerNotOwner :: String
  , signerIsSubject :: String
  , purchaseExists :: String
  , noSuchPurchase :: String
  , noSuchPledge :: String
  , alreadyPledged :: String
  , amountNotPositive :: String
  , amountNegative :: String
  , balanceTooLow :: String
  , memberBalanceTooLow :: String
  , commonFundTooLow :: String
  , commonFundNegative :: String
  , purchaseNotPermitted :: String
  , pledgesPending :: String
  , noAuthorization :: String
  , questionIdUsed :: String
  , voterNotAdmin :: String
  , noSuchQuestion :: String
  , voterNotDesignee :: String
  , signerNotProposer :: String
  , notAnEvent :: String
  , notAQuestion :: String
  , groupNotBelievable :: String
  , groupOfBefore :: String
  , trialRules :: String
  , newerRules :: String
  , newerRecipe :: String
  , noKeyYet :: String
  , noKeyFor :: String
  , historyNotBelievable :: String
  , wrongKeys :: String
  , wrongPassword :: String
  , answerNotUnderstood :: String
  , noAnswer :: String
  , nothingRecorded :: String
  , pressLost :: String
  , rulesFailed :: String
  , notRecorded :: String
  , notKnown :: String
  , oldKeys :: String
  , notAFile :: String
  , noList :: String
  , tooManyLists :: String
  , tooManyOwnLists :: String
  , noSecret :: String
  , notARequest :: String
  , notAnIdentifier :: String
  , damagedRequest :: String
  , madeForAnotherGroup :: String
  , requestTooLarge :: String
  , notAFounder :: String
  , alreadyThere :: String
  , keyOfAnotherServer :: String
  , alreadyAccepted :: String
  , movedAway :: String
  , olderRules :: String
  , rulesNotHere :: String
  , inClear :: String
  , notLocked :: String
  , keyNeeded :: String
  , keyNotForThem :: String
  , noGroupNamed :: String
  , noQuantumKey :: String
  , unknownRecipe :: String
  , notAsKeriWrites :: String
  , tooManyWaiting :: String
  , tooManyAfterRemoval :: String
  , notProven :: String
  , wrongServerName :: String
  , notSignedIn :: String
  , notYourHistory :: String
  , notInThisGroup :: String
  , notStarted :: String
  , notACopy :: String
  , notAnAddress :: String
  , notAServerKey :: String
  , stillServed :: String
  , badHistory :: String
  , newerKind :: String
  , notOfThisGroup :: String
  , diverges :: String
  , waitingForAdmins :: String
  , groupIsHere :: String
  , alreadySaid :: String
  , signedToComeHere :: String
  , lacksRecorded :: String
  , badLine :: String
  , copyAhead :: String
  , notMovedHere :: String

  -- producers, offers, requests and orders
  , noProducerNamed :: String
  , orderInstead :: String
  , sameOrder :: String
  , onlyTheirOwn :: String
  , samePledge :: String
  , figuresMissing :: String
  , moreThanPledged :: String
  , nothingToShare :: String
  , sharingAsked :: String
  , noSharingYet :: String
  , sharedSince :: String
  , answeredSince :: String
  , noFiguresYet :: String
  , noMoreTaken :: String
  , nameMissing :: String
  , nameUsed :: String
  , noSuchProducer :: String
  , producerNotListed :: String
  , voteAlreadyOpen :: String
  , noVoteOpen :: String
  , notYourProposal :: String
  , numberUsed :: String
  , entryEmpty :: String
  , sameRecord :: String
  , noOpinionYet :: String
  , stillBuying :: String
  , noListAnyMore :: String
  , noRecordsYet :: String
  , nothingSaid :: String
  , nothingToTalkAbout :: String
  , contactEmpty :: String
  , noGoods :: String
  , badGood :: String
  , codeTwice :: String
  , noSuchOffer :: String
  , offerOfAnother :: String
  , noSuchRequest :: String
  , requestTaken :: String
  , requestOfAnother :: String
  , notYourRequest :: String
  , askerCannotLeave :: String
  , notJoined :: String
  , notInOffer :: String
  , noQuantity :: String
  , noOffer :: String
  , noOrder :: String
  , ordersStopped :: String
  , ordersOpen :: String
  , ordersClosed :: String
  , noLink :: String
  , notALink :: String
  , tooManyLinks :: String
  , dayPassed :: String
  , dayNotLater :: String
  , sameArrival :: String
  , notAnOffer :: String
  , olderProgram :: String
  }

-- | What the page says of a refusal.
refused :: Words -> Trouble -> String
refused words trouble
  -- where the group went is part of what is to be done about it
  | trouble.error == "movedAway" = words.problem.movedTo trouble.detail
  | trouble.error == "notMovedHere" && trouble.detail /= "" = words.problem.movedElsewhere trouble.detail
  -- the server says which of the two it is, when it can
  | trouble.error == "wrongKeys" && trouble.detail == "notHere" = words.moved.notHereTitle <> "."
  | trouble.error == "wrongKeys" && trouble.detail == "olderKey" = words.refusals.notProven
  -- what was written is the reason, and reading the page again changes nothing
  | String.contains (String.Pattern "too long") trouble.detail = words.problem.tooLong
  | otherwise = fromMaybe unnamed (Object.lookup trouble.error said)
      where
      said = Object.fromHomogeneous words.refusals
      -- a server that fails, however it numbers the failure; and one that is not
      -- there, where what stands before it answers
      unnamed
        | trouble.error == "status404" = words.refusals.noAnswer
        | String.take 7 trouble.error == "status5" = words.refusals.status500
        | otherwise = words.problem.other trouble.error

-- | What the page knows, and what a person can do on it.
module Reactivegas.Page.State
  ( Action(..)
  , Adding
  , Founding
  , Overdrawn
  , Periods
  , State
  ) where

import Data.Argonaut.Core (Json)
import Data.Maybe (Maybe)
import Foreign.Object (Object)
import Reactivegas.Groups (Standing)
import Reactivegas.Home (Entry, Home)
import Reactivegas.Model (Departure, Names, Purchase, Target)
import Reactivegas.Moving as Moving
import Reactivegas.Server (Loaded)
import Reactivegas.Still (Still)
import Reactivegas.Words (Words)

type State =
  { server :: String
  , home :: Home
  , names :: Names
  , group :: Maybe String
  , loaded :: Maybe Loaded
  -- | The server says this person does not read the group in view
  , outside :: Boolean
  -- | Why this server takes none of one's keys for the group in view, in its
  -- word, which can be none
  , untaken :: Maybe String
  -- | The newest action this browser had seen of the group in view, to say
  -- | to who is no longer let in
  , readBefore :: Maybe Number
  -- | The server the person is about to propose to move the group to
  , moving :: Maybe Moving.Place
  -- | Whom to ask before this server takes a group in
  , permission :: Maybe { group :: String, contact :: String }
  , standings :: Object Standing
  , adding :: Maybe Adding
  , overdrawn :: Maybe Overdrawn
  -- The language of the page, and what it last has to say, in any language
  , words :: Words
  , trouble :: Maybe (Words -> String)
  -- Asked to leave: the page has said what happens and waits for the answer
  , leaving :: Boolean
  -- | What the periods chosen for a group's rules leave to approve an election
  , electionTime :: Maybe { asked :: Periods, seconds :: Number }
  , said :: Maybe (Words -> String)
  , founding :: Maybe Founding
  -- | Nothing until the server says
  , copied :: Maybe Boolean
  , busy :: Boolean
  -- The email could not be copied: it is shown, to be selected
  , uncopied :: Boolean
  , inputs :: Object String
  , chosen :: Maybe String
  , chosenGroup :: Maybe String
  }

-- | How a group is created on this server: by anybody, or by those who asked
-- | at an address and were allowed; and the identity that would found it.
type Founding = { contact :: Maybe String, allowed :: Boolean, founder :: Entry }

-- | Somebody who asks to be added, with the first event their request brings,
-- | and what their introduction shows.
type Adding = { identity :: String, event :: Maybe Json, shown :: Words -> String, name :: Maybe String }

-- | Cash about to be recorded past what the admin who hands it over holds.
type Overdrawn = { from :: String, amount :: Number, held :: Number }

data Action
  = Start
  | Type String String
  | CreateIdentity
  | AskToJoin
  | LookAgain
  | OpenGroup String
  | CloseGroup
  | Refresh
  | GoOn
  | NameMember String
  | CreateGroup
  | AskAdd
  | ConfirmAdd
  | NotAdd
  -- | What is missing before anything can be signed
  | Unwritten (Words -> String)
  | Speak String
  | Leaving Boolean
  | LeaveNow Departure
  | FileChosen
  | Sign (Words -> String) Json
  | SignAmount (Words -> String) (Number -> Json) String
  | AskVote Still String Target
  | Pay Purchase
  -- | Sign only if the group still says what the button showed
  | SignShown Still (Words -> String) Json
  | SignAmountShown Still (Words -> String) (Number -> Json) String
  | Collect String Number
  | CollectAnyway Overdrawn
  | NotCollect
  | NewKey
  | DownloadGroup
  | AskMove
  | MoveNow String
  | NotMove
  | StartFromFile
  | SuggestPassword
  | SaveFile
  | LeaveCopy
  | DeleteCopy
  | OpenCopy
  | OpenFile
  | Copy (Words -> String) String
  -- | Propose other rules, if those the form started from are still in force
  | ProposeRules Still Json

-- | The two periods of a group's rules, in seconds
type Periods = { silence :: Number, wait :: Number }

{- |
Module      : Reactivegas.Options
Description : What the command line can ask for
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Every setting is declared once, with its option, its environment variable
and its description; the help pages come from these declarations.
-}
module Reactivegas.Options (
    Options (..),
    Command (..),
    FounderCommand (..),
    IdentityCommand (..),
    GroupCommand (..),
    MoneyCommand (..),
    PurchaseCommand (..),
    Spent (..),
    Whose (..),
    ShareCommand (..),
    ProducerCommand (..),
    RequestCommand (..),
    OfferCommand (..),
    ContactCommand (..),
    Quantities,
    Rules (..),
    Majority (..),
    optionsParser,
) where

import Data.Char (isControl, isSpace)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import OptEnvConf hiding (Command, name)
import Reactivegas.Amount (readAmount, readQuantity)
import Reactivegas.Supply (About (..), Measure)
import Reactivegas.SupplyJson (largestName, largestText)
import Text.Read (readMaybe)

data Options = Options
    { home :: Maybe FilePath
    , draft :: Bool
    -- ^ Write down what would be signed, and sign nothing
    , command' :: Command
    }
    deriving stock (Show)

data Command
    = Serve Int (Maybe String) FilePath (Maybe FilePath) (Maybe Text) (Maybe Text) Bool [Text]
    | Backup FilePath FilePath
    | InFounders FilePath FounderCommand
    | Recovering FilePath FilePath Text (Maybe FilePath)
    | Joining Text (Maybe Text) (Maybe Text)
    | WhoAmI
    | NewKey
    | Name Text Text
    | OfficialNames Bool
    | InIdentity IdentityCommand
    | InGroup GroupCommand
    | InMoney MoneyCommand
    | InPurchase PurchaseCommand
    | InShare ShareCommand
    | InProducer ProducerCommand
    | InRequest RequestCommand
    | InOffer OfferCommand
    | Saying About Text
    | -- | About the purchase opened last with this name
      SayingOf Text Text
    | InContact ContactCommand
    deriving stock (Show)

data ContactCommand
    = Contacts
    | SetContact Text Text
    | RemoveContact Text
    deriving stock (Show)

data ProducerCommand
    = Producers
    | ProposeProducer Text Text
    | -- | With what it should be called and say instead, where its record is voted
      ChangeProducer Text (Maybe Text) (Maybe Text) [Text] [Text]
    | VoteProducer Text Bool
    | WithdrawProducer Text
    | ThinkOfProducer Text Bool Text
    | UnthinkProducer Text
    | RemoveProducer Text
    deriving stock (Show)

-- | How much of each good, by its code.
type Quantities = [(Text, (Integer, Measure))]

data RequestCommand
    = Requests
    | MakeRequest Text Text (Maybe Text) Text Quantities
    | JoinRequest Text Text Quantities
    | LeaveRequest Text
    | TakeBackRequest Text
    deriving stock (Show)

data OfferCommand
    = Offers
    | ShowOffer Text
    | CheckOffer FilePath
    | AddOffer Text Text FilePath
    deriving stock (Show)

data FounderCommand
    = AllowFounder Text
    | DisallowFounder Text
    | ListFounders
    deriving stock (Show)

-- | Where else one's identity is.
data IdentityCommand
    = Save FilePath
    | Load Text FilePath
    | Upload Text
    | Download Text Text
    | DeleteCopy
    deriving stock (Show)

data GroupCommand
    = Create Rules
    | Use Text
    | NameGroup Text
    | Show' Bool
    | Add Text Bool
    | List'
    | Remove Text Bool
    | MakeAdmin Text
    | UnmakeAdmin Text Bool
    | ChooseAdmin Text
    | ChangeRules Rules
    | AdoptRules
    | Approve Text Bool
    | WithdrawChange Text
    | Present
    | -- | Without asking again, when pledges stay behind
      LeaveGroup Bool
    | DownloadGroup FilePath
    | Move Text (Maybe Text)
    | AcceptServer
    | {- | Even where actions seen are not there; and without asking where
      the admins brought the group by themselves
      -}
      Follow (Maybe Text) (Maybe FilePath) Bool
    | -- | The copy of a group, and the server to give it to
      Start FilePath Text
    | -- | Where the group waits, if not where one's identity is kept
      Come (Maybe Text) Bool
    deriving stock (Show)

data MoneyCommand
    = Deposit Text Integer
    | Withdraw Text Integer
    | Collect Text Integer
    | Donate Integer
    | MoneyHistory Whose
    deriving stock (Show)

-- | Whose movements to show.
data Whose = Own | Of Text | Fund | CashHeld
    deriving stock (Show)

data PurchaseCommand
    = -- | With the last day to order, and the day the goods arrive when it is known
      Open Text Text (Maybe Text) (Maybe Text) Day (Maybe Day)
    | Until Text Day
    | Arrives Text (Maybe Day)
    | Pledge Text Integer
    | Change Text Integer (Maybe Text)
    | Accept Text Text
    | Refuse Text Text
    | Ask Text
    | Vote Text Bool
    | TakeBack Text
    | Pay Text Spent
    | Cancel Text
    | PurchaseHistory
    | -- | The whole order of the signer; nothing takes it away
      Order Text Quantities
    | Orders Text
    | StopOrders Text
    | TakeOrders Text
    deriving stock (Show)

-- | What each part of a purchase came to, when it is paid.
data Spent
    = Each [(Text, Integer)]
    | AsPledged
    | NotSaid
    deriving stock (Show)

data ShareCommand
    = ShowShares
    | AskShare (Maybe Integer)
    | VoteShare Bool (Maybe Integer)
    | TakeBackShare (Maybe Integer)
    | PayShare (Maybe Integer)
    deriving stock (Show)

-- | What a group fixes when it is created. Times are in seconds.
data Rules = Rules
    { majority :: Majority
    , silence :: Integer
    , wait :: Integer
    }
    deriving stock (Eq, Show)

-- | The part of the active admins a purchase needs.
data Majority
    = MoreThan Integer Integer
    | AtLeast Integer Integer
    deriving stock (Eq, Show)

instance HasParser Options where
    settingsParser = optionsParser

optionsParser :: Parser Options
optionsParser =
    withoutConfig $
        Options
            <$> optional
                ( setting
                    [ help "Folder with your keys and settings (default: reactivegas in your data folder)"
                    , reader str
                    , option
                    , long "home"
                    , env "REACTIVEGAS_HOME"
                    , metavar "DIR"
                    ]
                )
            <*> ( isJust
                    <$> optional
                        ( setting
                            [ help "Sign nothing: print what the command would sign, for somebody to look at and sign"
                            , switch ()
                            , long "draft"
                            ]
                        )
                )
            <*> commands
                [ command "join" "Set up here, and ask to join a group" $
                    Joining
                        <$> serverSetting
                        <*> optional (groupSetting "group" "The group to ask to join; its admins get the request this prints")
                        <*> optional (groupSetting "introduce" "A group of yours whose members should recognise you")
                , command "group" "Create a group, see it, and decide who is in it" $
                    InGroup <$> groupParser
                , command "money" "Deposits, withdrawals, donations, and their history" $
                    InMoney <$> moneyParser
                , command "purchase" "Open a purchase, pledge to it, vote on it, pay it" $
                    InPurchase <$> purchaseParser
                , command "share" "Share out the common fund among the members" $
                    InShare <$> shareParser
                , command "producer" "Choose together whom the group buys from" $
                    InProducer <$> producerParser
                , command "offer" "The producers' lists of goods and prices" $
                    InOffer <$> offerParser
                , command "request" "Ask for a purchase, and join what others ask" $
                    InRequest <$> requestParser
                , command "say" "Tell the group what you think" sayParser
                , command "contact" "How members can be reached outside the group" $
                    InContact <$> contactParser
                , command "name" "Say what you are called, or name somebody for yourself" $
                    Name
                        <$> text "MEMBER" "me or group, said to everybody; else a member's identifier or its first letters, named for you alone"
                        <*> text "NAME" "The name to use from now on; only an admin names the group. Somebody's official name takes yours away"
                , command "official-names" "Show the official names in brackets beside the names you gave, or hide them" $
                    OfficialNames <$> shownOrHidden
                , command "whoami" "Show your identifier in the group you work in" $
                    pure WhoAmI
                , command "new-key" "Replace your keys in every group, say after losing a device" $
                    pure NewKey
                , command "identity" "Use your identities on another computer or browser too" $
                    InIdentity <$> identityParser
                , command "serve" "Run a server, for any number of groups" serveParser
                , command "backup" "Copy everything your server keeps, while it runs" $
                    Backup
                        <$> dataSetting "The file the server keeps, as given to serve"
                        <*> setting
                            [ help "Folder to write the copy in, made if absent; an earlier copy is never written over"
                            , reader str
                            , option
                            , long "to"
                            , metavar "FOLDER"
                            ]
                , command "founder" "Choose who can create a group on your server" founderParser
                , command "recover" "Give your server a group back from a copy: one its old server lost with itself, or actions yours has lost" $
                    Recovering
                        <$> setting [help "The file written by group download", reader str, argument, metavar "COPY"]
                        <*> dataSetting "The file the server keeps, as given to serve"
                        <*> serverSetting
                        <*> optional
                            ( setting
                                [ help "Start the group over from this copy, and write what the server has of it to this file. It waits until more than half of its admins say that it goes on from the copy (reactivegas group come)"
                                , reader str
                                , option
                                , long "over"
                                , metavar "FILE"
                                ]
                            )
                ]

serveParser :: Parser Command
serveParser =
    Serve
        <$> setting
            [ help "Port to listen on"
            , reader auto
            , option
            , long "port"
            , env "REACTIVEGAS_PORT"
            , metavar "PORT"
            , value 8080
            ]
        <*> optional
            ( setting
                [ help "The address of this computer to listen on; 127.0.0.1 takes requests from this computer only (default: every address)"
                , reader str
                , option
                , long "listen"
                , env "REACTIVEGAS_LISTEN"
                , metavar "ADDRESS"
                ]
            )
        <*> dataSetting "File holding every signed action; created if absent"
        <*> optional
            ( setting
                [ help "Folder of the web page to serve (default: the one shipped with the program)"
                , reader str
                , option
                , long "web"
                , env "REACTIVEGAS_WEB"
                , metavar "DIR"
                ]
            )
        <*> optional
            ( setting
                [ help "Let only allowed people create a group, and tell the others to ask at this address (default: anyone can create one)"
                , reader str
                , option
                , long "ask-at"
                , env "REACTIVEGAS_ASK_AT"
                , metavar "EMAIL"
                ]
            )
        <*> optional
            ( setting
                [ help "Take over the server from its page with this PIN, once, to say there who can create a group: at least 6 letters or numbers"
                , reader str
                , option
                , long "owner-pin"
                , env "REACTIVEGAS_OWNER_PIN"
                , metavar "PIN"
                ]
            )
        <*> setting
            [ help "Read every signed action again from the first before serving, and stop if one is not as it was signed; a program of another version always does"
            , switch True
            , long "check"
            , value False
            ]
        <*> many
            ( setting
                [ help "A name members reach this server under, as in its address, with the port if it has one (default: localhost and 127.0.0.1 with the port)"
                , reader str
                , option
                , long "name"
                , metavar "HOST"
                ]
            )

dataSetting :: String -> Parser FilePath
dataSetting what =
    setting
        [ help what
        , reader str
        , option
        , long "data"
        , env "REACTIVEGAS_DATA"
        , metavar "FILE"
        ]

founderParser :: Parser Command
founderParser =
    commands
        [ command "allow" "Let somebody create one group, or a group move here" $
            on (AllowFounder <$> who)
        , command "disallow" "Take back a permission that was not used" $
            on (DisallowFounder <$> who)
        , command "list" "Who was allowed, and who created their group" $
            on (pure ListFounders)
        ]
  where
    on c = flip InFounders <$> c <*> dataSetting "The file the server keeps, as given to serve"
    who = text "IDENTIFIER" "The identifier they sent you, of the person or of the group"

identityParser :: Parser IdentityCommand
identityParser =
    commands
        [ command "save" "Write it to a file, locked with a password" $
            Save <$> file "The file to write; it must not exist"
        , command "load" "Bring it here from a file" $
            Load <$> serverSetting <*> file "The file written by save, or by the web page"
        , command "upload" "Leave a copy on the server, locked with a password" $
            Upload <$> copyName
        , command "download" "Bring it here from the copy on the server" $
            Download <$> serverSetting <*> copyName
        , command "delete-copy" "Delete the copy on the server; the one here stays" $
            pure DeleteCopy
        ]
  where
    copyName = text "NAME" "The name you open it with, together with the password"

groupSetting :: String -> String -> Parser Text
groupSetting name description =
    setting [help description, reader written, option, long name, metavar "GROUP"]

serverSetting :: Parser Text
serverSetting =
    setting
        [ help "Address of the server, for example https://gas.example.org"
        , reader (T.dropWhileEnd (== '/') <$> str)
        , option
        , long "server"
        , env "REACTIVEGAS_SERVER"
        , metavar "URL"
        ]

groupParser :: Parser GroupCommand
groupParser =
    commands
        [ command "show" "Members, money, purchases and open decisions" $
            Show'
                <$> setting
                    [ help "Print the whole state as JSON"
                    , switch True
                    , long "json"
                    , value False
                    ]
        , command "list" "Your groups on the server, and where you are a member" $
            pure List'
        , command "create" "Start a group with you as its first admin" $
            Create <$> rulesParser
        , command "use" "Choose the group you work in, among yours" $
            Use <$> text "GROUP" "The group's identifier, its name, or its first letters"
        , command "name" "Give the group you work in a name that only you see" $
            NameGroup <$> text "NAME" "What you call it; write its official name to go back to that"
        , command "add" "Add a member who sent you a request (any admin)" $
            Add
                <$> text "REQUEST" "The request they sent, or its link, or their identifier"
                <*> setting
                    [ help "Add without asking again"
                    , switch True
                    , long "yes"
                    , value False
                    ]
        , command "remove" "Propose to remove a member (admins vote)" $
            Remove <$> member <*> unasked "Do not ask when this removal is yours to decide and something is lost"
        , command "make-admin" "Propose to make a member an admin (admins vote)" $
            MakeAdmin <$> member
        , command "unmake-admin" "Propose to end an admin's role (admins vote)" $
            UnmakeAdmin <$> member <*> unasked "Do not ask when ending the role is yours to decide and something is lost"
        , command "choose-admin" "Propose a new admin when every admin is silent (members vote)" $
            ChooseAdmin <$> member
        , command "change-rules" "Propose new majority, silence and waiting times (admins vote)" $
            ChangeRules <$> rulesParser
        , command "new-rules" "Propose that the group takes the newest rules for its money (admins vote)" $
            pure AdoptRules
        , command "approve" "Approve another admin's proposal (your own if alone)" $
            Approve
                <$> text "PROPOSAL" "The proposal's identifier, or its first letters"
                <*> unasked "Do not ask when your approval decides and something is lost"
        , command "withdraw" "Withdraw your own proposal, whoever has approved it" $
            WithdrawChange <$> text "PROPOSAL" "The proposal's identifier, or its first letters"
        , command "present" "Sign that you are still taking part" $ pure Present
        , command "leave" "Leave the group: your account goes to the common fund" $
            LeaveGroup
                <$> setting
                    [ help "Leave without asking again when pledges stay in others' purchases"
                    , switch True
                    , long "yes"
                    , value False
                    ]
        , command "download" "Write the whole group to a file, to start it again on any server" $
            DownloadGroup <$> file "The file to write; it must not exist"
        , command "move" "Propose to move the group to another server (admins vote)" $
            Move
                <$> text "ADDRESS" "The other server, for example https://gas.example.org"
                <*> optional (named "key" "KEY" "The key it signs with, when it cannot be asked from here: whoever runs it reads it at ADDRESS/server")
        , command "accept-server" "Propose to accept the key this server signs with (admins vote)" $ pure AcceptServer
        , command "follow" "Go on with the group on the server it moved to" $
            Follow
                <$> optional
                    ( setting
                        [ help "Where the group is now, if its old server is gone (default: where the admins moved it)"
                        , reader str
                        , option
                        , long "server"
                        , metavar "URL"
                        ]
                    )
                <*> optional
                    ( setting
                        [ help "A copy of the group, if its old server is gone (default: the one the old server gives)"
                        , reader str
                        , option
                        , long "copy"
                        , metavar "FILE"
                        ]
                    )
                <*> unasked "Do not ask when the group came there by its admins' own signatures"
        , command "start" "Start a group again from its file, on a server where its admins then say it goes on" $
            Start
                <$> file "The file written by group download"
                <*> serverSetting
        , command "come" "Say, as an admin, that the group goes on at the server where it waits" $
            Come
                <$> optional
                    ( setting
                        [ help "Where the group waits (default: where your identity is kept)"
                        , reader (T.dropWhileEnd (== '/') <$> str)
                        , option
                        , long "server"
                        , metavar "URL"
                        ]
                    )
                <*> unasked "Do not ask when what waits there lacks actions you have seen"
        ]

rulesParser :: Parser Rules
rulesParser =
    Rules
        <$> setting
            [ help "Part of the admins, active or already voted, that a purchase needs: more-than-1/2, at-least-2/3, at-least-1/1 (all)"
            , reader (eitherReader readMajority)
            , option
            , long "majority"
            , metavar "PART"
            ]
        <*> duration
            "silence"
            "After this long without signing, an admin is no longer waited for: 14d, 12h, 30m"
        <*> duration
            "wait"
            "How long a decision waits when it passes only because someone is silent: 3d, 12h, 30m"

moneyParser :: Parser MoneyCommand
moneyParser =
    commands
        [ command "deposit" "Record cash a member gave you (admins)" $
            Deposit <$> member <*> amount
        , command "withdraw" "Record cash you gave back to a member (admins)" $
            Withdraw <$> member <*> amount
        , command "collect" "Record cash another admin handed over to you (admins)" $
            Collect <$> member <*> amount
        , command "donate" "Give money from your account to the common fund" $
            Donate <$> amount
        , command "history" "What moved your account, latest first" $
            MoneyHistory <$> whoseParser
        ]

whoseParser :: Parser Whose
whoseParser =
    choice
        [ setting
            [ help "What moved the common fund"
            , switch Fund
            , long "fund"
            ]
        , setting
            [ help "What moved the cash of the group you hold (admins)"
            , switch CashHeld
            , long "cash"
            ]
        , Of <$> setting [help "Whose account: a name you gave, or the first letters of an identifier (default: yours)", reader written, argument, metavar "MEMBER"]
        , pure Own
        ]

purchaseParser :: Parser PurchaseCommand
purchaseParser =
    commands
        [ command "open" "Open a purchase you will take care of (admins)" $
            Open
                <$> purchase
                <*> named "from" "PRODUCER" "The producer it is from, on the group's list"
                <*> optional (named "by" "OFFER" "The offer members order from")
                <*> optional (named "for" "REQUEST" "The request it answers")
                <*> setting [help "The last day to order, as 2027-01-31", calendarDay, option, long "until", metavar "DAY"]
                <*> optional (setting [help "The day the goods arrive, if it is known", calendarDay, option, long "arrives", metavar "DAY"])
        , command "until" "Move the last day to order later (who opened it)" $
            Until <$> purchase <*> setting [help "The last day to order, as 2027-01-31", calendarDay, argument, metavar "DAY"]
        , command "arrives" "Say what day the goods arrive (who opened it)" $
            Arrives
                <$> purchase
                <*> choice
                    [ Just <$> setting [help "The day the goods arrive, as 2027-01-31", calendarDay, argument, metavar "DAY"]
                    , setting [help "It is not known", switch Nothing, long "not-known"]
                    ]
        , command "pledge" "Commit money from your account to a purchase" $
            Pledge <$> purchase <*> amount
        , command "change" "Change a pledge; 0 withdraws one still waiting" $
            Change
                <$> purchase
                <*> amount
                <*> optional
                    ( setting
                        [ help "Whose accepted pledge to change, if you opened the purchase"
                        , reader written
                        , option
                        , long "member"
                        , metavar "MEMBER"
                        ]
                    )
        , command "accept" "Accept a member's pledge (who opened it)" $
            Accept <$> purchase <*> member
        , command "refuse" "Refuse a member's pledge (who opened it)" $
            Refuse <$> purchase <*> member
        , command "ask" "Ask the admins to vote on the purchase (admins)" $
            Ask <$> purchase
        , command "vote" "Vote on a purchase (admins)" $
            Vote <$> purchase <*> ballot
        , command "take-back" "Take back the vote you asked for, while it is open" $
            TakeBack <$> purchase
        , command "pay" "Pay the supplier after a yes vote, and give back what was not spent (who opened it)" $
            Pay
                <$> purchase
                <*> choice
                    [ Each <$> some figureSetting
                    , setting [help "Everything came as it was pledged for: each part is the whole pledge", switch AsPledged, long "as-pledged"]
                    , pure NotSaid
                    ]
        , command "cancel" "Cancel a purchase and return every pledge (who opened it, or any admin after a no vote)" $
            Cancel <$> purchase
        , command "history" "The purchases that are over, latest first" $
            pure PurchaseHistory
        , command "order" "Order from the offer: the money is pledged with it" $
            Order
                <$> purchase
                <*> choice
                    [ some (lineSetting "CODE=QUANTITY")
                    , setting [help "Take your order away", switch [], long "none"]
                    ]
        , command "orders" "What each member ordered, what it costs, and the whole" $
            Orders <$> purchase
        , command "stop-orders" "Take no more changes to the orders (who opened it)" $
            StopOrders <$> purchase
        , command "take-orders" "Take changes to the orders again (who opened it)" $
            TakeOrders <$> purchase
        ]

producerParser :: Parser ProducerCommand
producerParser =
    commands
        [ command "list" "The producers the group knows, and the open votes" $
            pure Producers
        , command "propose" "Write a producer down, so that the group knows it" $
            ProposeProducer <$> oneLine "NAME" "The producer's name" <*> long' "TEXT" "What the group should know of it"
        , command "think" "Say if you would buy from a producer, and why: it forbids nothing" $
            ThinkOfProducer <$> producer <*> ballot <*> long' "WHY" "Why, for the others to read"
        , command "unsay" "Take back what you said you think of a producer" $
            UnthinkProducer <$> producer
        , command "change" "Propose what the group should say of a producer (admins vote); in a group on older rules, ask to take it off the list or put it on again" $
            ChangeProducer
                <$> producer
                <*> optional (named "name" "NAME" "What it is called now")
                <*> optional (named "about" "TEXT" "What the group should know of it")
                <*> many (named "line" "HEADING=TEXT" "A line of its own, such as quality=very good; it takes the place of the one with that heading")
                <*> many (named "no-line" "HEADING" "Leave the line with this heading out")
        , command "vote" "Vote on a change to a producer (admins); in a group on older rules, on the list (every member)" $
            VoteProducer <$> producer <*> ballot
        , command "withdraw" "Withdraw your own proposal about a producer" $
            WithdrawProducer <$> producer
        , command "remove" "Take a producer off, with its offers, the requests for it and what was said about it (admins)" $
            RemoveProducer <$> producer
        ]
  where
    producer = text "NAME" "The producer's name"

offerParser :: Parser OfferCommand
offerParser =
    commands
        [ command "list" "The offers the group has" $ pure Offers
        , command "show" "Its goods, prices and what the producer asks" $
            ShowOffer <$> text "NAME" "The offer's name"
        , command "check" "Read an offer from a file, without signing anything" $
            CheckOffer <$> file "The offer as a file"
        , command "add" "Give the group an offer from a file" $
            AddOffer
                <$> oneLine "NAME" "The name of this offer, never used again"
                <*> named "from" "PRODUCER" "The producer it is of"
                <*> file "The offer as a file"
        ]

requestParser :: Parser RequestCommand
requestParser =
    commands
        [ command "list" "What members asked for, and who joined" $ pure Requests
        , command "make" "Ask for a purchase from a producer" $
            MakeRequest
                <$> oneLine "NAME" "The name of this request, never used again"
                <*> named "from" "PRODUCER" "The producer it is from"
                <*> optional (named "by" "OFFER" "The offer whose goods you name")
                <*> long' "TEXT" "What you would take, in your words"
                <*> many (lineSetting "CODE=QUANTITY")
        , command "join" "Say what you would take of what another asked for" $
            JoinRequest
                <$> request
                <*> long' "TEXT" "What you would take, in your words"
                <*> many (lineSetting "CODE=QUANTITY")
        , command "leave" "No longer take part in a request you joined" $
            LeaveRequest <$> request
        , command "take-back" "Take away a request you made" $
            TakeBackRequest <$> request
        ]
  where
    request = text "NAME" "The request's name"

sayParser :: Parser Command
sayParser =
    flip ($)
        <$> long' "TEXT" "What you say"
        <*> choice
            [ Saying . AboutProducer <$> named "producer" "NAME" "About this producer"
            , Saying . AboutOffer <$> named "offer" "NAME" "About this offer"
            , Saying . AboutRequest <$> named "request" "NAME" "About this request"
            , SayingOf <$> named "purchase" "NAME" "About this purchase, open or over; it changes no order"
            , pure (Saying AboutGroup)
            ]

contactParser :: Parser ContactCommand
contactParser =
    commands
        [ command "list" "Show how each member says they can be reached" $
            pure Contacts
        , command "set" "Write a way to reach you, for the members of the group" $
            SetContact
                <$> oneLine "KIND" "What it is: phone, email, Telegram, or anything else"
                <*> text "VALUE" "The number, the address or the name there"
        , command "remove" "Take away a way to reach you" $
            RemoveContact <$> text "KIND" "What it is, as contact list says it"
        ]

-- | The name of something new: one line, and not too long to be taken.
oneLine :: String -> String -> Parser Text
oneLine name description =
    setting [help description, reader (bounded largestName), argument, metavar name]

-- | Words for people to read.
long' :: String -> String -> Parser Text
long' name description =
    setting [help description, reader (bounded largestText), argument, metavar name]

bounded :: Int -> Reader Text
bounded most = eitherReader check
  where
    check s
        | all isSpace s = Left "this is blank: write what the line above says"
        | length s > most = Left ("too long: write at most " <> show most <> " letters")
        | most == largestName, any isControl s || T.strip (T.pack s) /= T.pack s = Left "write it on one line, without spaces around it"
        | otherwise = Right (T.pack s)

lineSetting :: String -> Parser (Text, (Integer, Measure))
lineSetting name =
    setting
        [ help "A good's code and how much of it, as farina=1.5kg or eggs=6"
        , reader (eitherReader readLine)
        , argument
        , metavar name
        ]

readLine :: String -> Either String (Text, (Integer, Measure))
readLine s = case break (== '=') s of
    (code@(_ : _), '=' : quantity) -> (,) (T.pack code) <$> readQuantity quantity
    _ -> Left ("not a good and how much: " <> show s <> " (write it like farina=1.5kg)")

shareParser :: Parser ShareCommand
shareParser =
    commands
        [ command "show" "What each member would get now, by what they spent" $ pure ShowShares
        , command "ask" "Ask the admins to vote on sharing out the whole common fund, by what each member spent" $
            AskShare <$> each
        , command "vote" "Vote on it (admins)" $ VoteShare <$> ballot <*> each
        , command "take-back" "Take back the vote you asked for, while it is open" $
            TakeBackShare <$> each
        , command "pay" "Move the money after a yes vote (admins)" $
            PayShare <$> each
        ]
  where
    each =
        optional $
            setting
                [ help "The same amount to each member, in a group on the older rules"
                , reader (eitherReader readAmount)
                , option
                , long "each"
                , metavar "AMOUNT"
                ]

file :: String -> Parser FilePath
file what = setting [help what, reader str, argument, metavar "FILE"]

text :: String -> String -> Parser Text
text name description =
    setting [help description, reader written, argument, metavar name]

{- | A name, or the first letters of one. The first letters of nothing are
those of everything, so something has to be written.
-}
calendarDay :: Builder Day
calendarDay = reader . eitherReader $ \s ->
    maybe (Left "Write the day as 2027-01-31.") Right (parseTimeM False defaultTimeLocale "%Y-%m-%d" s)

written :: Reader Text
written = eitherReader $ \s ->
    if all isSpace s
        then Left "this is blank: write what the line above says"
        else Right (T.pack s)

named :: String -> String -> String -> Parser Text
named name meta description =
    setting [help description, reader written, option, long name, metavar meta]

member, purchase :: Parser Text
member = text "MEMBER" "A name you gave or one they said, or the first letters of an identifier"
purchase = text "PURCHASE" "The purchase's name"

-- | @--yes@: the word that would be asked for is given already
unasked :: String -> Parser Bool
unasked description =
    setting [help description, switch True, long "yes", value False]

amount :: Parser Integer
amount =
    setting
        [ help "An amount of money, for example 12.50"
        , reader (eitherReader readAmount)
        , argument
        , metavar "AMOUNT"
        ]

-- | What the part of a member came to.
figureSetting :: Parser (Text, Integer)
figureSetting =
    setting
        [ help "What the part of a member came to, as bruno=13.40; 0 when nothing came for them"
        , reader (eitherReader readFigure)
        , argument
        , metavar "MEMBER=AMOUNT"
        ]
  where
    readFigure s = case break (== '=') (reverse s) of
        (v, '=' : who) | not (null who) -> (\a -> (T.pack (reverse who), a)) <$> readAmount (reverse v)
        _ -> Left "write it as bruno=13.40"

shownOrHidden :: Parser Bool
shownOrHidden =
    setting
        [ help "show or hide"
        , reader $ eitherReader $ \case
            "show" -> Right True
            "hide" -> Right False
            other -> Left ("say show or hide, not " <> show other)
        , argument
        , metavar "show|hide"
        ]

ballot :: Parser Bool
ballot =
    setting
        [ help "yes or no"
        , reader $ eitherReader $ \case
            "yes" -> Right True
            "no" -> Right False
            other -> Left ("answer yes or no, not " <> show other)
        , argument
        , metavar "yes|no"
        ]

duration :: String -> String -> Parser Integer
duration name description =
    setting
        [ help description
        , reader (eitherReader readDuration)
        , option
        , long name
        , metavar "TIME"
        ]

readDuration :: String -> Either String Integer
readDuration s = case span (`elem` ['0' .. '9']) s of
    (n@(_ : _), [u])
        | Just k <- lookup u [('d', 86400), ('h', 3600), ('m', 60)] ->
            Right (read n * k)
    _ -> Left ("not a time: " <> show s <> " (write it like 14d, 12h or 30m)")

readMajority :: String -> Either String Majority
readMajority s =
    maybe (Left wrong) Right $
        parse MoreThan "more-than-" <|> parse AtLeast "at-least-"
  where
    parse make prefix = do
        part <- T.stripPrefix prefix (T.pack s)
        case T.splitOn "/" part of
            [a, b] -> do
                n <- readMaybe (T.unpack a)
                d <- readMaybe (T.unpack b)
                if n >= 0 && d > 0 && n <= d then Just (make n d) else Nothing
            _ -> Nothing
    wrong =
        "not a majority: " <> show s <> " (write it like more-than-1/2 or at-least-2/3)"

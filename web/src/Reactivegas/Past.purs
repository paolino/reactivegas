-- | What moved the money and the purchases that are over, as the rules work
-- | them out from the history, and how the page shows them.
module Reactivegas.Past
  ( dayWritten
  , Movement
  , Over
  , Rest
  , Line
  , Reading
  , movements
  , rowsOf
  , fundMovements
  , heldMovements
  , purchasesOver
  , onDay
  , atTime
  , dayOver
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Tuple (Tuple(..))
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (joinWith)
import Foreign.Object (Object)
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Reactivegas.Past.Words (Words)

foreign import dayWritten :: String -> String -> String

foreign import dayImpl :: String -> Number -> String

-- | Whether a day written 2027-01-31 has gone by. Asked each time it is shown.
foreign import dayOver :: String -> Boolean

-- | The day of an instant, in this language.
onDay :: String -> Number -> String
onDay = dayImpl

foreign import timeImpl :: String -> Number -> String

-- | The hour and the minute, where the reader is.
atTime :: String -> Number -> String
atTime = timeImpl

type Line = { account :: String, amount :: Number, after :: Number }

-- | One thing that moved money, with the accounts it moved.
type Movement =
  { time :: Number
  , by :: Maybe String
  , what :: String
  , purchase :: Maybe String
  , why :: Maybe String
  , who :: Maybe String
  -- | Whose pledges went to the common fund, being members no more
  , strangers :: Array String
  , lines :: Array Line
  -- | The cash admins hold that it moved, each by who holds it
  , cash :: Array Line
  }

-- | A purchase that is not open any more; no reason when it was paid.
type Over =
  { purchase :: String
  , buyer :: String
  , time :: Number
  -- | Which it was of those of its name, the first being 1
  , nth :: Int
  , by :: Maybe String
  , why :: Maybe String
  , shares :: Array { member :: String, amount :: Number, toFund :: Boolean }
  -- what each one had pledged
  , pledged :: Object Number
  -- whose order the producer was asked for
  , covered :: Array String
  , of ::
      Maybe
        { producer :: String
        , offer :: Maybe String
        -- the day the goods arrive, where it was said
        , arrives :: Maybe String
        , orders :: Array { member :: String, lines :: Array { code :: String, quantity :: Number } }
        }
  }

-- | How this reader reads: their language, amounts and names as the page
-- | writes them, and who they are. `them` is the name as it stands after a
-- | word such as "by", where the reader is not named.
type Reading =
  { code :: String
  , words :: Words
  , amount :: Number -> String
  , name :: String -> String
  , them :: String -> String
  , reader :: String
  -- | whom something was bought from, said
  , from :: String -> String
  -- | what somebody took in a purchase, one line for each thing
  , took :: Over -> String -> Array String
  -- | what the reader had ordered in one that was cancelled
  , had :: Over -> Array String
  -- | whether this purchase is over, and was paid
  , paid :: String -> Boolean
  }

-- | How many show before the rest is folded away.
shown :: Int
shown = 5

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

card :: forall w i. String -> Array (HH.HTML w i) -> HH.HTML w i
card title rows = HH.section_ ([ HH.h2_ [ HH.text title ] ] <> rows)

note :: forall w i. String -> HH.HTML w i
note text = HH.p [ cls "note" ] [ HH.text text ]

-- | The first ones, and the rest behind their number.
long :: forall w i. Reading -> Rest w i -> Array (HH.HTML w i) -> Array (HH.HTML w i)
long r rest rows =
  [ if Array.length rows <= shown then HH.text "" else note (r.words.latestOf shown (Array.length rows + rest.many))
  , HH.ul [ cls "past" ] (Array.take shown rows)
  ]
    <>
      if Array.length rows <= shown then []
      else
        [ HH.details_
            ( [ HH.summary_ [ HH.text (r.words.earlier (Array.length rows - shown + rest.many)) ]
              , HH.ul [ cls "past" ] (Array.drop shown rows)
              ]
                <> if rest.many > 0 then [ rest.button (r.words.evenEarlier rest.many) ] else []
            )
        ]

-- | How many rows are only on the disk, before those given, and the button that
-- | brings more of them.
type Rest w i = { many :: Int, button :: String -> HH.HTML w i }

-- | What moved one account, latest first.
rowsOf :: forall w i. Reading -> String -> Array Movement -> Array (HH.HTML w i)
rowsOf r account all = Array.reverse (Array.mapWithIndex Tuple all) >>= \(Tuple i m) ->
  Array.filter (\l -> l.account == account) m.lines <#> \l ->
    moving r m.time (happened r { paid = \p -> r.paid p && not (returned i m l.amount) } m l.amount <> ofStrangers m l.account) l
  where
  -- whether what was pledged came back whole before the purchase was paid
  returned i m amount = Array.any (_ > -0.005) $ Array.scanl (+) amount do
    later <- Array.drop (i + 1) all
    if later.purchase == m.purchase && later.what /= "restBack" then map _.amount (Array.filter (\l -> l.account == account) later.lines) else []
  -- the line of the common fund says whose pledges it took
  ofStrangers m line
    | line == "comune" && m.strangers == [ r.reader ] = r.words.strangerYou
    | line == "comune" && not (Array.null m.strangers) =
        r.words.strangers (Array.length m.strangers > 1) (joinWith ", " (map r.them m.strangers))
    | otherwise = ""

-- | What moved the cash of the group that the reader holds, latest first.
heldOf :: forall w i. Reading -> String -> Array Movement -> Array (HH.HTML w i)
heldOf r holder all = Array.reverse all >>= \m ->
  Array.filter (\l -> l.account == holder) m.cash <#> \l -> moving r m.time (why m l.amount) l
  where
  w = r.words
  why m amount = case m.what of
    "deposit" -> w.cashFrom (whose m)
    "withdrawal" -> w.cashBackTo (whose m)
    "cashDonation" -> w.cashGiven
    "handed"
      | amount > 0.0 -> w.cashHandedBy (r.them (fromMaybe "" m.who))
      | otherwise -> w.cashHandedTo (r.them (fromMaybe "" m.by))
    "restBack" -> w.cashPaid (fromMaybe "" m.purchase)
    _ -> w.cashOfNotAdminYou
  whose m = joinWith ", " (map (r.them <<< _.account) m.lines)

-- | One row: what happened, when, how much, and what was left.
moving :: forall w i. Reading -> Number -> String -> Line -> HH.HTML w i
moving r time what l = HH.li_
  [ HH.span [ cls "what" ] [ HH.text what ]
  , HH.span [ cls "note" ] [ HH.text (dayImpl r.code time) ]
  , HH.span [ cls "amount" ] [ HH.text ((if l.amount > 0.0 then "+" else "") <> r.amount l.amount) ]
  , HH.span [ cls "note after" ] [ HH.text (r.words.after (r.amount l.after)) ]
  ]

-- | What happened, for the account whose amount is given.
happened :: Reading -> Movement -> Number -> String
happened r m amount = case m.what of
  "deposit" -> w.deposit by
  "withdrawal" -> w.withdrawal by
  "donation" -> w.donation by
  "cashDonation" -> w.cashDonation by
  "share" -> w.shared by
  "pledge" -> (if r.paid purchase then w.pledgePaid else w.pledge) purchase
  "pledgeChanged" -> (if amount > 0.0 then w.changedLess else w.changed) purchase by
  "pledgeRefused" -> w.refused purchase by
  "restBack" -> w.restBack purchase
  "cancelled" -> case m.why of
    Just "vote" -> w.cancelledByVote purchase
    Just "left" -> w.cancelledLeft purchase
    Just "removed" -> w.cancelledRemoved purchase
    Just "notAdmin" -> w.cancelledNotAdmin purchase
    _ -> w.cancelledBy purchase by
  "cashTaken" -> case m.why of
    Just "left" -> about w.cashOfGoneYou w.cashOfGone
    Just "removed" -> about w.cashOfRemovedYou w.cashOfRemoved
    _ -> about w.cashOfNotAdminYou w.cashOfNotAdmin
  "accountToFund" ->
    if m.why == Just "removed" then about w.accountOfRemovedYou w.accountOfRemoved
    else about w.accountOfGoneYou w.accountOfGone
  other -> other
  where
  w = r.words
  by = r.them (fromMaybe "" m.by)
  purchase = fromMaybe "" m.purchase
  -- what is said of somebody, to them or of them
  about you they = if m.who == Just r.reader then you else they (r.name (fromMaybe "" m.who))

-- | The card of the reader's own account.
movements :: forall w i. Reading -> Rest w i -> String -> Array Movement -> HH.HTML w i
movements r rest reader all = card r.words.title case rowsOf r reader all of
  [] -> [ note r.words.nothing ]
  rows -> long r rest rows

-- | The card of the cash an admin holds.
heldMovements :: forall w i. Reading -> Rest w i -> String -> Array Movement -> HH.HTML w i
heldMovements r rest holder all = card r.words.heldTitle case heldOf r holder all of
  [] -> [ note r.words.heldNothing ]
  rows -> long r rest rows

-- | What moved the common fund, folded: for its card.
fundMovements :: forall w i. Reading -> Rest w i -> String -> Array Movement -> HH.HTML w i
fundMovements r rest fund all = HH.details_
  ( [ HH.summary_ [ HH.text r.words.fundTitle ] ] <> case rowsOf r fund all of
      [] -> [ note r.words.fundNothing ]
      rows -> long r rest rows
  )

-- | The card of the purchases that are over, latest first, with what more
-- | there is to do with one.
purchasesOver :: forall w i. Reading -> Rest w i -> (Over -> Array (HH.HTML w i)) -> Array Over -> HH.HTML w i
purchasesOver r left more all = card w.overTitle
  if Array.null all then [ note w.noneOver ]
  else long r left (map purchase (Array.reverse all))
  where
  w = r.words
  purchase o = HH.li_
    ( [ HH.strong [ cls "what" ] [ HH.text o.purchase ]
      , HH.span [ cls "what" ] [ HH.text (ended o) ]
      ]
        <> maybe [] (\b -> [ HH.span [ cls "what note" ] [ HH.text (r.from b.producer) ] ]) o.of
        <> (o.shares >>= \s -> [ HH.span [ cls "what note" ] [ HH.text (paidBack o s.toFund (r.name s.member) (r.amount s.amount) <> rest o s) ] ] <> taken o s.member)
        <> more o
    )
  -- nobody took anything from one that was cancelled
  taken o who
    | isNothing o.why = map (\t -> HH.span [ cls "what note took" ] [ HH.text t ]) (r.took o who)
    | who == r.reader = case r.had o of
        [] -> []
        some -> [ HH.span [ cls "what note took" ] [ HH.text (w.hadOrdered (joinWith ", " some)) ] ]
    | otherwise = []
  -- what was not spent of a pledge
  rest o s = case o.why, Object.lookup s.member o.pledged of
    Nothing, Just most | most > s.amount -> (if s.toFund then w.restToFund else w.rest) (r.amount most) (r.amount (most - s.amount))
    _, _ -> ""
  paidBack o toFund = case o.why of
    -- a name and an amount: the same in every language
    Nothing -> \name amount -> name <> ": " <> amount
    Just _ -> if toFund then w.toFund else w.returned
  ended o =
    let
      day = dayImpl r.code o.time
      buyer = r.them o.buyer
      about you they = if o.buyer == r.reader then you else they (r.name o.buyer)
    in
      case o.why of
        Nothing -> w.paid buyer (r.amount (sum (map _.amount o.shares))) day
        Just why -> w.cancelled buyer
          ( case why of
              "vote" -> w.byVote
              "left" -> about w.whenLeftYou w.whenLeft
              "removed" -> about w.whenRemovedYou w.whenRemoved
              "notAdmin" -> about w.whenNotAdminYou w.whenNotAdmin
              _ -> w.byBuyer (r.them (fromMaybe "" o.by))
          )
          day

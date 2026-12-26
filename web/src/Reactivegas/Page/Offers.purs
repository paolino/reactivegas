-- | What can be bought by an offer, as a list to read and as one to choose
-- | from, and writing an offer down.
module Reactivegas.Page.Offers
  ( addGood
  , chosen
  , goodsList
  , noDraft
  , offerRow
  , picker
  , quantityTyped
  , readOffer
  , removeGood
  , signOffer
  , wishLines
  , writeOffer
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object (Object)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Model (Good, Line, Offered, Offering, Terms, readAmount)
import Reactivegas.Page.Html (Card, Html, button, cls, field, folded, longField, note, pick, row, slot, strong, them, typed)
import Reactivegas.Page.State (Action(..), Handler, complain, input, signWritten)
import Reactivegas.Past (dayOver)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Page.State as State
import Reactivegas.Rules (ask)
import Reactivegas.Supply (bare, linesOf, matching, price, quantity, quantityKey, readQuantity, signedOffer, partOfBox)
import Reactivegas.Talk (decoded)
import Reactivegas.Words (Words)

-- | An offer to read: who wrote it down, how long it holds, what is in it.
offerRow :: forall m. Card -> Offering -> Html m
offerRow c o = folded o.offer $
  [ note (w.supply.offerBy (them c o.author) <> validity w o) ]
    <> (if o.note == "" then [] else [ HH.p_ [ HH.text o.note ] ])
    <> termsOf w o.terms
    <> [ folded (w.supply.goods (Array.length o.goods)) [ goodsList w o.goods ] ]
    <> statements c { t: "offer", name: Just o.offer }
  where
  w = c.words

validity :: forall r. Words -> { from :: Maybe String, until :: Maybe String | r } -> String
validity w o = holds <> if maybe false dayOver o.until then " " <> w.supply.daysOver else ""
  where
  holds = case o.from, o.until of
    Just a, Just b -> " " <> w.supply.valid a b
    Just a, Nothing -> " " <> w.supply.validFrom a
    Nothing, Just b -> " " <> w.supply.validUntil b
    Nothing, Nothing -> ""

termsOf :: forall m. Words -> Terms -> Array (Html m)
termsOf w t = if Array.null all then [] else [ note (String.joinWith " " all) ]
  where
  all = Array.catMaybes
    [ map (w.supply.terms.minBoxes <<< show <<< Int.round) t.minBoxes
    , map (w.supply.terms.minAmount <<< w.amount) t.minAmount
    , map (w.supply.terms.transport <<< w.amount) t.transport
    , map (w.supply.terms.freeFrom <<< w.amount) t.freeFrom
    ]

goodsList :: forall m. Words -> Array Good -> Html m
goodsList w goods = HH.ul [ cls "past" ] $ goods <#> \g ->
  HH.li_ [ HH.span [ cls "what" ] [ HH.text g.title ], HH.span [ cls "note" ] [ HH.text (price w g) ] ]

-- ----------------------------------------------------------
-- Choosing
-- ----------------------------------------------------------

-- | The goods with a field each for how much of them, starting from these
-- | lines. A long list is looked through by name.
picker :: forall m. Card -> String -> Array Good -> Array Line -> Array (Html m)
picker c stem goods now =
  (if Array.length goods > Array.length few.shown || find /= "" then [ field st findKey w.supply.find ] else [])
    <> [ HH.div [ cls "goods" ] (map one few.shown) ]
    <> (if few.more > 0 then [ note (w.supply.more few.more) ] else [])
  where
  { st } = c
  w = c.words
  findKey = "find " <> stem
  find = typed st findKey
  few = matching find wanted goods
  has code = Array.find (\l -> l.code == code) now
  wanted code = String.trim (maybe "" identity (Object.lookup (quantityKey stem code) st.inputs)) /= "" || isJust (has code)
  one g =
    let
      key = quantityKey stem g.code
      standing = maybe "" (\l -> bareNumber (quantity w g.measure l.quantity)) (has g.code)
    in
      HH.label [ cls "good" ]
        [ HH.span_ [ HH.text g.title, HH.small_ [ HH.text (price w g) ] ]
        , HH.input
            [ HP.name key
            , HP.value (fromMaybe standing (Object.lookup key st.inputs))
            , HP.attr (HH.AttrName "inputmode") (if g.measure == "piece" then "numeric" else "decimal")
            , HP.placeholder (sign g.measure)
            , HE.onValueInput (Quantity stem goods now <<< Object.singleton key)
            ]
        , maybe (HH.text "") (\part -> HH.small_ [ HH.text part ])
            (readQuantity g.measure (fromMaybe standing (Object.lookup key st.inputs)) >>= partOfBox w g)
        ]
  bareNumber = String.takeWhile (_ /= String.codePointFromChar ' ')
  sign = case _ of
    "gram" -> "kg"
    "millilitre" -> "l"
    _ -> "0"

-- | What these fields say is wanted, or the good whose quantity is no number.
chosen :: Card -> String -> Array Good -> Array Line -> Either Good (Array Line)
chosen { st } = linesOf st.inputs

-- | For a request: the lines wanted, or what to say of them.
wishLines :: Card -> String -> Maybe Offering -> Array Line -> Either (Words -> String) (Array Line)
wishLines c stem offer now = case offer of
  Nothing -> Right []
  Just o -> case chosen c stem o.goods now of
    Left g -> Left \w -> w.supply.problem.quantity g.title
    Right [] -> Left _.supply.problem.nothingChosen
    Right some -> Right some

-- | Keep what was typed, and have the rules say what it all comes to. The
-- | answer is for these fields as they are: typed on meanwhile, the next one
-- | brings its own.
quantityTyped :: forall o m. MonadAff m => String -> Array Good -> Array Line -> Object String -> Handler o m
quantityTyped stem goods now written = do
  H.modify_ \s -> s { inputs = Object.union written s.inputs, costs = Object.delete stem s.costs }
  st <- H.get
  case linesOf st.inputs stem goods now of
    Left _ -> pure unit
    Right wanted -> do
      r <- liftAff (ask (encodeJson { ask: "cost", goods: map bare (map encodeJson goods), lines: wanted }))
      after <- H.get
      when (hush (linesOf after.inputs stem goods now) == Just wanted) case r of
        Right json | Right (cents :: Number) <- decoded json ->
          H.modify_ \s -> s { costs = Object.insert stem cents s.costs }
        _ -> pure unit

-- ----------------------------------------------------------
-- Writing one down
-- ----------------------------------------------------------

-- | The name of a field of the form for this producer: each has a form of its own.
fieldOf :: String -> String -> String
fieldOf producer name = name <> " " <> producer

-- | Write down what this producer offers: from an AI that read the price list,
-- | or by hand; both end in the same list, to check before signing it.
writeOffer :: forall m. Card -> String -> Html m
writeOffer c producer = folded w.supply.addOffer $
  [ note w.supply.addExplain ]
    <>
      ( case mine of
          Nothing ->
            [ folded w.supply.withAi
                [ note w.supply.forAi
                , row
                    [ case st.forAi of
                        Just text -> button st (Copy _.supply.copiedForAi text) w.supply.copyForAi
                        Nothing -> HH.a [ cls "button", HP.href "offer-for-ai.txt", HP.target "_blank" ] [ HH.text w.supply.copyForAi ]
                    ]
                , longField st (at "offer-paste") w.supply.paste
                , row [ button st (if String.trim (typed st (at "offer-paste")) == "" then Unwritten _.supply.problem.paste else ReadOffer producer) w.supply.readPaste ]
                ]
            , folded w.supply.byHand byHand
            ]
          Just o ->
            [ HH.p_ [ HH.strong_ [ HH.text w.supply.understood ] ]
            , note w.supply.checkIt
            , note (String.trim (validity w o))
            , slot (termsOf w o.terms)
            , note (w.supply.howMany (Array.length o.goods))
            , slot (toCheck o.goods)
            , folded w.supply.byHand byHand
            , field st (at "offer-name") w.supply.offerName
            , longField st (at "offer-note") w.supply.offerNote
            , row [ strong st signing w.supply.signOffer, button st (NoDraft producer) w.supply.startAgain ]
            ]
      )
  where
  { st } = c
  w = c.words
  mine = Object.lookup producer st.drafts
  at = fieldOf producer
  -- a long list is looked through by name, so that signing it is never far
  toCheck goods =
    let
      few = matching (typed st (at "find new")) (const false) goods
    in
      (if Array.length goods > Array.length few.shown then [ field st (at "find new") w.supply.find ] else [])
        <>
          [ HH.ul [ cls "goods" ] $ few.shown <#> \g ->
              HH.li [ cls "good" ]
                [ HH.span_ [ HH.text g.title, HH.small_ [ HH.text (price w g) ] ]
                , button st (RemoveGood producer g.code) w.supply.removeGood
                ]
          ]
        <> (if few.more > 0 then [ note (w.supply.more few.more) ] else [])
  signing
    | String.trim (typed st (at "offer-name")) == "" = Unwritten _.supply.problem.offerName
    | maybe true (Array.null <<< _.goods) mine = Unwritten _.supply.problem.noGoods
    | otherwise = SignOffer producer
  byHand =
    [ field st (at "good-title") w.supply.goodTitle
    , field st (at "good-price") w.supply.goodPrice
    , pick st (at "good-per") w.supply.goodPer w.supply.choose
        [ { value: "piece", label: w.supply.piece }, { value: "gram", label: w.supply.kilo }, { value: "millilitre", label: w.supply.litre } ]
    , field st (at "good-tax") w.supply.goodTax
    , field st (at "good-box") w.supply.goodBox
    , row [ button st (AddGood producer) w.supply.addGood ]
    ]

readOffer :: forall o m. MonadAff m => String -> Handler o m
readOffer producer = do
  text <- input (at "offer-paste")
  r <- liftAff (ask (encodeJson { ask: "offered", text }))
  case r of
    Left t -> complain \w -> w.supply.notRead t.detail
    Right json -> case decoded json of
      Left t -> complain \w -> w.supply.notRead t.detail
      Right (offered :: Offered) -> H.modify_ \s -> s
        { drafts = Object.insert producer offered s.drafts
        , inputs = Object.insert (at "offer-note") offered.note (Object.delete (at "offer-paste") s.inputs)
        }
  where
  at = fieldOf producer

-- | One more thing in the offer being written.
addGood :: forall o m. MonadAff m => String -> Handler o m
addGood producer = do
  title <- String.trim <$> input (at "good-title")
  priced <- readAmount <$> input (at "good-price")
  measure <- input (at "good-per")
  tax <- readAmount <$> input (at "good-tax")
  boxed <- String.trim <$> input (at "good-box")
  st <- H.get
  let
    so = fromMaybe nothingYet (Object.lookup producer st.drafts)
    code = String.trim (String.take 80 (String.joinWith " " (Array.filter (_ /= "") (String.split (String.Pattern "\n") title))))
    box = if boxed == "" then Just Nothing else map Just (readQuantity measure boxed)
  case priced, tax, box of
    _, _, _ | code == "" -> complain _.supply.problem.title
    _, _, _ | Array.any (\g -> g.code == code) so.goods -> complain _.supply.problem.sameTitle
    Nothing, _, _ -> complain _.supply.problem.price
    _, _, _ | measure == "" -> complain \w -> w.supply.goodPer <> ": " <> w.choose
    _, Nothing, _ -> complain _.supply.problem.tax
    _, _, Just (Just 0.0) -> complain _.supply.problem.box
    _, _, Nothing -> complain _.supply.problem.box
    Just cents, Just percent, Just some -> H.modify_ \s -> s
      { drafts = Object.insert producer
          (so { goods = Array.snoc so.goods { code, title: String.take 200 title, measure, price: cents, per: if measure == "piece" then 1.0 else 1000.0, tax: percent, box: some } })
          s.drafts
      -- the measure and the tax are often the same for the next one
      , inputs = Object.delete (at "good-title") (Object.delete (at "good-price") (Object.delete (at "good-box") s.inputs))
      }
  where
  at = fieldOf producer
  nothingYet = { note: "", from: Nothing, until: Nothing, terms: { minBoxes: Nothing, minAmount: Nothing, transport: Nothing, freeFrom: Nothing }, goods: [] }

removeGood :: forall o m. String -> String -> Handler o m
removeGood producer code = H.modify_ \s -> s
  { drafts = Object.update (\o -> Just o { goods = Array.filter (\g -> g.code /= code) o.goods }) producer s.drafts }

-- | Leave an offer unfinished, with what was written of it.
noDraft :: forall o m. String -> Handler o m
noDraft producer = H.modify_ \s -> s
  { drafts = Object.delete producer s.drafts
  , inputs = Object.delete (fieldOf producer "offer-name") (Object.delete (fieldOf producer "offer-note") s.inputs)
  }

signOffer :: forall o m. MonadAff m => String -> Handler o m
signOffer producer = do
  st <- H.get
  case Object.lookup producer st.drafts of
    Just offered -> do
      signWritten [ (at "offer-name"), (at "offer-note") ] _.supply.offerAdded
        (State.money (offer (String.trim (typed st (at "offer-name"))) (String.trim (typed st (at "offer-note"))) offered))
      after <- H.get
      when (isNothing after.trouble) (noDraft producer)
    Nothing -> pure unit
  where
  at = fieldOf producer
  offer :: String -> String -> Offered -> Json
  offer = signedOffer producer

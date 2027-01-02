-- | What can be bought by an offer, as a list to read and as one to choose
-- | from, and writing an offer down.
module Reactivegas.Page.Offers
  ( addGood
  , chosen
  , goodsList
  , inBox
  , noDraft
  , offerCard
  , offerLine
  , offerRow
  , picker
  , quantityTyped
  , fieldOf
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
import Reactivegas.Page.Html (Card, Entry, Html, explain, button, card, cls, field, folded, line, longField, note, pick, row, slot, them, typed, keyed, strongKeyed)
import Reactivegas.Page.Part (offerThing)
import Reactivegas.Page.State (Action(..), Handler, complain, input, signWritten)
import Reactivegas.Past (dayOver, dayWritten)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Page.State as State
import Reactivegas.Rules (ask)
import Reactivegas.Supply (asked, bare, linesOf, matching, price, quantity, quantityKey, readQuantity, signedOffer, partOfBox, netPrice)
import Reactivegas.Talk (decoded)
import Reactivegas.Words (Words)

-- | An offer to read: who wrote it down, how long it holds, what is in it.
offerRow :: forall m. Card -> Offering -> Html m
offerRow c o = folded o.offer (reading c o (pure <<< folded (c.words.supply.goods (Array.length o.goods))))

-- | The same alone on the screen, with all that is in it in view.
offerCard :: forall m. Card -> Offering -> Html m
offerCard c o = card o.offer (reading c o (Array.cons (note (c.words.supply.goods (Array.length o.goods)))))

-- | The line that opens it, under its producer.
offerLine :: Card -> Offering -> Entry
offerLine c o = line (offerThing o.producer o.offer) o.offer (w.supply.goods (Array.length o.goods)) ""
  where
  w = c.words

reading :: forall m. Card -> Offering -> (Array (Html m) -> Array (Html m)) -> Array (Html m)
reading c o goods =
  [ note (w.supply.offerBy (them c o.author) <> validity w o) ]
    <> (if o.note == "" then [] else [ HH.p_ [ HH.text o.note ] ])
    <> termsOf w o.terms
    <> goods [ goodsList w o.goods ]
    <> statements c { t: "offer", name: Just o.offer }
  where
  w = c.words

validity :: forall r. Words -> { from :: Maybe String, until :: Maybe String | r } -> String
validity w o = holds <> if maybe false dayOver o.until then " " <> w.supply.daysOver else ""
  where
  holds = case o.from, o.until of
    Just a, Just b -> " " <> w.supply.valid (day a) (day b)
    Just a, Nothing -> " " <> w.supply.validFrom (day a)
    Nothing, Just b -> " " <> w.supply.validUntil (day b)
    Nothing, Nothing -> ""
  day = dayWritten w.code

termsOf :: forall m. Words -> Terms -> Array (Html m)
termsOf w t = if Array.null all then [] else [ note (String.joinWith " " all) ]
  where
  all = asked w w.amount t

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
      standing = maybe "" (\l -> inBox w g l.quantity) (has g.code)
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
  sign = case _ of
    "gram" -> "kg"
    "millilitre" -> "l"
    _ -> "0"

-- | A quantity as it is written in the box of a good, which says the measure.
inBox :: Words -> Good -> Number -> String
inBox w g = String.takeWhile (_ /= String.codePointFromChar ' ') <<< quantity w g.measure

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
          H.modify_ \s -> s { costs = Object.insert stem { lines: wanted, cost: cents } s.costs }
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
  [ explain w.supply.addExplain ]
    <>
      ( case mine of
          Nothing ->
            [ folded w.supply.withAi
                [ explain w.supply.forAi
                , row
                    [ case st.forAi of
                        Just text -> button st (Copy _.supply.copiedForAi text) w.supply.copyForAi
                        Nothing -> HH.a [ cls "button", HP.href "offer-for-ai.txt", HP.target "_blank" ] [ HH.text w.supply.copyForAi ]
                    ]
                , longField st (at "offer-paste") w.supply.paste
                , row [ button st (if String.trim (typed st (at "offer-paste")) == "" then Unwritten _.supply.problem.paste else ReadOffer producer) w.supply.readPaste ]
                ]
            , folded w.supply.byHand ([ note w.supply.byHandFirst, field st (at "offer-name") w.supply.offerName ] <> byHand)
            ]
          Just o ->
            [ HH.p_ [ HH.strong_ [ HH.text w.supply.understood ] ]
            , note w.supply.checkIt
            , note (String.trim (validity w o))
            , slot (termsOf w o.terms)
            , note (w.supply.howMany (Array.length o.goods))
            , slot (toCheck o.goods)
            , byHandFold
            , folded w.supply.byHandTerms
                [ day "offer-from" w.supply.offerFrom
                , day "offer-until" w.supply.offerUntil
                , field st (at "offer-transport") w.supply.offerTransport
                , field st (at "offer-free") w.supply.offerFree
                , field st (at "offer-least") w.supply.offerLeast
                , field st (at "offer-boxes") w.supply.offerBoxes
                , note w.supply.termsUntaxed
                ]
            , field st (at "offer-name") w.supply.offerName
            , longField st (at "offer-note") w.supply.offerNote
            , row
                [ strongKeyed (map at [ "offer-name", "offer-from", "offer-until", "offer-transport", "offer-free", "offer-least", "offer-boxes" ]) st signing w.supply.signOffer
                , button st (NoDraft producer) w.supply.startAgain
                ]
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
  -- whoever writes by hand goes on writing: it stays open after each thing
  byHandFold
    | typed st (at "by-hand") == "" = folded w.supply.byHand byHand
    | otherwise = HH.details [ HP.attr (HH.AttrName "open") "open" ] (Array.cons (HH.summary_ [ HH.text w.supply.byHand ]) byHand)
  day key label = HH.label_
    [ HH.span_ [ HH.text label ]
    , HH.input [ HP.type_ HP.InputDate, HP.name (at key), HP.value (typed st (at key)), HE.onValueInput (Type (at key)) ]
    ]
  byHand =
    [ field st (at "good-title") w.supply.goodTitle
    , field st (at "good-price") w.supply.goodPrice
    , pick st (at "good-per") w.supply.goodPer w.supply.choose
        [ { value: "piece", label: w.supply.piece }, { value: "gram", label: w.supply.kilo }, { value: "millilitre", label: w.supply.litre } ]
    , pick st (at "good-taxin") w.supply.goodTaxIn w.supply.choose
        [ { value: "in", label: w.supply.withTax }, { value: "out", label: w.supply.withoutTax } ]
    , note w.supply.taxUnsure
    , field st (at "good-tax") w.supply.goodTax
    , field st (at "good-box") case typed st (at "good-per") of
        "gram" -> w.supply.goodBoxKilos
        "millilitre" -> w.supply.goodBoxLitres
        _ -> w.supply.goodBox
    , note w.supply.boxShared
    , row [ keyed (map at [ "good-title", "good-price", "good-tax", "good-box" ]) st (AddGood producer) w.supply.addGood ]
    ]

readOffer :: forall o m. MonadAff m => String -> Handler o m
readOffer producer = do
  text <- input (at "offer-paste")
  r <- liftAff (ask (encodeJson { ask: "offered", text }))
  let
    marks mark = Array.length (String.split (String.Pattern mark) text)
    unreadable w = if marks "{" > marks "}" then w.supply.cut else w.supply.notRead
  case r of
    Left _ -> complain unreadable
    Right json -> case decoded json of
      Left _ -> complain unreadable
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
  included <- input (at "good-taxin")
  -- who wrote a price with the tax in it need not know how much of it is tax
  tax <- (\t -> if String.trim t == "" && included == "in" then Just 0.0 else readAmount (String.replace (String.Pattern "%") (String.Replacement "") t)) <$> input (at "good-tax")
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
    _, _, _ | included == "" -> complain \w -> w.supply.goodTaxIn <> ": " <> w.choose
    Just cents, Just percent, Just some -> case netPrice (included == "in") measure cents percent of
      Nothing -> complain _.supply.problem.tooLarge
      Just { price: net, per } -> H.modify_ \s ->
        s
          { drafts = Object.insert producer
              (so { goods = Array.snoc so.goods { code, title: String.take 200 title, measure, price: net, per, tax: percent, box: some } })
              s.drafts
          -- the tax and whether it was in are often the same for the next one;
          -- what the price is for is asked again, or a jar goes by the kilo
          , inputs = Object.insert (at "by-hand") "yes"
              (Object.delete (at "good-title") (Object.delete (at "good-price") (Object.delete (at "good-box") (Object.delete (at "good-per") s.inputs))))
          }
  where
  at = fieldOf producer
  nothingYet = { note: "", from: Nothing, until: Nothing, terms: { minBoxes: Nothing, minAmount: Nothing, transport: Nothing, freeFrom: Nothing }, goods: [] }

-- | The offer with what was written by hand beside its things: days, delivery
-- | and least order. What is left empty stays as it was.
besides :: (String -> String) -> Offered -> Either (Words -> String) Offered
besides written o = do
  transport <- money "offer-transport" o.terms.transport
  freeFrom <- money "offer-free" o.terms.freeFrom
  minAmount <- money "offer-least" o.terms.minAmount
  minBoxes <- case written "offer-boxes" of
    "" -> Right o.terms.minBoxes
    text -> maybe (Left _.supply.problem.box) (Right <<< Just <<< Int.toNumber) (Int.fromString text)
  pure o
    { from = day "offer-from" o.from
    , until = day "offer-until" o.until
    , terms = { minBoxes, minAmount, transport, freeFrom }
    }
  where
  money key kept = case written key of
    "" -> Right kept
    text -> maybe (Left _.problem.amount) (Right <<< Just) (readAmount text)
  day key kept = if written key == "" then kept else Just (written key)

removeGood :: forall o m. String -> String -> Handler o m
removeGood producer code = H.modify_ \s -> s
  { drafts = Object.update (\o -> Just o { goods = Array.filter (\g -> g.code /= code) o.goods }) producer s.drafts }

-- | Leave an offer unfinished, with what was written of it.
noDraft :: forall o m. String -> Handler o m
noDraft producer = H.modify_ \s -> s
  { drafts = Object.delete producer s.drafts
  , inputs = Array.foldr (Object.delete <<< fieldOf producer) s.inputs
      [ "by-hand", "offer-name", "offer-note", "offer-from", "offer-until", "offer-transport", "offer-free", "offer-least", "offer-boxes", "good-title", "good-price", "good-per", "good-tax", "good-taxin", "good-box" ]
  }

signOffer :: forall o m. MonadAff m => String -> Handler o m
signOffer producer = do
  st <- H.get
  case Object.lookup producer st.drafts of
    Just offered -> case besides (String.trim <<< typed st <<< at) offered of
      Left why -> complain why
      Right whole -> do
        signWritten [ (at "offer-name"), (at "offer-note") ] _.supply.offerAdded
          (State.money (offer (String.trim (typed st (at "offer-name"))) (String.trim (typed st (at "offer-note"))) whole))
        after <- H.get
        when (isNothing after.trouble) (noDraft producer)
    Nothing -> pure unit
  where
  at = fieldOf producer
  offer :: String -> String -> Offered -> Json
  offer = signedOffer producer

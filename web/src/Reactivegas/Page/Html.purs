-- | What every card is drawn with.
module Reactivegas.Page.Html
  ( Card
  , Html
  , Entry
  , amountButton
  , button
  , card
  , cls
  , danger
  , explain
  , field
  , folded
  , inOrder
  , instead
  , keyed
  , pressedBy
  , quiet
  , strongKeyed
  , line
  , lines
  , listed
  , longField
  , movedLink
  , movedRows
  , note
  , offered
  , onShow
  , only
  , outermost
  , ownName
  , password
  , passwordInUse
  , pick
  , reading
  , rest
  , row
  , secret
  , shownAmountButton
  , shownLink
  , slot
  , strong
  , thereLink
  , them
  , toOthers
  , tookIn
  , typed
  , voters
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Assistant (alike)
import Reactivegas.Browser as Browser
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Good, Line, View, officialName, offerOf, producerCalled, saysCalled)
import Reactivegas.Page.Part (Thing)
import Reactivegas.Page.State (Action(..), State)
import Reactivegas.Past as Past
import Reactivegas.Server (Older)
import Reactivegas.Still (Still)
import Reactivegas.Supply (portion, price)
import Reactivegas.Tell as Tell
import Reactivegas.Words (Words)

-- | What every card of a group's page is drawn from.
type Card =
  { st :: State
  , view :: View
  -- | Who the card is drawn for: nobody, for who signs nothing here
  , me :: String
  , admin :: Boolean
  , name :: String -> String
  , words :: Words
  -- | Who reads the page, a member or not
  , reader :: String
  , group :: String
  }

type Html m = H.ComponentHTML Action () m

cls :: forall r i. String -> HP.IProp (class :: String | r) i
cls = HP.class_ <<< HH.ClassName

field :: forall m. State -> String -> String -> Html m
field st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.input
      [ HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , completes (filledWith key)
      , HE.onValueInput (Type key)
      ]
  ]

password :: forall m. State -> String -> String -> Html m
password st key = secret st key (filledWith key)

-- | A password that was chosen before: none is suggested for it.
passwordInUse :: forall m. State -> String -> String -> Html m
passwordInUse st key = secret st key "current-password"

secret :: forall m. State -> String -> String -> String -> Html m
secret st key filled label = HH.div [ cls "secret" ]
  [ HH.label_
      [ HH.span_ [ HH.text label ]
      , HH.input
          [ HP.type_ (if onShow st key then HP.InputText else HP.InputPassword)
          , HP.value (fromMaybe "" (Object.lookup key st.inputs))
          , HP.name key
          , completes filled
          , HP.attr (HH.AttrName "autocapitalize") "none"
          , HP.attr (HH.AttrName "spellcheck") "false"
          , HE.onValueInput (Type key)
          ]
      ]
  , HH.button
      [ HP.type_ HP.ButtonButton
      , HP.attr (HH.AttrName "aria-label") (if onShow st key then st.words.identity.hide else st.words.identity.show)
      , HE.onClick (const (Type ("shown " <> key) (if onShow st key then "" else "1")))
      ]
      [ HH.text (if onShow st key then st.words.identity.hideIt else st.words.identity.showIt) ]
  ]

-- | Whether the person chose to read what they write in this password's field.
onShow :: State -> String -> Boolean
onShow st key = Object.lookup ("shown " <> key) st.inputs == Just "1"

-- | What a field is for, said to who keeps names and passwords for the person.
completes :: forall r i. String -> HP.IProp r i
completes = HP.attr (HH.AttrName "autocomplete")

filledWith :: String -> String
filledWith key =
  if Array.elem key [ "identity-name", "open-name" ] then "username"
  else if Array.elem key [ "identity-password", "identity-again", "owner-new", "owner-again" ] then "new-password"
  else if Array.elem key [ "open-password", "file-password", "owner-password" ] then "current-password"
  else "on"

longField :: forall m. State -> String -> String -> Html m
longField st key label = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.textarea
      [ HP.value (fromMaybe "" (Object.lookup key st.inputs))
      , HP.name key
      , HP.rows 3
      , HE.onValueInput (Type key)
      ]
  ]

button :: forall m. State -> Action -> String -> Html m
button st action label =
  HH.button ([ HP.type_ HP.ButtonButton, HE.onClick (const action), HP.disabled st.busy ] <> marked st action []) [ HH.text label ]

-- | What says of a button that the keyboard's key presses it, in these fields
-- | and in no other: where no button names a field, the key does nothing there.
pressedBy :: forall r i. Array String -> HP.IProp r i
pressedBy = HP.attr (HH.AttrName "data-enter") <<< String.joinWith "\n"

-- | A button that the keyboard's key presses too.
keyed :: forall m. Array String -> State -> Action -> String -> Html m
keyed fields st action label =
  HH.button ([ pressedBy fields, HE.onClick (const action), HP.disabled st.busy ] <> marked st action []) [ HH.text label ]

strongKeyed :: forall m. Array String -> State -> Action -> String -> Html m
strongKeyed fields st action label =
  HH.button ([ pressedBy fields, HE.onClick (const action), HP.disabled st.busy ] <> marked st action [ "strong" ]) [ HH.text label ]

-- | The one thing a card is there for.
strong :: forall m. State -> Action -> String -> Html m
strong = weighed "strong"

-- | What removes somebody, or leaves.
danger :: forall m. State -> Action -> String -> Html m
danger = weighed "danger"

weighed :: forall m. String -> State -> Action -> String -> Html m
weighed weight st action label =
  HH.button ([ HE.onClick (const action), HP.disabled st.busy ] <> marked st action [ weight ]) [ HH.text label ]

-- | How a button looks: the one that does what an assistant prepared shows it.
marked :: forall r i. State -> Action -> Array String -> Array (HP.IProp (class :: String | r) i)
marked st action looks = case looks <> (if does then [ "suggested" ] else []) of
  [] -> []
  some -> [ cls (String.joinWith " " some) ]
  where
  does = fromMaybe false (alike <$> (_.payload <$> Array.head st.steps) <*> signs action)

-- | What pressing this signs, as far as it takes to know it for the same thing:
-- | an amount is not said, as it can still be changed.
signs :: Action -> Maybe Json
signs = case _ of
  Sign _ payload -> Just payload
  SignShown _ _ payload -> Just payload
  SignWritten _ _ payload -> Just payload
  SignWrittenIf _ _ _ payload -> Just payload
  ProposeRules _ payload -> Just payload
  SignAmount _ make _ -> Just (make 0.0)
  SignAmountShown _ _ make _ -> Just (make 0.0)
  ThenOpen _ action -> signs action
  ThenTell _ action -> signs action
  SignName _ _ t -> Just (encodeJson { t })
  SignOffer producer -> Just (encodeJson { t: "addOffer", producer })
  Collect from _ -> Just (encodeJson { t: "transferCash", from })
  OrderPledging p _ -> Just (encodeJson { t: "order", purchase: p.purchase })
  Order p _ -> Just (encodeJson { t: "order", purchase: p.purchase })
  Pay p _ -> Just (encodeJson { t: "settle", purchase: p.purchase })
  AskVote _ _ target
    | target.t == "sharing" -> Just (encodeJson { t: "askSharing" })
    | otherwise -> Just (encodeJson { t: "askMoney", target: { purchase: target.purchase } })
  _ -> Nothing

-- | A place of its own for what may be there or not, or be more or fewer: what
-- | stands below it keeps its own place, so a field there is not drawn again
-- | under somebody who is typing in it.
slot :: forall m. Array (Html m) -> Html m
slot = HH.div_

card :: forall m. String -> Array (Html m) -> Html m
card title rows = HH.section_ ([ HH.h2_ [ HH.text title ] ] <> rows)

note :: forall m. String -> Html m
note text = HH.p [ cls "note" ] [ HH.text text ]

-- | What only explains: who knows the page can have it without. What may cost
-- | money or an identity, and what says how things stand, is a `note`.
explain :: forall m. String -> Html m
explain text = HH.p [ cls "note explain" ] [ HH.text text ]

row :: forall m. Array (Html m) -> Html m
row = HH.div [ cls "row" ]

-- | A line of a list opens one thing, alone on the screen: what it is, why it is
-- | there or how it stands, and a figure.
type Entry = { opens :: Thing, title :: String, why :: String, aside :: String }

line :: Thing -> String -> String -> String -> Entry
line opens title why aside = { opens, title, why, aside }

lines :: forall m. State -> Array Entry -> Html m
lines st = case _ of
  [] -> HH.text ""
  some -> HK.div [ cls "lines" ] $ some <#> \l -> Tuple (String.joinWith "\n" l.opens) $
    HH.button
      ( [ HE.onClick (const (Open l.opens)), HP.attr (HH.AttrName "data-opens") (String.joinWith "/" l.opens) ]
          <> if l.opens /= [] && Array.take (Array.length l.opens) st.thing == l.opens then [ HP.attr (HH.AttrName "aria-current") "true" ] else []
      )
      [ HH.span_ [ HH.b_ [ HH.text l.title ], if l.why == "" then HH.text "" else HH.small_ [ HH.text l.why ] ]
      , HH.span [ cls "aside" ] [ HH.text l.aside ]
      ]

-- | There only while this thing is what is open: the empty one is the list a
-- | part begins with.
only :: forall m. State -> Thing -> Array (Html m) -> Html m
only st thing = HH.div [ HP.attr (HH.AttrName "data-thing") (String.joinWith "/" thing), hiddenWhen (st.thing /= thing) ]

-- | There while this thing is open, or anything opened in it.
outermost :: forall m. State -> Thing -> Html m -> Html m
outermost st thing one = HH.div [ HP.attr (HH.AttrName "data-thing") (String.joinWith "/" thing), hiddenWhen (Array.take (Array.length thing) st.thing /= thing) ] [ one ]

hiddenWhen :: forall r i. Boolean -> HP.IProp r i
hiddenWhen = HP.prop (HH.PropName "hidden")

-- | What is needed rarely: only its title shows until it is opened.
folded :: forall m. String -> Array (Html m) -> Html m
folded title = HH.details_ <<< Array.cons (HH.summary_ [ HH.text title ])

-- | The way to the group on another server. The address was kept or received:
-- | it is a link only if it is a web address.
thereLink :: forall m. Words -> String -> String -> Html m
thereLink w address group = linkTo w address ("#group=" <> group)

-- | The same from the address a group left: who follows it was a member, and is
-- | asked first for the identity they had.
movedLink :: forall m. Words -> String -> String -> Html m
movedLink w address group = linkTo w address ("#group=" <> group <> "&moved")

linkTo :: forall m. Words -> String -> String -> Html m
linkTo w address at = case Browser.webOrigin address of
  "" -> HH.text ""
  server -> HH.a [ cls "button", HP.href (server <> "/" <> at) ] [ HH.text w.moved.openThere ]

-- | What is shown only where the rules would accept it.
offered :: forall a. Offer -> Array a -> Array a
offered offer what = if offer == Offered then what else []

-- | In the place of the buttons that are missing, what they wait for.
instead :: forall m. Words -> Array Offer -> Array (Html m)
instead w = map (note <<< Tell.lacking w) <<< May.missing

-- | One of these, with nothing chosen in advance: what comes first says so.
pick :: forall m. State -> String -> String -> String -> Array { value :: String, label :: String } -> Html m
pick st key label first options = HH.label_
  [ HH.span_ [ HH.text label ]
  , HH.select [ HP.name key, HE.onValueChange (Type key) ]
      ( Array.cons (HH.option [ HP.value "" ] [ HH.text first ])
          (map (\o -> HH.option [ HP.value o.value, HP.selected (typed st key == o.value) ] [ HH.text o.label ]) options)
      )
  ]

-- | What is written in this field.
typed :: State -> String -> String
typed st key = fromMaybe "" (Object.lookup key st.inputs)

-- | A field for an amount and the button that signs for it.
amountButton :: forall m. State -> String -> String -> (Number -> Words -> String) -> (Number -> Json) -> Html m
amountButton st key label done make =
  row [ field st key st.words.purchase.amount, keyed [ key ] st (SignAmount done make key) label ]

-- | The same, signed only if the group still says what the button showed.
shownAmountButton :: forall m. State -> Still -> String -> String -> (Number -> Words -> String) -> (Number -> Json) -> Html m
shownAmountButton st still key label done make =
  row [ field st key st.words.purchase.amount, keyed [ key ] st (SignAmountShown still done make key) label ]

-- | These people, by the name they go by here: the reader first, and the others as
-- | in a list of names.
inOrder :: Card -> Array String -> Array String
inOrder { name, reader } = Array.sortWith \i -> Tuple (i /= reader) (String.toLower (name i))

-- | These people by name, or that there is nobody: after a word such as "by".
voters :: Card -> Array String -> String
voters c = people c (them c)

-- | The same, in a list after a colon.
listed :: Card -> Array String -> String
listed c@{ words: w, name, reader } = people c \i -> if i == reader then w.you.listed else name i

people :: Card -> (String -> String) -> Array String -> String
people { words: w } called = case _ of
  [] -> w.nobody
  some -> String.joinWith ", " (map called some)

-- | Those a decision waits for who have signed nothing for a day: nobody is
-- | blamed for a night's sleep. Each with the day from which they are waited for
-- | no more.
quiet :: Card -> (String -> String -> String) -> Array String -> Array String
quiet c say = Array.mapMaybe \who -> case Object.lookup who v.countsUntil of
  Just until | who /= c.reader && v.time - (until - v.rules.config.silence) > 86400.0 -> Just (say (c.name who) (Past.onDay c.words.code until))
  _ -> Nothing
  where
  v = c.view

-- | One of them after such a word.
them :: Card -> String -> String
them { words: w, name, reader } = Tell.them w name reader

-- | What others call this person: for the reader it is what the group hears, not
-- | the word the page speaks to them with.
toOthers :: Card -> String -> String
toOthers c who
  | who /= c.reader = c.name who
  | otherwise = fromMaybe (String.take 10 who) (saysCalled c.view who <|> (Object.lookup who c.st.names >>= \kept -> if kept == "me" then Nothing else Just kept))

-- | What somebody took in a purchase that is over, one line for each thing.
tookIn :: (Array Good -> Line -> String) -> Card -> Past.Over -> String -> Array String
tookIn said c o who = if Array.elem who o.covered then orderedIn said c o who else []

-- | What somebody had in their order there, paid or not.
orderedIn :: (Array Good -> Line -> String) -> Card -> Past.Over -> String -> Array String
orderedIn said c o who = fromMaybe [] do
  b <- o.of
  offer <- b.offer >>= offerOf c.view
  theirs <- Array.find (\x -> x.member == who) b.orders
  pure (map (said offer.goods) theirs.lines)

-- | How the movements of a group's money are told.
reading :: Card -> Past.Reading
reading c@{ words: w, name, reader } =
  { code: w.code, words: w.past, amount: w.amount, name, them: them c, reader, from: w.supply.from <<< producerCalled c.view, took: tookIn priced c, had, paid }
  where
  had o = orderedIn (portion w) c o reader
  -- one of the same name may be open again
  paid p = not (Array.any (\x -> x.purchase == p) c.view.money.purchases) && Array.any (\x -> x.purchase == p && isNothing x.why && Array.any (\s -> s.member == reader) x.shares) c.view.over
  -- with the price the offer gave for it
  priced goods l = portion w goods l <> maybe "" (\g -> w.supply.offeredAt (price w (g { box = Nothing }))) (Array.find (\g -> g.code == l.code) goods)

-- | What moved an account: the latest that this browser put away, and what came
-- | after.
movedRows :: forall m. Card -> (Older -> { rows :: Array Past.Movement, count :: Int }) -> String -> (Past.Reading -> Past.Rest (H.ComponentSlot () m Action) Action -> String -> Array Past.Movement -> Html m) -> Html m
movedRows c which account draw = draw (reading c) (rest c (maybe 0 (\some -> some.count - Array.length some.rows) there)) account (maybe [] _.rows there <> c.view.movements)
  where
  there = which <<< _.older <$> c.st.loaded

-- | What is left on the disk, and the button for some of it.
rest :: forall m. Card -> Int -> Past.Rest (H.ComponentSlot () m Action) Action
rest c many = { many, button: button c.st Earlier }

-- | A link that could not be passed on, to be selected and copied.
shownLink :: forall m. String -> Html m
shownLink link = HH.textarea [ HP.name "link", HP.value link, HP.readOnly true, HP.rows (if String.length link < 120 then 2 else 4) ]

-- | Where the reader writes a name of their own for somebody or for a group,
-- | with the way back to the official one.
ownName :: forall m. State -> String -> String -> Html m
ownName st key says = HH.div_
  [ row [ field st ("name-" <> key) says, keyed [ "name-" <> key ] st (NameMember key) w.save ]
  , slot case officialName st.names key of
      Just official -> [ note (w.official official), row [ button st (UseOfficialName key) w.useOfficial ] ]
      Nothing -> []
  ]
  where
  w = st.words.members

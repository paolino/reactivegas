-- | One's identity: making it, saving it, bringing it here from a file or a
-- | copy, and putting it on a new key.
module Reactivegas.Page.Identity
  ( bring
  , createIdentity
  , deleteCopy
  , firstStep
  , leaveCopy
  , newKey
  , openCopy
  , openFile
  , saveFile
  , settled
  , suggestPassword
  , keeping
  , welcome
  , keptElsewhere
  , yourIdentity
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Either (Either(..), either, hush, isRight)
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Reactivegas.Days (stamp)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Data.Argonaut.Core (jsonEmptyObject)
import Data.Argonaut.Encode (encodeJson, (:=), (~>))
import Effect (Effect)
import Effect.Aff (attempt)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Browser as Browser
import Reactivegas.Carry (Kept, Opener)
import Reactivegas.Carry as Carry
import Reactivegas.Groups as Groups
import Reactivegas.Home (Entry)
import Reactivegas.Home as Home
import Reactivegas.Memory as Memory
import Reactivegas.Model (groupCalled)
import Reactivegas.Page.Html (Html, explain, button, card, cls, danger, field, folded, note, password, passwordInUse, row, slot, strong, keyed, strongKeyed)
import Reactivegas.Page.Html as Html
import Reactivegas.Page.Settings (choice)
import Reactivegas.Page.State (Action(..), Handler, State, busily, clearPasswords, complain, failed, founder, givenYes, identityOf, inRequest, input, keep, look, lookForFounding, setAside, signers, stored, toFoundWith, waitingFor, lookForCopy, lookForStandings, refresh, reload, say, synced, working)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server as Server
import Reactivegas.Talk ((>>>=))
import Reactivegas.Words (refused)

createIdentity :: forall o m. MonadAff m => Handler o m
createIdentity = busily do
  secret <- liftEffect randomHex
  liftEffect (Home.addSecrets [ secret ] *> Browser.save "choosing" "1" *> Browser.persist)
  H.modify_ _ { choosing = true }
  _ <- reload
  -- The first question is on show now, and a second tap would answer it. What
  -- the server still has to say changes nothing here: later taps count
  liftEffect Browser.settle
  synced
  look

-- | How to keep a new identity has been chosen: it is not asked again.
settled :: forall o m. MonadAff m => Handler o m
settled = do
  liftEffect (Browser.save "choosing" "")
  H.modify_ \s -> s { choosing = false, inputs = Object.delete "keeping" s.inputs }

suggestPassword :: forall o m. MonadAff m => Handler o m
suggestPassword = do
  words <- liftAff (attempt Browser.sixWords)
  case words of
    Left e -> failed { error: "noAnswer", detail: message e }
    Right w -> H.modify_ \s -> s { inputs = Object.insert "suggested" w (Object.insert "shown identity-password" "1" (Object.insert "identity-password" w s.inputs)) }

saveFile :: forall o m. MonadAff m => Handler o m
saveFile = working $ withPassword \secret -> do
  synced
  home <- reload
  { names, words, copied } <- H.get
  -- who is in no group is asked for one as an identity the file has to carry
  none <- Array.null <$> signers
  made <- if none then map (const unit) <$> founder else pure (Right unit)
  case made of
    Left t -> failed t
    Right _ -> do
      what <- liftEffect (Carry.kept home names)
      liftAff (Carry.lock secret what) >>= case _ of
        Left t -> failed t
        Right text -> do
          liftEffect do
            -- what it is, and since when: one saved before the key was replaced
            -- opens nothing, and a copy of the group is a file too
            now <- stamp
            Browser.saveFile ("reactivegas-" <> words.identity.fileWord <> "-" <> now <> ".json") text
            Home.addFiled home.secrets
          void reload
          clearPasswords
          say (if copied == Just true then _.done.savedToFileToo else _.done.savedToFile)
          settled

leaveCopy :: forall o m. MonadAff m => Handler o m
leaveCopy = working $ withPassword \secret -> do
  name <- input "identity-name"
  if String.trim name == "" then complain _.problem.copyName
  else do
    synced
    home <- reload
    server <- H.gets _.server
    names <- H.gets _.names
    theirs <- signers
    liftAff (Carry.holder theirs) >>= case _ of
      Left t -> failed t
      Right holder -> do
        -- the change is signed: as one the server takes, or, for who is in no
        -- group, as the identity kept to found one
        signing <- case holder of
          Just entry -> pure (Right entry)
          Nothing -> liftAff (Groups.taken home.secrets (Home.here server home)) >>= case _ of
            Just actor -> pure (Right actor.entry)
            Nothing -> maybe founder (pure <<< Right) (Array.head theirs)
        case signing of
          Left t -> failed t
          Right entry -> liftEffect (Carry.kept home names) >>= \mine -> liftAff (Carry.opener name secret >>>= \by -> Carry.leaveCopy entry by mine) >>= case _ of
            Left t -> failed t
            Right what -> do
              keepHere Home.addCopied what
              before <- H.gets _.copied
              H.modify_ _ { copied = Just true }
              clearPasswords
              say if before == Just true then _.done.copyUpdated else _.done.copyLeft
              settled
              -- asked when the page opened, and perhaps without an answer then
              unasked <- H.gets (isNothing <<< _.founding)
              when unasked lookForFounding

deleteCopy :: forall o m. MonadAff m => Handler o m
deleteCopy = working do
  home <- reload
  theirs <- signers
  r <- liftAff $ Carry.holder theirs >>>= maybe (pure (Right unit)) (Carry.deleteCopy home.secrets)
  case r of
    Left t -> failed t
    Right _ -> H.modify_ _ { copied = Just false } *> say _.done.copyDeleted

openCopy :: forall o m. MonadAff m => Handler o m
openCopy = working do
  name <- input "open-name"
  secret <- input "open-password"
  -- an empty one is no try: the server grants few wrong ones to one house
  if name == "" || secret == "" then complain _.problem.openerOfCopy
  else liftAff (Carry.opener name secret >>>= Carry.openCopy) >>= either failed (openHere Home.addCopied)

openFile :: forall o m. MonadAff m => Handler o m
openFile = working do
  secret <- input "file-password"
  text <- liftAff (attempt (Browser.chosenFile "open-file"))
  case text of
    Left e -> failed { error: "notAFile", detail: message e }
    Right "" -> complain _.problem.chooseFile
    Right _ | secret == "" -> complain _.problem.passwordOfFile
    Right t -> liftAff (Carry.unlock secret t) >>= either failed (openHere Home.addFiled)

welcome :: forall m. State -> Html m
welcome st = card w.join.title
  [ HH.p_ [ HH.text w.join.what ]
  , folded w.join.invited
      [ explain w.join.openIt
      , field st "invitation-link" w.join.link
      , row [ keyed [ "invitation-link" ] st OpenLink w.join.openLink ]
      ]
  , row [ strong st CreateIdentity w.join.button ]
  , note w.join.secret
  , row [ button st (OpenHelp "index") w.help.what ]
  ]
  where
  w = st.words

-- | The first screen of a new identity: what it is, and the three ways to keep
-- | it, none put before another. Nothing of a group yet.
firstStep :: forall m. State -> Html m
firstStep st = card w.first.title
  [ HH.p_ [ HH.text w.first.what ]
  , HH.p_ [ HH.text w.first.how ]
  , HH.div
      [ cls "choices", HP.attr (HH.AttrName "role") "group", HP.attr (HH.AttrName "aria-label") w.first.how ]
      [ way "copy" w.first.copy, way "file" w.first.file, way "here" w.first.here ]
  , slot case chosen of
      Just "file" -> [ inFile st ]
      Just "copy" -> [ onServer st w.identity.leaveCopy ]
      Just "here" ->
        -- it only notes what was chosen: what is still being looked up does not hold it back
        [ note w.first.risk, row [ HH.button [ cls "strong", HE.onClick (const OnlyHere) ] [ HH.text w.first.goOn ] ] ]
      _ -> []
  ]
  where
  w = st.words
  chosen = Object.lookup "keeping" st.inputs
  way name label = choice (chosen == Just name) "keeping" name label

-- | Saving to a file. Who keeps passwords for the person is told what this one
-- | is of: the name of the file.
inFile :: forall m. State -> Html m
inFile st = HH.form_ $
  [ explain w.first.fileWhat
  , HH.input
      [ HP.name "file-name", HP.value (fileName st.home), HP.readOnly true, HP.tabIndex (-1), cls "unseen"
      , HP.attr (HH.AttrName "autocomplete") "username", HP.attr (HH.AttrName "aria-hidden") "true"
      ]
  ] <> passwords st
    <> [ row [ button st SuggestPassword w.identity.suggest, strongKeyed [ "identity-password", "identity-again" ] st SaveFile w.identity.saveFile ] ]
  where
  w = st.words

-- | Leaving a copy on the server: a name and a password, the name first.
onServer :: forall m. State -> String -> Html m
onServer st label = HH.form_ $
  [ explain w.first.copyWhat, field st "identity-name" w.identity.copyName ] <> passwords st
    <> [ row [ button st SuggestPassword w.identity.suggest, strongKeyed [ "identity-name", "identity-password", "identity-again" ] st LeaveCopy label ] ]
  where
  w = st.words

-- | What the file with one's identity is called.
fileName :: Home.Home -> String
fileName home = "reactivegas-" <> maybe "identity" (String.take 10 <<< _.identity) (Array.head home.entries) <> ".json"

-- | A password to choose. It is written twice, unless it is on show: then who
-- | writes it can read it.
passwords :: forall m. State -> Array (Html m)
passwords st =
  [ password st "identity-password" w.identity.password
  ] <> case suggested of
    -- the words take the place of what was there, which is as large: the
    -- buttons under them do not move
    Just six | onShow ->
      [ HH.div [ cls "either" ]
          [ HH.div [ cls "away" ] again
          , HH.div_ [ note w.identity.writeDown, HH.code_ [ HH.text six ] ]
          ]
      ]
    _ | onShow -> [ note w.first.locked ]
    _ -> [ HH.div [ cls "either" ] [ HH.div_ again, HH.div_ [] ] ]
  where
  w = st.words
  again = [ password st "identity-again" w.identity.again, note w.first.locked ]
  onShow = Html.onShow st "identity-password"
  suggested = case Object.lookup "suggested" st.inputs of
    Just six | Just six == Object.lookup "identity-password" st.inputs -> Just six
    _ -> Nothing

-- | Where one's identity is, and one line for each thing that can be done with
-- | it: one of them is open at a time, and nothing is asked before.
yourIdentity :: forall m. State -> Html m
yourIdentity st = card w.identity.title
  [ explain w.identity.secret
  -- a new key is here a moment before it is in the copy
  , HH.p_ [ HH.text (if kept || st.busy && st.copied == Just true then w.identity.safe else w.identity.onlyHere) ]
  , HH.div [ cls "doors" ] $ Array.concat
      [ door "copy" w.first.copy
          ( case st.copied of
              Just true -> w.identity.copyThere
              Just false -> w.identity.copyNotThere
              Nothing -> w.identity.copyUnknown
          )
          $ [ onServer st (if there then w.identity.updateCopy else w.identity.leaveCopy) ]
              <> if there then [ row [ danger st DeleteCopy w.identity.deleteCopy ] ] else []
      , door "file" w.first.file (if filed then w.identity.fileSaved else if admin then w.identity.adminWhy else w.identity.fileNotSaved) [ inFile st ]
      , door "lost" w.identity.replace w.identity.lost
          [ note w.identity.replaceHow
          , HH.form_ $
              -- another browser may have left one that this page has not heard of
              ( if st.copied == Just false then []
                else
                  [ note (if there then w.identity.replaceCopy else w.identity.replaceMaybeCopy), field st "identity-name" w.identity.nameOfCopy, passwordInUse st "identity-password" w.identity.itsPassword, note w.identity.passwordSeen ]
              ) <> [ row [ button st NewKey w.identity.replaceNow ] ]
          ]
      , door "bring" w.identity.replaced "" (bring st)
      ]
  , folded w.identity.about [ note w.identity.whereIt, note w.identity.lockedHow, note w.identity.mayLose ]
  ]
  where
  w = st.words
  open = Object.lookup "keeping" st.inputs
  door name title why inside =
    [ HH.button
        [ HP.type_ HP.ButtonButton
        , HP.attr (HH.AttrName "aria-expanded") (show (open == Just name))
        , HE.onClick (const (Keeping (if open == Just name then "" else name)))
        ]
        [ HH.span_ [ HH.b_ [ HH.text title ], if why == "" then HH.text "" else HH.small_ [ HH.text why ] ] ]
    , HH.div [ cls "behind" ] (if open == Just name then inside else [])
    ]
  there = st.copied == Just true
  filed = Array.all (_ `Array.elem` st.home.filed) st.home.secrets
  admin = st.loaded # maybe false \l ->
    Array.any (\e -> e.group == l.group && Array.elem e.identity l.view.admins) st.home.entries
  kept = keptElsewhere st

-- | Every secret of this browser is also in a file or in a copy on the server. A
-- | copy since deleted, here or in another browser, holds nothing.
keptElsewhere :: State -> Boolean
keptElsewhere st = Array.all elsewhere st.home.secrets
  where
  elsewhere secret =
    Array.elem secret st.home.filed
      || st.copied /= Just false && Array.elem secret st.home.copied

-- | Opening a file or the copy on the server: each asks for its own password.
bring :: forall m. State -> Array (Html m)
bring st =
  [ note w.identity.bring
  , HH.form_
  [ HH.p_ [ HH.b_ [ HH.text w.first.copy ] ]
  , field st "open-name" w.identity.nameOfCopy
  , password st "open-password" w.identity.itsPassword
  , row [ keyed [ "open-password", "open-name" ] st OpenCopy w.identity.openCopy ]
  ]
  , HH.form_
  [ HH.p_ [ HH.b_ [ HH.text w.first.file ] ]
  -- the browser's own file control speaks the browser's language: it is kept
  -- for the keyboard and the file chooser, out of sight
  , HH.div [ cls "row" ]
      [ HH.label [ cls "button" ]
          [ HH.text w.identity.chooseFile
          , HH.input [ HP.type_ HP.InputFile, HP.name "open-file", cls "unseen", HP.attr (HH.AttrName "aria-label") w.identity.file, HE.onChange \_ -> FileChosen ]
          ]
      , HH.span [ cls "note" ] [ HH.text (fromMaybe w.identity.noFile st.chosen) ]
      ]
  , password st "file-password" w.identity.passwordOfFile
  , row [ keyed [ "file-password" ] st OpenFile w.identity.openFile ]
  ] ]
  where
  w = st.words

-- | Take a new secret and put every identity on its keys. A lost device holds
-- | the key in use of each identity and the one after it: the first rotation
-- | puts in use the one it has, only the second a new one.
newKey :: forall o m. MonadAff m => Handler o m
newKey = do
  -- who goes elsewhere meanwhile leaves no password behind
  name <- input "identity-name"
  secret <- input "identity-password"
  synced
  home <- reload
  server <- H.gets _.server
  theirs <- signers
  let mine = Home.here server home
  -- A browser whose keys were replaced already changes nothing
  tried <- liftAff (traverse (Server.signIn home.secrets) mine)
  let
    refusedHere = Array.any (either (eq Server.wrongKeys.error <<< _.error) (const false)) tried
    some = Array.any (either (const false) (const true)) tried
  let
    answered = Array.zip mine tried
    taking = Array.mapMaybe (\(Tuple e r) -> hush r <#> const e.group) answered
    -- never sent, or gone from the waiting list, beside one of its group that
    -- the server takes: not a group left behind
    spare = Array.mapMaybe
      (\(Tuple e r) -> if notHere r && Array.elem e.group taking then Just e.identity else Nothing)
      answered
  if refusedHere && not some then failed Server.wrongKeys
  else liftAff (Carry.holder theirs) >>= case _ of
    Left t -> failed t
    Right Nothing -> replaceKeys spare Nothing
    Right (Just entry) -> do
      there <- liftAff $ Carry.opener name secret >>>= \by -> map (by <$ _) (Carry.thereIs by)
      case there of
        Right by -> replaceKeys spare (Just { entry, by })
        Left { error: "noCopy" } -> do
          H.modify_ _ { copied = Just true }
          complain _.problem.copyNeedsKey
        Left t -> failed t

-- | The new secret is kept, here and in the copy, before anything is
-- | announced: no interruption can lose it.
replaceKeys :: forall o m. MonadAff m => Array String -> Maybe { entry :: Entry, by :: Opener } -> Handler o m
replaceKeys spare copy = do
  secret <- liftEffect randomHex
  liftEffect (Home.addSecrets [ secret ])
  home <- reload
  names <- H.gets _.names
  server <- H.gets _.server
  -- those in no group yet will found it, and a file or a copy of before has
  -- them too. Noted first, in the copy as well, so that what cannot be done
  -- now is done when the group is created
  waiting <- waitingFor
  movedToo (map _.identity waiting)
  what <- liftEffect (Carry.kept home names)
  theirs <- signers
  for_ copy \c -> liftAff (Carry.leaveCopy c.entry c.by what)
  let mine = Home.here server home
  left <- liftAff $ for (Array.filter (\e -> not (Array.elem e.identity spare)) mine) \e -> map (Tuple e) (Groups.moveKeys home.secrets e)
  early <- liftAff $ for waiting \e -> Server.known home.secrets e >>>= \_ -> Groups.moveKeys home.secrets e
  synced
  let
    -- Of those of the same group, the ones that got the new key
    beside e = Array.mapMaybe
      (\(Tuple o r) -> if o.group == e.group && isRight r then Just (String.take 10 o.identity) else Nothing)
      left
    -- replaced elsewhere already, and the group goes on with another: nothing
    -- to press again for
    settled (Tuple e r) = either (\t -> Groups.replaced t && not (Array.null (beside e))) (const true) r
    -- where several identities are kept for the group, which one it is
    several e = Array.length (Array.filter (\o -> o.group == e.group) mine) > 1
    unmoved (Tuple e r) = case r of
      Right _ -> Nothing
      Left t -> Just \w ->
        let
          group = groupCalled names e.group
          identity = String.take 10 e.identity
          others = beside e
          also = if Array.null others then "" else " " <> (if Array.length others > 1 then w.problem.newBesides else w.problem.newBeside) (String.joinWith w.and others)
        in
          if settled (Tuple e r) then w.problem.oldKeyStays group identity <> also <> " " <> w.problem.tellAdmin
          else if several e then w.problem.notReplacedOne group identity (refused w t) <> also
          else w.problem.notReplaced group (refused w t)
    failures =
      Array.mapMaybe unmoved left
        <> map (\t w -> w.problem.notReplacedYet (refused w t)) (Array.take 1 (Array.mapMaybe (either Just (const Nothing)) early))
        <> map (\s w -> w.problem.keepsOld s)
          (Array.nub (Array.filter (_ /= server) (map _.server home.entries)))
  clearPasswords
  -- The key is replaced by now: said before the reads that follow, which on a
  -- bad line take minutes and change nothing of it
  when (Array.null failures) $ say _.done.keyReplaced
  -- Another browser may have put another copy in its place meanwhile, or the
  -- first one
  whole <- liftAff case copy of
    Just c -> Carry.hasSecret c.by secret
    Nothing -> map (Array.all (either (const false) (not <<< _.copy))) (traverse (Carry.copyState <<< _.identity) theirs)
  for_ copy \_ -> when whole do
    liftEffect (Home.addCopied home.secrets)
    void reload
  -- nothing of these two has to be waited for
  void $ H.fork do
    lookForCopy
    lookForStandings
  refresh
  if Array.null failures then when (isJust copy && whole) $ say \w -> w.done.keyReplaced <> " " <> w.done.copyHasKey
  else complain \w -> String.joinWith " "
    (map (_ $ w) failures <> if Array.all settled left then [] else [ w.problem.pressAgain ])
  unless whole $ complain _.problem.copyWithoutKey

-- | The password, if it was typed twice.
withPassword :: forall o m. (String -> Handler o m) -> Handler o m
withPassword go = do
  one <- input "identity-password"
  two <- input "identity-again"
  read <- input "shown identity-password"
  if one == "" then complain _.problem.writePassword
  else if read == "" && two == "" then complain _.problem.repeatPassword
  else if read == "" && one /= two then complain _.problem.differentPasswords
  else go one

-- | Open one of the lines about one's identity, with nothing written in it yet.
keeping :: forall o m. String -> Handler o m
keeping which = do
  clearPasswords
  H.modify_ \s -> s { inputs = Object.insert "keeping" which s.inputs }


-- | Keep here what a file or a copy has, and note where its secrets are.
keepHere :: forall o m. MonadAff m => (Array String -> Effect Unit) -> Kept -> Handler o m
keepHere seenIn what = do
  names <- H.gets _.names
  liftEffect do
    Home.addSecrets what.secrets
    seenIn what.secrets
    Home.addPlaces what.identities
    traverse_ (\(Tuple group there) -> Memory.bringHad group there)
      (maybe [] Object.toUnfoldable what.had :: Array _)
  let all = Object.union names what.names
  H.modify_ _ { names = all }
  keep "names" (encodeJson all)
  void reload
  -- the first of them was the one in use there: it comes last
  for_ (Array.reverse what.founders) restoreFounder

-- | The identity a group is asked for with comes back as it was: a yes is for
-- | that one and no other. It is made again from whichever secret gives it.
-- | The one already here may have been asked with, or have its yes: both are
-- | kept, and the one asked with stays in use. Where a creation was not heard of
-- | the group may be there: the server is asked, and then it is one of theirs.
restoreFounder :: forall o m. MonadAff m => Carry.Founder -> Handler o m
restoreFounder from = do
  home <- reload
  server <- H.gets _.server
  held <- toFoundWith
  others <- waitingFor
  when (from.moved == Just true) (movedToo [ from.identity ])
  unless
    ( from.server /= server
        || Array.any (\e -> e.identity == from.identity) others
        || Array.any (\e -> e.identity == from.identity) home.entries
    )
    do
      made <- liftAff (traverse (\secret -> identityOf server [ secret ] from.tag) home.secrets)
      written <- H.gets _.inputs
      let asking = Array.any (_ /= "") (Object.values (Object.filterKeys inRequest written))
      for_ (Array.find (eq from.identity <<< _.identity) (Array.mapMaybe hush made)) \entry -> do
        there <- liftAff (Server.signIn home.secrets entry >>>= Server.see)
        if isRight there then do
          liftEffect (Home.keep entry { pending = Nothing })
          void reload
        else do
          stays <- case held of
            Nothing -> pure false
            Just one -> liftAff (givenYes one) >>=
              if _ then pure true
              else if asking then not <$> liftAff (givenYes entry)
              else pure false
          if stays then setAside entry
          else do
            for_ held setAside
            keep "founder" (encodeJson entry)

-- | The keys of these were replaced before they founded a group.
movedToo :: forall o m. MonadAff m => Array String -> Handler o m
movedToo identities = do
  before <- stored "founders-moved"
  keep "founders-moved" (encodeJson (Array.nub (fromMaybe [] before <> identities)))

-- | The groups of a file or a copy: if they are all on one server, that is
-- | this one's address now.
moved :: String -> Array Home.Place -> Array Home.Place
moved server places =
  if Array.length (Array.nub (map _.server places)) == 1 then map (_ { server = server }) places
  else places

refusedKeys :: forall a. Either Trouble a -> Boolean
refusedKeys = either (eq Server.wrongKeys.error <<< _.error) (const false)

-- | The server has no history of this identity: its group is not there.
notHere :: forall a. Either Trouble a -> Boolean
notHere = either (\t -> t.error == Server.wrongKeys.error && t.detail == "notHere") (const false)

-- | Use here what was opened, beside what this browser has of it.
openHere :: forall o m. MonadAff m => (Array String -> Effect Unit) -> Kept -> Handler o m
openHere seenIn what = do
  home <- reload
  server <- H.gets _.server
  -- Each identity that may be of this server is asked of it. One whose group
  -- is not here stays where it was, so that its link is kept
  asked <- liftAff $ for (Array.zip what.identities (moved server what.identities)) \(Tuple kept p) ->
    if p.server /= server then pure (Tuple kept Nothing)
    else
      Server.signIn what.secrets
        { server: p.server, group: p.group, identity: p.identity, tag: p.tag, pending: Nothing }
        <#> \answer -> Tuple (if notHere answer then kept else p) (Just answer)
  let
    places = map fst asked
    tried = Array.mapMaybe snd asked
    onIt = tried
    -- Kept for another address: this server may not have its group yet, so
    -- that it takes none of these keys does not show them old
    elsewhere = Array.any (\p -> p.server /= server) places
    refusedHere = Array.any (\answer -> refusedKeys answer && not (notHere answer)) tried
    usedBefore = Array.any (either (\t -> t.error == Server.wrongKeys.error && t.detail == "olderKey") (const false)) tried
    opened = Array.mapMaybe hush tried
    silent = Array.head (Array.mapMaybe (either Just (const Nothing)) tried)
    shared = Array.any (_ `Array.elem` home.secrets) what.secrets
  if not (Array.null home.entries) && not shared then complain _.problem.somebodyElse
  else if Array.null opened && (usedBefore || refusedHere && not elsewhere) then failed { error: "oldKeys", detail: "" }
  else case silent of
    -- an identity of this server that it has no history of is kept too: who
    -- waited may have lost the place, and can have the request written again
    Just t | Array.null opened && not (t.error == Server.wrongKeys.error && (elsewhere || t.detail == "notHere")) -> failed t
    _ -> do
      -- a file that says nothing of what was seen of a group still says where
      -- it was
      liftEffect $ for_ what.identities \p ->
        unless (maybe false (Object.member p.group) what.had) $ Memory.broughtFrom p.group p.server
      keepHere seenIn what { identities = places }
      clearPasswords
      synced
      refresh
      look
      -- Saved while a key was being replaced, it may sign and not replace
      replaces <- liftAff $ for opened \actor ->
        Server.history actor >>>= \events ->
          ask
            ( "ask" := "replace"
                ~> "secrets" := what.secrets
                ~> "tag" := actor.entry.tag
                ~> "history" := events
                ~> jsonEmptyObject
            )
      say
        if Array.null opened && not (Array.null onIt) then _.done.identityWaiting
        else if Array.all (either (const false) (const true)) replaces then _.done.identityHere
        else _.done.identityOld
      -- one brought from elsewhere is kept there already
      settled

-- | One's identity: making it, saving it, bringing it here from a file or a
-- | copy, and putting it on a new key.
module Reactivegas.Page.Identity
  ( bring
  , createIdentity
  , deleteCopy
  , leaveCopy
  , newKey
  , openCopy
  , openFile
  , saveFile
  , suggestPassword
  , welcome
  , yourIdentity
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Either (Either(..), either, hush, isRight)
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String as String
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
import Reactivegas.Page.Html (Html, button, card, cls, danger, field, folded, note, password, row, slot, strong, keyed, strongKeyed)
import Reactivegas.Page.State (Action(..), Handler, State, complain, failed, input, keep, look, lookForCopy, lookForStandings, refresh, reload, say, synced, working)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Server as Server
import Reactivegas.Talk ((>>>=))
import Reactivegas.Words (refused)

createIdentity :: forall o m. MonadAff m => Handler o m
createIdentity = working do
  secret <- liftEffect randomHex
  liftEffect (Home.addSecrets [ secret ] *> Browser.persist)
  _ <- reload
  synced
  look

suggestPassword :: forall o m. MonadAff m => Handler o m
suggestPassword = do
  words <- liftAff (attempt Browser.sixWords)
  case words of
    Left e -> failed { error: "noAnswer", detail: message e }
    Right w -> H.modify_ \s -> s { inputs = Object.insert "suggested" w (Object.insert "identity-again" w (Object.insert "identity-password" w s.inputs)) }

saveFile :: forall o m. MonadAff m => Handler o m
saveFile = working $ withPassword \secret -> do
  synced
  home <- reload
  names <- H.gets _.names
  what <- liftEffect (Carry.kept home names)
  liftAff (Carry.lock secret what) >>= case _ of
    Left t -> failed t
    Right text -> do
      let name = maybe "identity" (String.take 10 <<< _.identity) (Array.head home.entries)
      liftEffect do
        Browser.saveFile ("reactivegas-" <> name <> ".json") text
        Home.addFiled home.secrets
      void reload
      clearPasswords
      say _.done.savedToFile

leaveCopy :: forall o m. MonadAff m => Handler o m
leaveCopy = working $ withPassword \secret -> do
  name <- input "identity-name"
  if String.trim name == "" then complain _.problem.copyName
  else do
    synced
    home <- reload
    server <- H.gets _.server
    names <- H.gets _.names
    let mine = Home.here server home
    liftAff (Carry.holder mine) >>= case _ of
      Left t -> failed t
      Right holder -> do
        -- the change is signed: as one the server takes
        signing <- case holder of
          Just entry -> pure (Just entry)
          Nothing -> liftAff (Groups.taken home.secrets mine) <#> map _.entry
        case signing <|> Array.head mine of
          Nothing -> complain _.problem.nothingToKeep
          Just entry -> liftEffect (Carry.kept home names) >>= \mine' -> liftAff (Carry.opener name secret >>>= \by -> Carry.leaveCopy entry by mine') >>= case _ of
            Left t -> failed t
            Right what -> do
              keepHere Home.addCopied what
              H.modify_ _ { copied = Just true }
              clearPasswords
              say _.done.copyLeft

deleteCopy :: forall o m. MonadAff m => Handler o m
deleteCopy = working do
  home <- reload
  server <- H.gets _.server
  r <- liftAff $ Carry.holder (Home.here server home) >>>= maybe (pure (Right unit)) (Carry.deleteCopy home.secrets)
  case r of
    Left t -> failed t
    Right _ -> H.modify_ _ { copied = Just false } *> say _.done.copyDeleted

openCopy :: forall o m. MonadAff m => Handler o m
openCopy = working do
  name <- input "open-name"
  secret <- input "open-password"
  r <- liftAff (Carry.opener name secret >>>= Carry.openCopy)
  either failed (openHere Home.addCopied) r

openFile :: forall o m. MonadAff m => Handler o m
openFile = working do
  secret <- input "open-password"
  text <- liftAff (attempt (Browser.chosenFile "open-file"))
  case text of
    Left e -> failed { error: "notAFile", detail: message e }
    Right "" -> complain _.problem.chooseFile
    Right t -> liftAff (Carry.unlock secret t) >>= either failed (openHere Home.addFiled)

welcome :: forall m. State -> Html m
welcome st = card w.join.title
  [ HH.p_ [ HH.text w.join.what ]
  , row [ strong st CreateIdentity w.join.button ]
  , note w.join.secret
  , folded w.join.invited
      [ note w.join.openIt
      , field st "invitation-link" w.join.link
      , row [ keyed [ "invitation-link" ] st OpenLink w.join.openLink ]
      ]
  ]
  where
  w = st.words

-- | Where one's identity is, and the ways to have it elsewhere. Each is the
-- | person's choice: the page says what it risks.
yourIdentity :: forall m. State -> Html m
yourIdentity st = card w.identity.title
  [ HH.p_
      [ HH.text case st.copied of
          Just true -> w.identity.copyThere
          Just false -> w.identity.copyNotThere
          Nothing -> w.identity.copyUnknown
      ]
  , note w.identity.secret
  , if kept then HH.text "" else note w.identity.onlyHere
  , slot (if admin then [ note w.identity.adminWhy ] else [])
  , folded w.identity.about
      ( [ note w.identity.whereIt, note w.identity.lockedHow ] <> if kept then [] else [ note w.identity.mayLose ] )
  -- the words the page suggests take the place of this, which is as large as
  -- they need: above the buttons that lock with them, which do not move
  , HH.div [ cls "either" ]
      [ HH.div [ cls (if isJust suggested then "away" else "") ] [ note w.identity.choose ]
      , HH.div [ cls (if isJust suggested then "" else "away") ]
          [ note w.identity.writeDown
          -- the place of the words, which are on the page only when there are any
          , HH.div [ cls "words" ] (maybe [] (\six -> [ HH.code_ [ HH.text six ] ]) suggested)
          ]
      ]
  , password st "identity-password" w.identity.password
  , password st "identity-again" w.identity.again
  , row [ button st SuggestPassword w.identity.suggest, strongKeyed [ "identity-password", "identity-again" ] st SaveFile w.identity.saveFile ]
  , field st "identity-name" w.identity.copyName
  , row $
      [ keyed [ "identity-name" ] st LeaveCopy (if there then w.identity.updateCopy else w.identity.leaveCopy) ]
        <> if there then [ danger st DeleteCopy w.identity.deleteCopy ] else []
  , folded w.identity.lost
      [ note (w.identity.replaceHow <> if there then w.identity.replaceCopy else "")
      , row [ button st NewKey w.identity.replace ]
      ]
  , folded w.identity.replaced (bring st)
  ]
  where
  w = st.words
  there = st.copied == Just true
  admin = st.loaded # maybe false \l ->
    Array.any (\e -> e.group == l.group && Array.elem e.identity l.view.admins) st.home.entries
  suggested = case Object.lookup "suggested" st.inputs of
    Just six | Just six == Object.lookup "identity-password" st.inputs -> Just six
    _ -> Nothing
  kept = Array.all elsewhere st.home.secrets
  -- a copy since deleted, here or in another browser, holds nothing
  elsewhere secret =
    Array.elem secret st.home.filed
      || st.copied /= Just false && Array.elem secret st.home.copied

-- | Opening a file or the copy on the server.
bring :: forall m. State -> Array (Html m)
bring st =
  [ note w.identity.bring
  , password st "open-password" w.identity.itsPassword
  , field st "open-name" w.identity.nameOfCopy
  , row [ keyed [ "open-password", "open-name" ] st OpenCopy w.identity.openCopy ]
  -- the browser's own file control speaks the browser's language: it is kept
  -- for the keyboard and the file chooser, out of sight
  , HH.div [ cls "row" ]
      [ HH.label [ cls "button" ]
          [ HH.text w.identity.chooseFile
          , HH.input [ HP.type_ HP.InputFile, HP.name "open-file", cls "unseen", HP.attr (HH.AttrName "aria-label") w.identity.file, HE.onChange \_ -> FileChosen ]
          ]
      , HH.span [ cls "note" ] [ HH.text (fromMaybe w.identity.noFile st.chosen) ]
      ]
  , row [ button st OpenFile w.identity.openFile ]
  ]
  where
  w = st.words

-- | Take a new secret and put every identity on its keys. A lost device holds
-- | the key in use of each identity and the one after it: the first rotation
-- | puts in use the one it has, only the second a new one.
newKey :: forall o m. MonadAff m => Handler o m
newKey = do
  synced
  home <- reload
  server <- H.gets _.server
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
  else liftAff (Carry.holder mine) >>= case _ of
    Left t -> failed t
    Right Nothing -> replaceKeys spare Nothing
    Right (Just entry) -> do
      name <- input "identity-name"
      secret <- input "identity-password"
      there <- liftAff $ Carry.opener name secret >>>= \by -> map (by <$ _) (Carry.thereIs by)
      case there of
        Right by -> replaceKeys spare (Just { entry, by })
        Left { error: "noCopy" } -> complain _.problem.copyNeedsKey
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
  what <- liftEffect (Carry.kept home names)
  for_ copy \c -> liftAff (Carry.leaveCopy c.entry c.by what)
  let mine = Home.here server home
  left <- liftAff $ for (Array.filter (\e -> not (Array.elem e.identity spare)) mine) \e -> map (Tuple e) (Groups.moveKeys home.secrets e)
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
        <> map (\s w -> w.problem.keepsOld s)
          (Array.nub (Array.filter (_ /= server) (map _.server home.entries)))
  clearPasswords
  -- Another browser may have put another copy in its place meanwhile, or the
  -- first one
  whole <- liftAff case copy of
    Just c -> Carry.hasSecret c.by secret
    Nothing -> map (Array.all (either (const false) (not <<< _.copy))) (traverse (Carry.copyState <<< _.identity) mine)
  for_ copy \_ -> when whole do
    liftEffect (Home.addCopied home.secrets)
    void reload
  lookForCopy
  lookForStandings
  refresh
  if Array.null failures then say _.done.keyReplaced
  else complain \w -> String.joinWith " "
    (map (_ $ w) failures <> if Array.all settled left then [] else [ w.problem.pressAgain ])
  unless whole $ complain _.problem.copyWithoutKey

-- | The password, if it was typed twice.
withPassword :: forall o m. (String -> Handler o m) -> Handler o m
withPassword go = do
  one <- input "identity-password"
  two <- input "identity-again"
  if one == "" then complain _.problem.writePassword
  else if one /= two then complain _.problem.differentPasswords
  else go one

-- | Passwords do not stay in the page.
clearPasswords :: forall o m. Handler o m
clearPasswords = H.modify_ \s -> s
  { inputs = Array.foldr Object.delete s.inputs [ "suggested", "identity-password", "identity-again", "open-password" ] }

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

-- | Asking to be told on this device that something waits for the reader.
module Reactivegas.Page.Alerts (keepTelling, short, startTelling, stopTelling, tellMe) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..), isRight)
import Data.Maybe (Maybe(..))
import Data.Traversable (for)
import Effect.Aff (attempt)
import Effect.Aff.Class (class MonadAff, liftAff)
import Halogen as H
import Reactivegas.Alerts as Alerts
import Reactivegas.Browser as Browser
import Reactivegas.Home as Home
import Reactivegas.Page.Html (Html, button, card, explain, note, row, strong)
import Reactivegas.Page.State (Action(..), Handler, State, complain, noticeWords, say)
import Reactivegas.Server as Server
import Reactivegas.Talk (parsed, request, (>>>=))

-- | Said beside the line that opens the card.
short :: State -> String
short st = case st.alerts of
  Just "on" -> st.words.alerts.on
  Just _ -> st.words.alerts.off
  Nothing -> ""

startTelling :: forall o m. MonadAff m => Handler o m
startTelling = do
  allowed <- liftAff (attempt Alerts.permit)
  case allowed of
    Right "granted" -> do
      told <- toServer
      now <- liftAff Alerts.standing
      H.modify_ \st -> st { alerts = Just now, toldAs = identities st }
      if told then noticeWords *> say _.alerts.started else complain _.alerts.notStarted
    _ -> do
      now <- liftAff Alerts.standing
      H.modify_ _ { alerts = Just now }
      unless (now == "denied") (complain _.alerts.notAllowed)

stopTelling :: forall o m. MonadAff m => Handler o m
stopTelling = do
  _ <- liftAff (attempt Alerts.off)
  now <- liftAff Alerts.standing
  H.modify_ _ { alerts = Just now }
  if now == "on" then complain _.alerts.notStopped else say _.alerts.stopped

-- | A browser that is told is told for whoever is here now: the server forgets
-- | where it is once a key is replaced, and knows nothing of who came later.
keepTelling :: forall o m. MonadAff m => Handler o m
keepTelling = do
  st <- H.get
  when (st.alerts == Just "on" && not st.busy && st.toldAs /= identities st) do
    H.modify_ _ { toldAs = identities st }
    noticeWords
    void (H.fork (void toServer))

-- | Who is here, and with how many keys.
identities :: State -> Array String
identities st = Array.cons (show (Array.length st.home.secrets)) (map _.identity (Home.here st.server st.home))

-- | Say to the server where this browser is, for each of the identities kept
-- | here, also of who waits to be let in. Whether it took one at least.
toServer :: forall o m. MonadAff m => H.HalogenM State Action () o m Boolean
toServer = do
  st <- H.get
  liftAff do
    key <- request (Browser.get "/alerts") >>>= (pure <<< parsed)
    case key of
      Left _ -> pure false
      Right ({ key: ours } :: { key :: String }) -> attempt (Alerts.here ours) >>= case _ of
        Left _ -> pure false
        Right at -> do
          said <- for (Home.here st.server st.home) \entry ->
            Server.signIn st.home.secrets entry >>>= \actor -> request (Browser.postAs actor.session "/alerts" (stringify (encodeJson at)))
          pure (Array.any isRight said)

tellMe :: forall m. State -> Html m
tellMe st = card w.title case st.alerts of
  Just "on" -> [ note w.what, explain w.says, row [ button st StopTelling w.stop ] ]
  Just "denied" -> [ note w.what, note w.denied ]
  Just "install" -> [ note w.what, note w.install, note w.installFirst, note w.installThen, note w.installLast ]
  Just "unable" -> [ note w.what, note w.unable ]
  _ -> [ note w.what, explain w.says, row [ strong st StartTelling w.start ] ]
  where
  w = st.words.alerts

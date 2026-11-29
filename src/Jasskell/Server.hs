{-# LANGUAGE ViewPatterns #-}

module Jasskell.Server
  ( Config (..),
    LimiterConfig (..),
    WebSocketConfig (..),
    application,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (STM)
import Control.Concurrent.STM qualified as STM
import Control.Exception (Exception (toException), catch, fromException)
import Control.Monad (when, (<=<))
import Data.Aeson (eitherDecode, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.CaseInsensitive qualified as CI
import Data.Function (fix)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import GHC.TypeLits (KnownNat)
import Jasskell.Clock (Duration, MonotonicClock)
import Jasskell.Clock qualified as Clock
import Jasskell.Database qualified as DB
import Jasskell.Form qualified as Form
import Jasskell.Game (Action, GameId, Manager, Message (..))
import Jasskell.Game qualified as Game
import Jasskell.Id qualified as Id
import Jasskell.Limiter (Limiter)
import Jasskell.Limiter qualified as Limiter
import Jasskell.Logger
import Jasskell.Logger qualified as Logger
import Jasskell.Player (Player (id))
import Jasskell.Player qualified as Player
import Jasskell.Render qualified as Render
import Jasskell.Static qualified as Static
import Jasskell.Throw
import Network.HTTP.Types qualified as HTTP
import Network.Wai (Middleware)
import Network.Wai qualified as Wai
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.WebSockets qualified as WS
import Network.WebSockets.Connection qualified as WS
import System.Random qualified as Random
import Web.Cookie (SetCookie, parseCookies, renderSetCookieBS)

data Config = Config
  { limiter :: LimiterConfig,
    websocket :: WebSocketConfig
  }
  deriving (Show)

data LimiterConfig = LimiterConfig
  { slots :: Int,
    rate :: Double,
    burst :: Int,
    header :: ByteString
  }
  deriving (Show)

data WebSocketConfig = WebSocketConfig
  { rate :: Double,
    burst :: Int
  }
  deriving (Show)

application :: Logger -> MonotonicClock -> DB.Pool -> Config -> Manager -> IO Wai.Application
application logger clock db config manager = do
  let limit = Limiter.makeLimit config.limiter.rate config.limiter.burst
  limiter <- Limiter.newLimiter clock config.limiter.slots limit
  pure
    $ rateLimiter config.limiter.header limiter
      . websocketsOr WS.defaultConnectionOptions (websocketApp logger clock db config.websocket manager)
      . requestLogger clock logger
      . Static.handlers
    $ routes logger db

websocketApp :: Logger -> MonotonicClock -> DB.Pool -> WebSocketConfig -> Manager -> WS.ServerApp
websocketApp logger clock db config tm pending = handling handleReject $ \reject -> do
  let request = WS.pendingRequest pending
  gameId <- case parseGameId (WS.requestPath request) of
    Nothing -> throw reject $ WS.defaultRejectRequest {WS.rejectCode = 404}
    Just t -> pure t
  sessionCookie <- case parseSessionCookie (WS.requestHeaders request) of
    Nothing -> throw reject $ WS.defaultRejectRequest {WS.rejectCode = 401}
    Just sc -> pure sc
  player <-
    Player.fromSessionCookie db sessionCookie >>= \case
      Left err -> do
        logger.error "invalid session cookie" ["error" =: show err]
        throw reject $ WS.defaultRejectRequest {WS.rejectCode = 401}
      Right p -> pure p
  result <- Game.join logger db player gameId tm $
    \sendAction receiveMsg -> do
      connection <- WS.acceptRequest pending
      let l = Logger.withContext logger ["game_id" =: gameId, "player_id" =: player.id]
      l.debug "websocket connection accepted" []
      runWebSocketConnection l clock limit connection sendAction receiveMsg
  maybe (throw reject $ WS.defaultRejectRequest {WS.rejectCode = 404}) pure result
  where
    limit = Limiter.makeLimit config.rate config.burst
    handleReject rr = do
      logger.info "reject websocket request" ["code" =: WS.rejectCode rr]
      WS.rejectRequestWith pending rr
    parseGameId path = do
      t <- BS.stripPrefix "/games/" path
      either (const Nothing) Just $ Id.decodeByteString t
    parseSessionCookie headers = do
      cookies <- lookup HTTP.hCookie headers
      lookup Player.sessionCookieName $ parseCookies cookies

data RateLimitExceeded = RateLimitExceeded
  deriving (Eq, Show)

pingInterval, pongTimeout, closeTimeout :: Duration
pingInterval = Clock.seconds 20
pongTimeout = Clock.seconds 60
closeTimeout = Clock.seconds 5

runWebSocketConnection ::
  (KnownNat n) =>
  Logger ->
  MonotonicClock ->
  Limiter.Limit ->
  WS.Connection ->
  (Action n -> STM ()) ->
  STM (Message n) ->
  IO ()
runWebSocketConnection logger clock limit connection sendAction receiveMsg = do
  start <- Clock.getMonotonicTime clock
  lastPong <- STM.newTVarIO start
  let options = WS.connectionOptions connection
      onPong = do
        now <- Clock.getMonotonicTime clock
        STM.atomically $ STM.writeTVar lastPong now
        WS.connectionOnPong options
      conn = connection {WS.connectionOptions = options {WS.connectionOnPong = onPong}}
      receiverTat = Limiter.initTat limit 0.5 start
  Async.withAsync (receiver conn receiverTat) (sender conn lastPong)
    `catch` \(ce :: WS.ConnectionException) ->
      logWebSocketConnectionException "sender" (toException ce)
  where
    receiver conn = fix $ \loop tat -> do
      msg <- WS.receiveData @LazyByteString conn
      now <- Clock.getMonotonicTime clock
      case Limiter.nextTat limit 1 now tat of
        Nothing -> loop tat -- ignore messages from clients that exceed the rate limit
        Just newTat -> do
          case eitherDecode msg of
            Left err -> logger.warning "decode websocket message" ["error" =: err]
            Right action -> STM.atomically $ sendAction action
          loop newTat
    sender conn lastPong receiverThread = fix $ \loop -> do
      result <- STM.atomically $ Left <$> Async.waitCatchSTM receiverThread <|> Right <$> receiveMsg
      case result of
        Left (Left e) -> logWebSocketConnectionException "receiver" e
        Left (Right ()) -> logger.warning "websocket receiver exited" []
        Right msg -> case msg of
          GameClosed -> closeWith conn receiverThread Render.closedView "closed"
          Superseded -> closeWith conn receiverThread Render.supersededView "superseded"
          Rejected rejection -> do
            -- JSON without a "content" field is not swapped by hx-ws;
            -- toast.js picks it up instead.
            WS.sendTextData conn $
              Aeson.encode $
                Aeson.object
                  [ "toast" .= Render.rejectionMessage rejection,
                    "type" .= ("error" :: Text)
                  ]
            loop
          Tickle tick -> do
            pong <- STM.readTVarIO lastPong
            let d = Clock.elapsed pong tick
            if d > pongTimeout
              then logger.info "websocket pong timeout" ["since" =: d]
              else do
                when (d > pingInterval) $ WS.sendPing conn (Text.show tick)
                loop
          UpdateWaiting view -> do
            sendFragment conn $ Render.waitingView view
            loop
          UpdatePlayer view -> do
            sendFragment conn $ Render.playerView view
            loop
          UpdateSpectator view -> do
            sendFragment conn $ Render.spectatorView view
            loop
    sendFragment conn = WS.sendTextData conn . Builder.toLazyByteString . Render.fragment
    -- Render a final message and send a normal close frame (code 1000).
    -- Without it the client sees an abnormal close (1006) and hx-ws
    -- reconnects, which would e.g. let two tabs supersede each other forever.
    closeWith conn receiverThread view reason = do
      sendFragment conn view
      -- After sending the close the receiverThread should receive a CloseRequest exception,
      -- only then is the connection considered closed.
      WS.sendClose conn (reason :: ByteString)
      deadline <- Clock.delayed clock closeTimeout $ Right ()
      result <- STM.atomically $ Async.waitCatchSTM receiverThread <|> deadline
      case result of
        Left e -> logWebSocketConnectionException "receiver" e
        Right () -> logger.warning "websocket receiver timed out after close" ["reason" =: decodeUtf8Lenient reason]
    logWebSocketConnectionException who = \e -> case fromException e of
      Just (WS.CloseRequest code reason) ->
        l.debug "websocket connection closed" ["code" =: code, "reason" =: decodeUtf8Lenient (BS.toStrict reason)]
      Just WS.ConnectionClosed ->
        l.info "websocket connection dropped" []
      Just ce ->
        l.warning "websocket protocol error" ["error" =: show ce]
      Nothing ->
        l.error "websocket connection crashed" ["exception" =: show e]
      where
        l = Logger.withContext logger ["who" =: (who :: Text)]

routes :: Logger -> DB.Pool -> Wai.Application
routes logger db request respond =
  respond =<< case Wai.pathInfo request of
    [] | method == HTTP.methodGet -> getRoot logger db request
    ["games"]
      | method == HTTP.methodGet -> getGames db request
      | method == HTTP.methodPost -> postGames logger db request
    ["games", Id.decodeText -> Right gameId]
      | method == HTTP.methodGet -> getGame logger db gameId request
    ["games", Id.decodeText -> Right gameId, "join"]
      | method == HTTP.methodPost -> postGameJoin db gameId request
    _ -> pure notFound
  where
    method = Wai.requestMethod request

notFound :: Wai.Response
notFound = Wai.responseLBS HTTP.status404 [] "Not Found"

responseHtml :: HTTP.ResponseHeaders -> Builder -> Wai.Response
responseHtml headers =
  Wai.responseBuilder HTTP.status200 (ct : headers)
  where
    ct = (HTTP.hContentType, "text/html; charset=utf-8")

getRoot :: Logger -> DB.Pool -> Wai.Request -> IO Wai.Response
getRoot logger db request = do
  mplayer <- handling (const $ pure Nothing) $ \sessionError ->
    getPlayerSession logger db sessionError request
  stdGen <- Random.newStdGen
  pure . responseHtml [] . Render.page "Jasskell" $ Render.index stdGen mplayer

getGames :: DB.Pool -> Wai.Request -> IO Wai.Response
getGames db _request = do
  games <- Game.getPublicGames db
  pure . responseHtml [] . Render.fragment $ Render.gameList games

postGames :: Logger -> DB.Pool -> Wai.Request -> IO Wai.Response
postGames logger db request = do
  requestBody <- consumeRequestBody request
  handling (pure . responseSessionError) $ \sessionError -> do
    msession <- getPlayerSession logger db sessionError request
    handling (pure . responseFormErrors) $ \formErrors -> do
      let sessionParser = case msession of
            Nothing ->
              Form.field "nickname" (Player.parseNickname <=< Form.text)
                <&> \nickname -> do
                  (player, setCookie) <- Player.newSession db nickname
                  pure (player.id, [setCookieHeader setCookie])
            Just player -> pure $ pure (player.id, [])
          -- An unchecked checkbox is not submitted at all.
          privateParser = isJust <$> Form.optional "private" (const $ Right ())
          parser = (,) <$> sessionParser <*> privateParser
      (makeSession, private) <- either (throw formErrors) pure $ Form.parseByteString parser requestBody
      (playerId, headers) <- makeSession
      gameId <- Game.create db playerId private
      let location = "/games/" <> Id.encodeByteString gameId
      pure $
        Wai.responseBuilder
          HTTP.status303
          ((HTTP.hLocation, location) : headers)
          mempty
  where
    responseFormErrors = Wai.responseBuilder HTTP.status400 [] . Form.renderErrors
    responseSessionError = const $ Wai.responseLBS HTTP.status401 [] "Invalid Session"

getGame :: Logger -> DB.Pool -> GameId -> Wai.Request -> IO Wai.Response
getGame logger db gameId request = do
  mplayer <- handling (const $ pure Nothing) $
    \sessionError -> getPlayerSession logger db sessionError request
  Game.getGameInfo db gameId >>= \case
    Nothing -> pure notFound
    Just info -> pure . responseHtml [] . Render.page "Jasskell" $ case mplayer of
      Nothing -> Render.gameLogin gameId info
      Just player -> Render.gameConnect player gameId

postGameJoin :: DB.Pool -> GameId -> Wai.Request -> IO Wai.Response
postGameJoin db gameId request = do
  requestBody <- consumeRequestBody request
  case Form.parseByteString formParser requestBody of
    Left errors ->
      pure . Wai.responseBuilder HTTP.status400 [] $
        Form.renderErrors errors
    Right nickname -> do
      (player, setCookie) <- Player.newSession db nickname
      pure
        . responseHtml [setCookieHeader setCookie]
        . Render.fragment
        $ Render.gameConnect player gameId
  where
    formParser = Form.field "nickname" (Player.parseNickname <=< Form.text)

consumeRequestBody :: Wai.Request -> IO ByteString
consumeRequestBody = fmap BS.toStrict . Wai.consumeRequestBodyStrict

getPlayerSession :: Logger -> DB.Pool -> Throw Player.SessionError -> Wai.Request -> IO (Maybe Player)
getPlayerSession logger db sessionError request =
  let mSessionCookie = do
        cookies <- lookup HTTP.hCookie $ Wai.requestHeaders request
        lookup Player.sessionCookieName $ parseCookies cookies
   in case mSessionCookie of
        Nothing -> pure Nothing
        Just sessionCookie ->
          Player.fromSessionCookie db sessionCookie >>= \case
            Left err -> do
              logger.warning "invalid session cookie" ["error" =: show err]
              throw sessionError err
            Right player -> pure $ Just player

setCookieHeader :: SetCookie -> HTTP.Header
setCookieHeader setCookie = ("Set-Cookie", renderSetCookieBS setCookie)

rateLimiter :: ByteString -> Limiter ByteString -> Middleware
rateLimiter header limiter next = \request respond -> do
  let headers = Wai.requestHeaders request
      key = fromMaybe "" $ lookup ciHeader headers
      method = Wai.requestMethod request
      cost
        | Just "websocket" <- lookup "Upgrade" headers = 5
        | method == HTTP.methodGet = 1
        | method == HTTP.methodHead = 1
        | otherwise = 5
  allow <- Limiter.allowN limiter key cost
  if allow
    then next request respond
    else respond $ Wai.responseLBS HTTP.status429 [] "Rate limit exceeded"
  where
    ciHeader = CI.mk header

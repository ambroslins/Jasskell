{-# LANGUAGE ApplicativeDo #-}

module Jasskell.Main (Config, configParser, main) where

import Control.Concurrent.Async qualified as Async
import Control.Exception (SomeAsyncException (..), fromException, handle, throwIO)
import Control.Monad (forever)
import Data.Bits qualified as Bits
import Data.Function ((&))
import Env (auto, def, str, switch, var)
import Env qualified as Envparse
import Hasql.Pipeline qualified
import Jasskell.Clock (MonotonicClock, SystemClock)
import Jasskell.Clock qualified as Clock
import Jasskell.Database qualified as DB
import Jasskell.Database.Migration (runMigrations)
import Jasskell.Game qualified as Game
import Jasskell.Logger (Level (..), Logger, withStderrLogger, (=:))
import Jasskell.Player qualified as Player
import Jasskell.Server qualified as Server
import Network.Socket (mkSocket)
import Network.Wai.Handler.Warp qualified as Warp

data Config = Config
  { port :: Int,
    database :: DB.Config,
    server :: Server.Config,
    listenSocket :: Bool
  }

configParser :: Envparse.Parser Envparse.Error Config
configParser = do
  port <- var auto "PORT" (def 8080)
  database <- parseDatabaseConfig
  server <- parseServerConfig
  listenSocket <- switch "LISTEN_FDS" mempty
  pure $ Config {port, database, server, listenSocket}
  where
    parseDatabaseConfig = do
      host <- var str "DATABASE_HOST" (def "localhost")
      port <- var auto "DATABASE_PORT" (def 5432)
      user <- var str "DATABASE_USER" (def "postgres")
      password <- var str "DATABASE_PASSWORD" (def "postgres")
      name <- var str "DATABASE_NAME" (def "jasskell")
      poolSize <- var auto "DATABASE_POOL_SIZE" (def 3)
      pure $ DB.Config {host, port, user, password, name, poolSize}
    parseServerConfig = do
      limiter <- parseLimiterConfig
      websocket <- parseWebsocketConfig
      pure $ Server.Config {limiter, websocket}
    parseLimiterConfig = do
      slots <- var auto "LIMITER_SLOTS" (def $ 1 `Bits.shiftL` 20)
      rate <- var auto "LIMITER_RATE" (def 1.0)
      burst <- var auto "LIMITER_BURST" (def 50)
      header <- var str "LIMITER_HEADER" (def "X-Forwarded-For")
      pure $ Server.LimiterConfig {slots, rate, burst, header}
    parseWebsocketConfig = do
      rate <- var auto "WEBSOCKET_RATE" (def 0.5)
      burst <- var auto "WEBSOCKET_BURST" (def 10)
      pure $ Server.WebSocketConfig {rate, burst}

main :: IO ()
main = do
  let monotonicClock = Clock.monotonic
      systemClock = Clock.system
  start <- Clock.getMonotonicTime monotonicClock
  config <- Envparse.parse (Envparse.header "jasskell 0.1.0") configParser
  withStderrLogger systemClock Debug $ \logger -> do
    let beforeMainLoop = do
          ready <- Clock.getMonotonicTime monotonicClock
          logger.info
            "server is ready"
            [ "duration" =: Clock.elapsed start ready,
              if config.listenSocket then "socket" =: True else "port" =: config.port
            ]
        warpSettings =
          Warp.defaultSettings
            & Warp.setPort config.port
            & Warp.setBeforeMainLoop beforeMainLoop

    DB.withPool config.database $ \db -> do
      runMigrations monotonicClock logger db
      Game.withManager monotonicClock $ \mangager ->
        Async.race_ (cleaner logger monotonicClock systemClock db) $ do
          application <- Server.application logger monotonicClock db config.server mangager
          if config.listenSocket
            then do
              socket <- mkSocket 3
              Warp.runSettingsSocket warpSettings socket application
            else Warp.runSettings warpSettings application

cleaner :: Logger -> MonotonicClock -> SystemClock -> DB.Pool -> IO ()
cleaner logger monotonicClock systemClock db = forever $ handle handler $ do
  Clock.sleep monotonicClock interval
  now <- Clock.getSystemTime systemClock
  (duration, ()) <-
    Clock.timed monotonicClock $
      DB.pipeline db $
        Hasql.Pipeline.statement now Player.deleteExpiredSessions
          *> Hasql.Pipeline.statement now Player.deleteExpiredPlayers
  logger.debug "cleaner done" ["duration" =: duration]
  where
    interval = Clock.minutes 5
    handler e
      | Just (SomeAsyncException _) <- fromException e = throwIO e
      | otherwise = logger.error "cleaner crashed" ["exception" =: show e]

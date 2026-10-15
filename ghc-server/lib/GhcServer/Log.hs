-- | Instrumentation helpers for the server's modules, publishing to the instrument channel.
module GhcServer.Log where

import Control.Concurrent.Chan (Chan, writeChan)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.IORef (newIORef)
import Data.Time (nominalDiffTimeToSeconds)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Utils.Outputable (showPprUnsafe)
import Internal.Log (publishLogMessage, renderLogMessage)
import Prelude hiding (log)
import System.IO (hPutStrLn)
import System.IO qualified as IO (stderr)
import Test.Data.TestLog (emptyTestLog)
import Test.Log (testLogger)
import Types.Api (Event (..))
import Types.Log (LogLevel (..), Logger (..))

-- | Push an arbitrary instrumentation event to the given channel, if instrumentation is enabled. No-op otherwise.
emitEvent :: Maybe (Chan Event) -> Event -> IO ()
emitEvent chan evt =
  traverse_ (\ c -> writeChan c evt) chan

-- | Push a 'LogMessage' event to the instrument channel, if instrumentation is enabled. No-op otherwise.
emitLog :: Maybe (Chan Event) -> String -> String -> String -> IO ()
emitLog chan category level message =
  emitLogWith (emitEvent chan) category level message

-- | Publish a 'LogMessage' with the current time.
emitLogWith :: (Event -> IO ()) -> String -> String -> String -> IO ()
emitLogWith publish category level message = do
  time <- nominalDiffTimeToSeconds <$> getPOSIXTime
  publish LogMessage {category, level, message, time}

-- | Wrap a 'Logger' so that every message it processes is also published as a 'LogMessage' with the given category.
--
-- A no-op passthrough when instrumentation is disabled ('Nothing' channel).
instrumentLogger :: Maybe (Chan Event) -> String -> Logger -> Logger
instrumentLogger Nothing _ logger = logger
instrumentLogger (Just chan) category logger =
  logger {
    debug = \ msg -> logger.debug msg *> publish (Right LogDebug) msg,
    debugD = \ doc -> logger.debugD doc *> publish (Right LogDebug) (showPprUnsafe doc),
    info = \ msg -> logger.info msg *> publish (Right LogInfo) msg,
    infoD = \ doc -> logger.infoD doc *> publish (Right LogInfo) (showPprUnsafe doc),
    fatal = \ doc -> logger.fatal doc *> publish (Right LogFatal) (showPprUnsafe doc),
    ghcAction = \ flags msg_class srcSpan msg -> do
      logger.ghcAction flags msg_class srcSpan msg
      traverse_ (uncurry publish) =<< renderLogMessage flags msg_class srcSpan msg
  }
  where
    publish level = publishLogMessage (writeChan chan) category level

-- | Create a logger.
--
-- When @verbose@ is 'True', debug and info messages are printed to stderr.
-- Diagnostics and errors are stored in 'Test.Data.TestLog.TestLog'.
newLogger :: Bool -> IO Logger
newLogger verbose = do
  logVar <- newIORef emptyTestLog
  let
    base = testLogger logVar

    debug message = do
      base.debug message
      when verbose do
        hPutStrLn IO.stderr message
  pure base {
    debug,
    debugD = debug . showPprUnsafe,
    info = debug,
    infoD = debug . showPprUnsafe,
    fatal = \ message -> base.fatal message *> debug (showPprUnsafe message),
    ghcAction = \ flags msg_class srcSpan msg -> do
      base.ghcAction flags msg_class srcSpan msg
      when verbose do
        traverse_ (debug . snd) =<< renderLogMessage flags msg_class srcSpan msg
  }

-- | Create a task logger that captures GHC messages and pass it to the given action.
--
-- Uses non-verbose mode since task loggers are internal; the main build logger handles user-visible output.
withBuildLog :: (Logger -> IO a) -> IO a
withBuildLog action =
  action =<< newLogger False

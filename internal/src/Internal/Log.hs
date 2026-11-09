module Internal.Log where

import Control.Concurrent (MVar, readMVar)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_)
import Control.Monad (unless)
import Control.Monad.Catch (MonadCatch, onException)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Either (fromRight)
import Data.Fixed (Milli, Pico)
import Data.Foldable (traverse_)
import Data.Hashable (hash)
import Data.Time (diffUTCTime, getCurrentTime, nominalDiffTimeToSeconds)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC (Ghc, Severity (..), SrcSpan)
import GHC.Driver.DynFlags (getDynFlags)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Driver.Monad qualified as GHC (logDiagnostics)
import GHC.Types.Error (
  DiagnosticCode,
  DiagnosticReason (..),
  MessageClass (..),
  getCaretDiagnostic,
  mkLocMessageWarningGroups,
  )
import GHC.Utils.Logger (LogAction, LogFlags (..))
import GHC.Utils.Outputable (
  Outputable,
  SDoc,
  blankLine,
  empty,
  getPprStyle,
  renderWithContext,
  setStyleColoured,
  showPprUnsafe,
  withPprStyle,
  ($+$),
  )
import Internal.Error (unknownMessages)
import Prelude hiding (log)
import System.Directory (createDirectoryIfMissing, doesPathExist)
import System.FilePath (addExtension, takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)
import Text.Printf (printf)
import qualified Types.Api
import Types.Api (Event (LogMessage), Events (..))
import Types.Log (Log (..), LogLevel (..), Logger (..), TraceId (..))
import Types.Target (TargetSpec (..), renderTargetSpec)

-- | After the current request's target has been determined, the log state can be updated to generate more specific log
-- file paths.
setLogTarget :: MVar Log -> TargetSpec -> IO ()
setLogTarget logVar target =
  modifyMVar_ logVar \ log -> pure log {target = Just target}

mapLog :: MVar Log -> (Log -> Log) -> IO ()
mapLog logVar f =
  modifyMVar logVar \ l -> pure (f l, ())

withLog_ :: MVar Log -> (Log -> IO a) -> IO a
withLog_ logVar f =
  modifyMVar logVar \ l -> do
    res <- f l
    pure (l, res)

logDiagnostics ::
  MonadIO m =>
  MVar Log ->
  String ->
  m ()
logDiagnostics logVar msg =
  liftIO $ mapLog logVar \ Log {diagnostics, ..} ->
    Log {diagnostics = msg : diagnostics, ..}

logOther ::
  MonadIO m =>
  LogLevel ->
  MVar Log ->
  String ->
  m ()
logOther level logVar msg =
  liftIO $ mapLog logVar \ Log {other, ..} ->
    Log {other = (msg, level) : other, ..}

decorateDiagnostic ::
  LogFlags ->
  MessageClass ->
  SrcSpan ->
  SDoc ->
  IO SDoc
decorateDiagnostic flags msg_class srcSpan msg = do
  caretDiagnostic <-
    if log_show_caret flags
    then getCaretDiagnostic msg_class srcSpan
    else pure empty
  pure $ getPprStyle \ style ->
    withPprStyle (setStyleColoured True style) (message $+$ caretDiagnostic $+$ blankLine)
  where
    message = mkLocMessageWarningGroups (log_show_warn_groups flags) msg_class srcSpan msg

-- | Render a GHC message, mostly resembling the native GHC action.
renderLogMessage ::
  LogFlags ->
  MessageClass ->
  SrcSpan ->
  SDoc ->
  IO (Maybe (Either (Severity, Maybe DiagnosticCode) LogLevel, String))
renderLogMessage flags msg_class srcSpan msg =
  case msg_class of
    MCOutput -> info
    MCDump -> info
    MCInteractive -> info
    MCInfo -> info
    MCFatal -> atLevel LogFatal
    MCDiagnostic SevIgnore _ _ -> pure Nothing
    MCDiagnostic severity _ code -> do
      decorated <- decorateDiagnostic flags msg_class srcSpan msg
      pure (Just (Left (severity, code), render decorated))
  where
    info = atLevel LogInfo

    atLevel level = pure (Just (Right level, rendered))

    rendered = render msg

    render = renderWithContext (log_default_user_context flags)

-- | Render a log message like GHC and write the result to the 'Log' state.
logGhcAction :: MVar Log -> LogAction
logGhcAction logVar flags msg_class srcSpan msg =
  renderLogMessage flags msg_class srcSpan msg >>= traverse_ \ (level, message) ->
    either (const logDiagnostics) logOther level logVar message

logDir :: FilePath
logDir =
  "/tmp/ghc-persistent-worker/log"

-- | Write the current session's log to a file in 'logDir', using the provided 'LogName' as relative path.
--
-- This name is usually the name of the module being compiled, or @metadata@.
--
-- If the session fails before the target could be determined, this is 'Nothing', so we choose @unknown@ for the file
-- name.
writeLogFile :: Maybe String -> Maybe TraceId -> Maybe TargetSpec -> [(String, LogLevel)] -> IO ()
writeLogFile prefix traceId target logLines =
  either warn pure =<< tryIOError do
    let path = targetIdDir </> addExtension (truncateName (prefixed prefix)) "log"
    createDirectoryIfMissing True (takeDirectory path)
    exists <- doesPathExist path
    unless exists do
      writeFile path ""
    appendFile path (unlines (fst <$> logLines))
  where
    targetIdDir | Just (TraceId wtId) <- traceId = logDir </> wtId
                | otherwise = logDir

    warn err = dbg ("Failed to write log file for " ++ logName ++ ": " ++ show err)

    logName = maybe "global" renderTargetSpec target

    prefixed = maybe logName \ p -> p ++ "-" ++ logName

    truncateName name
      | length name > 250 = take 220 name ++ "_" ++ printf "%.16x" (hash name)
      | otherwise = name

logFlushWith :: (Log -> [(String, LogLevel)] -> IO a) -> MVar Log -> IO a
logFlushWith use logVar =
  modifyMVar logVar \ log@Log {other, diagnostics} -> do
    let logLines = reverse (other ++ [(msg, LogInfo) | msg <- diagnostics])
    result <- use log logLines
    pure (log {diagnostics = [], other = []}, result)

-- | Write the current session's log to a file, clear the fields in the 'MVar' and return the log lines.
logFlush :: MVar Log -> IO [String]
logFlush =
  logFlushWith \ Log {prefix, traceId, target} logLines -> do
    writeLogFile prefix traceId target logLines
    pure [msg | (msg, level) <- logLines, level >= LogInfo]

-- | Return the log lines that 'logFlush' would return, leaving the log and the log file untouched.
logPeek :: MVar Log -> IO [String]
logPeek logVar = do
  Log {other, diagnostics} <- readMVar logVar
  pure [msg | (msg, level) <- reverse (other ++ [(msg, LogInfo) | msg <- diagnostics]), level >= LogInfo]

-- | Write the current session's log to stderr and clear the fields in the 'MVar'.
logFlushDebug :: MVar Log -> IO ()
logFlushDebug =
  logFlushWith (const (traverse_ (dbg . fst)))

newLogger :: MVar Log -> Logger
newLogger state =
  logger
  where
    debug = logOther LogDebug state

    info = logOther LogInfo state

    logger =
      Logger {
        setTarget = setLogTarget state,
        debug,
        debugD = debug . showPprUnsafe,
        info,
        infoD = info . showPprUnsafe,
        fatal = info . showPprUnsafe,
        ghcAction = logGhcAction state,
        flush = logFlush state,
        peek = logPeek state
      }

dbg :: MonadIO m => String -> m ()
dbg = liftIO . hPutStrLn stderr

dbgs :: Show a => MonadIO m => a -> m ()
dbgs = dbg . show

dbgp :: Outputable a => MonadIO m => a -> m ()
dbgp = dbg . showPprUnsafe

logDebugD ::
  MonadIO m =>
  Logger ->
  SDoc ->
  m ()
logDebugD log =
  liftIO . log.debugD

ghcLogd :: SDoc -> Ghc ()
ghcLogd doc = do
  dflags <- getDynFlags
  GHC.logDiagnostics (GhcDriverMessage <$> unknownMessages WarningWithoutFlag Nothing dflags doc)

-- | Run the given computation and write the given description and the elapsed real time it took to the debug log.
logTimed ::
  MonadIO m =>
  MonadCatch m =>
  Logger ->
  String ->
  m a ->
  m a
logTimed logger desc ma = do
  start <- liftIO getCurrentTime
  res <- onException ma do
    liftIO $ logger.debug ("Timed computation failed: " ++ desc)
  liftIO do
    end <- getCurrentTime
    logger.debug (desc ++ " | " ++ show (realToFrac @Pico @Milli (nominalDiffTimeToSeconds (diffUTCTime end start))))
    pure res

-- | Like 'logTimed', but takes an 'SDoc'.
logTimedD ::
  MonadIO m =>
  MonadCatch m =>
  Logger ->
  SDoc ->
  m a ->
  m a
logTimedD logger =
  logTimed logger . showPprUnsafe

-- | Publish a 'LogMessage' with the current time.
publishLogMessage :: (Event -> IO ()) -> String -> Either a LogLevel -> String -> IO ()
publishLogMessage publish category level message = do
  time <- nominalDiffTimeToSeconds <$> getPOSIXTime
  publish LogMessage {category, level = renderLevel (fromRight LogInfo level), message, time}
  where
    renderLevel = \case
      LogDebug -> "debug"
      LogInfo -> "info"
      LogFatal -> "fatal"

-- | Create a 'Logger' that publishes to the 'Events' stream in addition to the 'Log'.
-- The target is used for 'LogMessage.category'.
loggerWithEvents :: Events -> MVar Log -> Logger
loggerWithEvents events logVar =
  base {
    debug = \ msg -> base.debug msg *> publish (Right LogDebug) msg,
    debugD = \ doc -> base.debugD doc *> publish (Right LogDebug) (showPprUnsafe doc),
    info = \ msg -> base.info msg *> publish (Right LogInfo) msg,
    infoD = \ doc -> base.infoD doc *> publish (Right LogInfo) (showPprUnsafe doc),
    fatal = \ doc -> base.fatal doc *> publish (Right LogInfo) (showPprUnsafe doc),
    ghcAction = \ flags msg_class srcSpan msg -> do
      base.ghcAction flags msg_class srcSpan msg
      traverse_ (uncurry publish) =<< renderLogMessage flags msg_class srcSpan msg
  }
  where
    base = newLogger logVar

    publish level message = do
      name <- category
      publishLogMessage (events.publish . const) name level message

    category = maybe "worker" renderTargetSpec . (.target) <$> readMVar logVar

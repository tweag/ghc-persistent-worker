{-# LANGUAGE ApplicativeDo #-}

module GhcWorker.Run where

import BuckWorkerProto (Worker)
import Common.Grpc.Executor.Server (serveGrpcExecutor)
import Control.Applicative (many, optional, (<|>))
import Control.Concurrent (MVar, newChan, newMVar)
import Data.Aeson (eitherDecodeFileStrict')
import Data.Bifunctor (first)
import Data.Text (pack, unpack)
import GhcWorker.GhcHandler (ghcHandler)
import GhcWorker.Grpc (ghcMethods)
import GhcWorker.Instrumentation (WorkerStatus (..), toGrpcHandler)
import GhcWorker.Orchestration (runCentralGhcSpawned)
import Internal.Executor.Run (runExecutor)
import Internal.State (newState, withExecutorsState)
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods)
import Options.Applicative (
  Parser,
  ParserInfo,
  command,
  defaultPrefs,
  eitherReader,
  execParser,
  execParserPure,
  flag,
  fullDesc,
  handleParseResult,
  header,
  help,
  helper,
  info,
  long,
  metavar,
  option,
  progDesc,
  strOption,
  subparser,
  value,
  (<**>),
  )
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)
import System.OsPath.Extra (OsPath, fromOsPath, toOsPath)
import Types.Executors.State (ExecutorsState)
import Types.FeatureFlags (Feature (..), parseFeatureFlag)
import Types.Log (TraceId (..))
import Types.Orchestration (ServerSocketPath (..), serverSocketFromPath)
import Types.Settings (Settings (..), defaultExecutorRts, defaultSettings, featureOn, parseByteSize, setFeature)
import Types.State (WorkerState (..))

-- | Global options for the worker, passed when the process is started, in contrast to request options stored in
-- 'BuckArgs'.
data CliOptions =
  CliOptions {
    -- | If this is given, the app should start a GHC server synchronously, listening on the given path.
    serve :: ServerSocketPath,

    -- | Runtime feature flags.
    settings :: Settings
  }
  deriving stock (Eq, Show)

-- | Parser for runtime feature flags.
settingsParser :: Parser Settings
settingsParser =
  applyFlags <$> many (
    (option (flagOption True) (long "enable" <> metavar "FEATURE" <> help "Enable an optional feature"))
    <|>
    (option (flagOption False) (long "disable" <> metavar "FEATURE" <> help "Disable an optional feature"))
  )
  where
    applyFlags = foldl' (flip ($)) defaultSettings

    flagOption value = do
      feature <- eitherReader (first unpack . parseFeatureFlag . pack)
      pure (setFeature feature value)

captureStdioParser :: Parser (Settings -> Settings)
captureStdioParser =
  flag id (\ settings -> settings {executorCaptureStdio = True}) (
    long "executor-capture-stdio"
    <> help "Attribute the stdout and stderr of persistent executors to their tasks"
  )

-- | Parser for '--max-bytecode', bounding the loader state size.
maxBytecodeParser :: Parser (Maybe Int)
maxBytecodeParser =
  optional (
    option (eitherReader parseByteSize) (
      long "max-bytecode"
      <> metavar "NUM[k|M|G]"
      <> help "Maximum number of BCOs in the loader state (enables eviction)"
      )
    )

executorRtsParser :: Parser [String]
executorRtsParser =
  words <$> strOption (
    long "executor-rts"
    <> metavar "OPTS"
    <> help "RTS options for executor processes, separated by spaces"
    <> value (unwords defaultExecutorRts)
  )

cliOptionsParser :: Parser CliOptions
cliOptionsParser = do
  serve <- serverSocketFromPath . toOsPath <$> strOption (long "serve" <> metavar "SOCKET" <> help "Socket path for the GHC server")
  settings <- settingsParser
  captureStdio <- captureStdioParser
  maxBytecode <- maxBytecodeParser
  executorRts <- executorRtsParser
  pure CliOptions {serve, settings = (captureStdio settings) {lazyByteCodeCacheLimit = maxBytecode, executorRts}}

-- | Options of the @executor@ command.
data ExecutorOptions =
  ExecutorOptions {
    -- | The socket path on which the executor should listen.
    socket :: OsPath,
    -- | The prefix for the executor's log files.
    name :: String,
    -- | The JSON file with the 'Settings' of the worker that spawned the executor.
    settings :: OsPath
  }
  deriving stock (Eq, Show)

executorParser :: Parser ExecutorOptions
executorParser = do
  socket <- toOsPath <$> strOption (long "socket" <> metavar "PATH" <> help "Socket path")
  name <- strOption (long "name" <> metavar "NAME" <> help "Prefix for log files")
  settings <- toOsPath <$> strOption (long "settings" <> metavar "FILE" <> help "JSON file with the worker's settings")
  pure ExecutorOptions {socket, name, settings}

executorInfo :: ParserInfo ExecutorOptions
executorInfo =
  info (executorParser <**> helper) (progDesc "GHC bytecode executor")

-- | The worker's CLI commands.
data CliCommand =
  -- | Run the worker.
  RunWorker CliOptions
  |
  -- | Run an executor for bytecode evaluation.
  RunExecutor ExecutorOptions
  deriving stock (Eq, Show)

execModeParser :: Parser CliCommand
execModeParser =
  subparser (command "executor" (RunExecutor <$> executorInfo))
  <|>
  (RunWorker <$> cliOptionsParser)

execModeParserInfo :: ParserInfo CliCommand
execModeParserInfo =
  info (execModeParser <**> helper)
    (fullDesc <> progDesc "GHC persistent worker" <> header "ghc-worker")

-- | Construct the @worker@ service for the persistent worker.
-- Instrumentation is only active if the feature flag is enabled.
--
-- TODO pull Settings from WorkerState
createMethods ::
  Settings ->
  MVar WorkerState ->
  MVar ExecutorsState ->
  MVar WorkerStatus ->
  Maybe TraceId ->
  IO (Methods IO (ProtobufMethodsOf Worker))
createMethods settings state executors status traceId = do
  instrChan <- if featureOn FeatureInstrument settings then Just <$> newChan else pure Nothing
  pure (ghcMethods state instrChan (toGrpcHandler (ghcHandler state executors traceId) status state instrChan))

-- | Main function for running the default persistent worker using the provided server socket path and CLI options.
runCommandWorker :: CliOptions -> IO ()
runCommandWorker CliOptions {serve, settings} = do
  withExecutorsState \ executors -> do
    state <- newState settings
    status <- newMVar WorkerStatus {active = 0, nextRequestId = 0}
    methods <- createMethods settings state executors status traceId
    runCentralGhcSpawned methods serve
  where
    traceId = if null serve.traceId then Nothing else Just (TraceId serve.traceId)

-- | Read the settings that a worker wrote for an executor it spawned.
readExecutorSettings :: OsPath -> IO Settings
readExecutorSettings file =
  either (ioError . userError) pure =<< eitherDecodeFileStrict' (fromOsPath file)

-- | Run an executor for bytecode evaluation.
runCommandExecutor :: ExecutorOptions -> IO ()
runCommandExecutor ExecutorOptions {socket, name, settings = settingsFile} = do
  settings <- readExecutorSettings settingsFile
  runExecutor settings name (serveGrpcExecutor socket)

parseCliArgs :: IO CliCommand
parseCliArgs = execParser execModeParserInfo

runCommand :: CliCommand -> IO ()
runCommand = \case
  RunExecutor options ->
    runCommandExecutor options
  RunWorker options ->
    runCommandWorker options

workerCliMain :: IO ()
workerCliMain = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  runCommand =<< parseCliArgs

-- | Run the executor mode with the arguments following the @executor@ command, for executables with their own
-- command line that relaunch themselves as executors.
runExecutorArgs :: [String] -> IO ()
runExecutorArgs args =
  runCommandExecutor =<< handleParseResult (execParserPure defaultPrefs executorInfo args)

-- | The child side of a persistent executor subprocess of the @ghc-server@ (see 'GhcServer.Executors.Manage' for the
-- parent side).
--
-- Unlike the one-shot child in 'GhcServer.Build.ProcessChild', a persistent executor keeps a single
-- 'Types.State.WorkerState' for its whole lifetime, so that the GHC session state (loaded interfaces, bytecode,
-- interpreter) built up by one execute task is reused by the next one dispatched to the same
-- 'Types.Api.ExecutorId'. The gRPC service is implemented in 'GhcWorker.Executor.Child'.
module GhcServer.Executor.Child where

import Common.Grpc.Executor.Server (serveGrpcExecutor)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import qualified Data.Aeson as Aeson
import GhcServer.Build.ProcessChild (configInvalidResult, evalUncaptured)
import GhcWorker.Run (ExecutorOptions (..), executorInfo, readExecutorSettings)
import Internal.Executor.Evaluation (evaluatePlan, executorError)
import Internal.Executor.Load (PlanSessionVar, newPlanSessionVar)
import Internal.Executor.Output (Attach)
import Internal.Executor.Run (serveTasks)
import Internal.State (newState)
import Options.Applicative (defaultPrefs, execParserPure, handleParseResult)
import Types.Executor.Protocol (EvaluationResult, ExecutorTask (..), ExecutorError (..))
import Types.State (WorkerState)

-- | Evaluate one 'ExecutorTask' against the executor's persistent state.
-- The output is captured by 'serveTasks'.
-- Config tasks share the executor's 'Types.State.WorkerState' and are serialized with the given lock, whereas plans run
-- concurrently.
-- The name prefixes the log files.
dispatchTask :: String -> MVar () -> MVar WorkerState -> PlanSessionVar -> Attach -> ExecutorTask -> IO EvaluationResult
dispatchTask name moduleLock stateVar planVar attach = \case
  EvaluateConfig value ->
    withMVar moduleLock \ () -> either configInvalidResult (evalUncaptured (Just name) stateVar) (decodeConfig value)
  EvaluatePlan plan -> evaluatePlan name planVar attach plan
  EvaluateModule _ -> executorError (Unsupported "Evaluating a module task requires the ghc-worker executor")
  where
    decodeConfig value =
      case Aeson.fromJSON value of
        Aeson.Error err -> Left err
        Aeson.Success config -> Right config

-- | Entry point of the @executor@ CLI mode: serve the @Executor@ service on the given socket until stdin closes,
-- using the settings that the spawning process wrote to a file, and prefixing log files with the name.
runExecutor :: ExecutorOptions -> IO ()
runExecutor ExecutorOptions {socket, name, settings = settingsFile} = do
  settings <- readExecutorSettings settingsFile
  stateVar <- newState settings
  planVar <- newPlanSessionVar
  moduleLock <- newMVar ()
  serveTasks settings (dispatchTask name moduleLock stateVar planVar) (serveGrpcExecutor socket)

-- | Run the executor mode with the arguments following the @executor@ command, for executables with their own
-- command line that relaunch themselves as executors.
runExecutorArgs :: [String] -> IO ()
runExecutorArgs args =
  runExecutor =<< handleParseResult (execParserPure defaultPrefs executorInfo args)

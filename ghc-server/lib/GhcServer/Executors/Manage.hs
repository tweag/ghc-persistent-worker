-- | Parent-side management of persistent, gRPC-addressable executor subprocesses (see
-- 'Types.Executors.State.ExecutorsState' and 'Types.Api.ExecutorId').
--
-- An executor is a relaunch of the running executable in @executor@ mode ('GhcServer.Executor.Child'),
-- serving the @Executor@ gRPC service (@proto\/executor.proto@) on a Unix socket under the project's socket
-- directory. It is spawned lazily by the first execute task dispatched to its id, reused by all subsequent ones
-- (keeping its GHC session state warm), and lives until 'terminateExecutor' is called or the parent exits (the
-- child exits when its stdin pipe is closed). An executor that died is respawned transparently on the next call.
-- Spawning and respawning is implemented by "Internal.Executors.Lifecycle".
module GhcServer.Executors.Manage where

import Common.Grpc.Executor.Client (grpcTransport)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_, readMVar)
import Control.Lens (mapped, (%~), (.~))
import Data.Function ((&))
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.ByteString (toStrict)
import Data.Char (isAlphaNum)
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (pack)
import qualified Data.Text as Text
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Evaluate.ProcessEval (ExecutorCall (..), ProcessEvalConfig, ProcessEvalOutput (..))
import GhcServer.Log (emitEvent)
import Internal.Executors.Env (ExecutorsEnv (..), executorLens, lookupExecutor)
import qualified Internal.Executors.Lifecycle as Lifecycle
import Internal.Executors.Process (stopExecutor)
import Types.Api (ExecutorId (..), MemoryUsage (..), RequestId)
import Types.Executor.Protocol (EvaluationResult, ExecutorTask (..), ExecutorsError)
import Types.Executors.State (ExecutorState (..), ExecutorsState (..))

-- | The environment of the shared executor lifecycle logic.
executorEnv :: BuildEnv -> ExecutorsEnv
executorEnv env =
  ExecutorsEnv {
    worker = env.stateVar,
    executors = env.executors,
    publishEvent = emitEvent env.instrChan,
    transport = grpcTransport
  }

-- | Send one evaluation to an executor via its @Evaluate@ RPC, on behalf of the task with the given request id.
-- Spawns the executor if necessary and respawns it once if it can't be reached.
callExecutor :: BuildEnv -> ExecutorId -> RequestId -> ProcessEvalConfig -> IO (Either ExecutorsError EvaluationResult)
callExecutor env executorId requestId config =
  Lifecycle.runInExecutor (executorEnv env) executorId requestId (EvaluateConfig (Aeson.toJSON config))

-- | Terminate the persistent executor subprocess identified by 'ExecutorId', if one is running, and remove it
-- from the executors state. Returns whether an executor with that id was registered.
terminateExecutor :: BuildEnv -> ExecutorId -> IO Bool
terminateExecutor env executorId = do
  handle <- modifyMVar env.executors \ state ->
    pure (state & executorLens executorId .~ Nothing, lookupExecutor executorId state)
  traverse_ stopExecutor handle
  pure (isJust handle)

-- | Store the RTS stats an executor reported with a result in its handle.
recordExecutorStats :: BuildEnv -> ExecutorId -> MemoryUsage -> IO ()
recordExecutorStats env executorId stats =
  modifyMVar_ env.executors \ state ->
    pure (state & executorLens executorId . mapped %~ \ handle -> handle {memory = stats})

-- | One line per registered executor with the RTS stats it reported most recently.
executorStatsReport :: BuildEnv -> IO [String]
executorStatsReport env =
  fmap (uncurry reportLine) . Map.toList . (.executors) <$> readMVar env.executors
  where
    reportLine executorId handle =
      "executor " ++ Text.unpack executorId.text ++ ": " ++ formatStats handle.memory

    formatStats stats =
      "max mem in use " ++ mebibytes stats.allocated ++ ", max live " ++ mebibytes stats.live

    mebibytes bytes = show (bytes `div` (1024 * 1024)) ++ " MiB"

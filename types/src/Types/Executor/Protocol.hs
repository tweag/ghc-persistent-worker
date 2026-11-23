-- | The wire protocol between a GHC server and an executor subprocess.
module Types.Executor.Protocol where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Types.Api (ExecutorStatus, RequestId)
import Types.Evaluation.Module (ModuleEvaluation)
import Types.Evaluation.Report (EvalReport, evalAborted)
import Types.Text (showText)

-- | What an executor is asked to do.
data ExecutorTask =
  -- | Evaluate a module.
  EvaluateModule ModuleEvaluation
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The payload of the @Evaluate@ method of the gRPC service @executor@.
data ExecutorRequest =
  ExecutorRequest {
    requestId :: RequestId,
    task :: ExecutorTask
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The payload of the streaming @Events@ method of the gRPC service @executor@.
data ExecutorEvent =
  StatusEvent ExecutorStatus
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Reasons for which an executor couldn't start a task.
data ExecutorError =
  -- | Invalid task metadata, either task payload or CLI args.
  InvalidTask Text
  |
  -- | The unit's cache file exists but could not be read.
  CacheUnreadable Text
  |
  -- | The unit has no cache on disk, so its module map cannot be restored.
  CacheMissing
  |
  -- | The executor doesn't implement this kind of task.
  Unsupported Text
  |
  -- | The executor could not decode or link the bytecode of a 'PlanRequest'.
  -- Its loaded state is unknown afterwards, so the parent forgets what it recorded as loaded.
  LoadFailed Text
  |
  -- | The executor's plan session was started with GHC options different from the request's. Nothing was linked,
  -- but the executor can't serve the request, so the parent respawns it.
  OptionsMismatch Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The report for a task that the executor could not start.
executorErrorReport :: ExecutorError -> EvalReport
executorErrorReport err =
  evalAborted ("Executor failed: " <> showText err)

-- | What an evaluation wrote to the process-global stdout and stderr handles.
data Captured =
  Captured {
    stdout :: Text,
    stderr :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

emptyCaptured :: Captured
emptyCaptured =
  Captured {stdout = "", stderr = ""}

-- | The result of the @Evaluate@ method of the gRPC service @executor@.
data EvaluationResult =
  EvaluationResult {
    captured :: Captured,
    -- | Messages the handler sent to the logger.
    logMessages :: [Text],
    report :: EvalReport
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Why the parent has no 'EvaluationResult'.
data ExecutorsError =
  -- | The evaluation failed, e.g. because the executor died.
  Unreachable Text
  |
  -- | The child's answer could not be decoded.
  Undecodable Text
  deriving stock (Eq, Show)

displayExecutorsError :: ExecutorsError -> Text
displayExecutorsError = \case
  Unreachable err -> "Executor unreachable: " <> err
  Undecodable err -> "Could not decode the child's result: " <> err

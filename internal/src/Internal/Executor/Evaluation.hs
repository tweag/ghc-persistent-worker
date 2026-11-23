module Internal.Executor.Evaluation where

import Control.Concurrent.MVar (MVar)
import Data.Char (isAlphaNum)
import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text, pack)
import Internal.Evaluation.Run (evaluateDirectly)
import Internal.Executor.Load (PlanSessionVar, executePlan)
import Internal.Executor.Output (Attach)
import Internal.Log (newLogger)
import Internal.Memory (maxMemoryUsage)
import Types.Args (Args (..))
import Types.Env (Env (..))
import Types.Evaluation.Module (ModuleEvaluation (..))
import Types.Evaluation.Report (EvalReport (..))
import Types.ExecutorPlan (PlanRequest)
import Types.Executor.Protocol (
  EvaluationResult (..),
  ExecutorError (..),
  ExecutorTask (..),
  emptyCaptured,
  executorErrorReport,
  )
import Types.Log (Logger (..), newPrefixedLog)
import Types.State (WorkerState)
import Types.Target (ModuleTarget, TargetSpec (..), renderTargetSpec)
import Types.Text (showText)

-- | Assemble the result of an evaluation, recording the executor's maximum memory usage in the report.
evaluationResult :: [Text] -> Either ExecutorError EvalReport -> IO EvaluationResult
evaluationResult logMessages result = do
  maxMemory <- maxMemoryUsage
  pure EvaluationResult {
    captured = emptyCaptured,
    logMessages,
    failure = either Just (const Nothing) result,
    report = report {maxMemory}
  }
  where
    report = either executorErrorReport id result

evaluationResultFromLogger :: Logger -> Either ExecutorError EvalReport -> IO EvaluationResult
evaluationResultFromLogger logger result = do
  logger.debug ("Evaluation result: " <> show result)
  logMessages <- fmap pack <$> logger.flush
  evaluationResult logMessages result

-- | The result for a task that could not be run.
executorError :: ExecutorError -> IO EvaluationResult
executorError err =
  evaluationResult ["Evaluation failed: " <> showText err] (Left err)

-- | The log target for an evaluation.
-- An explicit name takes precedence, since the Buck rules specify the target name for that.
-- Otherwise, the target is the module, followed by the function name if the expression starts with one, and @:eval@.
evaluationTarget ::
  ModuleTarget ->
  String ->
  Maybe String ->
  TargetSpec
evaluationTarget moduleTarget expression = \case
  Just name ->
    TargetUnknown name
  Nothing ->
    TargetUnknown (renderTargetSpec (TargetModule moduleTarget) ++ foldMap (':' :) function ++ ":eval")
  where
    function = toList <$> nonEmpty (takeWhile (\ c -> isAlphaNum c || c == '_') expression)

-- | Evaluate a module task with a fresh logger, whose messages are returned in the result.
evaluateModule :: String -> MVar WorkerState -> ModuleEvaluation -> IO EvaluationResult
evaluateModule name state task = do
  logger <- newLogger <$> newPrefixedLog (Just name) Nothing
  evaluateModuleWith logger state task

-- | Evaluate a module task with the given logger, whose messages are returned in the result.
evaluateModuleWith :: Logger -> MVar WorkerState -> ModuleEvaluation -> IO EvaluationResult
evaluateModuleWith logger state task = do
  let env = Env {log = logger, state, args = task.args}
  logger.setTarget (evaluationTarget task.target task.expression task.args.evalTargetName)
  evaluationResultFromLogger logger . Right =<< evaluateDirectly env task

-- | Handle a 'Types.Executor.Protocol.EvaluatePlan': link the bytecode plan in the executor's plan session and run its
-- entry.
evaluatePlan :: String -> PlanSessionVar -> Attach -> PlanRequest -> IO EvaluationResult
evaluatePlan name planVar attach plan = do
  logger <- newLogger <$> newPrefixedLog (Just name) Nothing
  executePlan planVar attach plan >>= evaluationResultFromLogger logger

-- | Handle a task of the executor protocol with the executor's persistent worker state and plan session.
--
-- TODO do we really need two capture mechanisms (the logger's messages and the output router)?
evaluateTask :: String -> MVar WorkerState -> PlanSessionVar -> Attach -> ExecutorTask -> IO EvaluationResult
evaluateTask name state planVar attach = \case
  EvaluateModule task -> evaluateModule name state task
  EvaluatePlan plan -> evaluatePlan name planVar attach plan
  EvaluateConfig _ -> executorError (Unsupported "Evaluating a server config requires the ghc-server executor")

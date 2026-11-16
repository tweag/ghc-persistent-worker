-- | CLI entry point of the executor.
module Internal.Executor.Run where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Monad (forever)
import Control.Monad.Extra (whileM)
import Data.Functor (void)
import Internal.Executor.Evaluation (evaluateTask)
import Internal.Executor.Load (newPlanSessionVar)
import Internal.Executor.Status (ActiveCount, currentStatus, statusIntervalUs, trackActive, withActiveCount)
import Internal.State (newState)
import System.IO (hGetLine, hIsEOF, stdin)
import Types.Executor.Protocol (EvaluationResult, ExecutorEvent (..), ExecutorRequest (..), ExecutorTask)
import Types.Executor.Transport (ExecutorHandlers (..))
import Types.Settings (Settings)

-- | The handler for the tasks of an executor, which runs a task attributed to a request.
type TaskHandler = ExecutorTask -> IO EvaluationResult

-- | Produce the events of the executor's @Events@ stream.
--
-- Publishes a 'StatusEvent' with the current status every second.
statusEvents :: ActiveCount -> (ExecutorEvent -> IO ()) -> IO ()
statusEvents active send =
  forever do
    status <- currentStatus active
    send (StatusEvent status)
    threadDelay statusIntervalUs

-- | Block until stdin is closed.
-- This ensures that the executor terminates even when the main process is killed with @sigKILL@.
awaitStdinEof :: IO ()
awaitStdinEof =
  whileM do
    void $ hGetLine stdin
    not <$> hIsEOF stdin

-- | Serve tasks with the transport until stdin is closed, evaluating them with the handler.
serveTasks :: TaskHandler -> (ExecutorHandlers -> IO ()) -> IO ()
serveTasks handle serve =
  withActiveCount \ active ->
    race_ awaitStdinEof $ serve ExecutorHandlers {
      events = statusEvents active,
      evaluate = \ ExecutorRequest {task} -> trackActive active (handle task)
    }

-- | Entry point of the worker's @executor@ CLI mode.
--
-- Evaluates tasks in a worker state created from the settings, see 'serveTasks'.
-- The name prefixes the executor's log files.
runExecutor :: Settings -> String -> (ExecutorHandlers -> IO ()) -> IO ()
runExecutor settings name serve = do
  state <- newState settings
  planVar <- newPlanSessionVar
  serveTasks (evaluateTask name state planVar) serve

-- | CLI entry point of the executor.
module Internal.Executor.Run where

import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (atomically, check, orElse, readTVar, registerDelay)
import Control.Monad.Extra (whileM)
import Data.Functor (void)
import Internal.Executor.Evaluation (evaluateTask)
import Internal.Executor.Load (newPlanSessionVar)
import Internal.Executor.Output (Attach, OutputRouting (..), withOutputRouting)
import Internal.Executor.Status (ActiveCount, currentStatus, statusIntervalUs, trackActive, withActiveCount)
import Internal.State (newState)
import System.IO (hGetLine, hIsEOF, stdin)
import Types.Executor.Protocol (EvaluationResult, ExecutorEvent (..), ExecutorRequest (..), ExecutorTask)
import Types.Executor.Transport (ExecutorHandlers (..))
import Types.Settings (Settings)

-- | The handler for the tasks of an executor, which runs a task attributed to a request.
type TaskHandler = Attach -> ExecutorTask -> IO EvaluationResult

-- | Produce the events of the executor's @Events@ stream.
--
-- Forwards the output events that the routing publishes to the callback.
-- Additionally, publishes a 'StatusEvent' with the current status every second, to this stream only.
-- Both are handled in a single loop, so that the callback is never called concurrently, and the status events
-- aren't sent to the other subscribers of the output events.
statusEvents :: ActiveCount -> OutputRouting -> (ExecutorEvent -> IO ()) -> IO ()
statusEvents active routing send =
  routing.subscribe \ source ->
    registerDelay statusIntervalUs >>= loop source
  where
    loop source timer =
      next source timer >>= \case
        Right event -> send event >> loop source timer
        Left () -> do
          status <- currentStatus active
          send (StatusEvent status)
          registerDelay statusIntervalUs >>= loop source

    next source timer =
      atomically ((Right <$> source) `orElse` (Left <$> (readTVar timer >>= check)))

-- | Block until stdin is closed.
-- This ensures that the executor terminates even when the main process is killed with @sigKILL@.
awaitStdinEof :: IO ()
awaitStdinEof =
  whileM do
    void $ hGetLine stdin
    not <$> hIsEOF stdin

-- | Serve tasks with the transport until stdin is closed, evaluating them with the handler.
-- If the settings enable 'executorCaptureStdio', stdio is rerouted to the @Events@ stream.
serveTasks :: Settings -> TaskHandler -> (ExecutorHandlers -> IO ()) -> IO ()
serveTasks settings handle serve =
  withActiveCount \ active ->
    withOutputRouting settings \ routing ->
      race_ awaitStdinEof $ serve ExecutorHandlers {
        events = statusEvents active routing,
        evaluate = \ ExecutorRequest {requestId, task} ->
          trackActive active (routing.scoped requestId \ attach -> handle attach task)
      }

-- | Entry point of the worker's @executor@ CLI mode.
--
-- Evaluates tasks in a worker state created from the settings, see 'serveTasks'.
-- The name prefixes the executor's log files.
runExecutor :: Settings -> String -> (ExecutorHandlers -> IO ()) -> IO ()
runExecutor settings name serve = do
  state <- newState settings
  planVar <- newPlanSessionVar
  serveTasks settings (evaluateTask name state planVar) serve

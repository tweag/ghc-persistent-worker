{-# LANGUAGE NoFieldSelectors #-}

-- | The abstraction over the channel between a GHC server and an executor process.
module Types.Executor.Transport where

import System.OsPath (OsPath)
import Types.Api (RequestId)
import Types.Executor.Protocol (EvaluationResult, ExecutorEvent, ExecutorRequest, ExecutorTask, ExecutorsError)
import Types.Log (Logger)

-- | Handlers that implement a concrete backend for an executor, like a gRPC server.
-- The names correspond to the methods of the proto service @executor@.
data ExecutorTransport =
  ExecutorTransport {
    -- | Endpoint @Evaluate@: Evaluate some bytecode specified by the task.
    evaluate :: OsPath -> RequestId -> ExecutorTask -> IO (Either ExecutorsError EvaluationResult),
    -- | Endpoint @Stream@: Stream the events published by an executor.
    events :: Logger -> OsPath -> (ExecutorEvent -> IO ()) -> IO ()
  }

-- | Handlers that implement the logic for an executor, which may be served by an 'ExecutorTransport'.
data ExecutorHandlers =
  ExecutorHandlers {
    -- | Handle an @Evaluate@ request.
    evaluate :: ExecutorRequest -> IO EvaluationResult,
    -- | Produce the events of an @Events@ stream by passing them to the callback, until the stream ends.
    events :: (ExecutorEvent -> IO ()) -> IO ()
  }

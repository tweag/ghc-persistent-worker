module GhcWorker.Grpc where

import BuckWorkerProto ()
import Common.Grpc (GrpcHandler, execute, workerMethods)
import Control.Concurrent.Chan (Chan, dupChan, readChan, writeChan)
import Control.Concurrent.MVar (MVar, modifyMVar_, readMVar)
import Control.Monad (forever)
import Data.Aeson (eitherDecodeStrict, encode)
import Data.Binary qualified as Binary
import Data.Foldable (for_)
import Data.ByteString (toStrict)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (pack)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Network.GRPC.Common (NextElem (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods (..))
import Proto.Worker (Encoded, Worker)
import Proto.Worker_Fields qualified as Fields
import Types.FeatureFlags (Feature (..))
import Types.Settings (toggleFlag)
import qualified Types.State as State
import Types.Api (
  ApiRequest (..),
  ApiResponse (..),
  Event (..),
  SomeApiRequest (..),
  Target,
  TaskKind (..),
  TaskTrigger (..),
  TrackedBytecode (..),
  homeModuleFromGhc,
  homeModuleMatchTarget,
  )
import Types.State (WorkerState (..))
import Types.State.Make (BcoHistoryEntry (..), MakeState (..))

-- | Fetch statistics about the current state of the RTS for instrumentation.
mkStats :: WorkerState -> IO Event
mkStats _ = do
  s <- getRTSStats
  pure $
    Stats
      { memory = Map.fromList
          [ ("Total", fromIntegral s.gc.gcdetails_mem_in_use_bytes)
          ]
      , gcCpuNs = fromIntegral s.gc_cpu_ns
      , cpuNs = fromIntegral s.cpu_ns
      }

-- | Implementation of the streaming @Events@ method, forwarding the 'Chan' to each consumer.
events ::
  MVar WorkerState ->
  Maybe (Chan Event) ->
  (NextElem (Proto Encoded) -> IO ()) ->
  IO ()
events _ Nothing callback = callback NoNextElem
events stateVar (Just chan) callback = do
  state <- readMVar stateVar
  myChan <- dupChan chan
  stats <- mkStats state
  callback $ NextElem $
    defMessage
      & Fields.payload .~ toStrict (Binary.encode stats)
  forever $ do
    msg <- readChan myChan
    callback $ NextElem $
      defMessage
        & Fields.payload .~ toStrict (Binary.encode msg)

triggerTask :: TaskTrigger -> IO (ApiResponse a)
triggerTask = \case
  TaskTrigger {task = Metadata} ->
    pure (ApiFailure "Cannot trigger metadata")
  TaskTrigger {task = Build _rebuild} ->
    pure (ApiFailure "Cannot trigger build")
  TaskTrigger {task = Execute {}} ->
    pure (ApiFailure "Cannot trigger execute")

-- | Toggle a 'Feature' in 'WorkerState'.
toggleFeature :: MVar WorkerState -> Feature -> IO ()
toggleFeature stateVar feature =
  modifyMVar_ stateVar \ state -> pure state {State.settings = toggleFlag feature state.settings}

-- | Compute cache-tracking info for every module ever tracked in 'MakeState.bcoHistory' (current residents and
-- past evictees alike), decorated with whether it's currently resident in 'MakeState.bcoCache' and whether it has
-- a pending eviction request. Shared by 'getBytecodeState' (RPC response) and 'pushBytecodeState' (pushed event).
bytecodeEntries :: WorkerState -> [TrackedBytecode]
bytecodeEntries state =
  [
    TrackedBytecode {
      key = homeModuleFromGhc m,
      resident = Map.member m state.make.bcoCache,
      pendingEviction = Set.member m state.make.pendingEvictions,
      ..
    }
    | (m, BcoHistoryEntry {..}) <- Map.toList state.make.bcoHistory
  ]

-- | Snapshot the historic lazily-loaded bytecode cache for the instrumentation UI.
getBytecodeState :: MVar WorkerState -> IO [TrackedBytecode]
getBytecodeState stateVar = bytecodeEntries <$> readMVar stateVar

-- | Push a snapshot of the bytecode cache (see 'bytecodeEntries') to the instrumentation channel.
-- Called whenever the cache may have changed.
pushBytecodeState :: MVar WorkerState -> Chan Event -> IO ()
pushBytecodeState stateVar chan = do
  state <- readMVar stateVar
  writeChan chan (BytecodeSnapshot (bytecodeEntries state))

-- | Apply a bytecode-eviction request to 'WorkerState', recording the matched modules into
-- 'MakeState.pendingEvictions' without pushing any instrumentation event. Split out from 'evictBytecode' so
-- 'GhcServer.Grpc' can perform the eviction itself even when instrumentation is disabled.
applyEviction :: MVar WorkerState -> Target -> IO ()
applyEviction stateVar target =
  modifyMVar_ stateVar \ state -> do
    let targets = Set.filter matches (Map.keysSet state.make.bcoCache)
    pure state {make = state.make {pendingEvictions = state.make.pendingEvictions <> targets}}
  where
    matches m = homeModuleMatchTarget (homeModuleFromGhc m) target

-- TODO immediately evict instead of scheduling it
evictBytecode :: MVar WorkerState -> Maybe (Chan Event) -> Target -> IO ()
evictBytecode stateVar chan req = do
  applyEviction stateVar req
  for_ chan (pushBytecodeState stateVar)

-- | Dispatch a single decoded 'ApiRequest' to the appropriate handler.
apiRequest :: Maybe (Chan Event) -> MVar WorkerState -> ApiRequest a -> IO (ApiResponse a)
apiRequest chan stateVar = \case
  TriggerTask trigger ->
    triggerTask trigger
  EvictBytecode req ->
    ApiSuccess () <$ evictBytecode stateVar chan req
  Clean _ ->
    pure (ApiFailure "Cleaning not supported")
  ToggleFeature {feature} ->
    ApiSuccess () <$ toggleFeature stateVar feature
  TerminateExecutor {} ->
    pure (ApiFailure "Executor subprocesses not supported by this worker")

-- | Implementation of the @Api@ method.
api ::
  (forall a . ApiRequest a -> IO (ApiResponse a)) ->
  Proto Encoded ->
  IO (Proto Encoded)
api run req = do
  resp <- case eitherDecodeStrict req.payload of
    Left err -> do
      pure (encode (ApiFailure @() ("api: failed to decode payload: " <> pack err)))
    Right (SomeApiRequest cmd) -> encode <$> run cmd
  pure (defMessage & Fields.payload .~ LBS.toStrict resp)

-- | Server methods for the @worker@ proto.
ghcMethods ::
  MVar WorkerState ->
  Maybe (Chan Event) ->
  GrpcHandler ->
  Methods IO (ProtobufMethodsOf Worker)
ghcMethods stateVar chan handler =
  workerMethods (api (apiRequest chan stateVar)) (events stateVar chan) (execute handler)

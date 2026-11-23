module Types.Executors.State where

import Control.Concurrent.Async (Async)
import Data.Aeson (FromJSON, ToJSON)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Time (UTCTime)
import GHC.Fingerprint (Fingerprint)
import GHC.Generics (Generic)
import GHC.Unit.Types (UnitId)
import Language.Haskell.Syntax.Module.Name (ModuleName)
import System.IO (Handle)
import System.OsPath (OsPath)
import Types.Api (ExecutorId, MemoryUsage)
import Types.Executors.Process (ExecutorProcess)

-- | Identifies a home module across units in executor bytecode plans.
type HomeModuleId = (UnitId, ModuleName)

-- | A home module whose bytecode an executor has linked, as recorded by the parent.
-- The direct dependencies are kept so that replacing a module can invalidate its loaded dependents, which still
-- refer to the replaced module's old closures.
data LoadedModule =
  LoadedModule {
    -- | Content hash of the bytecode payload that was sent.
    hash :: Fingerprint,
    deps :: [HomeModuleId]
  }
  deriving stock (Eq)

-- | The parent's record of the bytecode loaded by one executor.
-- It is part of 'ExecutorState', so a respawned executor starts with an empty set.
data ExecutorLoaded =
  ExecutorLoaded {
    modules :: Map HomeModuleId LoadedModule,
    -- | Number of plans sent so far. The child uses it to derive distinct linkable times, since GHC's loader only
    -- relinks a module if its linkable time differs from the loaded one.
    generation :: Int
  }
  deriving stock (Eq)

emptyExecutorLoaded :: ExecutorLoaded
emptyExecutorLoaded = ExecutorLoaded {modules = Map.empty, generation = 0}

-- | Identifies the contents of a file on disk without reading it.
data FileStamp =
  FileStamp {
    modified :: UTCTime,
    size :: Integer
  }
  deriving stock (Eq, Show)

-- | A byte range in a shared payload segment, which contains the serialized bytecode of one module in the format of
-- a @.gbc@ file.
data SegmentSlice =
  SegmentSlice {
    segment :: FilePath,
    offset :: Int,
    size :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Parent-side state of an append-only payload segment on a @tmpfs@, which executors map into memory.
-- Since the parent only ever appends, the ranges of existing slices are immutable.
data PayloadArena =
  PayloadArena {
    segment :: FilePath,
    -- | Opened for appending.
    handle :: Handle,
    -- | Current size of the segment.
    end :: Int,
    -- | Payloads in the segment, keyed by content hash.
    slices :: Map Fingerprint SegmentSlice
  }
  deriving stock (Eq, Show)

-- | Parent-side cache of bytecode payloads shared by all executors.
data PayloadCache =
  PayloadCache {
    -- | Content hashes of @.gbc@ files, valid as long as the file's stamp is unchanged.
    fileHashes :: Map FilePath (FileStamp, Fingerprint),
    -- | Payload files written by the parent for modules whose bytecode has no @.gbc@ file, keyed by content hash.
    written :: Map Fingerprint FilePath,
    -- | The shared payload segment, created on first use.
    arena :: Maybe PayloadArena
  }
  deriving stock (Eq, Show)

emptyPayloadCache :: PayloadCache
emptyPayloadCache = PayloadCache {fileHashes = Map.empty, written = Map.empty, arena = Nothing}

-- | Resources and state for an executor, owned by the 'Async' that runs its process.
-- Cancelling the task terminates the process.
data ExecutorState =
  ExecutorState {
    executor :: ExecutorProcess,
    thread :: Async (),
    -- | The bytecode this executor has linked.
    loaded :: ExecutorLoaded,
    -- | Last reported memory usage.
    --
    -- TODO should this not be the maxiumum?
    memory :: MemoryUsage
  }
  deriving stock (Generic)

-- | State for executor management in the main worker process.
data ExecutorsState =
  ExecutorsState {
    tempDir :: OsPath,
    nextId :: Int,
    executors :: Map ExecutorId ExecutorState,
    -- | Bytecode payloads prepared for executors, shared by all of them.
    payloads :: PayloadCache
  }
  deriving stock (Generic)

newExecutorsState :: OsPath -> ExecutorsState
newExecutorsState tempDir =
  ExecutorsState {
    tempDir,
    nextId = 0,
    executors = [],
    payloads = emptyPayloadCache
  }

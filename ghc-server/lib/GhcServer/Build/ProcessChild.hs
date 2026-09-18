-- | The subprocess side of the self-relaunched execute-task child process (see 'GhcServer.Build.Process' for
-- the parent side and the overall design rationale, @kb-process-isolation@ for why a subprocess relaunch is
-- used instead of forking).
--
-- Everything in this module runs only in the child: it decodes the 'ProcessEvalConfig' passed on argv,
-- rebuilds a minimal 'GhcServer.Data.BuildEnv.BuildEnv' from scratch around the one unit being executed,
-- restores that unit's module map from the on-disk cache the parent's compile step already wrote, runs
-- 'GhcServer.Build.Execute.executeModuleTask', and writes exactly one JSON-encoded 'ProcessEvalResult' to
-- stdout before exiting. It never prints operational messages to the real stdout\/stderr; those are captured
-- and folded into the result instead.
module GhcServer.Build.ProcessChild where

import Control.Concurrent.MVar (MVar, newMVar)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as Lazy.ByteString
import Data.IORef (newIORef)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Text (Text, pack, unpack)
import GHC.Data.Graph.Directed (graphFromEdgedVerticesOrd)
import GHC.Unit.Types (unitIdString)
import GhcServer.Build.Execute (executeModuleTask)
import GhcServer.Build.Schedule (BuildExt (..), ModuleInfo, ModuleKey (..), emptyBuildExt, resolveFromCachedUnit)
import GhcServer.Build.SharedBytecode (bytecodeImportEntries, importSharedBytecode)
import GhcServer.Cache (loadCachedUnit, loadCachedUnitAt, loadDepUnitPlans)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.BuildEvent (newBuildEvents)
import GhcServer.Evaluate.ProcessEval (ProcessEvalConfig (..), ProcessEvalOptions (..))
import GhcServer.Data.Unit (Project (..), Unit (..), UnitCache)
import GhcServer.Path (outputDirName, tmpDirName)
import Internal.Executor.Evaluation (evaluationResultFromLogger, executorError)
import Internal.Log (newLogger)
import Internal.State (newState)
import Internal.State.Linkables.Import (installImportLinkables)
import Prelude hiding (log)
import System.Directory.OsPath (createDirectoryIfMissing)
import qualified System.IO as IO
import System.IO.Silently (capture, hCapture)
import System.OsPath.Extra (OsPath, fromOsPath, (</>))
import Test.Log (newTestLog)
import Test.Data.Scheduler (TaskResult (..))
import Types.Api (ModuleName (..), ProcessStats (..), UnitName (..), toGhcModuleName)
import qualified Types.Args as Args
import Types.Args (emptyArgs)
import Types.CachedDeps (CachedBuildPlan (..), CachedBuildPlans (..), CachedUnit (..), JsonFs (..))
import Types.Evaluation.Report (EvalReport (..), EvalStatus (..), evalAborted, evalReport)
import Types.Executor.Protocol (Captured (..), EvaluationResult (..), ExecutorError (..))
import Types.Log (Logger (..), debugT, newLog)
import Types.Settings (defaultSettings)
import Types.State (WorkerState)
import Types.Executors.State (newExecutorsState)

-- | Resolve a unit's own module map plus its full transitive dependency closure's module maps, purely from the
-- on-disk cache written by a prior in-process build (@cached_unit.json@ and, for each dependency unit,
-- @dep_units.json@'s @cached_unit.json@ paths). Returns 'Nothing' if the target unit itself has no cache.
--
-- This mirrors what the in-process scheduler accumulates incrementally in 'BuildExt.moduleMap' across every
-- unit's metadata completion (see 'GhcServer.Build.Propagate.propagateCompletion'): 'buildModuleCachedDeps'
-- needs the *full* module map to resolve a module's cross-unit dependencies, not just its own unit's. The
-- subprocess child has no such accumulated history -- it never ran metadata for the dependency units, only the
-- parent did -- so it must reconstruct the same closure from disk instead. Without this, cross-unit imports
-- silently resolve to an empty 'Types.CachedDeps.CachedDeps', leaving the HPT missing the dependency (visible as
-- @hugSomeThingsBelowUs@ warnings, masked in-process only because the long-lived session already has the
-- dependency loaded from earlier scheduler tasks).
--
-- Dependency units are resolved by 'GHC.Unit.Types.unitIdString' on the 'Types.CachedDeps.CachedBuildPlan' name,
-- which is exactly how 'GhcServer.Build.Schedule.resolveFromCachedUnit' derives package-dependency 'ModuleKey's,
-- so the two agree on unit naming.
loadTransitiveModuleMap ::
  OsPath ->
  UnitName ->
  UnitCache ->
  ExceptT Text IO (Maybe (Map ModuleKey ModuleInfo))
loadTransitiveModuleMap outputDir name unitCache =
  loadCachedUnit unitCache >>= traverse \ cu -> do
    depMap <- maybe (pure Map.empty) loadDepUnits cu.dep_units
    pure (Map.union (resolveFromCachedUnit name outputDir cu) depMap)
  where
    loadDepUnits depUnitsPath =
      loadDepUnitPlans depUnitsPath >>= \case
        Nothing -> pure []
        Just (CachedBuildPlans plans) -> Map.unions <$> traverse loadPlan plans

    loadPlan CachedBuildPlan {name = JsonFs uid, build_plan} =
      maybe Map.empty (resolveFromCachedUnit (depUnitName uid) outputDir) <$> loadCachedUnitAt build_plan

    depUnitName uid = UnitName (pack (unitIdString uid))

-- | Rebuild the 'GhcServer.Data.BuildEnv.BuildEnv' from scratch (a fresh 'Types.State.WorkerState', no state
-- inherited from the parent) around the unit the parent already resolved, restore the target unit's module map
-- from @cached_unit.json@ (plus its transitive dependency units' own @cached_unit.json@ files, so that
-- cross-unit imports resolve to cached interfaces instead of leaving the HPT missing them -- see
-- 'loadTransitiveModuleMap'), and run 'GhcServer.Build.Execute.executeModuleTask'. All progress reporting goes
-- to the given logger; the outcome is returned rather than written anywhere.
runEval :: Logger -> MVar WorkerState -> ProcessEvalConfig -> IO (Either ExecutorError EvalReport)
runEval logger stateVar ProcessEvalConfig {projectRoot, unit, moduleName, sharedBytecodePath} = do
  debugT logger ("Evaluating " <> moduleName.text <> " in unit " <> unit.name.text)
  runExceptT (loadTransitiveModuleMap outputDir unit.name unit.cache) >>= \case
    Left err -> pure (EvalCacheUnreadable err)
    Right Nothing -> pure EvalCacheMissing
    Right (Just moduleMap) -> do
      buildEnv <- childBuildEnv
      let ext = emptyBuildExt {moduleMap}
      sessionHook <- traverse (importBytecode buildEnv) sharedBytecodePath
      Right . outcome <$> executeModuleTask buildEnv ext unit (toGhcModuleName moduleName) 0 sessionHook
  where
    -- Restore mirrored bytecode from shared memory (if any was exported by the parent) and install a 'Linkables'
    -- implementation that rehydrates it lazily (see 'Internal.State.Linkables.Import.installImportLinkables'), only
    -- for modules actually reached by the executed module's link dependencies, instead of eagerly installing every
    -- mirrored module up front via 'GhcServer.Build.SharedBytecode.installBytecode'.
    importBytecode buildEnv path = do
      imported <- importSharedBytecode path >>= \case
        Just bytecodeMap -> do
          debugT logger (
            "Restored bytecode for " <> pack (show (Map.size bytecodeMap)) <> " module(s) from shared memory"
            )
          pure (bytecodeImportEntries bytecodeMap)
        Nothing -> do
          debugT logger "Could not restore bytecode from shared memory; falling back to cached interfaces"
          pure Map.empty
      importVar <- newMVar imported
      pure (pure . installImportLinkables logger buildEnv.stateVar importVar)

    outcome = \case
      Just (TaskSuccess payload) -> (evalReport (EvalFinished True)) {result = unpack <$> payload}
      Just (TaskFailed msg) -> evalAborted (pack msg)
      Nothing -> evalReport EvalNoEntry

    outputDir = projectRoot </> outputDirName
    tmpDir = projectRoot </> tmpDirName

    -- A minimal 'BuildEnv' around the given 'Types.State.WorkerState', which is fresh for a one-shot child
    -- ('runProcessEval') and shared across calls in a persistent executor ('GhcServer.Executor.Child'):
    -- default feature
    -- flags (the parent's flags aren't available here and don't matter for a single execute task),
    -- instrumentation disabled (no channel to forward events to), and the in-memory logger created by
    -- 'evalResult', so that nothing reaches stdio. The 'Project' only ever needs to contain the one unit
    -- being executed; 'executeModuleTask' and cache restoration never consult sibling units.
    childBuildEnv = do
      createDirectoryIfMissing True outputDir
      createDirectoryIfMissing True tmpDir
      events <- newBuildEvents
      extDepsDb <- newMVar Nothing
      diff <- newMVar Map.empty
      requestIdCounter <- newIORef 0
      executors <- newMVar (newExecutorsState tmpDir)
      pure BuildEnv {
        baseArgs = (emptyArgs Map.empty) {Args.settings = defaultSettings},
        projectRoot,
        outputDir,
        tmpDir,
        stateVar,
        project = Project {units = Map.singleton unit.name unit, depGraph = graphFromEdgedVerticesOrd []},
        log = logger,
        events,
        instrChan = Nothing,
        extDepsDb,
        diff,
        requestIdCounter,
        executors
      }

resolveConfig :: Maybe OsPath -> IO (Either String ProcessEvalConfig)
resolveConfig = \case
  Just path ->
    Aeson.eitherDecodeFileStrict' (fromOsPath path)
  Nothing ->
    Aeson.eitherDecodeStrict' <$> ByteString.getContents

-- | Run one evaluation against the given 'Types.State.WorkerState' with a fresh in-memory logger and assemble the
-- 'EvaluationResult', whose captured output is empty.
evalUncaptured :: MVar WorkerState -> ProcessEvalConfig -> IO EvaluationResult
evalUncaptured stateVar config = do
  logger <- newLogger <$> newLog Nothing
  outcome <- runEval logger stateVar config
  evaluationResultFromLogger logger outcome

-- | Run one evaluation like 'evalUncaptured', capturing the stdout and stderr of everything it does by redirecting
-- the file descriptors.
evalResult :: MVar WorkerState -> ProcessEvalConfig -> IO EvaluationResult
evalResult stateVar config = do
  (logger, _) <- newTestLog
  (evalStderr, (evalStdout, outcome)) <- hCapture [IO.stderr] (capture (runEval logger stateVar config))
  finishResult logger (pack evalStdout) (pack evalStderr) outcome

-- | The result for a config that could not be decoded.
configInvalidResult :: String -> IO ProcessEvalResult
configInvalidResult err = do
  (logger, _) <- newTestLog
  finishResult logger "" "" (EvalConfigInvalid (pack err))

-- | The result for a call whose config could not be decoded.
configInvalidResult :: String -> IO EvaluationResult
configInvalidResult =
  executorError . InvalidTask . pack

-- | Run in the one-shot child process: evaluate the config read from a file or stdin against a fresh
-- 'Types.State.WorkerState' and write the single JSON-encoded 'ProcessEvalResult' to the restored stdout.
--
-- The exit code is deliberately not part of the protocol: the child always exits successfully once it has
-- emitted a result, so a nonzero exit code unambiguously means it crashed before doing so.
runProcessEval :: ProcessEvalOptions -> IO ()
runProcessEval ProcessEvalOptions {configFile} = do
  result <- resolveConfig configFile >>= \case
    Left err -> configInvalidResult err
    Right config -> do
      stateVar <- newState defaultSettings
      evalResult stateVar config
  Lazy.ByteString.putStr (Aeson.encode result)

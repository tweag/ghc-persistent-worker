{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Feasibility experiment for the multiprocess execution redesign: run metadata and compile for a
-- single unit with two modules in-process (no scheduler -- direct calls to
-- 'GhcServer.Build.Metadata.runMetadata'\/'GhcServer.Build.Compile.compileSingleModule'), then run the
-- @execute@ step for the module that depends on the other one in a genuinely separate OS process, using the
-- production 'GhcServer.Build.Process' machinery (self-relaunch of this test executable via
-- 'GhcServer.Build.Process.evalProcessFlag' in its argv, see @test/Main.hs@).
--
-- This sidesteps the @forkProcess@ deadlock documented in @kb-process-isolation@
-- entirely: rather than forking a live multi-capability GHC session, the child is a freshly started
-- process that builds its own 'GhcServer.Data.BuildEnv.BuildEnv' and 'Types.State.WorkerState' from scratch,
-- restoring the compiled unit's state purely from the on-disk cache the parent process's metadata\/compile
-- steps wrote (@cached_unit.json@ plus the @.dyn_hi@\/@.dyn_o@ interface files) -- the same mechanism Buck
-- uses to resume a killed-and-restarted worker (see @kb-buck-cache@).
module Test.SubprocessTest where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Text (Text)
import GHC (mkModuleName)
import GhcServer.Build (newBuildState)
import GhcServer.Build.Compile (compileSingleModule)
import GhcServer.Executors.Manage (callExecutor, executorEnv, terminateExecutor)
import Internal.Executors.Lifecycle (acquireExecutor, respawnExecutor)
import GhcServer.Build.Metadata (runMetadata)
import GhcServer.Build.Process (spawnProcessEval)
import Internal.Log (newLogger)
import Types.Log (Logger (..), newLog)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import Types.Evaluation.Report (EvalReport (..), EvalStatus (..))
import Types.Executor.Protocol (
  Captured (..),
  EvaluationResult (..),
  ExecutorsError,
  displayExecutorsError,
  )
import GhcServer.Evaluate.ProcessEval (ProcessEvalConfig (..))
import GhcServer.Data.Unit (Project (..))
import GhcServer.Data.UnitConfig (UnitConfig (..))
import Hedgehog (TestT, annotate, assert, property, test, withTests, (===))
import System.Directory (createDirectoryIfMissing)
import System.Environment (getExecutablePath)
import System.FilePath (takeBaseName)
import System.OsPath.Extra (toOsPath)
import Test.BuildTest (
  TestProject (..),
  acquireProject,
  acquireTemp,
  baseGhcArgs,
  newBuildEnv,
  writeProjectFile,
  writeUnitConfig,
  )
import Test.Tasty (TestName, TestTree)
import Test.Tasty.Hedgehog (testProperty)
import Types.Api (Event (..), ExecutorId (..), RequestId (..), UnitName (..))
import Control.Concurrent (newChan, readChan)
import System.Timeout (timeout)
import Types.CachedDeps (CachedDeps (..))
import qualified Types.State as State
import Types.State (WorkerState (..))
import Types.State.Make (MakeState (..))
import Types.Executors.Process (ExecutorProcess (..))
import Types.Executors.State (ExecutorState (..))
import Internal.Executors.Env (lookupExecutorMVar)
import Internal.Executors.Process (isRunning)
import System.Process.Typed (getPid)
import Control.Concurrent.MVar (MVar, modifyMVar_, readMVar)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import GhcServer.Executors.Task (executeModuleTaskExecutor)
import Test.Data.Scheduler (TaskResult (..))
import Types.FeatureFlags (Feature (FeatureExecutorPlans, FeatureLazyByteCode))
import Types.Settings (defaultSettings, featureOn, setFeature)
import GHC.Utils.Outputable (showPprUnsafe)
import Data.Maybe (isJust)
import Data.Traversable (for)
import GHC.Unit.Home.Graph (lookupHug)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GhcServer.Build.ProcessChild (runEval)
import GhcServer.Data.Unit (Unit (..), unitId)
import Internal.State (newState)

#if defined(GBC)
import Internal.Executors.Plan (executePlanned, showHomeModuleId)
import GhcServer.Executors.Task (executorGhcOptions, payloadTransport)
import Types.ExecutorPlan (EntryKind (..), ExecutorPlan (..), PlannedModule (..))
#endif

-- ---------------------------------------------------------------------------
-- Fixture: one unit, two modules -- M1 (leaf) and Main (imports M1, has 'main')
-- ---------------------------------------------------------------------------

subprocessUnitName :: Text
subprocessUnitName = "unit1"

createSubprocessProject :: FilePath -> IO ()
createSubprocessProject root = do
  createDirectoryIfMissing True (root ++ "/" ++ Text.unpack subprocessUnitName)
  writeUnitConfig root (Text.unpack subprocessUnitName) UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root (Text.unpack subprocessUnitName ++ "/M1.hs") $ unlines
    [ "module M1 where"
    , ""
    , "m1 :: String"
    , "m1 = \"hello from subprocess\""
    ]
  writeProjectFile root (Text.unpack subprocessUnitName ++ "/Main.hs") $ unlines
    [ "module Main where"
    , ""
    , "import M1 (m1)"
    , ""
    , "main :: IO String"
    , "main = pure m1"
    ]

-- | This test self-relaunches the compiled @ghc-server-test@ binary with an @eval@ argv (see
-- 'GhcServer.Build.Process.spawnProcessEval'/'GhcServer.Build.Process.evalProcessFlag'). Under @ghcid@/@ghci@,
-- 'getExecutablePath' resolves to the ghci wrapper process rather than the compiled test binary, so relaunching
-- it with @eval@ is meaningless (ghci interprets it as a module/file argument) -- see @kb-process-isolation@.
-- Skip in that environment rather than failing on an environmental limitation.
test_subprocessExecute :: TestTree
test_subprocessExecute =
  testProperty testName $ withTests 1 $ property $ test do
    selfPath <- liftIO getExecutablePath
    if takeBaseName selfPath /= "ghc-server-test"
      then annotate ("skipping: running under ghcid/ghci (executable is " ++ selfPath ++ ", not ghc-server-test)")
      else do
        (_, cfg) <- compiledProject "ghc-server-subprocess"
        logger <- liftIO (newLogger <$> newLog Nothing)
        checkOutput =<< liftIO (spawnProcessEval (toOsPath selfPath) logger cfg)
  where
    testName = "execute module in a fresh subprocess restoring cached state" :: TestName

-- | Run metadata and compile the fixture project in-process, returning the build env and the eval config for
-- @Main@.
compiledProject :: String -> TestT IO (BuildEnv, ProcessEvalConfig)
compiledProject tempName = do
  tp <- liftIO do
    root <- acquireTemp tempName
    createSubprocessProject root
    acquireProject (pure root)
  stateVar <- liftIO (newBuildState defaultSettings)
  (buildEnv, _events) <- liftIO (newBuildEnv tp stateVar)
  let name = UnitName subprocessUnitName
  unit <- maybe (fail "unit not found") pure (Map.lookup name tp.project.units)
  (metaErrs, _) <- liftIO (runMetadata buildEnv unit)
  annotate ("metadata errors: " ++ show metaErrs)
  unless (null metaErrs) (fail "metadata failed")
  (m1Errs, _) <- liftIO (compileSingleModule buildEnv unit (mkModuleName "M1") (CachedDeps []) (RequestId 0))
  unless (null m1Errs) (fail ("M1 compile failed: " ++ show m1Errs))
  (mainErrs, _) <- liftIO (compileSingleModule buildEnv unit (mkModuleName "Main") (CachedDeps []) (RequestId 0))
  unless (null mainErrs) (fail ("Main compile failed: " ++ show mainErrs))
  pure (buildEnv, ProcessEvalConfig {projectRoot = toOsPath tp.root, unit, moduleName = "Main", sharedBytecodePath = Nothing})

checkOutput :: Either ExecutorsError EvaluationResult -> TestT IO ()
checkOutput output = do
  result <- either (fail . Text.unpack . displayExecutorsError) pure output
  annotate ("subprocess log: " ++ show result.logMessages)
  annotate ("eval stdout: " ++ Text.unpack result.captured.stdout)
  annotate ("eval stderr: " ++ Text.unpack result.captured.stderr)
  result.failure === Nothing
  checkReport result.report

-- | The report of the successful evaluation of @Main@.
checkReport :: EvalReport -> TestT IO ()
checkReport report = do
  report.status === EvalFinished True
  report.result === Just "hello from subprocess"

-- | Spawn a persistent executor, run the same module in it twice, check that the second call reuses the same
-- process, and terminate it. Like 'test_subprocessExecute', this relaunches the test binary (in @executor@ mode, see
-- @test/Main.hs@), so it is skipped under ghcid.
test_executorExecute :: TestTree
test_executorExecute =
  testProperty testName $ withTests 1 $ property $ test do
    selfPath <- liftIO getExecutablePath
    if takeBaseName selfPath /= "ghc-server-test"
      then annotate ("skipping: running under ghcid/ghci (executable is " ++ selfPath ++ ", not ghc-server-test)")
      else do
        (buildEnv, cfg) <- compiledProject "ghc-server-executor"
        let executorId = ExecutorId "unit1"
            env = executorEnv buildEnv
        handle1 <- liftIO (acquireExecutor isRunning env executorId)
        checkOutput =<< liftIO (callExecutor buildEnv executorId (RequestId 0) cfg)
        handle2 <- liftIO (acquireExecutor isRunning env executorId)
        checkOutput =<< liftIO (callExecutor buildEnv executorId (RequestId 0) cfg)
        pid1 <- liftIO (getPid handle1.executor.process)
        pid2 <- liftIO (getPid handle2.executor.process)
        annotate ("executor pids: " ++ show (pid1, pid2))
        assert (isJust pid1)
        pid1 === pid2
        replaced <- liftIO (respawnExecutor env executorId handle2)
        replacedPid <- liftIO (getPid replaced.executor.process)
        assert (replacedPid /= pid2)
        -- A second respawn for the stale handle keeps the running replacement.
        kept <- liftIO (respawnExecutor env executorId handle2)
        keptPid <- liftIO (getPid kept.executor.process)
        keptPid === replacedPid
        checkOutput =<< liftIO (callExecutor buildEnv executorId (RequestId 0) cfg)
        terminated <- liftIO (terminateExecutor buildEnv executorId)
        assert terminated
        registered <- liftIO (lookupExecutorMVar executorId buildEnv.executors)
        assert (null registered)
        again <- liftIO (terminateExecutor buildEnv executorId)
        again === False
  where
    testName = "execute module twice in a persistent executor" :: TestName

-- | Whether the HPT entries of @M1@ and @Main@ in the given state have bytecode.
homeBytecode :: ProcessEvalConfig -> MVar WorkerState -> IO [(String, Maybe Bool)]
homeBytecode cfg stateVar = do
  state <- readMVar stateVar
  for ["M1", "Main"] \ name -> do
    hmi <- lookupHug state.make.hug (unitId cfg.unit.name) (mkModuleName name)
    pure (name, isJust . homeMod_bytecode . hm_linkable <$> hmi)

-- | A logger that additionally records its debug messages.
recordingLogger :: IO (Logger, IO [String])
recordingLogger = do
  base <- newLogger <$> newLog Nothing
  ref <- newIORef []
  let
    debug msg = modifyIORef' ref (msg :) >> base.debug msg
  pure (base {debug, debugD = debug . showPprUnsafe}, reverse <$> readIORef ref)

-- | Run the persistent executor's module mode implementation twice in this process against the same state, like an
-- executor serving two calls.
-- After the first call, the lazily loaded bytecode of @M1@ and @Main@ must be memoized in the state's HPT, so that
-- the second call doesn't compile it from Core again.
test_executorStateReuse :: TestTree
test_executorStateReuse =
  testProperty testName $ withTests 1 $ property $ test do
    if featureOn FeatureLazyByteCode defaultSettings
      then stateReuse
      else annotate "skipping: lazy bytecode loading is not available in this build"
  where
    testName = "executor module mode reuses its state across calls" :: TestName

stateReuse :: TestT IO ()
stateReuse = do
    (_, cfg) <- compiledProject "ghc-server-executor-reuse"
    stateVar <- liftIO (newState defaultSettings)
    let
      run label = do
        (logger, messages) <- liftIO recordingLogger
        outcome <- liftIO (runEval logger stateVar cfg)
        logLines <- liftIO messages
        annotate (label ++ " log:\n" ++ unlines logLines)
        either (fail . show) checkReport outcome
        bytecode <- liftIO (homeBytecode cfg stateVar)
        annotate (label ++ ": bytecode in HPT: " ++ show bytecode)
        pure (bytecode, length (filter (isPrefixOf "Loading lazy bytecode") logLines))
    (first, firstLoads) <- run "first call"
    (second, secondLoads) <- run "second call"
    first === [("M1", Just True), ("Main", Just True)]
    second === first
    annotate ("lazy loads: " ++ show (firstLoads, secondLoads))
    assert (firstLoads > 0)
    secondLoads === 0


-- | A spawned executor streams 'ExecutorUpdate' events to the instrumentation channel, and an 'ExecutorGone' event
-- follows its termination. Skipped under ghcid like 'test_executorExecute'.
test_executorEvents :: TestTree
test_executorEvents =
  testProperty testName $ withTests 1 $ property $ test do
    selfPath <- liftIO getExecutablePath
    if takeBaseName selfPath /= "ghc-server-test"
      then annotate ("skipping: running under ghcid/ghci (executable is " ++ selfPath ++ ", not ghc-server-test)")
      else do
        (buildEnv0, _) <- compiledProject "ghc-server-executor-events"
        chan <- liftIO newChan
        let buildEnv = buildEnv0 {instrChan = Just chan}
            executorId = ExecutorId "unit1"
            awaitEvent :: (Event -> Maybe a) -> IO (Maybe a)
            awaitEvent match = timeout 10_000_000 loop
              where
                loop = readChan chan >>= maybe loop pure . match
            update = \ case
              ExecutorUpdate {executor, pid} | executor == executorId -> Just pid
              _ -> Nothing
            gone = \ case
              ExecutorGone {executor} | executor == executorId -> Just ()
              _ -> Nothing
        _ <- liftIO (acquireExecutor isRunning (executorEnv buildEnv) executorId)
        updated <- liftIO (awaitEvent update)
        annotate ("update pid: " ++ show updated)
        assert (maybe False isJust updated)
        terminated <- liftIO (terminateExecutor buildEnv executorId)
        assert terminated
        goneEvent <- liftIO (awaitEvent gone)
        goneEvent === Just ()
  where
    testName = "executor status events" :: TestName

-- | Run a module's execute task through the dispatch of 'executeModuleTaskExecutor' with 'FeatureExecutorPlans'
-- enabled and disabled, and check which mode ran it.
-- Without the GBC backport, plans are unavailable, so module mode is used in both cases.
-- Skipped under ghcid like 'test_executorExecute'.
test_executorModes :: TestTree
test_executorModes =
  testProperty testName $ withTests 1 $ property $ test do
    selfPath <- liftIO getExecutablePath
    if takeBaseName selfPath /= "ghc-server-test"
      then annotate ("skipping: running under ghcid/ghci (executable is " ++ selfPath ++ ", not ghc-server-test)")
      else do
        (buildEnv0, cfg) <- compiledProject "ghc-server-executor-modes"
        (logger, messages) <- liftIO recordingLogger
        let
          buildEnv = buildEnv0 {log = logger}
          run plans = do
            liftIO (modifyMVar_ buildEnv.stateVar \ state -> pure state {State.settings = setFeature FeatureExecutorPlans plans state.settings})
            (result, _) <- liftIO (executeModuleTaskExecutor buildEnv (ExecutorId "unit1") (RequestId 0) cfg.unit (mkModuleName "Main"))
            logLines <- liftIO messages
            annotate ("log:\n" ++ unlines logLines)
            case result of
              Just (TaskSuccess payload) -> payload === Just "hello from subprocess"
              _ -> fail ("unexpected result: " ++ show (fmap (const ()) result))
            pure logLines
          ranInModuleMode :: [String] -> Bool
          ranInModuleMode = any (isInfixOf "in a subprocess")
        modeOff <- run False
        assert (ranInModuleMode modeOff)
        modeOn <- run True
#if defined(GBC)
        assert (any (isInfixOf "Executed Main with") modeOn)
#else
        assert (ranInModuleMode modeOn)
#endif
        _ <- liftIO (terminateExecutor buildEnv (ExecutorId "unit1"))
        pure ()
  where
    testName = "executor tasks run in plan or module mode depending on the feature" :: TestName

#if defined(GBC)

-- | Execute @Main@ from bytecode plans in a persistent executor: the first plan carries the whole closure, the
-- second one nothing, since the executor has already linked it.
-- After the executor is respawned, the whole closure is sent again.
-- Skipped under ghcid like 'test_executorExecute'.
test_executorPlanExecute :: TestTree
test_executorPlanExecute =
  testProperty testName $ withTests 1 $ property $ test do
    selfPath <- liftIO getExecutablePath
    if takeBaseName selfPath /= "ghc-server-test"
      then annotate ("skipping: running under ghcid/ghci (executable is " ++ selfPath ++ ", not ghc-server-test)")
      else do
        (buildEnv, cfg) <- compiledProject "ghc-server-executor-plan"
        let executorId = ExecutorId "unit1"
            root = (unitId cfg.unit.name, mkModuleName "Main")
            run = do
              options <- executorGhcOptions buildEnv cfg.unit
              transport <- payloadTransport buildEnv
              executePlanned (executorEnv buildEnv) transport executorId (RequestId 0) options [] root "main" EntryString
            planned = either (fail . Text.unpack . displayExecutorsError) pure
            sentModules plan = showHomeModuleId . (.home) <$> plan.modules
            check (plan, result) = do
              annotate ("plan: " ++ show (sentModules plan))
              checkOutput (Right result)
        first <- planned =<< liftIO run
        check first
        length (sentModules (fst first)) === 2
        second <- planned =<< liftIO run
        check second
        sentModules (fst second) === []
        _ <- liftIO (terminateExecutor buildEnv executorId)
        third <- planned =<< liftIO run
        check third
        length (sentModules (fst third)) === 2
        _ <- liftIO (terminateExecutor buildEnv executorId)
        pure ()
  where
    testName = "execute module from bytecode plans in a persistent executor" :: TestName

#endif

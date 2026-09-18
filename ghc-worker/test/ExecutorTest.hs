-- | Tests for module mode of eval executors, which links the bytecode of dependencies from interface Core.
--
-- The fixture has three units: @unit1@ holds a base module, @unit2@ and @unit3@ hold four test modules each that import
-- it.
-- Each test module exports one test that sleeps for 500ms and then writes @success@ to the file
-- @\<results dir>/\<executor pid>/\<module name>@.
-- The project is compiled with the harness from @test-common@ and its Buck cache files are written, as for a resume
-- build.
-- Then the tests are evaluated by executors named after their unit, which have to restore the modules from those cache
-- files.
module ExecutorTest where

import Common.Grpc.Executor.Client (grpcTransport)
import Control.Concurrent (newMVar, readMVar)
import Control.Concurrent.Async (mapConcurrently)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_, traverse_)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC.Clock (getMonotonicTime)
import GHC.Unit.Types (UnitId (..))
import Hedgehog (TestT, annotate, assert, (===))
import Hedgehog qualified as Hedgehog
import Internal.Evaluation.Run (executorReport)
import Internal.Executor.Evaluation (evaluateModuleWith)
import Internal.Executors.Env (ExecutorsEnv (..), lookupExecutorMVar)
import Internal.Executors.Lifecycle (runInExecutor)
import Internal.Executors.Process (stopExecutor)
import Internal.State (newState)
import Language.Haskell.Syntax.Module.Name (ModuleName (..))
import System.Directory.OsPath (createDirectoryIfMissing)
import System.Environment (getExecutablePath)
import System.FilePath (takeBaseName)
import System.OsPath.Extra (OsPath, fromOsPath, osp, toOsPath, (</>))
import System.Process.Typed (getPid)
import Test.Build (compileTarget)
import Test.BuildSystem (mkBuildSystem)
import Test.Bytecode (enableLazyByteCode)
import Test.Data.BuildSystem (BuildSystem (..))
import Test.Data.Env (SessionEnv (..), TestEnv (..))
import Test.Data.Project (
  BuildModule (..),
  GenUnit (..),
  ModuleCache (..),
  ModuleKey (..),
  ModuleSource (..),
  ResumeComponent (..),
  UnitKey (..),
  )
import Test.Data.Schedule (Schedule (..), ScheduleNode (..))
import Test.Env (newSessionEnv, withTestEnv)
import Test.Gen.ProjectBuild (sortSchedule, unitTasks)
import Test.Log (newTestLog)
import Test.Path (moduleName, moduleSourcePath, unitDir, unitName)
import Test.ProjectBuild.Property (assertNoFailures)
import Test.Run (unitTest)
import Test.Source (writeProjectSources)
import Test.Tasty (TestTree)
import Types.Api (ExecutorId (..), RequestId (..))
import qualified Types.Args as Args
import Types.Args (Args (..))
import Types.CachedDeps (CachedDep (..), CachedDeps (..), jsonFsFromString)
import Types.Env (Env (..))
import Types.Evaluation.Module (ModuleEvaluation (..))
import Types.Evaluation.Report (EvalReport (..), EvalStatus (..))
import Types.Executor.Protocol (EvaluationResult (..), ExecutorTask (..))
import Types.Executors.Process (ExecutorProcess (..))
import Types.Executors.State (ExecutorState (..), ExecutorsState (..), newExecutorsState)
import Types.Log (Logger (..))

-- | The module in @unit1@ that all tests import.
base :: BuildModule
base =
  BuildModule {
    key = ModuleKey {unit = 1, number = 1, errorVariant = Nothing},
    deps = mempty,
    th = False,
    bindings = 1,
    extDeps = mempty
  }

-- | The modules of a test unit.
testModule :: UnitKey -> Int -> BuildModule
testModule unit number =
  BuildModule {
    key = ModuleKey {unit, number, errorVariant = Nothing},
    deps = Set.singleton base.key,
    th = False,
    bindings = 1,
    extDeps = mempty
  }

baseUnit :: GenUnit BuildModule
baseUnit = GenUnit {key = 1, depUnits = mempty, modules = [base]}

testUnit :: UnitKey -> GenUnit BuildModule
testUnit key = GenUnit {key, depUnits = Set.singleton baseUnit.key, modules = testModule key <$> [1 .. 4]}

testUnits :: [GenUnit BuildModule]
testUnits = [testUnit 2, testUnit 3]

testModules :: [BuildModule]
testModules = foldMap (.modules) testUnits

testName :: ModuleKey -> String
testName key = "test_" ++ show key.unit.number ++ "_" ++ show key.number

-- | The source of a test module, which sleeps and then reports to a file named after the module in a directory named
-- after the process that runs it.
testSource :: BuildModule -> String
testSource BuildModule {key} =
  unlines [
    "module " ++ moduleName key ++ " where",
    "",
    "import Control.Concurrent (threadDelay)",
    "import Control.Exception (evaluate)",
    "import System.Directory (createDirectoryIfMissing)",
    "import System.FilePath ((</>))",
    "import System.Posix.Process (getProcessID)",
    "import " ++ moduleName base.key,
    "",
    testName key ++ " :: FilePath -> IO ()",
    testName key ++ " resultsDir = do",
    "  _ <- evaluate value_1_1",
    "  threadDelay 500000",
    "  pid <- getProcessID",
    "  let dir = resultsDir </> show pid",
    "  createDirectoryIfMissing True dir",
    "  writeFile (dir </> " ++ show (moduleName key) ++ ") \"success\""
  ]

writeSources :: SessionEnv -> IO ()
writeSources sessionEnv = do
  writeProjectSources sessionEnv.sourceDir (Map.singleton base.key (baseSource base))
  for_ testModules \ m -> do
    createDirectoryIfMissing True (sessionEnv.sourceDir </> unitDir m.key.unit)
    writeFile (fromOsPath (sessionEnv.sourceDir </> moduleSourcePath m.key)) (testSource m)
  where
    baseSource BuildModule {deps, th, bindings, extDeps} =
      ModuleSource {deps = Set.toList deps, th, bindings, extDeps}

resultsDir :: SessionEnv -> OsPath
resultsDir sessionEnv = sessionEnv.tempDir </> [osp|results|]

-- | A session in which the packages used by the test modules are exposed.
newFixtureEnv :: TestEnv -> IO SessionEnv
newFixtureEnv testEnv = do
  sessionEnv <- newSessionEnv (enableLazyByteCode testEnv)
  pure sessionEnv {globalPackages = ["directory", "filepath", "unix"]}

-- | Compile the fixture project and write the cache files, returning the cache data of each module.
prepareProject :: SessionEnv -> TestT IO (Map ModuleKey ModuleCache)
prepareProject sessionEnv = do
  liftIO (writeSources sessionEnv)
  initial <- liftIO (buildSys.runInitialBuild schedule)
  assertNoFailures "initial" initial
  Schedule {tasks} <- liftIO (buildSys.writeCache schedule)
  pure (Map.fromList [(key, cache) | ScheduleNode {value = ResumeModule key cache} <- tasks])
  where
    buildSys = mkBuildSystem 6 False sessionEnv
    (schedule, _) = sortSchedule (foldMap unitTasks (baseUnit : testUnits))

-- | Assemble the request that runs the test of a module like Buck would send it.
evalTask :: SessionEnv -> Map ModuleKey ModuleCache -> BuildModule -> TestT IO ModuleEvaluation
evalTask sessionEnv caches BuildModule {key} = do
  cache <- case Map.lookup key caches of
    Just cache -> pure cache
    Nothing -> annotate ("No cache data for " ++ moduleName key) *> Hedgehog.failure
  liftIO (createDirectoryIfMissing True evalTmp)
  pure ModuleEvaluation {
    args = sessionEnv.shared.baseArgs {
      Args.tempDir = Just evalTmp,
      Args.homeUnit = Just cache.cachedUnit,
      Args.cachedDeps = Just (withTarget cache.cachedDeps),
      Args.evalTargetName = Just (moduleName key)
    },
    target = compileTarget key,
    expression = testName key ++ " " ++ show (fromOsPath (resultsDir sessionEnv))
  }
  where
    evalTmp = sessionEnv.tempDir </> [osp|eval|]

    -- The dependencies of an eval target include the target module itself, since the Buck rule passes all modules of
    -- the target.
    withTarget (CachedDeps deps) =
      CachedDeps (deps ++ [target])

    target =
      CachedDep {
        name = jsonFsFromString (moduleName key),
        package = jsonFsFromString (unitName key.unit)
      }

-- | Run the test of a module twice in the same worker state of this process, like an executor serving two evaluations.
--
-- After the first evaluation, the bytecode of the modules must be memoized in the state, so the second one may not
-- link anything from Core again.
test_executorStateReuse :: TestTree
test_executorStateReuse =
  withTestEnv \ getTestEnv ->
    unitTest "executor module mode reuses its state across evaluations" do
      testEnv <- liftIO getTestEnv
      sessionEnv <- liftIO (newFixtureEnv testEnv)
      caches <- prepareProject sessionEnv
      task <- evalTask sessionEnv caches (testModule 2 1)
      stateVar <- liftIO (newState task.args.settings)
      let
        run label = do
          (logger, _) <- liftIO newTestLog
          result <- liftIO (evaluateModuleWith logger stateVar task)
          logLines <- liftIO logger.peek
          annotate (label ++ " log:\n" ++ unlines logLines)
          result.report.status === EvalFinished {success = True}
          pure (length (filter ("Loading lazy bytecode" `isPrefixOf`) logLines))
      firstLoads <- run "first evaluation"
      secondLoads <- run "second evaluation"
      annotate ("lazy loads: " ++ show (firstLoads, secondLoads))
      assert (firstLoads > 0)
      secondLoads === 0

-- | Run all eight tests in parallel in two executor processes, one per test unit.
--
-- Each test sleeps for 500ms, so running the four tests of a unit concurrently in its executor takes much less than
-- running them in sequence.
-- The tests report to files in directories named after the pid of the executor, which the harness checks.
--
-- The test binary relaunches itself in executor mode (see @test/Main.hs@).
-- Under @ghcid@/@ghci@, 'getExecutablePath' resolves to the ghci wrapper instead of the compiled test binary, so the
-- test is skipped there.
test_executorSubprocess :: TestTree
test_executorSubprocess =
  withTestEnv \ getTestEnv ->
    unitTest "run tests in parallel in persistent executor processes" do
      selfPath <- liftIO getExecutablePath
      if takeBaseName selfPath /= "ghc-worker-test"
      then annotate ("skipping: not running the compiled test binary (executable is " ++ selfPath ++ ")")
      else do
        testEnv <- liftIO getTestEnv
        sessionEnv <- liftIO (newFixtureEnv testEnv)
        caches <- prepareProject sessionEnv
        tasks <- traverse (evalTask sessionEnv caches) testModules
        executorsVar <- liftIO $ newMVar (newExecutorsState sessionEnv.tempDir)
        let
          env = sessionEnv.env

          executorsEnv =
            ExecutorsEnv {worker = env.state, logger = env.log, executors = executorsVar, publishEvent = const (pure ()), transport = grpcTransport}

          run (number, (m, task)) = do
            result <- runInExecutor executorsEnv (executorId m.key.unit) (RequestId number) (EvaluateModule task)
            report <- executorReport env.log result
            pure (m, report)

        start <- liftIO getMonotonicTime
        reports <- liftIO (mapConcurrently run (zip [1 ..] (zip testModules tasks)))
        elapsed <- (subtract start) <$> liftIO getMonotonicTime
        annotate ("elapsed: " ++ show elapsed)
        for_ reports \ (m, report) -> do
          annotate (moduleName m.key ++ ": " ++ show report.status)
          report.status === EvalFinished {success = True}

        pids <- traverse (executorPid executorsVar) (testUnit <$> [2, 3])
        annotate ("executor pids: " ++ show pids)
        length (Set.fromList pids) === 2
        for_ testModules \ m -> do
          pid <- maybe Hedgehog.failure pure (lookup m.key.unit pids)
          let file = resultsDir sessionEnv </> toOsPath (show pid) </> toOsPath (moduleName m.key)
          result <- liftIO (readFile (fromOsPath file))
          result === "success"
        -- Running the four tests of one unit in sequence would take 2s alone.
        assert (elapsed < 2)
        liftIO do
          readMVar executorsVar >>= \ ExecutorsState {executors} ->
            traverse_ stopExecutor executors
  where
    executorId unit = ExecutorId (Text.pack (unitName unit))

    executorPid executorsVar unit = do
      liftIO (lookupExecutorMVar (executorId unit.key) executorsVar) >>= \case
        Just handle -> liftIO (getPid handle.executor.process) >>= maybe Hedgehog.failure (pure . (unit.key,))
        Nothing -> annotate "executor is not registered" *> Hedgehog.failure

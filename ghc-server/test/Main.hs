module Main where

import GhcServer.Executor.Child (runExecutorArgs)
import GhcServer.Build.ProcessChild (runProcessEval)
import GhcServer.Evaluate.ProcessEval (ProcessEvalOptions (..))
import System.Environment (getArgs)
import Test.BuildTest (test_serverBuild)
import Test.CabalTest (test_cabalTests)
import Test.CacheTest (test_depLoadOrder)
import Test.ScheduleTest (test_schedule)
import Test.SchedulerTest (test_scheduler)
import Test.Tasty (DependencyType (..), TestTree, defaultMain, dependentTestGroup)

tests :: TestTree
tests =
  dependentTestGroup "ghc-server" AllFinish [test_serverBuild, test_cabalTests, test_depLoadOrder, test_schedule, test_scheduler]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["eval"] -> runProcessEval ProcessEvalOptions {configFile = Nothing}
    "executor" : executorArgs -> runExecutorArgs executorArgs
    _ -> defaultMain tests

{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | Tests for 'Internal.Compile.NeededIface'.
--
-- __Label convention.__ Every fixture name starts with a bracketed label:
--
-- @
-- [case N]      exercises bullet N of the "needed" definition in PROMPT_min_iface.md
--              (the bullets are numbered 1-9 in order)
-- [case N/M]    exercises bullets N and M together; the slash means "and", not
--              a range. E.g. [case 3/4] is a module found through a type
--              (case 3) whose instance is also needed (case 4)
-- [boundary]    documents behaviour next to a case, but is not itself a case:
--              it pins down where the design diverges from the oracle
-- [xfail]       the prediction is expected to be incomplete; a pass means the
--              limitation has been fixed and the marker should be removed
-- @
--
-- The oracle is the verification procedure from @DESIGN_min_iface.md@ (section
-- 9): build a small module graph, remove one interface file together with
-- @M.hi@, and try to rebuild @M@. If the rebuild fails, the removed interface
-- was needed.
--
-- Every test asserts:
--
--   1. the oracle produces the hand-written expected set;
--   2. the prediction never claims a superfluous module (subset of the oracle);
--   3. the prediction equals the oracle (completeness).
--
-- A fixture with 'fxExpectedFailure' set is wrapped so that a failing assertion
-- turns into a passing @xfail@; if the prediction unexpectedly becomes complete,
-- the wrapped test fails, prompting removal of the marker.
module NeededIfaceTest (tests) where

import Control.Exception (try)
import Control.Monad (forM, forM_)
import Control.Monad.IO.Class (liftIO)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import GHC (ModuleName, getSession, getSessionDynFlags, runGhc)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Session (targetProfile)
import GHC.Iface.Binary (CheckHiWay (IgnoreHiWay), TraceBinIFace (QuietBinIFace), readBinIface)
import GHC.Unit (Module, UnitId, moduleName, moduleUnitId)
import GHC.Unit.Module.ModIface (ModIface, mi_module)
import GHC.Utils.Outputable (ppr, showSDocUnsafe)
import qualified GHC.Paths
import Internal.Compile.NeededIface (LoadIface, NeededReason (..), neededFiles, neededMods)
import Language.Haskell.Syntax.Module.Name (moduleNameString)
import System.Directory (
  copyFile,
  doesFileExist,
  listDirectory,
  removeFile,
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, takeFileName, (</>))
import System.IO.Temp (createTempDirectory, withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (
  Assertion,
  HUnitFailure,
  assertBool,
  assertEqual,
  assertFailure,
  testCase,
  )

tests :: TestTree
tests = testGroup "needed-interface-prediction" (fixtureTest <$> fixtures)

-- | A self-contained module graph plus the oracle's expected answer.
data Fixture = Fixture
  { -- | Includes the case number, e.g. @"[case 3] ..."@.
    fxName :: String
  , -- | @(module name, source)@ for each @.hs@ file.
    fxSources :: [(String, String)]
  , -- | Extra non-Haskell files (e.g. @addDependentFile@ inputs).
    fxFiles :: [(FilePath, String)]
  , -- | Compilation order; the target @M@ is last.
    fxOrder :: [String]
  , -- | Extra flags for the fixture build and the oracle.
    fxFlags :: [String]
  , -- | Modules the oracle is expected to report as needed.
    fxExpected :: Set String
  , -- | Files that must appear in 'neededFiles' (case 2).
    fxRequiredFiles :: [FilePath]
  , -- | @(module, reason tag)@ that the prediction must attach (see 'reasonTag').
    fxExpectedReasons :: [(String, [String])]
  , -- | Justification when the prediction is known to be incomplete.
    fxExpectedFailure :: Maybe String
  }

fixtureTest :: Fixture -> TestTree
fixtureTest fixt@Fixture { fxName, fxExpectedFailure } =
  case fxExpectedFailure of
    Nothing -> testCase fxName (runFixtureTest fixt)
    Just why -> testCase ("[xfail] " ++ fxName ++ " (" ++ why ++ ")") (expectFailure (runFixtureTest fixt))

-- | Turn a failing assertion into a pass, and an unexpected pass into a
-- failure.
expectFailure :: Assertion -> Assertion
expectFailure act = do
  outcome <- try act :: IO (Either HUnitFailure ())
  case outcome of
    Left _ -> pure ()
    Right () -> assertFailure "expected this test to fail, but it passed"

runFixtureTest :: Fixture -> Assertion
runFixtureTest fixt = withSystemTempDirectory "needed-iface" \dir -> do

  oracle <- oracleNeededModules dir fixt

  writeSources dir fixt.fxSources fixt.fxFiles
  (code, out, err) <- compileAll dir fixt.fxFlags fixt.fxOrder
  assertBuildSucceeded "fixture build" code out err
  (miface, loader) <- readRootAndLoader dir
  mods <- neededMods loader miface

  let files = neededFiles miface
  let predicted = homeModules miface mods
  assertEqual ("oracle for " ++ fixt.fxName) fixt.fxExpected oracle
  assertBool
    ("prediction is not a subset of the oracle: " ++ show (Set.toAscList predicted, Set.toAscList oracle))
    (predicted `Set.isSubsetOf` oracle)
  assertEqual ("predicted modules for " ++ fixt.fxName) oracle predicted
  forM_ fixt.fxRequiredFiles \file ->
    assertBool
      ("expected file " ++ file ++ " in " ++ show files)
      (file `elem` map takeFileName files)
  forM_ fixt.fxExpectedReasons \(modName, tags) ->
    let reasons = sort $ map reasonTag $ reasonsForName mods modName
        stags = sort tags :: [String]
     in assertEqual
          ("expected reasons for " ++ modName)
          stags
          reasons

-- | Yields the modules that are needed according to @ghc -c@
--
-- For every module candidate @D@, remove @D.hi@ and @M.hi@ and
-- try to rebuild module @M@. Failure means module @D@ was needed.
oracleNeededModules :: FilePath -> Fixture -> IO (Set String)
oracleNeededModules dir fixt = do
    -- For every module candidate
    results <- forM (filter (/= target) fixt.fxOrder) \candidate -> do
        -- copy the previously compiled sources to a temporary directory
        tmpDir <- createTempDirectory dir ("candidate-" ++ candidate ++ "-")
        -- write the sources to the new directory
        writeSources tmpDir fixt.fxSources fixt.fxFiles
        -- compile the sources
        (ec, out, err) <- compileAll tmpDir fixt.fxFlags (fixt.fxOrder)
        assertBuildSucceeded "fixture build" ec out err
        -- remove the candidate's and target's interfaces
        removeIface tmpDir candidate
        removeIface tmpDir target
        -- attempt recompilation of the target module
        (ec2, _, _) <- compileAll tmpDir fixt.fxFlags [target]
        pure (candidate, ec2)
    pure (Set.fromList [candidate | (candidate, ec) <- results, ec /= ExitSuccess])
  where
    target = "M"

homeModules :: ModIface -> Map (UnitId, ModuleName) [NeededReason] -> Set String
homeModules root mods =
  Set.fromList
    [ renderName name
    | ((uid, name), _) <- Map.toList mods
    , uid == targetUid
    , (uid, name) /= rootKey
    ]
  where
    rootKey = (moduleUnitId rootModule, moduleName rootModule)
    rootModule = mi_module root
    targetUid = moduleUnitId rootModule

renderName :: ModuleName -> String
renderName = showSDocUnsafe . ppr

-- | All reasons attached to a module, matched by module name (fixtures are
-- single-unit, so the unit is ignored).
reasonsForName
  :: Map (UnitId, ModuleName) [NeededReason] -> String -> [NeededReason]
reasonsForName mods name =
    concat
      [ rs
      | ((_, mn), rs) <- Map.toList mods
      , renderName mn == name
      ]

-- | Stable tag for a reason, so fixtures can name the constructor they expect.
reasonTag :: NeededReason -> String
reasonTag = \case
  UsedByUsages -> "UsedByUsages"
  MentionedInType d -> "MentionedInType:" ++ d
  InstanceInScope c -> "InstanceInScope:" ++ c
  OrphanModule -> "OrphanModule"
  RuleMentionsUsedDefinition r -> "RuleMentionsUsedDefinition:" ++ r
  MentionedInUnfolding d -> "MentionedInUnfolding:" ++ d

writeSources :: FilePath -> [(String, String)] -> [(FilePath, String)] -> IO ()
writeSources dir sources files = do
  forM_ sources \(name, source) -> writeFile (dir </> (name ++ ".hs")) source
  forM_ files \(path, contents) -> writeFile (dir </> path) contents

compileAll :: FilePath -> [String] -> [String] -> IO (ExitCode, String, String)
compileAll dir flags modules =
  runGhcIn dir (["-c", "-dynamic", "-O", "-v0"] ++ flags ++ [name ++ ".hs" | name <- modules])

runGhcIn :: FilePath -> [String] -> IO (ExitCode, String, String)
runGhcIn dir args = do
  compiler <- ghcBinary
  readCreateProcessWithExitCode ((proc compiler args) { cwd = Just dir }) ""

ghcBinary :: IO FilePath
ghcBinary = maybe GHC.Paths.ghc id <$> lookupEnv "NEEDED_IFACE_GHC"

assertBuildSucceeded :: String -> ExitCode -> String -> String -> Assertion
assertBuildSucceeded what code out err =
  assertBool
    (what ++ " failed (exit " ++ show code ++ "):\n" ++ out ++ err)
    (code == ExitSuccess)

removeIface :: FilePath -> String -> IO ()
removeIface dir name =
  forM_ ([".hi", ".dyn_hi"] :: [String]) \ext -> do
    let path = dir </> (name ++ ext)
    exists <- doesFileExist path
    if exists then removeFile path else pure ()

-- | Read @M.hi@ and build a 'LoadIface' that reads sibling @.hi@ files from the
-- fixture directory. External modules are absent from the directory and yield
-- 'Nothing'.
readRootAndLoader :: FilePath -> IO (ModIface, LoadIface)
readRootAndLoader dir =
    runGhc (Just GHC.Paths.libdir) do
      dflags <- getSessionDynFlags
      hsc <- getSession
      let HscEnv { hsc_NC } = hsc
          profile = targetProfile dflags
          readOne path = readBinIface profile hsc_NC IgnoreHiWay QuietBinIFace path
          loader :: LoadIface
          loader m = do
            let path = dir </> moduleFilePath m
            exists <- doesFileExist path
            if exists then Just <$> readOne path else pure Nothing
      root <- liftIO (readOne (dir </> "M.hi"))
      pure (root, loader)

moduleFilePath :: Module -> FilePath
moduleFilePath m =
  map (\c -> if c == '.' then '/' else c) (moduleNameString (moduleName m)) ++ ".hi"

-- | Module graphs exercising the cases of the requirement. The expected sets
-- were established with the same oracle.
fixtures :: [Fixture]
fixtures =
  [ -- Case 1: A is imported only transitively and never used, so it is
    -- superfluous. (A *directly* imported module is always needed.)
    Fixture
      { fxName = "[case 1] transitive unused import is superfluous"
      , fxSources =
          [
            ( "A"
            , unlines
                [ "module A where"
                , "aunused :: Int"
                , "aunused = 1"
                ]
            )
          ,
            ( "B"
            , unlines
                [ "module B where"
                , "import A"
                , "bval :: Int"
                , "bval = 2"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import B"
                , "mval :: Int"
                , "mval = bval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["A", "B", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["B"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("B", ["MentionedInUnfolding:mval", "UsedByUsages"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 2: addDependentFile records a file, exposed through neededFiles.
    Fixture
      { fxName = "[case 2] addDependentFile is reported as a needed file"
      , fxSources =
          [
            ( "M"
            , unlines
                [ "{-# LANGUAGE TemplateHaskell #-}"
                , "module M where"
                , "import Language.Haskell.TH.Syntax (addDependentFile)"
                , "$(do addDependentFile \"data.txt\"; pure [])"
                , "mval :: Int"
                , "mval = 1"
                ]
            )
          ]
      , fxFiles = [("data.txt", "hello\n")]
      , fxOrder = ["M"]
      , fxFlags = []
      , fxExpected = Set.empty
      , fxRequiredFiles = ["data.txt"]
      , fxExpectedReasons = []
      , fxExpectedFailure = Nothing
      }
  , -- Case 3: A is used only in a type.
    Fixture
      { fxName = "[case 3] module used only in a type is needed"
      , fxSources =
          [
            ( "A"
            , unlines
                [ "module A where"
                , "data T = T"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import A"
                , "f :: T -> T"
                , "f x = x"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["A", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["A"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("A", ["MentionedInType:f", "UsedByUsages"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 3 and 4: T2 is needed only because a *needed entity's* signature names
    -- its type. M's own interface does not mention T2 (NOINLINE suppresses the
    -- unfolding, and M never names T2), so this requires following Mid's
    -- interface. Exercises the 'LoadIface' closure.
    Fixture
      { fxName = "[case 3 and 4] transitive instance reachable through a needer's signature"
      , fxSources =
          [
            ( "C"
            , unlines
                [ "module C where"
                , "class C a where cval :: a -> String"
                ]
            )
          ,
            ( "T2"
            , unlines
                [ "module T2 where"
                , "import C"
                , "data T2 = T2"
                , "instance C T2 where cval _ = \"T2\""
                ]
            )
          ,
            ( "Mid"
            , unlines
                [ "module Mid where"
                , "import T2"
                , "mk :: Int -> T2"
                , "mk _ = T2"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import C"
                , "import Mid"
                , "mval :: String"
                , "mval = cval (mk 0)"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["C", "T2", "Mid", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["C", "Mid", "T2"]
      , fxRequiredFiles = []
      , fxExpectedReasons =
          [ ( "T2"
            , ["InstanceInScope:C","MentionedInType:mk","MentionedInUnfolding:mk","MentionedInUnfolding:mval"]
            )
          ]
      , fxExpectedFailure = Nothing
      }
  , -- Case 4: M uses a value whose type mentions the class; the instance that
    -- discharges it lives in a transitively-imported module.
    Fixture
      { fxName = "[case 4] instance in scope of a class mentioned by a type is needed"
      , fxSources =
          [
            ( "C"
            , unlines
                [ "module C where"
                , "class C a where cval :: a -> String"
                ]
            )
          ,
            ( "T2"
            , unlines
                [ "module T2 where"
                , "import C"
                , "data T2 = T2"
                , "instance C T2 where cval _ = \"T2\""
                ]
            )
          ,
            ( "B"
            , unlines
                [ "module B (module T2) where"
                , "import T2"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import B"
                , "import C"
                , "mfun :: T2 -> String"
                , "mfun = cval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["C", "T2", "B", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["B", "C", "T2"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("T2", ["InstanceInScope:C","MentionedInType:mfun","MentionedInUnfolding:mfun","UsedByUsages"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 4: Dependency defines an unrelated class instance
    Fixture
      { fxName = "[case 4] unrelated class instance in scope is not needed"
      , fxSources =
          [
            ( "C"
            , unlines
                [ "module C where"
                , "class C a where cval :: a -> String"
                ]
            )
          ,
            ( "T2"
            , unlines
                [ "module T2 where"
                , "import C"
                , "data T2 = T2"
                , "instance C T2 where cval _ = \"T2\""
                , "class C2 a where cval2 :: a -> String"
                , "instance C2 T2 where cval2 _ = \"T2\""
                ]
            )
          ,
            ( "B"
            , unlines
                [ "module B (module T2) where"
                , "import T2"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import B"
                , "import C"
                , "mfun :: T2 -> String"
                , "mfun = cval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["C", "T2", "B", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["B", "C", "T2"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("T2", ["InstanceInScope:C","InstanceInScope:C2","MentionedInType:mfun","MentionedInUnfolding:mfun","UsedByUsages"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 4: M uses @cval@ (class C, from @C@), so the class is mentioned by
    -- the context of a needed entity. The instance @C E@ is defined in the
    -- orphan module @D@, reachable only through @Mid@. @dep_orphs@ supplies
    -- @D@; @M@'s usages do not.
    Fixture
      { fxName = "[case 4] orphan instance in scope of a used class method is needed"
      , fxSources =
          [
            ( "C"
            , unlines
                [ "module C where"
                , "class C a where cval :: a -> String"
                ]
            )
          ,
            ( "E"
            , unlines
                [ "module E where"
                , "data E = E"
                ]
            )
          ,
            ( "D"
            , unlines
                [ "module D where"
                , "import C"
                , "import E"
                , "instance C E where cval _ = \"E\""
                ]
            )
          ,
            ( "Mid"
            , unlines
                [ "module Mid where"
                , "import D"
                , "midval :: Int"
                , "midval = 0"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import C"
                , "import E"
                , "import Mid"
                , "mval :: E -> String"
                , "mval = cval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["C", "E", "D", "Mid", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["C", "D", "E", "Mid"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("D", ["MentionedInUnfolding:mval","OrphanModule"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 5: M itself re-exports a definition from A, so A is named by M's
    -- @mi_exports@.
    Fixture
      { fxName = "[case 5] re-exported module is needed"
      , fxSources =
          [
            ( "A"
            , unlines
                [ "module A where"
                , "aval :: Int"
                , "aval = 1"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M (module A) where"
                , "import A"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["A", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["A"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("A", ["UsedByUsages"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 6: M *defines* an instance of C. D is reachable only transitively,
    -- defines an orphan instance of the same class. Orphan modules are loaded
    -- eagerly, so D is needed even though M never mentions it.
    Fixture
      { fxName = "[case 6] M instantiates a class; a transitive orphan instance of that class is needed"
      , fxSources =
          [
            ( "C"
            , unlines
                [ "module C where"
                , "class C a where cval :: a -> String"
                ]
            )
          ,
            ( "E"
            , unlines
                [ "module E where"
                , "data E = E"
                ]
            )
          ,
            ( "D"
            , unlines
                [ "module D where"
                , "import C"
                , "import E"
                , "instance C E where cval _ = \"E\""
                ]
            )
          ,
            ( "Mid"
            , unlines
                [ "module Mid where"
                , "import D"
                , "midval :: Int"
                , "midval = 0"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import C"
                , "import Mid"
                , "data M = M"
                , "instance C M where cval _ = \"M\""
                , "mval :: Int"
                , "mval = midval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["C", "E", "D", "Mid", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["C", "D", "Mid"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("D", ["OrphanModule"])]
      , fxExpectedFailure = Nothing
      }
  ,
    Fixture
      { fxName = "[boundary] non-orphan transitive instance is superfluous in one-shot (not case 6)"
      , fxSources =
          [
            ( "C"
            , unlines
                [ "module C where"
                , "class C a where cval :: a -> String"
                ]
            )
          ,
            ( "D"
            , unlines
                [ "module D where"
                , "import C"
                , "data D = D"
                , "instance C D where cval _ = \"D\""
                ]
            )
          ,
            ( "Mid"
            , unlines
                [ "module Mid where"
                , "import D"
                , "midval :: Int"
                , "midval = 0"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import C"
                , "import Mid"
                , "data M = M"
                , "instance C M where cval _ = \"M\""
                , "mval :: Int"
                , "mval = midval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["C", "D", "Mid", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["C", "Mid"]
      , fxRequiredFiles = []
      , fxExpectedReasons = []
      , fxExpectedFailure = Nothing
      }
  ,
    Fixture
      { fxName = "[case 6] transitive orphan family instance is needed"
      , fxSources =
          [
            ( "F"
            , unlines
                [ "{-# LANGUAGE TypeFamilies #-}"
                , "module F where"
                , "type family F a"
                ]
            )
          ,
            ( "T"
            , unlines
                [ "module T where"
                , "data T = T"
                ]
            )
          ,
            ( "D"
            , unlines
                [ "{-# LANGUAGE TypeFamilies #-}"
                , "module D where"
                , "import F"
                , "import T"
                , "type instance F T = Int"
                ]
            )
          ,
            ( "Mid"
            , unlines
                [ "module Mid where"
                , "import D"
                , "midval :: Int"
                , "midval = 0"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "{-# LANGUAGE TypeFamilies #-}"
                , "module M where"
                , "import F"
                , "import T"
                , "import Mid"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["F", "T", "D", "Mid", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["D", "F", "Mid", "T"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("D", ["OrphanModule"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 7: orphan rule in D whose left-hand side mentions f from A.
    Fixture
      { fxName = "[case 7] transitive orphan rule is needed"
      , fxSources =
          [
            ( "A"
            , unlines
                [ "module A where"
                , "f :: Int -> Int"
                , "f x = x"
                ]
            )
          ,
            ( "D"
            , unlines
                [ "module D where"
                , "import A"
                , "{-# RULES \"df\" forall x. f x = x + 1 #-}"
                ]
            )
          ,
            ( "Mid"
            , unlines
                [ "module Mid where"
                , "import D"
                , "midval :: Int"
                , "midval = 0"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import A"
                , "import Mid"
                , "g :: Int -> Int"
                , "g = f"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["A", "D", "Mid", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["A", "D", "Mid"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("D", ["OrphanModule", "RuleMentionsUsedDefinition:df"])]
      , fxExpectedFailure = Nothing
      }
  ,
    Fixture
      { fxName = "[case 8] module referenced only by an unfolding is needed"
      , fxSources =
          [
            ( "D"
            , unlines
                [ "module D where"
                , "{-# INLINABLE k #-}"
                , "k :: Int -> Int"
                , "k x = x + 1"
                ]
            )
          ,
            ( "A"
            , unlines
                [ "module A where"
                , "import D"
                , "{-# INLINABLE h #-}"
                , "h :: Int -> Int"
                , "h x = k x"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import A"
                , "{-# INLINABLE g #-}"
                , "g :: Int -> Int"
                , "g x = h x"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["D", "A", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["A", "D"]
      , fxRequiredFiles = []
      , fxExpectedReasons =
          [ ("A", ["UsedByUsages"])
          , -- D appears in two unfoldings: M's g (h was inlined into g) and
            -- A's h (h = k). Both are true, so both are reported.
            ("D", ["MentionedInUnfolding:g", "MentionedInUnfolding:h"])
          ]
      , fxExpectedFailure = Nothing
      }
  ,
    Fixture
      { fxName = "[case 8] module needed through an imported unfolded definition"
      , fxSources =
          [
            ( "D"
            , unlines
                [ "module D where"
                , "{-# INLINABLE k #-}"
                , "k :: Int -> Int"
                , "k x = x + 1"
                ]
            )
          ,
            ( "A"
            , unlines
                [ "module A where"
                , "import D"
                , "{-# INLINABLE h #-}"
                , "h :: Int -> Int"
                , "h x = k x"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import A"
                , "{-# NOINLINE g #-}"
                , "g :: Int -> Int"
                , "g x = h x"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["D", "A", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["A", "D"]
      , fxRequiredFiles = []
      , fxExpectedReasons =
          [ ("A", ["UsedByUsages"])
          , ("D", ["MentionedInUnfolding:h"])
          ]
      , fxExpectedFailure = Nothing
      }
  ,
    Fixture
      { fxName = "[case 8] unused imported unfolding does not need the module"
      , fxSources =
          [
            ( "D"
            , unlines
                [ "module D where"
                , "{-# INLINABLE k #-}"
                , "k :: Int -> Int"
                , "k x = x + 1"
                ]
            )
          ,
            ( "A"
            , unlines
                [ "module A where"
                , "import D"
                , "{-# INLINABLE h #-}"
                , "h :: Int -> Int"
                , "h x = k x"
                , "{-# NOINLINE plain #-}"
                , "plain :: Int -> Int"
                , "plain x = x"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import A"
                , "{-# NOINLINE g #-}"
                , "g :: Int -> Int"
                , "g = plain"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["D", "A", "M"]
      , fxFlags = []
      , fxExpected = Set.fromList ["A"]
      , fxRequiredFiles = []
      , fxExpectedReasons = [("A", ["UsedByUsages"])]
      , fxExpectedFailure = Nothing
      }
  , -- Case 1 limitation: with -fno-write-if-self-recomp there are no usages,
    -- so a module used only by a term (and hidden by NOINLINE) is invisible to
    -- the prediction. The oracle still needs it, so this is an expected
    -- failure until the utility has another source for used terms.
    Fixture
      { fxName = "[case 1] usages absent with -fno-write-if-self-recomp"
      , fxSources =
          [
            ( "B"
            , unlines
                [ "module B where"
                , "bval :: Int"
                , "bval = 2"
                ]
            )
          ,
            ( "M"
            , unlines
                [ "module M where"
                , "import B"
                , "{-# NOINLINE mval #-}"
                , "mval :: Int"
                , "mval = bval"
                ]
            )
          ]
      , fxFiles = []
      , fxOrder = ["B", "M"]
      , fxFlags = ["-fno-write-if-self-recomp"]
      , fxExpected = Set.fromList ["B"]
      , fxRequiredFiles = []
      , fxExpectedReasons = []
      , fxExpectedFailure = Just "mi_usages is not written, so case 1 is unavailable"
      }
  ]

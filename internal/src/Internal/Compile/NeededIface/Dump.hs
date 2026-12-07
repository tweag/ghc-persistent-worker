-- | Worker integration for "Internal.Compile.NeededIface": render the predicted
-- needed dependencies of a module into the worker's log file.
--
-- This backs the @--enable needed-iface-dump@ feature flag. Output goes through
-- 'Logger.debug', i.e. @LogDebug@ level: 'Internal.Log.logFlush' writes every
-- level to the per-request log file under @/tmp/ghc-persistent-worker/log/@ but
-- returns only @LogInfo@ lines to Buck, so the dump lands in the log files and
-- does not change what Buck sees on stderr.
--
-- Everything here is read-only. In particular the loader never calls
-- 'GHC.Iface.Load.loadInterface', which would mutate the external package state
-- ('eps_PIT', @eps_inst_env@, @eps_rule_base@, …) and perturb later requests
-- served by the same worker process.
module Internal.Compile.NeededIface.Dump
  ( dumpNeededIfaces
  , renderNeeded
  ) where

import Data.List (intercalate, sort)
import qualified Data.Map.Strict as Map
import GHC (ModuleName, ModIface, Module, moduleName)
import GHC.Unit (UnitId, moduleUnitId, unitString)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Session (targetProfile)
import GHC.Iface.Binary (CheckHiWay (IgnoreHiWay), TraceBinIFace (QuietBinIFace), readBinIface)
import GHC.Unit.Env (UnitEnv (..))
import GHC.Unit.Home.Graph (HomeUnitEnv (..), lookupHug, unitEnv_lookup_maybe)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))
import GHC.Unit.Module.ModIface (mi_module)
import Internal.Cache.Hpt (canonicalInterfacePath)
import Internal.Compile.NeededIface (
  NeededReason,
  neededFiles,
  neededMods,
  renderReason,
  )
import Language.Haskell.Syntax.Module.Name (moduleNameString)
import System.IO.Error (tryIOError)
import System.OsPath.Extra (fromOsPath)
import Types.Log (Logger (..))

-- | Predict the needed interfaces of a freshly compiled module and write them to
-- the worker log.
--
-- Failures to render are deliberately not fatal: the dump is diagnostic, and
-- must never turn a successful compilation into a failed one.
dumpNeededIfaces :: Logger -> HscEnv -> ModIface -> IO ()
dumpNeededIfaces logger hsc_env iface = do
  mods <- neededMods (loadIfaceReadOnly hsc_env) iface
  let files = neededFiles iface
  logger.debug (renderNeeded iface mods files)

-- | The text of the dump, one line per module plus one per file.
--
-- The first line carries the module and the counts, so a log file with several
-- requests stays parseable:
--
-- @
-- needed-ifaces M (3 modules, 1 file)
--   C: InstanceInScope:C
--   D: OrphanModule, RuleMentionsUsedDefinition:df
--   file A.o
-- @
renderNeeded :: ModIface -> Map.Map (UnitId, ModuleName) [NeededReason] -> [FilePath] -> String
renderNeeded root mods files =
  unlines $
    [header]
      ++ [ "  " ++ qualifier uid ++ moduleNameString name ++ ": " ++ reasonText reasons
         | ((uid, name), reasons) <- Map.toAscList mods
         ]
      ++ [ "  file " ++ f | f <- files ]
  where
    header =
      "needed-ifaces " ++ rootName
        ++ " ("
        ++ show (Map.size mods)
        ++ " modules, "
        ++ show (length files)
        ++ " files)"

    rootName = moduleNameString (moduleName (mi_module root))
    rootUnit = moduleUnitId (mi_module root)

    -- Only qualify with the unit when it is not the root's, so home modules read
    -- as plain names.
    qualifier uid
      | uid == rootUnit = ""
      | otherwise = unitString uid ++ ":"

    reasonText rs = intercalate ", " (sort (map renderReason rs))

-- | Load an interface without any side effect on the session.
--
-- Two steps, in order of cost:
--
-- 1. ask the home unit graph — every module loaded by this compilation is
--    there, with a fully populated 'ModIface';
-- 2. read the @.hi@ file from the canonical interface path, which only reads
--    from disk;
-- 3. give up, which makes the prediction report the module as needed anyway
--    (a missing interface is never a reason to omit a dependency).
--
-- Deliberately *not* consulted: the package interface table @eps_PIT@. The
-- interfaces stored there have their declaration-bearing fields replaced with
-- panics — @set_mi_insts (panic "No mi_insts in PIT")@ and siblings in
-- @GHC.Iface.Load.loadInterface@ — because the real payload lives in the
-- matching 'ModDetails'. Touching them here aborts the process with
-- @No mi_insts in PIT@, which is exactly what happened before this note was
-- written. External package modules are therefore reported as needed but not
-- traversed below their own entry.
loadIfaceReadOnly :: HscEnv -> Module -> IO (Maybe ModIface)
loadIfaceReadOnly hsc_env m =
  lookupLoaded >>= \case
    Just iface -> pure (Just iface)
    Nothing -> readFromDisk
  where
    home_graph = (hsc_unit_env hsc_env).ue_home_unit_graph

    lookupLoaded =
      fmap hm_iface <$> lookupHug home_graph (moduleUnitId m) (moduleName m)

    readFromDisk =
      case unitEnv_lookup_maybe (moduleUnitId m) home_graph of
        Nothing -> pure Nothing
        Just home ->
          case canonicalInterfacePath (homeUnitEnv_dflags home) (moduleName m) of
            Nothing -> pure Nothing
            Just path -> do
              result <-
                tryIOError $
                  readBinIface
                    (targetProfile (hsc_dflags hsc_env))
                    (hsc_NC hsc_env)
                    IgnoreHiWay
                    QuietBinIFace
                    (fromOsPath path)
              pure (either (const Nothing) Just result)

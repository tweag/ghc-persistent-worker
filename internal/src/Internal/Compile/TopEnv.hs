-- | Compiler plugin for computing @mi_top_env@ for an interface without having to run the compilation pipeline again in
-- interpreter mode.
-- Without @mi_top_env@, which comprises a module's exports and imports, we cannot run the interpreter.
module Internal.Compile.TopEnv where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified GHC
import GHC (ModIface, ModSummary (..))
import GHC.Driver.Env (HscEnv (..), hscInsertHPT, hscSetFlags, hsc_HPT)
import GHC.Driver.Main (hscParse, hscTypecheckRename)
import GHC.Driver.Plugins (Plugin (..), PluginWithArgs (..), Plugins (..), defaultPlugin)
import GHC.Tc.Types (ImportUserSpec, TcGblEnv (..))
import GHC.Types.Name.Reader (GlobalRdrEnv)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))
import GHC.Unit.Home.PackageTable (lookupHpt)
import GHC.Unit.Module.ModIface (set_mi_top_env)
import GHC.Utils.Monad (MonadIO (..))
import Internal.Compat.GHC914 (ifaceTopEnv, mkIfaceImports, mkStaticPlugin)
import Types.Target (ModuleTarget (..), TargetSpec (..))

-- | The data captured from a module's 'TcGblEnv' that is sufficient to reconstruct its top-level environment.
data CapturedTopEnv =
  CapturedTopEnv {
    rdrEnv :: GlobalRdrEnv,
    importDecls :: [ImportUserSpec]
  }

-- | A 'Plugin' that stores a module's 'GlobalRdrEnv' and import declarations in the given 'IORef' as soon as
-- typechecking completes.
captureTopEnvPlugin :: IORef (Maybe CapturedTopEnv) -> Plugin
captureTopEnvPlugin ref =
  defaultPlugin {
    typeCheckResultAction = \ _ _ tc_gbl ->
      liftIO $ atomicModifyIORef' ref \ _old ->
        (Just CapturedTopEnv {rdrEnv = tc_gbl.tcg_rdr_env, importDecls = tc_gbl.tcg_import_decls}, tc_gbl)
  }

-- | Add the top env plugin to the session's static plugins and return an 'IORef' that exfiltrates the env.
withCaptureTopEnv :: HscEnv -> IO (HscEnv, IORef (Maybe CapturedTopEnv))
withCaptureTopEnv hsc_env = do
  ref <- newIORef Nothing
  pure (hsc_env {hsc_plugins = plugins {staticPlugins = plugin ref : staticPlugins plugins}}, ref)
  where
    plugins = hsc_env.hsc_plugins

    plugin ref = mkStaticPlugin (PluginWithArgs (captureTopEnvPlugin ref) [])

-- | Set @mi_top_env@ on a 'ModIface' from a captured env.
patchTopEnv :: CapturedTopEnv -> ModIface -> ModIface
patchTopEnv CapturedTopEnv {rdrEnv, importDecls} =
  set_mi_top_env (ifaceTopEnv rdrEnv (mkIfaceImports importDecls))

-- | Run an action with an 'HscEnv' that includes a plugin for capturing a module's environment.
-- This should be used when typechecking a single module, since the plugin just overwrites its state whenever the
-- typechecker is run.
withFullTopEnv :: HscEnv -> (HscEnv -> IO HomeModInfo) -> IO HomeModInfo
withFullTopEnv hsc_env0 use = do
  (hsc_env1, ref) <- withCaptureTopEnv hsc_env0
  result <- use hsc_env1
  captured <- readIORef ref
  pure (maybe id patch captured result)
  where
    patch env hmi = hmi {hm_iface = patchTopEnv env hmi.hm_iface}

-- | Ensure a module's 'HomeModInfo' -- already present in the HPT from an earlier ordinary compile task in this
-- session, or restored from the on-disk cache (see "GhcServer.Build.Schedule"'s
-- @buildModuleCachedDepsWithSelf@/"Internal.Cache.Hpt"'s @loadCachedDep@) -- has a real @mi_top_env@, so that
-- GHCi-style evaluation ('GHC.Runtime.Eval.setContext' with an 'GHC.Runtime.Context.IIModule') can resolve its
-- top-level names.
--
-- Unlike 'compileModuleWithDepsInHpt' with a 'TargetModuleInterp' target, this never recompiles the module: it
-- runs only the frontend's parse/rename/typecheck steps ('GHC.Driver.Main.hscParse'/'hscTypecheckRename', no
-- codegen, no dependency recompilation) with 'Internal.Compile.TopEnv.withCaptureTopEnv' installed, and patches
-- the captured environment onto the existing iface -- leaving whatever bytecode/object code the 'HomeModInfo'
-- already carries untouched.
--
-- If the iface already has a real @mi_top_env@ (from an earlier call, or from an exports-only approximation
-- synthesized by 'Internal.Cache.Hpt.loadCachedDep' when loading a cached module for an interpreted session),
-- it is unconditionally recomputed and replaced, since the synthesized version lacks qualified-import and
-- instance information that only a real rename/typecheck pass provides.
--
-- Returns 'Nothing' if the target module has no entry in the HPT at all -- the caller is responsible for
-- ensuring it has been loaded first.
--
-- TODO Move to separate module, refactor and reword
ensureTopEnv :: HscEnv -> TargetSpec -> IO ModSummary -> IO (Maybe ModIface)
ensureTopEnv hsc_env target fetchSummary =
  case target of
    TargetModule (ModuleTarget m) -> go (GHC.moduleName m)
    TargetModuleInterp (ModuleTarget m) -> go (GHC.moduleName m)
    _ -> pure Nothing
  where
    go modName = do
      existing <- lookupHpt (hsc_HPT hsc_env) modName
      case existing of
        Nothing -> pure Nothing
        Just hmi -> Just <$> refresh hmi

    refresh hmi = do
      summary <- fetchSummary
      (hsc_env0, ref) <- withCaptureTopEnv hsc_env
      let hsc_env' = hscSetFlags summary.ms_hspp_opts hsc_env0
      hpm <- hscParse hsc_env' summary
      _ <- hscTypecheckRename hsc_env' summary hpm
      captured <- readIORef ref
      let iface' = maybe hmi.hm_iface (\ env -> patchTopEnv env hmi.hm_iface) captured
      hscInsertHPT hmi {hm_iface = iface'} hsc_env
      pure iface'

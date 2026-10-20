{-# LANGUAGE CPP #-}

module Internal.Compat.GHC914 where

import GHC (DynFlags, InteractiveImport (..), Located, ModIface, ModSummary, Module, ModuleGraph, ModuleName, PkgQual)
import GHC.Driver.Config (initEvalOpts)
import GHC.Driver.Env (HscEnv (..))
import GHCi.Message (EvalOpts)
import qualified GHC.Driver.Session as GHC
import GHC.Iface.Syntax (IfaceBindingX, IfaceImport (..), IfaceMaybeRhs, IfaceTopBndrInfo, ImpIfaceList (..))
import GHC.LanguageExtensions (Extension)
import GHC.Tc.Types (ImpUserList (..), ImportUserSpec (..))
import GHC.Types.Name.Reader (GlobalRdrEnv, forceGlobalRdrEnv, globalRdrEnvLocal)
import GHC.Unit.Module.Graph (NodeKey)

#if MIN_VERSION_GLASGOW_HASKELL(9,12,0,0)

import GHC.Driver.Config (EvalStep (..))

#endif

#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)

import Data.Functor ((<&>))
import GHC.Driver.Flags (OnOff (..))
import GHC.Unit.Env (UnitEnv (..))
import GHC.Unit.Module.Graph (ModuleNodeEdge, ModuleNodeInfo (..), edgeTargetKey, mgMapM, mkNormalEdge)
import GHC.Types.Name.Set (nameSetElemsStable)
import GHC.Types.Avail (sortAvails)
import GHC.Types.Name.Reader (globalRdrEnvElts, gresToAvailInfo)
import GHC.Unit.Module.ModIface (IfaceSimplifiedCore (..), IfaceTopEnv (..), set_mi_simplified_core)
import GHC.Unit.Module.WholeCoreBindings (emptyIfaceForeign)

hscModuleGraph :: HscEnv -> ModuleGraph
hscModuleGraph hsc_env = hsc_env.hsc_unit_env.ue_module_graph

hscSetModuleGraph :: ModuleGraph -> HscEnv -> HscEnv
hscSetModuleGraph ue_module_graph hsc_env = hsc_env {hsc_unit_env = hsc_env.hsc_unit_env {ue_module_graph}}

moduleNodeEdge :: NodeKey -> ModuleNodeEdge
moduleNodeEdge = mkNormalEdge

edgeTarget :: ModuleNodeEdge -> NodeKey
edgeTarget = edgeTargetKey

textualImports :: (a, PkgQual, Located ModuleName) -> (PkgQual, Located ModuleName)
textualImports (_, pkg, name) = (pkg, name)

setExtraDecls :: Maybe [IfaceBindingX IfaceMaybeRhs IfaceTopBndrInfo] -> ModIface -> ModIface
setExtraDecls new =
  set_mi_simplified_core $ new <&> \ mi_sc_extra_decls ->
    IfaceSimplifiedCore {mi_sc_foreign = emptyIfaceForeign, ..}

-- | Like 'mapMG', but monadic.
mapMGM :: (ModSummary -> IO ModSummary) -> ModuleGraph -> IO ModuleGraph
mapMGM f = mgMapM $ \mni -> case mni of
  ModuleNodeCompile ms -> ModuleNodeCompile <$> f ms
  _ -> pure mni

-- | Like @mkIfaceImports@ in 'GHC.Iface.Make', which is not exported.
mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map \case
  ImpUserSpec decl ImpUserAll -> IfaceImport decl ImpIfaceAll
  ImpUserSpec decl (ImpUserExplicit env parents) ->
    IfaceImport decl (ImpIfaceExplicit (sortAvails env) (nameSetElemsStable parents))
  ImpUserSpec decl (ImpUserEverythingBut ns) -> IfaceImport decl (ImpIfaceEverythingBut (nameSetElemsStable ns))

ifaceTopEnv :: GlobalRdrEnv -> [IfaceImport] -> IfaceTopEnv
ifaceTopEnv rdrEnv imports =
  IfaceTopEnv (sortAvails (gresToAvailInfo (globalRdrEnvElts exports))) imports
  where
    exports = forceGlobalRdrEnv (globalRdrEnvLocal rdrEnv)

impliedXFlags :: [(Extension, Bool, Extension)]
impliedXFlags =
  [compat ext dep | (ext, dep) <- GHC.impliedXFlags]
  where
    compat ext = \case
      On dep -> (ext, True, dep)
      Off dep -> (ext, False, dep)

-- | An interactive context import for a whole module.
moduleImport :: Module -> InteractiveImport
moduleImport = IIModule

#else

import Control.Monad (forM)
import GHC (moduleName)
import GHC.Unit.Module.ModIface (IfaceTopEnv (..))
import GHC.Unit.Module.Graph (ModuleGraph (..), ModuleGraphNode (..), ModuleNodeInfo (..))

#if defined(MWB)

import GHC.Unit.Module.ModIface (set_mi_extra_decls)

setExtraDecls :: Maybe [IfaceBindingX IfaceMaybeRhs IfaceTopBndrInfo] -> ModIface -> ModIface
setExtraDecls = set_mi_extra_decls

#else

import GHC (mi_extra_decls)

setExtraDecls :: Maybe [IfaceBindingX IfaceMaybeRhs IfaceTopBndrInfo] -> ModIface -> ModIface
setExtraDecls mi_extra_decls iface = iface {mi_extra_decls}

#endif

hscModuleGraph :: HscEnv -> ModuleGraph
hscModuleGraph hsc_env = hsc_env.hsc_mod_graph

hscSetModuleGraph :: ModuleGraph -> HscEnv -> HscEnv
hscSetModuleGraph hsc_mod_graph hsc_env = hsc_env {hsc_mod_graph}

moduleNodeEdge :: NodeKey -> NodeKey
moduleNodeEdge = id

edgeTarget :: NodeKey -> NodeKey
edgeTarget = id

textualImports :: (PkgQual, Located ModuleName) -> (PkgQual, Located ModuleName)
textualImports = id

mgMapM :: (ModuleNodeInfo -> IO ModuleNodeInfo) -> ModuleGraph -> IO ModuleGraph
mgMapM f mg = do
  mgns <- forM (mg_mss mg) $ \mgn -> case mgn of
      ModuleNode deps mni  -> ModuleNode deps <$> f mni
      _ -> pure mgn
  pure mg { mg_mss = mgns }

-- | Like 'mapMG', but monadic.
mapMGM :: (ModSummary -> IO ModSummary) -> ModuleGraph -> IO ModuleGraph
mapMGM f = mgMapM $ \mni -> case mni of
  ModuleNodeCompile ms -> ModuleNodeCompile <$> f ms
  _ -> pure mni

-- | Like @mkIfaceImports@ in 'GHC.Iface.Make', but forcing the environment of explicit import lists.
mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map \case
  ImpUserSpec decl ImpUserAll -> IfaceImport decl ImpIfaceAll
  ImpUserSpec decl (ImpUserExplicit env) -> IfaceImport decl (ImpIfaceExplicit (forceGlobalRdrEnv env))
  ImpUserSpec decl (ImpUserEverythingBut ns) -> IfaceImport decl (ImpIfaceEverythingBut ns)

ifaceTopEnv :: GlobalRdrEnv -> [IfaceImport] -> Maybe IfaceTopEnv
ifaceTopEnv rdrEnv imports = Just (IfaceTopEnv (forceGlobalRdrEnv (globalRdrEnvLocal rdrEnv)) imports) 

impliedXFlags :: [(Extension, Bool, Extension)]
impliedXFlags = GHC.impliedXFlags

moduleImport :: Module -> InteractiveImport
moduleImport = IIModule . moduleName

#endif

#if MIN_VERSION_GLASGOW_HASKELL(9,12,0,0)

initEvalOptsNoStep :: DynFlags -> EvalOpts
initEvalOptsNoStep dflags = initEvalOpts dflags EvalStepNone

#else

initEvalOptsNoStep :: DynFlags -> EvalOpts
initEvalOptsNoStep dflags = initEvalOpts dflags False

#endif

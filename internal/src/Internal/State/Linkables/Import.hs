{-# LANGUAGE CPP #-}

-- | Making bytecode that was provided by another process available to the linker.
module Internal.State.Linkables.Import where

import Control.Concurrent (MVar)
import Data.Map.Strict qualified as M
import GHC (Module, ModuleName)
import GHC.Driver.Env.Types (HscEnv)
import GHC.Unit (UnitId)
import Internal.State.Linkables (ByteCodeLoader, installLinkablesWith)
import Types.Compat.Gbc (HomeByteCode)
import Types.Log (Logger (..))
import Types.State (WorkerState)

#if defined(LINKABLES)

import Control.Concurrent (modifyMVar, modifyMVar_)
import GHC.Unit (moduleUnitId)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))
import GHC.Unit.Module.ModIface (mi_module)
import GHC.Unit.Types (moduleName)
import GHC.Utils.Outputable (ppr, (<+>))
import Internal.State.Linkables (insertIntoHpt, lazyLoadByteCode)

#endif

-- | Bytecode from an external source that hasn't been loaded yet, in some intermediate form that is reified when the
-- stored function is called.
-- Executors store the bytecode received from the main process here.
type ImportedBytecode = M.Map (UnitId, ModuleName) (HscEnv -> Module -> IO HomeByteCode)

#if defined(LINKABLES)

-- | Load bytecode for the given module from the imported bytecode if present, or compile it from interface Core if
-- not.
-- Imported entries are consumed on use.
loadImportedByteCode ::
  Logger ->
  MVar WorkerState ->
  MVar ImportedBytecode ->
  ByteCodeLoader
loadImportedByteCode logger stateVar importVar hsc_env hmi = do
  imported <- modifyMVar importVar \ available ->
    pure case M.lookup key available of
      Nothing -> (available, Nothing)
      Just rehydrate -> (M.delete key available, Just rehydrate)
  case imported of
    Just rehydrate -> do
      bytecode <- rehydrate hsc_env module_
      modifyMVar_ stateVar \ state -> insertIntoHpt state hmi bytecode
      logger.debugD ("Restored imported bytecode for " <+> ppr module_)
      pure (Just bytecode)
    Nothing -> lazyLoadByteCode logger stateVar hsc_env hmi
  where
    module_ = mi_module hmi.hm_iface
    key = (moduleUnitId module_, moduleName module_)

#else

loadImportedByteCode ::
  Logger ->
  MVar WorkerState ->
  MVar ImportedBytecode ->
  ByteCodeLoader
loadImportedByteCode _ _ _ _ _ = pure Nothing

#endif

-- | Install a 'Linkables' implementation for executors, which prefers imported bytecode over lazy loading.
installImportLinkables :: Logger -> MVar WorkerState -> MVar ImportedBytecode -> HscEnv -> HscEnv
installImportLinkables logger stateVar importVar =
  installLinkablesWith (loadImportedByteCode logger stateVar importVar) stateVar

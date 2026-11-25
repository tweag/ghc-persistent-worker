-- | LRU tracking and unloading of lazily-loaded bytecode (the @lazyByteCode@ feature, see 'Types.FeatureFlags').
module Internal.Cache.Bytecode where

import Data.Bifunctor (bimap)
import Data.Foldable (foldr', for_, traverse_)
import qualified Data.List as List
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.ByteCode.Types (bc_bcos)
import GHC.Data.FlatBag (sizeFlatBag)
import GHC.Driver.Env (HscEnv, hscInterp)
import GHC.Linker.Types (Linkable, linkableBCOs, linkableModule)
import GHC.Unit.Home.Graph (HomeUnitEnv (..), UnitEnvGraph (..), unitEnv_lookup_maybe)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (addHomeModInfoToHpt, lookupHpt)
import GHC.Unit.Types (Module, moduleName, moduleUnitId)
import Internal.Compat.Unload (unloadModules)
import Types.State.Make (BcoCacheEntry (..), MakeState (..))

-- | Count the number of BCOs in a 'Linkable' as a coarse proxy measure for memory usage.
-- Note: this ignores @LazyBCOs@.
linkableBcoCount :: Linkable -> Int
linkableBcoCount lnk =
  sum (fromIntegral . sizeFlatBag . bc_bcos <$> linkableBCOs lnk)

-- | Module and BCO count of a 'Linkable' if it contains bytecode.
linkableBcoUsage :: Linkable -> Maybe (Module, Int)
linkableBcoUsage lnk
  | null (linkableBCOs lnk) = Nothing
  | otherwise = Just (linkableModule lnk, linkableBcoCount lnk)

-- | Increase the access counter and update the LRU cache entries for each module that had its bytecode loaded or
-- used.
--
-- The size is 'Nothing' when the linkable isn't available (because it was already loaded and the linker only reports
-- its usage), in which case the last known size is retained.
touchBcoCache :: [(Module, Maybe Int)] -> MakeState -> MakeState
touchBcoCache usages make =
  make {
    bcoCache = foldr' touch make.bcoCache usages,
    bcoAccessCounter
  }
  where
    touch (m, size) = Map.insert m BcoCacheEntry {lastAccess = bcoAccessCounter, size = resolveSize m size}

    resolveSize m = fromMaybe (maybe 0 (.size) (Map.lookup m make.bcoCache))

    bcoAccessCounter = make.bcoAccessCounter + 1

-- | Clear the bytecode field of a module's HPT entry.
dropFromHpt :: UnitEnvGraph HomeUnitEnv -> Module -> IO ()
dropFromHpt hug target =
  for_ unitEnv \ hue -> do
    lookupHpt (homeUnitEnv_hpt hue) (moduleName target) >>= traverse_ \ hmi ->
      addHomeModInfoToHpt (clear hmi) (homeUnitEnv_hpt hue)
  where
    clear hmi = hmi {hm_linkable = hmi.hm_linkable {homeMod_bytecode = Nothing}}

    unitEnv = unitEnv_lookup_maybe (moduleUnitId target) hug

-- | Break the list of cache entries where the total size of BCOs exceeds the given number.
splitEvictions :: Int -> [(Module, BcoCacheEntry)] -> ([(Module, BcoCacheEntry)], [(Module, BcoCacheEntry)])
splitEvictions limit entries =
  bimap (fmap fst) (fmap fst) $
    break (\ (_, size) -> size >= limit) $
    zip entries $
    scanl (+) 0 [entry.size | (_, entry) <- entries]

-- | Clear the bytecode fields in the HPT for the given evicted modules and drop them from the interpreter's loader
-- state. No-ops if the evicted list is empty.
unloadEvicted :: HscEnv -> [(Module, BcoCacheEntry)] -> MakeState -> IO MakeState
unloadEvicted hsc_env evicted make
  | null evicted = pure make
  | otherwise = do
      traverse_ (dropFromHpt make.hug . fst) evicted
      unloadModules (hscInterp hsc_env) hsc_env modules
      pure make {bcoCache = Map.withoutKeys make.bcoCache (Set.fromList modules)}
  where
    modules = fst <$> evicted

-- | If the tracked total size of 'bcoCache' exceeds the given limit, unload the least recently used excess entries.
evictBcoCache :: HscEnv -> Int -> MakeState -> IO MakeState
evictBcoCache hsc_env limit make =
  unloadEvicted hsc_env evicted make
  where
    (_, evicted) = splitEvictions limit sorted

    sorted = reverse (List.sortOn ((.lastAccess) . snd) (Map.toList make.bcoCache))

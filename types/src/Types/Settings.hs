{-# LANGUAGE CPP #-}

module Types.Settings where

import Control.Monad (join)
import Control.Monad.Extra (whenMaybe)
import Data.Aeson (FromJSON, ToJSON)
import Data.Binary (Binary)
import Data.Char (isDigit)
import Data.Either.Extra (maybeToEither)
import qualified Data.Set as Set
import Data.Set (Set)
import GHC.Generics (Generic)
import Text.Read (readMaybe)
import Types.FeatureFlags (Feature (..))

data Settings =
  Settings {
    -- | Enabled features.
    features :: Set Feature,
    -- | Limit the number of BCOs that may reside in the loader state.
    --
    -- When set and 'lazyByteCode' is enabled, the least recently used entries are unloaded at the end of each compile
    -- job once the tracked total exceeds this limit. 'Nothing' disables unloading entirely.
    lazyByteCodeCacheLimit :: Maybe Int,
    -- | RTS options passed to persistent executor subprocesses spawned by the worker's eval mode.
    executorRts :: [String],
    -- | Replace the @stdout@ and @stderr@ of persistent executors with handles that attribute the output to the calls
    -- that wrote it (see 'Internal.Executor.Output'). It is read when an executor is spawned, so changing it affects
    -- executors spawned afterwards. Without it, the output goes to the real stdio of the executor process and results
    -- carry no captured output.
    executorCaptureStdio :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

settingsWithFeatures :: Set Feature -> Settings
settingsWithFeatures features =
  Settings {
    features,
    lazyByteCodeCacheLimit = Nothing,
    executorRts = defaultExecutorRts,
    executorCaptureStdio = False
  }

-- | The nursery of an executor needs to be much smaller than the compiled-in default of the worker, and it doesn't
-- benefit from all capabilities.
defaultExecutorRts :: [String]
defaultExecutorRts = ["-N2", "-A16M"]

defaultSettings :: Settings
defaultSettings =
  settingsWithFeatures [
    FeatureFixedNodesCache,
    FeatureConcurrentInitUnits,
    FeatureIncrementalBuildPlan,
    FeatureIncrModGraph
#if defined(LINKABLES)
    , FeatureLazyByteCode
#endif
#if defined(GBC)
    , FeatureGbc
    , FeatureExecutorPlans
#endif
  ]

featureOn :: Feature -> Settings -> Bool
featureOn feature Settings {features} = Set.member feature features

whenFeature ::
  Applicative m =>
  Feature ->
  Settings ->
  m (Maybe a) ->
  m (Maybe a)
whenFeature feature settings =
  fmap join . whenMaybe (featureOn feature settings)

setFeature :: Feature -> Bool -> Settings -> Settings
setFeature feature enable settings =
  settings {features = apply feature settings.features}
  where
    apply =
      if enable
      then Set.insert
      else Set.delete

toggleFlag :: Feature -> Settings -> Settings
toggleFlag feature settings =
  setFeature feature (not (featureOn feature settings)) settings

-- | Parse a @--max-bytecode@ CLI argument: a decimal number followed by an optional @k@, @M@ or @G@ suffix.

parseByteSize :: String -> Either String Int
parseByteSize s = do
  number <- maybeToEither invalid (readMaybe digits)
  factor <- parseFactor suffix
  pure (number * factor)
  where
    invalid = "Invalid --max-bytecode value: " ++ s

    parseFactor = \case
      "" -> Right 1
      "k" -> Right 1000
      "M" -> Right 1000000
      "G" -> Right 1000000000
      _ -> Left ("Invalid --max-bytecode suffix (expected k, M or G): " ++ suffix)

    (digits, suffix) = span isDigit s

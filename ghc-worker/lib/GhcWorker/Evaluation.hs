module GhcWorker.Evaluation where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Int (Int32)
import Data.Maybe (isNothing)
import Types.Args (Args (..))
import Types.Env (Env (..))
import Types.Evaluation.Module (ModuleEvaluation (..))
import Types.Log (Logger (..))
import Types.Target (TargetSpec (..))

-- | Ensure that the CLI args @--module@, @--unit@ and @--expression@ were specified.
validateEvaluationArgs ::
  Env ->
  IO (Either (Int32, Maybe TargetSpec) ModuleEvaluation)
validateEvaluationArgs env =
  result <$> checkTarget <*> checkExpr
  where
    result (Just target) (Just expression) =
      Right ModuleEvaluation {args = env.args, target, expression}
    result target _ =
      Left (1, targetFallback target)

    checkTarget = do
      when (isNothing env.args.moduleTarget) do
        env.log.fatal "worker: No module specified for evaluation"
      pure env.args.moduleTarget

    checkExpr = do
      when (isNothing env.args.expression) do
        env.log.fatal "worker: No expression specified for evaluation"
      pure env.args.expression

    targetFallback modTarget =
      noTarget <|> (TargetModule <$> modTarget)

    noTarget = TargetUnknown <$> env.args.evalTargetName

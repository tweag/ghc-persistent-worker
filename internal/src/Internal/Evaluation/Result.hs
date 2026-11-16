module Internal.Evaluation.Result where

import Data.Functor ((<&>))
import Data.List (find)
import Data.Text (Text, pack)
import GHC (HscEnv)
import GHC.Builtin.Types (boolTy, charTy, doubleTy, floatTy, intTy, integerTy, mkBoxedTupleTy, stringTy)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.Type (Type)
import GHC.Driver.Env (hscInterp)
import GHC.Runtime.Interpreter (wormhole)
import GHC.Tc.Utils.TcType (tcSplitIOType_maybe)
import GHCi.Message (EvalResult (..), EvalStatus_ (..), fromSerializableException)
import GHCi.RemoteTypes (ForeignHValue, HValueRef)
import Text.Read (readMaybe)
import Unsafe.Coerce (unsafeCoerce)

-- | How an execution result of @IO (Int, Int)@ is interpreted, to accomodate the approach used in the Buck rules.
data TupleMode =
  -- | The pair is @(total, failed)@, and the evaluation fails if @failed /= 0@.
  TupleFailureCount
  |
  -- | No special treatment.
  TuplePlain
  deriving stock (Eq, Show)

-- | Classifies a module's @main@ result type.
-- For 'IO a', where @a@ is a stringly or numeric type, the result is propagated to the events stream, for clients to
-- display or process.
data ResultSort =
  ResultIgnore
  |
  -- | @main :: IO String@
  ResultString
  |
  -- | @main :: Show a => IO a@ for a stringly/numeric @a@
  ResultShowable
  |
  -- | @IO (Int, Int)@
  -- Shown like 'ResultShowable', and additionally interpreted as @(total, failed)@ if the caller asks for it with
  -- 'TupleFailureCount'.
  ResultCounts
  deriving stock (Eq, Show)

-- | Inspect the result type of the main function for an evaluation task.
--
-- If it has the type @IO a@, try to classify it as one of the variants of 'MainResultSort'.
classifyResult :: Type -> ResultSort
classifyResult ty =
  maybe ResultIgnore snd do
    (_ioTyCon, resTy) <- tcSplitIOType_maybe ty
    find (eqType resTy . fst) resultSorts
  where
    resultSorts =
      [
        (stringTy, ResultString),
        (mkBoxedTupleTy [intTy, intTy], ResultCounts)
      ]
      ++
      [(showable, ResultShowable) | showable <- [intTy, integerTy, doubleTy, floatTy, charTy, boolTy]]

-- | How an expression is run and its result handled, determined once from the 'MainResultSort'.
data ResultAdapter =
  ResultAdapter {
    -- | A statement that binds the expression's result to @result@.
    -- The interpreter unconditionally prints results to stdout unless they're bound.
    -- If the result is to be processed further, the bound value is a 'String'.
    statement :: String,
    -- | 'Nothing' if the result is to be ignored, otherwise decides whether the result string counts as a success.
    predicate :: Maybe (String -> Bool)
  }

-- | If the user enabled 'TupleFailureCount', parse the shown @(Int, Int)@ and treat its second element as the number of
-- failures.
countsSucceeded :: TupleMode -> String -> Bool
countsSucceeded = \case
  TupleFailureCount -> maybe False (\ (_total, failed) -> failed == 0) . readMaybe @(Int, Int)
  TuplePlain -> const True

-- | Choose the statement and the success criterion for an expression.
resultAdapter :: TupleMode -> String -> ResultSort -> ResultAdapter
resultAdapter mode expression = \case
  ResultIgnore -> ResultAdapter {statement = bound, predicate = Nothing}
  ResultString -> ResultAdapter {statement = bound, predicate = Just (const True)}
  ResultShowable -> ResultAdapter {statement = shown, predicate = Just (const True)}
  ResultCounts -> ResultAdapter {statement = shown, predicate = Just (countsSucceeded mode)}
  where
    bound = "result <- (" ++ expression ++ ")"

    shown = "result <- Prelude.fmap Prelude.show (" ++ expression ++ ")"

-- | Interpret the outcome of a statement that is expected to bind exactly one value.
--
-- Breakpoints can't occur since we neither single-step nor enable break-on-exception.
bindingResult :: EvalStatus_ [ForeignHValue] [HValueRef] -> Either Text ForeignHValue
bindingResult = \case
  EvalComplete _ (EvalSuccess [fhv]) -> Right fhv
  EvalComplete _ (EvalSuccess fhvs) ->
    Left ("Expected the statement to bind one value, but it bound " <> pack (show (length fhvs)))
  EvalComplete _ (EvalException e) -> Left (pack (show (fromSerializableException e)))
  EvalBreak {} -> Left "Evaluation stopped at an unexpected breakpoint"

checkExpressionResult ::
  HscEnv ->
  ForeignHValue ->
  Maybe (String -> Bool) ->
  IO (Bool, Maybe String)
checkExpressionResult hsc_env result = \case
  Nothing ->
    pure (True, Nothing)
  Just predicate ->
    reifyResult <&> \ value -> (predicate value, Just value)
  where
    reifyResult =
      unsafeCoerce <$> wormhole (hscInterp hsc_env) result

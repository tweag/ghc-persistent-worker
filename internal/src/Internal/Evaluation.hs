{-# LANGUAGE CPP #-}
-- TODO is this needed?
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
-- | Core logic for bytecode evaluation.
module Internal.Evaluation where

import Control.Concurrent (withMVar)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, mapExceptT, runExceptT, throwE, withExceptT)
import Data.Functor ((<&>))
import Data.Text (Text, pack)
import GHC (Ghc, getSession, getSessionDynFlags, moduleNameString, setInteractiveDynFlags, setSession)
import GHC.Driver.DynFlags (wopt_unset)
import GHC.Driver.Env (
  hscInterp,
  hscSetActiveUnitId,
  hscUpdateFlags,
  hsc_home_unit,
  mkInteractiveHscEnv,
  runInteractiveHsc,
  )
import GHC.Driver.Env.Types (HscEnv (..))
import GHC.Driver.Flags (WarningFlag (Opt_WarnUnusedLocalBinds))
import GHC.Driver.Main (hscParseStmtWithLocation, hscParsedStmt)
import GHC.Hs.Extension (GhcPs)
import GHC.Hs.ImpExp (simpleImportDecl)
import GHC.Runtime.Context (InteractiveImport (..))
import GHC.Runtime.Eval (exprType, setContext)
import GHC.Runtime.Interpreter (EvalExpr (..), evalStmt)
import GHC.Tc.Module (TcRnExprMode (..))
import GHC.Types.PkgQual (PkgQual (..))
import GHC.Unit (homeUnitId, moduleUnitId)
import GHC.Unit.Finder (findImportedModule)
import GHC.Unit.Finder.Types (FindResult (..))
import GHC.Unit.Types (moduleName)
import GHCi.RemoteTypes (ForeignHValue)
import Internal.Cache.Hpt (loadHomeUnit)
import Internal.Compat.GHC914 (hscSetModuleGraph, initEvalOptsNoStep, moduleImport)
import Internal.Evaluation.Result (
  ResultAdapter (..),
  ResultSort,
  TupleMode,
  bindingResult,
  checkExpressionResult,
  classifyResult,
  resultAdapter,
  )
import Internal.Log (logTimed)
import Language.Haskell.Syntax.Expr (GhciLStmt)
import Language.Haskell.Syntax.ImpExp (ImportDecl (..), ImportDeclQualifiedStyle (..))
import Language.Haskell.Syntax.Module.Name (ModuleName (..), mkModuleName)
import System.OsPath (OsPath)
import Types.Env (Env (..))
import Types.State (WorkerState (..))
import Types.State.Make (EModuleGraph (..), MakeState (..))
import Types.Target (ModuleTarget (..))

-- | Load a target's home unit into the current session, activate its unit id, and refresh interactive
-- 'DynFlags' so subsequent evaluation runs against the freshly loaded state.
setupEvaluationSession :: Env -> ModuleTarget -> OsPath -> Ghc HscEnv
setupEvaluationSession env target homeUnit = do
  hsc_env0 <- getSession
  dflags0 <- getSessionDynFlags
  hsc_env2 <- liftIO $ withMVar env.state \ state -> do
    (_, hsc_env1) <- loadHomeUnit env.log dflags0 (moduleUnitId target.module_) (state, hsc_env0) homeUnit
    pure (hscSetModuleGraph state.make.moduleGraphState.moduleGraph hsc_env1)
  let hsc_env3 = hscSetActiveUnitId (moduleUnitId target.module_) hsc_env2
  setSession hsc_env3
  dflags <- getSessionDynFlags
  setInteractiveDynFlags dflags
  pure hsc_env3


-- | The Finder's possible failure reasons.
data ModuleLookupError =
  ModuleNotFound
  |
  ModulePackageNotFound
  |
  ModuleAmbiguous

renderModuleLookupError :: ModuleName -> ModuleLookupError -> Text
renderModuleLookupError modName err =
  reason err <> pack (moduleNameString modName)
  where
    reason = \case
      ModuleNotFound -> "Module not found: "
      ModulePackageNotFound -> "Package not found for module "
      ModuleAmbiguous -> "Multiple candidate modules found for "

-- | Verify that a module is present in the finder for the given package qualifier.
validateTargetModule :: HscEnv -> ModuleName -> PkgQual -> ExceptT ModuleLookupError IO ()
validateTargetModule hsc_env modname pkgqual =
  ExceptT $ findImportedModule hsc_env modname pkgqual <&> \case
    Found _ _ -> Right ()
    NoPackage _ -> Left ModulePackageNotFound
    FoundMultiple _ -> Left ModuleAmbiguous
    NotFound {} -> Left ModuleNotFound

-- | Evaluate a single parsed statement as bytecode.
--
-- Turn off -fwarn-unused-local-binds when running a statement, to hide warnings about the implicit bindings
-- introduced by the statement's own desugaring.
evaluateParsedStatement :: HscEnv -> GhciLStmt GhcPs -> ExceptT Text IO ForeignHValue
evaluateParsedStatement hsc_env0 statement =
  liftIO (hscParsedStmt hsc_env1 statement) >>= \case
    Nothing -> throwE "The statement has nothing to run"
    Just (_ids, hval, _fix_env) ->
      except . bindingResult =<< liftIO (eval hval)
  where
    eval hval = evalStmt (hscInterp hsc_env0) eval_opts (EvalThis hval)

    eval_opts = initEvalOptsNoStep hsc_env1.hsc_dflags

    hsc_env1 = hscUpdateFlags (flip wopt_unset Opt_WarnUnusedLocalBinds) (mkInteractiveHscEnv hsc_env0)

-- | Run a statement that binds exactly one value in the current interactive context, and return that value.
parseAndEvaluateStatement :: HscEnv -> String -> ExceptT Text IO ForeignHValue
parseAndEvaluateStatement hsc_env input =
  maybe emptyInput (evaluateParsedStatement hsc_env) =<< liftIO parse
  where
    parse = runInteractiveHsc hsc_env (hscParseStmtWithLocation "<test expression>" 1 input)

    emptyInput = throwE "The input contains no statement"

evaluateBoundExpression :: ResultSort -> TupleMode -> HscEnv -> String -> ExceptT Text IO (Bool, Maybe String)
evaluateBoundExpression resultSort mode hsc_env expression = do
  value <- parseAndEvaluateStatement hsc_env path.statement
  liftIO (checkExpressionResult hsc_env value path.predicate)
  where
    path = resultAdapter mode expression resultSort

-- | A qualified import of "Prelude" for the interpreter.
qualifiedPrelude :: InteractiveImport
qualifiedPrelude =
  IIDecl (simpleImportDecl (mkModuleName "Prelude")) {ideclQualified = QualifiedPre}

-- | Interpret an expression in the context of the target module.
--
-- Return whether evaluation succeeded and, if possible, the return value of the expression.
--
-- The 'HscEnv' used for evaluation is fetched after the interactive context was set, since it carries the context.
evaluateExpression :: TupleMode -> ModuleTarget -> String -> ExceptT Text Ghc (Bool, Maybe String)
evaluateExpression mode target expression = do
  lift (setContext [moduleImport target.module_, qualifiedPrelude])
  resultSort <- lift (classifyResult <$> exprType TM_Inst expression)
  hsc_env <- lift getSession
  mapExceptT liftIO (evaluateBoundExpression resultSort mode hsc_env expression)

-- | Set up an evaluation session for the given target, ensure that its module exists, and run the given action in this
-- GHC session.
withTargetModule :: Env -> OsPath -> ModuleTarget -> (HscEnv -> ExceptT Text Ghc a) -> ExceptT Text Ghc a
withTargetModule env homeUnit target use = do
  hsc_env <- lift (setupEvaluationSession env target homeUnit)
  withExceptT lookupFailed (mapExceptT liftIO (validateTargetModule hsc_env modname (pkgqual hsc_env)))
  use hsc_env
  where
    lookupFailed = renderModuleLookupError modname

    pkgqual hsc_env = ThisPkg (homeUnitId (hsc_home_unit hsc_env))

    modname = moduleName target.module_

-- | Evaluate an expression in the context of the target module.
evaluate :: Env -> OsPath -> ModuleTarget -> TupleMode -> String -> Ghc (Either Text (Bool, Maybe String))
evaluate env homeUnit target mode expression =
  logTimed env.log "evaluate" do
    runExceptT $ withTargetModule env homeUnit target \ _ ->
      evaluateExpression mode target expression

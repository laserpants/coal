{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData #-}

{- |
Module: Coal.Compiler.Pipeline
Description: Main compiler pipeline orchestrating all compilation phases

This module defines the central compiler pipeline that coordinates all
compilation phases from source files to executable binaries. The pipeline
consists of six sequential phases: parsing, preflight, type checking,
translation, lowering, and linking. It also provides error formatting
utilities for presenting compilation errors to users.
-}
module Coal.Compiler.Pipeline (
  pipeline,
  compile,
  compileWithCFiles,
  prettyError,
) where

import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build.Envelope (BuildEnvelope (..))
import Coal.Compiler.Config (CompilerConfig (..))
import Coal.Compiler.Environment (emptyCompilerEnvironment)
import Coal.Compiler.Error (errorLocation)
import Coal.Compiler.Metadata (Metadata (..))
import Coal.Compiler.Pass (Pass (..), liftPass, mapPass, (>->))
import qualified Coal.Compiler.Pass.Counts as Counts
import Coal.Compiler.Pass.PhaseLowering.KernelCodegen (passKernelCodegen)
import Coal.Compiler.Pass.PhaseLowering.KernelTranslate (kernelTranslateModule)
import Coal.Compiler.Pass.PhaseLowering.Linking (passLinking)
import Coal.Compiler.Pass.PhaseParsing (phaseParsing)
import Coal.Compiler.Pass.PhasePreflight (phasePreflight)
import Coal.Compiler.Pass.PhaseTranslation (phaseTranslation)
import Coal.Compiler.Pass.PhaseTypeChecking (phaseTypeChecking)
import Coal.Compiler.Stack
import Coal.Compiler.State
import Coal.Compiler.TypeInference.Errors (prettyErrorMessage)
import Coal.Language (IndexedType, Kind (..))
import Coal.Language.Module.Path (principalPath)
import Coal.Language.Type (Type (TVariable))
import Coal.Pretty (CoalPretty (..))
import Coal.TypeSystem.Constraint.Generation.Stack
import Coal.TypeSystem.Kind.Error (KindError (..))
import Coal.TypeSystem.Substitution (normalizeTypeIndexes)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.State (gets)
import Data.IORef (modifyIORef', newIORef)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Extras (forM_)
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.Text (renderStrict)
import System.IO (hPutStr, stderr)
import Text.Megaparsec (errorBundlePretty)
import TextShow (showt)

import Coal.Compiler.Progress (ProgressRef, writeStatus, writeStatusSimpleUnsafe)
import Coal.Compiler.Terminal (TerminalCapabilities (..), sanitizeForTerminal)

pipeline :: (MonadIO m) => Pass Metadata m [FilePath] ()
pipeline =
  timed "Parsing" phaseParsing
    >-> timed "Preflight" phasePreflight
    >-> phaseMainPasses (phaseTypeChecking >-> phaseTranslation >-> kernelTranslateModule)
    >-> timed "Kernel codegen" passKernelCodegen
    >-> timed "Linking" passLinking

timed :: (MonadIO m) => String -> Pass Metadata m i o -> Pass Metadata m i o
timed label p =
  Pass
    { runPass = \i -> do
        config <- gets compilerConfig
        t0 <- liftIO getCurrentTime
        result <- runPass p i
        t1 <- liftIO getCurrentTime
        let secs = realToFrac (diffUTCTime t1 t0) :: Double
            msg =
              if configShowTiming config
                then label <> "... " <> show secs <> "s"
                else label <> "..."
        liftIO $ writeStatusSimpleUnsafe config msg
        pure result
    }

pipelineWithProgress :: (MonadIO m) => TerminalCapabilities -> ProgressRef -> Pass Metadata m [FilePath] ()
pipelineWithProgress caps ref =
  timedWeighted caps ref "Parsing" Counts.weightParsing phaseParsing
    >-> Pass{runPass = updateTotal ref}
    >-> timedWeighted caps ref "Preflight" Counts.weightPreflight phasePreflight
    >-> perModulePasses caps ref phaseTypeChecking phaseTranslation kernelTranslateModule
    >-> timedWeighted caps ref "Kernel codegen" Counts.weightKernelCodegen passKernelCodegen
    >-> timedWeighted caps ref "Linking" Counts.weightLinking passLinking

timedWeighted :: (MonadIO m) => TerminalCapabilities -> ProgressRef -> String -> Int -> Pass Metadata m i o -> Pass Metadata m i o
timedWeighted caps ref label weight p =
  Pass
    { runPass = \i -> do
        config <- gets compilerConfig
        t0 <- liftIO getCurrentTime
        result <- runPass p i
        t1 <- liftIO getCurrentTime
        let secs = realToFrac (diffUTCTime t1 t0) :: Double
            msg =
              if configShowTiming config
                then label <> "... " <> show secs <> "s"
                else label <> "..."
        liftIO $ do
          modifyIORef' ref (\(done, total) -> (done + weight, total))
          writeStatus config caps ref msg
        pure result
    }

perModulePasses :: (MonadIO m) => TerminalCapabilities -> ProgressRef -> Pass Metadata m i o -> Pass Metadata m o p -> Pass Metadata m p q -> Pass Metadata m [BuildEnvelope i] [BuildEnvelope q]
perModulePasses caps ref p1 p2 p3 =
  Pass
    { runPass = traverse runOne
    }
 where
  sourceStage =
    liftPass
      ( timedWeightedPerModule caps ref "Type checking" Counts.weightTypeChecking p1
          >-> timedWeightedPerModule caps ref "Translation" Counts.weightTranslation p2
          >-> timedWeightedPerModule caps ref "Kernel translate" Counts.weightKernelTranslate p3
      )
  cachedStage = liftPass (p1 >-> p2 >-> p3)
  runOne env = case env of
    BSource _ -> runPass sourceStage env
    BCached _ -> runPass cachedStage env

timedWeightedPerModule :: (MonadIO m) => TerminalCapabilities -> ProgressRef -> String -> Int -> Pass Metadata m i o -> Pass Metadata m i o
timedWeightedPerModule caps ref label weight p =
  Pass
    { runPass = \i -> do
        config <- gets compilerConfig
        t0 <- liftIO getCurrentTime
        result <- runPass p i
        t1 <- liftIO getCurrentTime
        let secs = realToFrac (diffUTCTime t1 t0) :: Double
            msg =
              if configShowTiming config
                then label <> "... " <> show secs <> "s"
                else label <> "..."
        liftIO $ do
          modifyIORef' ref (\(done, total) -> (done + weight, total))
          writeStatus config caps ref msg
        pure result
    }

updateTotal :: (MonadIO m) => ProgressRef -> [BuildEnvelope a] -> CompilerT Metadata m [BuildEnvelope a]
updateTotal ref envelopes = do
  let numSource = length [() | BSource _ <- envelopes]
      moduleWeight = Counts.weightTypeChecking + Counts.weightTranslation + Counts.weightKernelTranslate
      globalWeight = Counts.weightParsing + Counts.weightPreflight + Counts.weightKernelCodegen + Counts.weightLinking
      total = globalWeight + numSource * moduleWeight
  -- Reset both counters: parsing is already done, so done = parsing weight.
  liftIO $ modifyIORef' ref (\(_, _) -> (Counts.weightParsing, total))
  pure envelopes

phaseMainPasses :: (MonadIO m) => Pass a m i o -> Pass a m [BuildEnvelope i] [BuildEnvelope o]
phaseMainPasses = mapPass . liftPass

compileWithCFiles :: TerminalCapabilities -> CompilerConfig -> [FilePath] -> [FilePath] -> IO (Either CompilerFailureMode ())
compileWithCFiles caps config files cFiles = do
  ref <- newIORef (0, 0)
  let go = runCompilerT emptyCompilerEnvironment $ do
        setConfigC config{configCFiles = configCFiles config <> cFiles}
        runPass (pipelineWithProgress caps ref) files
  (e, CompilerState{compilerSources}, es) <- go
  let errs = nub es
  forM_ errs $
    \err -> do
      case errorLocation err of
        Just (ErrorLocation name _) ->
          putStrLn ("\nIn module '" <> Text.unpack name <> "':\n")
        Nothing ->
          pure ()
      Text.putStrLn (sanitizeForTerminal caps $ prettyError compilerSources err)
  case e of
    Left failure -> do
      -- Not every aborted build records a diagnostic (for example a `Main`
      -- module without a `main` function), so fall back to a readable summary
      -- rather than failing silently.
      when (null errs) $
        Text.putStrLn (sanitizeForTerminal caps $ "Compilation failed: " <> prettyFailureMode failure <> ".")
      pure (Left failure)
    Right{} -> do
      writeStatus config caps ref ("Executable written to: " <> configExecutableName config)
      hPutStr stderr "\n"
      pure (Right ())

compile :: TerminalCapabilities -> CompilerConfig -> [FilePath] -> IO (Either CompilerFailureMode ())
compile caps config files = compileWithCFiles caps config files []

{- | Human-readable description of an aborted compilation. Used only when a pass
failed without recording a diagnostic, so that a failed build is never
completely silent.
-}
prettyFailureMode :: CompilerFailureMode -> Text
prettyFailureMode =
  \case
    ParserFailure -> "the input could not be parsed"
    PreflightFailure -> "a preflight check failed"
    NoSuchIdentifier -> "a name could not be resolved"
    MissingMainEntryPoint -> "no entry point (a `main` function) was found"
    TraitError -> "a trait instance could not be resolved"
    PatternAnomaly -> "a pattern match could not be compiled"
    TypeError -> "type checking failed"
    CallCycleError -> "the definition graph contains a cycle"
    TraitAnnotationError -> "a trait annotation is missing or invalid"
    CompilerError -> "an internal compilation step failed"

prettyRule :: InferenceRule Kind a -> Text
prettyRule =
  \case
    RuleAnnotation _ t1 _ ->
      "Type annotation doesn't match inferred type: " <> prettyType u1
     where
      u1 = normalizeTypeIndexes t1
    RuleLetImplicit _ _ t1 t2 ->
      "Cannot unify " <> prettyType u1 <> " with " <> prettyType u2 <> "."
     where
      u1 = normalizeTypeIndexes t1
      u2 = normalizeTypeIndexes t2
    RuleTypeConstraint _ name t1 s ->
      "Cannot unify the type of `" <> name <> "`\n\n  " <> prettyType s <> "\n\nwith type\n\n  " <> prettyType u1
     where
      u1 = normalizeTypeIndexes t1
    RuleTuple _ t1 t2 ->
      "Cannot unify tuple type " <> prettyType u1 <> " with " <> prettyType u2 <> "."
     where
      u1 = normalizeTypeIndexes t1
      u2 = normalizeTypeIndexes t2
    RuleListLiteral _ _ ->
      "List elements must all have the same type."
    RuleRecordEquality _ t1 t2 ->
      "Expected a record of the form " <> prettyType u1 <> ", but got " <> prettyType u2 <> "."
     where
      u1 = normalizeTypeIndexes t1
      u2 = normalizeTypeIndexes t2
    RuleRecordUpdate _ t1 t2 ->
      "Record update type " <> prettyType u1 <> " doesn't match expected type " <> prettyType u2 <> "."
     where
      u1 = normalizeTypeIndexes t1
      u2 = normalizeTypeIndexes t2
    RuleAssumption _ t1 t2 ->
      "Cannot unify " <> prettyType u1 <> " with " <> prettyType u2 <> "."
     where
      u1 = normalizeTypeIndexes t1
      u2 = normalizeTypeIndexes t2
    RuleOrConstraint _ t1 t2 ->
      "Or-pattern left-hand side type " <> prettyType u1 <> " doesn't match right-hand side type " <> prettyType u2
     where
      u1 = normalizeTypeIndexes t1
      u2 = normalizeTypeIndexes t2
    RuleApplication _ t1 ts ->
      "Cannot apply function of type " <> prettyType (normalizeTypeIndexes t1) <> " to arguments of types " <> Text.intercalate ", " ((prettyType . normalizeTypeIndexes) <$> ts)
    RuleIfCondition _ t1 ->
      "Condition must have type `bool`, but got type " <> prettyType (normalizeTypeIndexes t1)
    RuleIfBranches _ t1 t2 ->
      "If-branches must have the same type, but got " <> prettyType (normalizeTypeIndexes t1) <> " and " <> prettyType (normalizeTypeIndexes t2)
    RuleLetBindingPattern _ t1 t2 ->
      "Let-binding pattern type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match expression type " <> prettyType (normalizeTypeIndexes t2)
    RuleMatchClauseGuard _ ->
      "Match clause guard must have type `bool`."
    RuleMatchClauseExpressions _ ->
      "All match clause expressions must have the same type."
    RuleListConstructor _ t1 s ->
      "List constructor type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match expected type " <> prettyType s
    RuleMatchClausePatterns _ ->
      "All match clause patterns must have the same type."
    RuleOperator _ ->
      "Operator application type error."
    RuleTopLevelFunction _ ->
      "Top-level function type error."
    RuleTopLevelConstant _ ->
      "Top-level constant type error."
    RuleAsConstraint _ ->
      "Type constraint in 'as' pattern doesn't match."
    RuleFoldType _ ->
      "Fold expression type error."
    RuleDataConstructor _ name t1 s ->
      "Data constructor `" <> name <> "` type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match expected type " <> prettyType s
    RuleSelectEquality _ t1 t2 ->
      "Record select type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match expected type " <> prettyType (normalizeTypeIndexes t2)
    RuleRecordField _ name t1 ->
      "Record field `" <> name <> "` type error: " <> prettyType (normalizeTypeIndexes t1)
    RuleCodataEquality _ t1 t2 ->
      "Expected a codata value of the form " <> prettyType (normalizeTypeIndexes t1) <> ", but got " <> prettyType (normalizeTypeIndexes t2) <> "."
    RuleCodataField _ name t1 ->
      "Codata field `" <> name <> "` type error: " <> prettyType (normalizeTypeIndexes t1)
    RuleCodataSelect _ t1 t2 ->
      "Codata select type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match expected type " <> prettyType (normalizeTypeIndexes t2)
    RuleRecordLacks _ name t1 ->
      "Record lacks field `" <> name <> "`: " <> prettyType (normalizeTypeIndexes t1)
    RuleTailRow _ t1 t2 ->
      "Row tail type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match " <> prettyType (normalizeTypeIndexes t2)
    RuleTraitInstance _ t1 s ->
      "Trait instance type " <> prettyType (normalizeTypeIndexes t1) <> " doesn't match expected type " <> prettyType s
    RuleAssumptionExplicit _ name t1 s ->
      "Use of '"
        <> name
        <> "' here has type "
        <> prettyType u1
        <> ", but its definition has type "
        <> prettyType s
     where
      u1 = normalizeTypeIndexes t1

prettyType :: (CoalPretty t) => t -> Text
prettyType p = "`" <> prettyTypeRaw p <> "`"

{- | Like 'prettyType', but without the surrounding code-span backticks. Used by
messages that place the rendered type inside their own delimiters.
-}
prettyTypeRaw :: (CoalPretty t) => t -> Text
prettyTypeRaw = renderStrict . layoutPretty defaultLayoutOptions . prettyCoal

prettyConstraintsGenError :: ConstraintsGenError a -> Text
prettyConstraintsGenError =
  \case
    EIllFormedTypeAnnotation (EAnnotationNonDistinctParameter _ name) ->
      "Type annotation is too general: error in the parameter '" <> name <> "'."
    EIllFormedTypeAnnotation (EAnnotationKindMismatch _) ->
      "Type annotation has a kind mismatch."
    EIllFormedTypeAnnotation (EAnnotationConstructor _ name) ->
      "Type constructor '" <> name <> "' is not in scope."
    EIllFormedTypeAnnotation (EAnnotationMonomorphicType _ name t) ->
      "Type parameter '" <> name <> "' resolves to concrete type " <> prettyType (normalizeTypeIndexes t) <> " instead of being polymorphic."
    EFoldPatternInRegularMatch _ ->
      "Fold patterns are not supported in regular match expression clauses. Perhaps you intended to use a 'fold'?"
    ENoCodataField _ name ->
      "Codata field '" <> name <> "' is not in scope."
    EMixedCodataFields _ ->
      "Codata literal mixes fields from more than one codata type."
    ENoDataConstructor _ name ->
      "Data constructor '" <> name <> "' not in scope."
    EDataConstructorArityMismatch _ name expected actual ->
      "Data constructor '" <> name <> "' expects " <> Text.pack (show expected) <> " arguments, but got " <> Text.pack (show actual) <> "."

-- | Render a kind the way the surface syntax spells types.
prettyKind :: Kind -> Text
prettyKind =
  \case
    KType ->
      "type"
    KRow ->
      "row"
    KTrait ->
      "trait"
    KArrow k1 k2 ->
      "(" <> prettyKind k1 <> " -> " <> prettyKind k2 <> ")"
    KVariable n ->
      "k" <> Text.pack (show n)

prettyKindInferenceError :: KindError -> Text
prettyKindInferenceError =
  \case
    ENoTypeConstructor name ->
      "No type constructor '" <> name <> "' in scope."
    ENoTrait name ->
      "No trait '" <> name <> "' in scope."
    ECannotUnifyKinds k1 k2 ->
      "Cannot unify kind `" <> prettyKind k1 <> "` with `" <> prettyKind k2 <> "`."
    EInfiniteKind ->
      "Infinite kind"

prettyError :: Environment Text -> CompilerError Metadata -> Text
prettyError env =
  \case
    ParserError file err ->
      "In file \"" <> Text.pack file <> "\":\n\n" <> Text.pack (errorBundlePretty err)
    BadModuleName file path ->
      "The module name '" <> path <> "' doesn't match the file name '" <> Text.pack file <> "'."
    BadFilename _ err ->
      Text.pack err
    AmbiguousModuleImport _ name providers ->
      "The import '"
        <> name
        <> "' is ambiguous: a module with this name is provided by multiple dependencies as "
        <> Text.intercalate ", " ((\p -> "'" <> p <> "'") <$> providers)
        <> ". Import the intended module by its qualified name, or add a local module named '"
        <> name
        <> "' to shadow the package modules."
    NoModuleMain missing ->
      "No entry point module '" <> missing <> "'"
    MissingMainFunction funcName erl ->
      errorMessage
        [ "No entry point function '" <> funcName <> "' was found."
        , "Define a function named '" <> funcName <> "' in the entry point module."
        ]
        env
        erl
    ModuleCycle names ->
      "Module imports form a cycle: " <> showt names
    MisplacedImportStatement erl -> do
      errorMessage ["Misplaced import statement"] env erl
    ModuleNotFound name erl ->
      errorMessage ["No such module: " <> name] env erl
    SolverError rule erl ->
      errorMessage ["Type error: " <> prettyRule rule] env erl
    NameNotInScope name erl ->
      errorMessage ["Name not in scope: '" <> name <> "'"] env erl
    ConstraintsError e erl ->
      errorMessage ["Type error: " <> prettyConstraintsGenError e] env erl
    NonExhaustivePatterns erl ->
      errorMessage ["Non-exhaustive patterns"] env erl
    FoldPatternInRegularMatch erl ->
      errorMessage ["Fold pattern cannot appear in regular match expression"] env erl
    FoldPatternOutsideConstructor erl ->
      errorMessage ["Fold pattern cannot appear outside constructor"] env erl
    Shadowing name erl ->
      errorMessage ["Name shadowing: '" <> name <> "'"] env erl
    MissingInstance trait erl ->
      errorMessage ["Missing trait instance " <> prettyType trait] env erl
    TraitDictionaryMismatch name actual expected erl ->
      errorMessage
        [ "Cannot determine the trait dictionaries required by `" <> name <> "`."
        , "It is used at type `"
            <> prettyType actual
            <> "`, which does not match its own type `"
            <> prettyType expected
            <> "`."
        , "This usually means that a trait instance does not implement the trait at the type it is declared for."
        ]
        env
        erl
    NameAlreadyDefined name erl ->
      errorMessage ["Name already defined: '" <> name <> "'"] env erl
    DuplicateTypeName name kind erl ->
      errorMessage ["'" <> name <> "' is already in scope as a " <> kind] env erl
    ConflictingImports name path erl ->
      errorMessage ["'" <> name <> "' conflicts with an earlier import from '" <> principalPath path <> "'"] env erl
    ConflictingParameter name erl ->
      errorMessage ["Conflicting parameter name: '" <> name <> "'"] env erl
    TypeAliasCycle name erl ->
      errorMessage ["Cyclic definition in type alias: '" <> name <> "'"] env erl
    ImportNotInModule name path erl ->
      errorMessage ["The module '" <> principalPath path <> "' doesn't export '" <> name <> "'."] env erl
    ExportNotInModule name _ erl ->
      errorMessage ["A definition '" <> name <> "' doesn't exist in this module."] env erl
    MissingType name path erl ->
      errorMessage ["The module '" <> principalPath path <> "' doesn't export a type '" <> name <> "'."] env erl
    NoDataConstructorForType ctor name _ erl ->
      errorMessage ["No constructor '" <> ctor <> "' for type '" <> name <> "' in scope"] env erl
    TraitNotInScope trait erl ->
      errorMessage ["No trait '" <> trait <> "' in scope"] env erl
    UnboundTypeVariable var typeName params erl ->
      errorMessage
        [ "Type variable '" <> var <> "' is not bound in the definition of '" <> typeName <> "'"
        , "  Declared parameters: " <> Text.intercalate ", " params
        ]
        env
        erl
    TypeArgumentCountMismatch name expected actual erl ->
      errorMessage
        [ "The type alias '"
            <> name
            <> "' takes "
            <> showt expected
            <> " type argument(s), but is applied to "
            <> showt actual
            <> "."
        ]
        env
        erl
    MissingTraitDefinition name trait erl ->
      errorMessage ["A definition for '" <> name <> "' is missing from the instance for trait '" <> trait <> "'"] env erl
    UnexpectedTraitDefinition name trait erl ->
      errorMessage ["The trait '" <> trait <> "' doesn't have a method '" <> name <> "'"] env erl
    MissingRequiredInstance name t erl ->
      errorMessage ["Missing required instance for trait '" <> name <> "<" <> prettyTypeRaw t <> ">'"] env erl
    KindError err erl ->
      errorMessage ["Kind error: " <> prettyKindInferenceError err] env erl
    OrPatternVariableMismatch _ _ erl ->
      errorMessage ["Sub-patterns must bind the same variable in or-patterns"] env erl
    CallCycle cycles erl ->
      errorMessage ((\cs -> "Explicit recursion detected: " <> Text.intercalate " → " cs) <$> cycles) env erl
    MissingTraitAnnotation name traits erl ->
      errorMessage
        [ "Missing trait annotation for '" <> name <> "'"
        , "Required traits: " <> Text.intercalate ", " (prettyType <$> traits)
        , "When type parameters are explicitly annotated, all required trait constraints must be included in the annotation."
        ]
        env
        erl
    TupleTooLarge actual limit erl ->
      errorMessage
        [ "Tuple has " <> showt actual <> " elements, but tuples are limited to at most " <> showt limit <> " elements."
        ]
        env
        erl
    NamedFoldNotAllowed erl ->
      errorMessage ["Named fold pattern inside expression fold."] env erl
    InvalidMainFunctionType name t erl ->
      errorMessage
        ( [ "The entry point function '"
              <> name
              <> "' has type '"
              <> prettyType t
              <> "', but it must be an IO action."
          ]
            <> entryPointAdvice t
        )
        env
        erl

{- | Advice appended to an 'InvalidMainFunctionType' message.

A concrete non-@IO@ type can simply be wrapped in an action, but an unresolved
type variable needs different advice: nothing determined what the action is, so
the fix is to say so explicitly. In practice a variable here comes either from a
bare numeric literal (its type is a trait-constrained conversion that the
surrounding context never pins down) or from a definition caught in a call
cycle, which leaves the type unresolved too.
-}
entryPointAdvice :: IndexedType -> [Text]
entryPointAdvice = \case
  TVariable _ ->
    [ "Nothing determined the entry point's type, so it does not say which action to run."
    , "Return an action explicitly, e.g. `return(5 : int32)`, or annotate the entry point, e.g. `fun main() : IO<int32> = ...`."
    , "A bare numeric literal leaves the type undetermined this way; a call cycle does too."
    ]
  _ ->
    [ "The value inside the IO action becomes the process exit status, so it should be `unit` (exit status 0) or `int32`."
    , "Wrap the result in an IO action, e.g. `return(())` or `return(0 : int32)`."
    ]

errorMessage :: [Text] -> Environment Text -> ErrorLocation Metadata -> Text
errorMessage msgs env (ErrorLocation path loc) =
  maybe
    -- If source not found, return a basic error message
    (Text.unlines $ ("Internal compiler error: source file not found for module '" <> path <> "'") : msgs)
    (prettyErrorMessage (("\n• " <>) <$> msgs) loc)
    (Environment.lookup path env)

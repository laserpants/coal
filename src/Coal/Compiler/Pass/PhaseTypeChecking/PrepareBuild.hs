{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild
Description: Build environment population before type inference

This module implements a compiler pass that populates the Build environment by
collecting and cataloging all definitions from a Coal module. It serves as the
foundation for type inference and later compilation stages.

The pass operates in several strictly ordered steps:

1. **Type constructor collection**: Gather all type definitions and their kinds
2. **Export expansion**: Resolve wildcard exports (Type(*) -> Type(A, B, C))
3. **Data constructor collection**: Gather data constructors with their schemes
4. **Trait collection**: Register trait definitions
5. **Trait interface collection**: Register trait member signatures
6. **Instance collection**: Register trait implementations
7. **Builtin instance insertion**: Add compiler-provided instances
7b. **Stdlib instance import**: Import instances from all stdlib modules (always globally available)
8. **Import collection**: Process imports from other modules
9. **Placeholder collection**: Register function/let names for type inference
10. **Qualified name resolution**: Build mapping of local to qualified names

The ordering is critical: export expansion depends on type constructors, data
constructors depend on both the type constructors and the expanded export list
(so the export list gates constructor visibility), instances depend on traits,
and imports depend on all prior definitions being registered in the imported
modules.

Monad stack:
  @ReaderT (ExportList a) (StateT (Build a) (CompilerT a m))@

The Reader provides export context (what names should be exported), the State
accumulates the Build structure, and CompilerT provides access to other modules
and error reporting.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild (
  passPrepareBuild,
  prepareBuild,
) where

import qualified Coal.Common.Environment as Environment
import Coal.Common.FreeVars (freeIn, notConstructor)
import Coal.Common.Label (Label, labelName)
import Coal.Compiler.Build
import qualified Coal.Compiler.Build as Build
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Builtin.Instances (builtinInstances)
import Coal.Compiler.Builtin.Modules (builtinModulesPaths)
import Coal.Compiler.Journal (listenErrors)
import Coal.Compiler.Metadata (Metadata (..))
import Coal.Compiler.Pass (Pass (..))
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Builtins (insertBuiltins)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Imports
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Instances
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Members
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Placeholders
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Traits (
  collectTraits,
  collectTraitsInterface,
 )
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Utils (importedBuild)
import Coal.Compiler.Stack
import Coal.Language
import Coal.Language.Module.Path (Path (..), principalPath)
import Control.Monad (foldM_, unless)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (ReaderT, local, runReaderT)
import Control.Monad.State (StateT, execStateT, get, modify)
import Control.Monad.Trans (lift)
import Control.Monad.Writer (Writer, execWriter, tell)
import Data.Data (Data)
import Data.Generics.Uniplate.Data (transformM)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Tuple.Extra (uncurry3)
import Extras (Name, forM_, traverse_, (<.>))
import Extras.Control.Monad (concatForM)

passPrepareBuild :: (MonadIO m) => Pass Metadata m (Module Metadata Kind ()) (Module Metadata Kind ())
passPrepareBuild = Pass{runPass = passImpl}

passImpl :: (MonadIO m) => Module Metadata Kind () -> CompilerT Metadata m (Module Metadata Kind ())
passImpl m = do
  (_, errors) <- listenErrors (prepareBuild m)
  unless (null errors) (throwError PreflightFailure)
  return m

prepareBuild :: (Monad m, Monoid a, Data a) => Module a Kind () -> CompilerT a m ()
prepareBuild Module{..} =
  updateCurrentBuildC $
    \build ->
      execStateT
        (runReaderT (prepareDefinitions moduleDefinitions) moduleExportList)
        build
          { buildPath = modulePath
          }

prepareDefinitions :: (Monad m, Monoid a, Data a) => [Definition a Kind ()] -> PrepareM a m ()
prepareDefinitions defs = do
  -- Step 0: Builtin type and data constructors (List, Zero, Succ)
  insertBuiltins

  -- Step 1: Collect type constructors
  -- Must happen first because data constructors reference their parent type
  -- Track import sources to detect conflicts (same name from different modules)
  foldM_ collectTypeConstructors Map.empty defs

  -- Step 2: Expand wildcard exports
  -- Converts wildcard exports (Type(*) -> Type(A, B, C)) to explicit member
  -- lists. Must happen after type constructors are registered (Step 1) and
  -- before data constructors are collected (Step 3), so that the export list
  -- actually gates which constructors are exported.
  exports <- expandExports (traitInterfaces defs)

  local (const exports) $ do
    -- Step 3: Collect data constructors
    -- Depends on type constructors being registered (Step 1); honours the
    -- expanded export list produced by Step 2
    traverse_ collectDataConstructors defs

    traverse_ collectFolds defs

    -- Step 4: Collect trait definitions
    -- Must happen before trait interfaces and instances
    traverse_ collectTraits defs

    -- Step 5: Collect trait interface members
    -- Depends on traits being registered (Step 4)
    traverse_ collectTraitsInterface defs

    -- Step 6: Collect trait instances
    -- Depends on traits being defined (Step 4)
    traverse_ collectInstances defs

    -- Step 7: Insert compiler built-in instances
    -- Standard instances provided by the compiler (e.g., Show for primitives)
    forM_ builtinInstances (modify . uncurry3 insertBuildInstance)

    -- Step 7b: Import all instances from stdlib modules (always globally available).
    -- This mirrors how builtinInstances are always in scope: stdlib module instances
    -- (e.g. Comparable<List<a>>, Comparable<Option<a>>) do not require an explicit
    -- import of the module that defines them.
    -- `importedBuild` returns emptyBuild for modules not yet compiled (safe for
    -- stdlib modules compiling themselves).
    -- Instance member name schemes are copied alongside the instances
    -- (mirroring the explicit import handling in step 8): dictionary insertion
    -- resolves member implementations through the compiler name store
    -- (collectTraits in InsertDictionaries), which is only populated in the
    -- module that defines the instance. Without these entries, members of a
    -- context-carrying instance (e.g. Comparable<Option<a>> with (Comparable<a>))
    -- lose their context dictionaries when a dictionary is built from a module
    -- that does not explicitly import the defining module. Qualified-name
    -- generation stays correct: generateQualifiedInstanceNames only qualifies
    -- names present in the defining module's export set, and instanceMemberQNames
    -- attributes entries to instanceEntryModule.
    forM_ ((Path . pure) <$> builtinModulesPaths) $ \path -> do
      Build{buildInstances, buildNames} <- lift $ lift $ importedBuild path
      forM_ (Environment.toList buildInstances) $
        \(traitName, instanceMap) ->
          forM_ (Map.toList instanceMap) $
            \(t, InstanceEntry{..}) -> do
              insertInstance traitName t InstanceEntry{..}
              forM_ (Map.keys instanceEntryTypeSchemes) $ \member -> do
                let instanceName = instanceLabel (Trait traitName instanceEntryType) member
                forM_ (Environment.lookupWithDefault mempty instanceName buildNames) $
                  \case
                    info@(NName n s) -> do
                      insertNameEntry info
                      _ <- lift $ lift $ insertNameC n s
                      pure ()
                    _ ->
                      pure ()

    -- Step 8: Collect imports from other modules
    -- Depends on all prior phases completing in the imported modules
    traverse_ collectImports defs

    -- Step 9: Collect function/let placeholders
    -- Creates entries for definitions that will be type-checked later
    traverse_ collectPlaceholders defs

  build@Build{buildInstances, buildPath} <- get
  qualifiedNames <- traverse (qualifiedImports build) defs
  -- Generate qualified name mappings for all stdlib module instances (complement
  -- to step 7b). Without this, the code generator resolves instance member names
  -- against the current module (e.g. Main.Comparable$List<a>$(==)) instead of
  -- the source module (e.g. List.Comparable$List<a>$(==)), causing linker errors.
  stdlibInstanceQNames <- concatForM ((Path . pure) <$> builtinModulesPaths) $ \path -> do
    Build
      { buildNames = importNames
      , buildInstances = importInstances
      , buildExportedNames = buildExportedNames'
      } <-
      lift $ lift $ importedBuild path
    generateQualifiedInstanceNames path importNames buildExportedNames' (Environment.toList importInstances)
  -- Generate qualified name mappings for instance members by their defining
  -- module. Instances are imported globally (step 8) regardless of which names
  -- the importing module lists, so an instance can reach a module through a
  -- transitive dependency without any of its own import statements covering it.
  -- Without this mapping, qualifyName falls back to prefixing the member name
  -- with the *current* module (e.g. Main.pretty__$impl_Pretty(...)), while the
  -- symbol is defined in the module that declared the instance, causing an
  -- undefined reference at link time. Instances defined by the current module
  -- itself are skipped: their member references already resolve through the
  -- qualifyName fallback to the local definition, and adding them to
  -- buildQualifiedNames would make the code generator emit a duplicate
  -- declaration for a function the module also defines. These mappings take
  -- precedence over the import-scoped ones below, whose fallback attributes
  -- transitively imported instances to the intermediate (importing) module
  -- rather than the definer.
  let instanceMemberQNames =
        [ (instanceName, principalPath module_ <.> instanceName)
        | (traitName, instanceMap) <- Environment.toList buildInstances
        , (_, InstanceEntry{..}) <- Map.toList instanceMap
        , member <- Map.keys instanceEntryTypeSchemes
        , let instanceName = instanceLabel (Trait traitName instanceEntryType) member
        , let module_ = instanceEntryModule
        , module_ /= buildPath
        ]
  modify (setQualifiedNames (Environment.fromList (instanceMemberQNames <> stdlibInstanceQNames <> concat qualifiedNames)))

collectFolds :: (Monad m, Data a) => Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectFolds =
  \case
    DFold _ name FoldDefinition{foldDefinitionClauses} -> do
      insertFold name
      modify (Build.insertBuildFoldExprDeps name (foldExprDeps foldDefinitionClauses))
      modify (Build.insertBuildFoldPatternDeps name (foldPatternDeps foldDefinitionClauses))
    _ ->
      pure ()

{- | Compute the expression-level dependencies of a fold's clauses.

Only the 'choiceExpression' bodies (and guards) of each clause contribute;
references in the pattern (plain variables as well as @-patterns / fold
patterns) are deliberately excluded. This is what lets the call-cycle checker
later distinguish valid structural recursion (through patterns, bounded by
destructuration) from invalid unbounded recursion through the fold's body.
-}
foldExprDeps :: forall a t. (Data a, Data t, Ord t) => NonEmpty (Clause a Kind t) -> Set Name
foldExprDeps clauses = foldMap (foldMap choiceNames . clauseChoices) clauses
 where
  choiceNames :: Choice Expression a Kind t -> Set Name
  choiceNames choice =
    let freeVars :: Set (Label t)
        freeVars = Set.filter notConstructor (freeIn (choiceExpression choice))
     in Set.fromList (labelName <$> Set.toList freeVars)

{- | Compute the @-pattern (structural recursion) dependencies of a fold's clauses.

Only the clause /patterns/ contribute: a 'PNamedFold' pattern (a fold name
applied in a guarded constructor position, e.g. @encode_array@) contributes a
reference to the named fold, marking a structural recursion call. A bare
'PAtVariable' pattern merely binds the subterm (no call is generated for it),
so it contributes nothing. Expression bodies contribute nothing here either
(see 'foldExprDeps').

Together with 'foldExprDeps' this gives the call-cycle checker a typed call
graph: references in this map are structural recursion calls, references in
'foldExprDeps' are ordinary calls.
-}
foldPatternDeps :: forall a. (Data a) => NonEmpty (Clause a Kind ()) -> Set Name
foldPatternDeps clauses = Set.fromList (foldMap patternDeps clauses)
 where
  patternDeps :: Clause a Kind () -> [Name]
  patternDeps clause = execWriter (transformM go (clausePattern clause))

  go :: Pattern a Kind () -> Writer [Name] (Pattern a Kind ())
  go =
    \case
      p@(PNamedFold _ target _) -> do
        tell [target]
        pure p
      p ->
        pure p

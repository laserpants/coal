{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.KindIndexing

The kind indexing pass is the entry point to the type checking phase.
It transforms a module from having no kind annotations to having proper
kind annotations on all type parameters, which is a prerequisite for
subsequent type inference.

This pass performs three main tasks:

1. Kind indexing: Converts the module to kind-indexed form via 'toKindIndexed',
   assigning proper 'Kind' annotations to type parameters throughout the AST.

2. Environment setup: Initializes the typing environment by clearing previous
   state and inserting builtin functions into the name store.

3. Build preparation: Collects type aliases and their metadata from the module
   and its imports, preparing the Build structure for later compilation phases.

The pass operates on 'Module Metadata () ()' (no kind or type information)
and produces 'Module Metadata Kind ()' (with kind annotations but no types yet).
-}
module Coal.Compiler.Pass.PhaseTypeChecking.KindIndexing (passKindIndexing) where

import qualified Coal.Common.Environment as Environment
import Coal.Common.Supply (supplied)
import Coal.Compiler.Build (Build (..), emptyBuild, insertHash, setBuildConfigHash)
import qualified Coal.Compiler.Build as Build
import Coal.Compiler.Build.NameEntry (AliasEntry (..), NameEntry (NTypeAlias))
import Coal.Compiler.Builtin.Definitions (builtinFunctions)
import Coal.Compiler.Builtin.Functions (machineType)
import Coal.Compiler.Builtin.Names (builtinNames)
import Coal.Compiler.Config (configHash)
import Coal.Compiler.Error (CompilerError (..), ErrorLocation (..))
import Coal.Compiler.Journal (tellErrors)
import Coal.Compiler.Metadata (Metadata (..))
import Coal.Compiler.Pass (Pass (..))
import Coal.Compiler.Pass.PhaseTypeChecking.TypeVariables (collectTypeVarNames)
import Coal.Compiler.Stack (
  CompilerFailureMode (..),
  CompilerT,
  clearAssumptionsC,
  clearNameStoreC,
  insertBuildC,
  insertNameC,
  setCurrentModuleC,
  updateCurrentBuildPureC,
 )
import Coal.Compiler.State
import Coal.Language (
  Kind (..),
  Parameter (..),
  Type (..),
  TypeIndex (..),
  constructors,
  forall2,
  (~>),
 )
import Coal.Language.Definition (AliasDefinition (..), Definition (..))
import Coal.Language.Module (ExportList (..), Module (..))
import Coal.Language.Module.Export (includesName)
import Coal.Language.Module.Import (Import (..))
import Coal.Language.Module.Path (Path (..), principalPath)
import Coal.Language.Type.Kind.Indexed (ToKindIndexed (..))
import Control.Monad (foldM_, unless, when)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.State (StateT, execStateT, get, gets, modify)
import Control.Monad.Trans (lift)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Extras (Name, foldM, forM, forM_)

{- | The kind indexing compiler pass.

Transforms a module from 'Module Metadata () ()' to 'Module Metadata Kind ()',
annotating all type parameters with their kinds and preparing the build
environment for subsequent type checking passes.

This is the first pass in the type phase pipeline and must complete successfully
before any type inference can occur.
-}
passKindIndexing :: (MonadIO m) => Pass Metadata m (Module Metadata () ()) (Module Metadata Kind ())
passKindIndexing = Pass{runPass = passImpl}

passImpl :: (MonadIO m) => Module Metadata () () -> CompilerT Metadata m (Module Metadata Kind ())
passImpl m = do
  setCurrentModuleC m
  kindIndexing m

{- This function:

1. Clears previous assumptions and name stores to ensure a clean state
2. Inserts builtin functions into the name environment
3. Transforms the module to kind-indexed form via 'toKindIndexed'
4. Prepares build aliases by collecting type alias information
5. Inserts a hash of the source code for change detection

The resulting module has all type parameters annotated with their kinds.
-}
kindIndexing :: (MonadIO m) => Module Metadata () () -> CompilerT Metadata m (Module Metadata Kind ())
kindIndexing m = do
  indexedM <- do
    clearAssumptionsC
    clearNameStoreC
    setCurrentModuleC m
    forM_ builtinFunctions (uncurry insertNameC)

    special <- supplied (TVariable . (TypeIndex KType))
    -- This type is special since it involves an existentially quantified
    -- type 's', which we need to instantiate using a fresh type index.
    --
    -- machine : s -> (i -> s -> s) -> (s -> o) -> Machine<i, o>
    --
    _ <- insertNameC "machine$_machine" $ forall2 (\t1 t2 -> special ~> (t1 ~> special ~> special) ~> (special ~> t2) ~> machineType t1 t2)

    toKindIndexed m

  prepareBuildAliases indexedM
  insertBuildHash
  return indexedM

prepareBuildAliases :: (Monad m, Monoid a) => Module a Kind () -> CompilerT a m ()
prepareBuildAliases Module{..} = do
  build <-
    execStateT
      (runReaderT (prepareDefinitions moduleDefinitions) moduleExportList)
      emptyBuild
        { buildPath = modulePath
        }
  insertBuildC build

insertBuildHash :: (Monad m) => CompilerT a m ()
insertBuildHash = do
  CompilerState{..} <- get
  case Environment.lookup (principalPath compilerCurrentPath) compilerSources of
    Nothing ->
      pure ()
    Just source -> do
      let cfgHash = configHash compilerConfig
      updateCurrentBuildPureC (insertHash source . setBuildConfigHash cfgHash)

prepareDefinitions :: (Monad m, Monoid a) => [Definition a Kind ()] -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
prepareDefinitions = foldM_ collectTypeAliases Map.empty

insertExportedName :: (Monad m) => Name -> ReaderT (ExportList a) (StateT (Build a) m) ()
insertExportedName name
  | name `elem` builtinNames =
      pure ()
  | otherwise = do
      exportList <- ask
      when (isExported name exportList) insertName
 where
  insertName = modify (Build.insertBuildExportedName name)

  isExported :: Name -> ExportList a -> Bool
  isExported _ ExportAll = True
  isExported n (Exports exports) = exports `includesName` n

insertNameEntry :: (Monad m) => NameEntry -> ReaderT (ExportList a) (StateT (Build a) m) ()
insertNameEntry entry = modify (Build.insertBuildNameEntry entry)

insertAlias :: (Monad m) => Name -> AliasEntry a -> ReaderT (ExportList a) (StateT (Build a) m) ()
insertAlias name entry = modify (Build.insertBuildAlias name entry)

collectTypeAliases :: (Monad m, Monoid a) => Map.Map Name Path -> Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) (Map.Map Name Path)
collectTypeAliases importSources = \case
  DTypeAlias loc name AliasDefinition{..} -> do
    build <- get
    if Environment.contains name (buildAliases build)
      || Environment.contains name (buildTypeConstructors build)
      || Environment.contains name (buildTraits build)
      then lift $ lift $ do
        currentPath <- gets compilerCurrentPath
        let existingKind
              | Environment.contains name (buildAliases build) = "type alias"
              | Environment.contains name (buildTraits build) = "trait"
              | otherwise = "type"
        tellErrors [DuplicateTypeName name existingKind (ErrorLocation (principalPath currentPath) loc)]
        throwError PreflightFailure
      else do
        -- Check for unbound type variables in the alias definition
        let declaredParams = Set.fromList (parameterName <$> aliasDefinitionParameters)
        let usedVars = collectTypeVarNames aliasDefinitionType
        let unboundVars = usedVars Set.\\ declaredParams
        unless (Set.null unboundVars) $ do
          forM_ (Set.toList unboundVars) $ \var -> do
            lift $ lift $ do
              currentPath <- gets compilerCurrentPath
              tellErrors
                [ UnboundTypeVariable
                    var
                    name
                    (parameterName <$> aliasDefinitionParameters)
                    (ErrorLocation (principalPath currentPath) loc)
                ]
              throwError PreflightFailure
        insertNameEntry (NTypeAlias name)
        insertExportedName name
        insertAlias name entry
    return importSources
   where
    entry =
      AliasEntry
        { aliasEntryMetadata = loc
        , aliasEntryName = name
        , aliasEntryParams = aliasDefinitionParameters
        , aliasEntryType = aliasDefinitionType
        }
  -- Skip built-in imports as they are handled separately
  DImport _ (Path ["Builtin$"]) _ ->
    return importSources
  DImport _ path imports -> do
    Build{buildExportedNames = exportedNames} <- lift $ lift $ importedBuild path
    foldM (checkAndImportType path exportedNames) importSources imports
  DNamespaceImport _ _ ->
    return importSources
  _ ->
    return importSources
 where
  checkAndImportType path exportedNames sources import' =
    case import' of
      TypeImport loc name _
        | name `Set.member` exportedNames -> do
            -- Check if already imported from a different module
            case Map.lookup name sources of
              Just existingPath
                | existingPath /= path -> do
                    lift $ lift $ do
                      currentPath <- gets compilerCurrentPath
                      tellErrors [ConflictingImports name existingPath (ErrorLocation (principalPath currentPath) loc)]
                      throwError PreflightFailure
              _ -> do
                build <- lift $ lift $ importedBuild path
                _ <- insertTypeName build loc name
                -- Track this import
                return (Map.insert name path sources)
        | otherwise ->
            -- Type not found in exported names; silently skip
            -- (error reporting happens in later phases)
            return sources
      -- Non-type imports (value imports, etc.) are handled in other passes
      _ ->
        return sources

insertTypeName :: (Monad m) => Build a -> a -> Name -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) Bool
insertTypeName Build{..} loc name =
  or <$> forM (Environment.lookupWithDefault [] name buildNames) go
 where
  go =
    \case
      NTypeAlias{} ->
        case Environment.lookup name buildAliases of
          Nothing -> do
            -- Invariant violation: name is in buildNames but not in buildAliases
            -- This should not happen; indicates a compiler bug
            throwError CompilerError
          Just
            AliasEntry
              { aliasEntryMetadata
              , aliasEntryName
              , aliasEntryParams
              , aliasEntryType
              } -> do
              insertAlias name AliasEntry{..}
              -- Recursively insert constructors used in the alias type
              forM_ (constructors aliasEntryType) (insertTypeName Build{..} loc)
              return True
      _ ->
        return False

importedBuild :: (Monad m, Monoid a) => Path -> CompilerT a m (Build a)
importedBuild path = do
  env <- gets compilerModules
  case Environment.lookup (principalPath path) env of
    Nothing -> do
      -- This should never happen if preflight validation passed correctly.
      -- However, handle gracefully instead of crashing with 'error'.
      tellErrors [ModuleNotFound (principalPath path) (ErrorLocation (principalPath path) mempty)]
      throwError CompilerError
    Just build ->
      return build

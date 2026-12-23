{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Members
Description: Data constructor and fold collection

Implements Steps 3 and folds of the PrepareBuild pass:

3. **Data constructor collection**: Gathers data constructors with their schemes,
   honouring the expanded export list.
Folds: Registers fold names and records their expression-level and @-pattern
(structural recursion) dependencies.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Members (
  collectDataConstructors,
) where

import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Error
import Coal.Compiler.Journal (tellErrors)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Utils (importedBuild)
import Coal.Compiler.Stack (CompilerT, insertNameC)
import Coal.Compiler.State (CompilerState (compilerCurrentPath))
import Coal.Language
import Coal.Language.Module.Import (Import (..))
import Coal.Language.Module.Path (Path (..), principalPath)
import Control.Monad (unless, when)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.Reader (ReaderT)
import Control.Monad.State (StateT, get, gets)
import Control.Monad.Trans (lift)
import qualified Data.Set as Set
import Extras (Name, for, forM_)

collectDataConstructors :: (Monad m) => Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectDataConstructors =
  \case
    DType loc typeName TypeDefinition{..} ->
      forM_ typeDefinitionConstructors $
        \ctor -> do
          -- Check for duplicate data constructor names
          build <- get
          if Environment.contains (constructorName ctor) (buildDataConstructors build)
            then lift $ lift $ do
              currentPath <- gets compilerCurrentPath
              tellErrors [DuplicateTypeName (constructorName ctor) "data constructor" (ErrorLocation (principalPath currentPath) loc)]
              throwError PreflightFailure
            else do
              entry <- dataConstructorEntry loc ctorSet ctor
              case entry of
                DataConstructorEntry
                  { dataConstructorEntryConstructor = DataConstructor{..}
                  } -> do
                    insertNameEntry (NName constructorName constructorScheme)
                    insertExportedMember typeName constructorName
                    insertDataConstructor constructorName entry
                    lift $ lift $ insertNameC constructorName constructorScheme
     where
      ctorSet = Set.fromList (for typeDefinitionConstructors constructorName)
    DCotype _ name CotypeDefinition{..} -> do
      -- The user-visible members of a cotype are its fields. Export them here
      -- (the export list has already been expanded by 'expandExports') so that
      -- an importer's member list can select individual fields.
      forM_ cotypeDefinitionFields $ \CodataField{..} ->
        insertExportedMember name fieldName

    -- Special case: Builtin$ module handling (see collectTypeConstructors)
    DImport _ (Path ["Builtin$"]) _ -> do
      pure ()
    DImport loc path imports -> do
      Build
        { buildExportedNames = importedExportedNames
        , buildExportedMembers = importedExportedMembers
        , buildTypeConstructors = importedTypeConstructors
        , buildDataConstructors = importedDataConstructors
        , buildCodataFields = importedCodataFields
        } <-
        lift $ lift $ importedBuild path
      forM_ imports $
        \case
          TypeImport _ name ctors
            | name `elem` importedExportedNames ->
                case Environment.lookup name importedTypeConstructors of
                  Nothing ->
                    pure ()
                  Just typeEntry@TypeConstructorEntry{..}
                    | isCotype typeEntry -> do
                        -- A cotype is imported unconditionally together with its
                        -- hidden single constructor (an implementation detail that
                        -- lowering and codegen require), plus the exported fields
                        -- selected by the member list.
                        forM_ typeConstructorEntryDataConstructors $ \ctor ->
                          case Environment.lookup ctor importedDataConstructors of
                            Nothing ->
                              lift $ lift $ do
                                currentPath <- gets compilerCurrentPath
                                tellErrors [NoDataConstructorForType ctor name path (ErrorLocation (principalPath currentPath) loc)]
                            Just ctorEntry@DataConstructorEntry{dataConstructorEntryMetaData, dataConstructorEntryConstructor = DataConstructor{..}} -> do
                              Build{buildDataConstructors = currentDataConstructors} <- get
                              unless (Environment.contains ctor currentDataConstructors) $ do
                                insertDataConstructor ctor ctorEntry
                                lift $ lift $ insertNewName constructorName dataConstructorEntryMetaData constructorScheme
                        forM_ (requestedConstructors ctors typeConstructorEntryMembers) $ \field ->
                          forM_ (Environment.lookup field importedCodataFields) $ \fieldEntry ->
                            when (field `Set.member` importedExportedMembers) $ do
                              Build{buildCodataFields = currentFields} <- get
                              unless (Environment.contains field currentFields) $
                                insertCodataField field fieldEntry
                        -- Explicitly requesting a field the exporting module does
                        -- not export is an error; a wildcard import silently takes
                        -- whatever is exported.
                        forM_ (unexportedConstructors ctors typeConstructorEntryMembers importedExportedMembers) $ \field ->
                          lift $ lift $ do
                            currentPath <- gets compilerCurrentPath
                            tellErrors [ImportNotInModule field path (ErrorLocation (principalPath currentPath) loc)]
                    | otherwise -> do
                        forM_ (requestedConstructors ctors typeConstructorEntryDataConstructors) $
                          \ctor ->
                            case Environment.lookup ctor importedDataConstructors of
                              Nothing ->
                                lift $ lift $ do
                                  currentPath <- gets compilerCurrentPath
                                  tellErrors [NoDataConstructorForType ctor name path (ErrorLocation (principalPath currentPath) loc)]
                              Just entry@DataConstructorEntry{dataConstructorEntryMetaData, dataConstructorEntryConstructor = DataConstructor{..}} ->
                                -- Only constructors the exporting module exports are
                                -- brought into scope.
                                when (ctor `Set.member` importedExportedMembers) $ do
                                  -- Check if already inserted (happens with duplicate imports from same module)
                                  Build{buildDataConstructors = currentDataConstructors} <- get
                                  let alreadyExists = Environment.contains ctor currentDataConstructors
                                  unless alreadyExists $ do
                                    insertDataConstructor ctor entry
                                    lift $ lift $ insertNewName constructorName dataConstructorEntryMetaData constructorScheme
                        -- Explicitly requesting a constructor the exporting module does
                        -- not export is an error; a wildcard import silently takes
                        -- whatever is exported.
                        forM_ (unexportedConstructors ctors typeConstructorEntryDataConstructors importedExportedMembers) $
                          \ctor ->
                            lift $ lift $ do
                              currentPath <- gets compilerCurrentPath
                              tellErrors [ImportNotInModule ctor path (ErrorLocation (principalPath currentPath) loc)]
            | otherwise -> do
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors [ImportNotInModule name path (ErrorLocation (principalPath currentPath) loc)]
          _ ->
            pure ()
    -- Namespace imports are handled in collectImports and qualifiedImports
    DNamespaceImport _ _ ->
      pure ()
    _ ->
      pure ()

insertNewName :: (Monad m) => Name -> a -> IndexedScheme -> CompilerT a m ()
insertNewName name loc s = do
  r <- insertNameC name s
  unless r $ do
    currentPath <- gets compilerCurrentPath
    tellErrors [NameAlreadyDefined name (ErrorLocation (principalPath currentPath) loc)]
    throwError PreflightFailure

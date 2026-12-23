{-# LANGUAGE FlexibleContexts #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
Description: Monad stack and shared state operations for PrepareBuild

Defines the 'PrepareM' monad alias used throughout the PrepareBuild pass and
the shared 'insert*' helpers that mutate the Build state within that monad.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad (
  PrepareM,
  insertNameEntry,
  insertDataConstructor,
  insertTypeConstructor,
  insertCodataField,
  insertFold,
  insertTrait,
  insertInstance,
  insertExportedName,
  insertExportedMember,
) where

import Coal.Common.Name (Name)
import Coal.Compiler.Build (Build)
import qualified Coal.Compiler.Build as Build
import Coal.Compiler.Build.NameEntry (CodataFieldEntry, DataConstructorEntry, InstanceEntry, NameEntry, TraitEntry, TypeConstructorEntry)
import Coal.Compiler.Builtin.Names (builtinNames)
import Coal.Compiler.Stack (CompilerT)
import Coal.Language (IndexedType)
import Coal.Language.Module (ExportList (..))
import Coal.Language.Module.Export (includesMember, includesName)
import Control.Monad.Reader (ReaderT, ask)
import Control.Monad.State (StateT, modify)

{- | Monad stack used by all PrepareBuild sub-modules:
  Reader provides export context; State accumulates the Build structure;
  CompilerT provides access to other modules and error reporting.
-}
type PrepareM a m = ReaderT (ExportList a) (StateT (Build a) (CompilerT a m))

insertNameEntry :: (Monad m) => NameEntry -> PrepareM a m ()
insertNameEntry entry = modify (Build.insertBuildNameEntry entry)

insertDataConstructor :: (Monad m) => Name -> DataConstructorEntry a -> PrepareM a m ()
insertDataConstructor name entry = modify (Build.insertBuildDataConstructor name entry)

insertTypeConstructor :: (Monad m) => Name -> TypeConstructorEntry a -> PrepareM a m ()
insertTypeConstructor name entry = modify (Build.insertBuildTypeConstructor name entry)

insertCodataField :: (Monad m) => Name -> CodataFieldEntry a -> PrepareM a m ()
insertCodataField name entry = modify (Build.insertBuildCodataField name entry)

insertFold :: (Monad m) => Name -> PrepareM a m ()
insertFold name = modify (Build.insertBuildFold name)

insertTrait :: (Monad m) => Name -> TraitEntry a -> PrepareM a m ()
insertTrait name entry = modify (Build.insertBuildTrait name entry)

insertInstance :: (Monad m) => Name -> IndexedType -> InstanceEntry a -> PrepareM a m ()
insertInstance name t entry = modify (Build.insertBuildInstance name t entry)

insertExportedName :: (Monad m) => Name -> PrepareM a m ()
insertExportedName name
  | name `elem` builtinNames =
      pure ()
  | otherwise = do
      exportList <- ask
      case exportList of
        ExportAll ->
          insertName
        Exports exports
          | exports `includesName` name ->
              insertName
        _ ->
          pure ()
 where
  insertName = modify (Build.insertBuildExportedName name)

insertExportedMember :: (Monad m) => Name -> Name -> PrepareM a m ()
insertExportedMember owner member
  | member `elem` builtinNames =
      pure ()
  | otherwise = do
      exportList <- ask
      case exportList of
        ExportAll ->
          insertName
        Exports exports
          | includesMember exports owner member ->
              insertName
        _ ->
          pure ()
 where
  insertName = modify (Build.insertBuildExportedMember member)

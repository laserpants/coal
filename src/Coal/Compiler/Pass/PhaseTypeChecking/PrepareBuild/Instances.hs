{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Instances (
  collectInstances,
) where

import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build (Build (..), emptyBuild)
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Error
import Coal.Compiler.Journal (tellErrors)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types (instantiateScheme)
import Coal.Compiler.Stack (CompilerT, insertNameC)
import Coal.Compiler.State
import Coal.Language
import Coal.Language.Module.Path (Path (..), principalPath)
import Coal.TypeSystem.Kind.Error (KindError (..))
import Coal.TypeSystem.Parameterized (ToIndexed (toIndexed))
import Coal.TypeSystem.Substitution (apply, normalizeScheme)
import qualified Coal.TypeSystem.Substitution as Substitution
import Control.Monad (unless)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.State (StateT, get, gets)
import Control.Monad.Trans (lift)
import qualified Data.Map.Strict as Map
import Data.Set ((\\))
import Data.Text (isPrefixOf)
import Extras (forM_)

collectInstances :: (Monad m) => Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectInstances =
  \case
    DInstance _ InstanceDefinition{..} -> do
      t <- instantiateType instanceDefinitionType
      forM_ instanceDefinitionImplementations $
        \case
          DLet _ name _ -> do
            insertNameEntry (NPlaceholder instanceName)
            insertExportedName instanceName
           where
            instanceName =
              instanceLabel
                (instanceDefinitionTrait InstanceDefinition{..})
                name
          DFunction _ name _ -> do
            insertNameEntry (NPlaceholder instanceName)
            insertExportedName instanceName
           where
            instanceName =
              instanceLabel
                (instanceDefinitionTrait InstanceDefinition{..})
                name
          _ ->
            pure ()

      Build{buildTraits, buildTypeConstructors, buildPath} <- get
      case Environment.lookup instanceDefinitionTraitName buildTraits of
        Just TraitEntry{..} -> do
          Environment env <- flip Environment.mapMEnvironment traitEntryInterface $
            \entry -> do
              (Forall{..}, env) <- instantiateScheme entry
              case lookup (parameterName traitEntryParameter) env of
                Just TypeIndex{..} -> do
                  let sub = Substitution.mapsTo typeIndexId t
                      vs = apply sub schemeTraits
                      t1 = apply sub schemeTypeBody
                  return $ Forall ((typeIndexesIn vs <> typeIndexesIn t1) \\ typeIndexesIn t) vs t1
                Nothing ->
                  error "Implementation error"

          forM_ (constructors t) $
            \constructor ->
              -- #Tuple constructors are builtins with a known kind formula;
              -- they are handled specially in kind inference and are never
              -- registered in buildTypeConstructors.
              unless (Environment.contains constructor buildTypeConstructors || "#Tuple" `isPrefixOf` constructor) $
                lift $
                  lift $ do
                    currentPath <- gets compilerCurrentPath
                    tellErrors [KindError (ENoTypeConstructor constructor) (ErrorLocation (principalPath currentPath) instanceDefinitionMetadata)]
                    throwError TypeError

          let entry =
                InstanceEntry
                  { instanceEntryMetadata = instanceDefinitionMetadata
                  , instanceEntryModule = buildPath
                  , instanceEntryType = instanceDefinitionType
                  , instanceEntryIndexedType = t
                  , instanceEntryTypeSchemes = normalizeScheme <$> env
                  }
          insertInstance instanceDefinitionTraitName t entry
        Nothing ->
          lift $ lift $ do
            currentPath <- gets compilerCurrentPath
            tellErrors [TraitNotInScope instanceDefinitionTraitName (ErrorLocation (principalPath currentPath) instanceDefinitionMetadata)]
    -- Import all instances from imported modules
    DImport _ (Path ["Builtin$"]) _ -> do
      pure ()
    DImport _ path _imports -> do
      Build{..} <- lift $ lift $ importedBuild path
      -- Import all instances from the imported module
      -- Instances are always imported (like in Haskell) regardless of what names are explicitly imported
      forM_ (Environment.toList buildInstances) $
        \(traitName, instanceMap) ->
          forM_ (Map.toList instanceMap) $
            \(t, InstanceEntry{..}) -> do
              insertInstance traitName t InstanceEntry{..}
              -- Import all instance member implementations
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
    DNamespaceImport _ path -> do
      Build{..} <- lift $ lift $ importedBuild path
      -- Import all instances from the imported module
      forM_ (Environment.toList buildInstances) $
        \(traitName, instanceMap) ->
          forM_ (Map.toList instanceMap) $
            \(t, InstanceEntry{..}) -> do
              insertInstance traitName t InstanceEntry{..}
              -- Import all instance member implementations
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
    _ ->
      pure ()

instantiateType :: (Monad m) => Type Parameter Kind -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) IndexedType
instantiateType t = lift $ lift $ runReaderT (toIndexed t) mempty

-- TODO: DRY
importedBuild :: (Monad m) => Path -> CompilerT a m (Build a)
importedBuild path = do
  env <- gets compilerModules
  case Environment.lookup (principalPath path) env of
    Nothing ->
      -- Module not found - this should have been caught earlier during dependency resolution
      -- Return empty build to allow compilation to continue and collect all errors
      return emptyBuild
    Just build ->
      return build

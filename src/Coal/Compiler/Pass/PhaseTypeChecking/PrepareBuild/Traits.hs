{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Traits
Description: Trait definition and interface collection

Implements Steps 4–5 of the PrepareBuild pass:

4. **Trait collection**: Register trait definitions.
5. **Trait interface collection**: Register trait member signatures.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Traits (
  collectTraits,
  collectTraitsInterface,
  traitInstances,
  typeInstances,
  instancesForType,
  traitDefinitionInterfaceEntryToPair,
) where

import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build (Build (..), InstanceMap, insertBuildNameEntry)
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Error
import Coal.Compiler.Journal (tellErrors)
import Coal.Compiler.KindEnvironment (importedBuild)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types (
  instantiateScheme,
 )
import Coal.Compiler.Pass.PhaseTypeChecking.TypeVariables (collectTypeConstructorNames)
import Coal.Compiler.Stack (insertNameC)
import Coal.Compiler.State (CompilerState (compilerCurrentPath))
import Coal.Language
import Coal.Language.Module.Import (Import (TypeImport))
import Coal.Language.Module.Path (Path (..), principalPath)
import Coal.TypeSystem.Substitution (normalizeScheme)
import Control.Monad (unless)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.State (get, gets, modify)
import Control.Monad.Trans (lift)
import Data.List (intersect)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Extras (Name, forM_, second)

{- | Step 4: Collect trait definitions.

Must happen before trait interfaces and instances.
-}
collectTraits :: (Monad m, Monoid a) => Definition a Kind t -> PrepareM a m ()
collectTraits =
  \case
    DTrait loc name TraitDefinition{..} -> do
      let entry =
            TraitEntry
              { traitEntryMetadata = loc
              , traitEntryName = name
              , traitEntryParameter = traitDefinitionParameter
              , traitEntryConstraints = traitDefinitionConstraints
              , traitEntryInterface = Environment.fromList (traitDefinitionInterfaceEntryToPair <$> traitDefinitionInterface)
              }
      build <- get
      let existingKind
            | Environment.contains name (buildTraits build) = Just "trait"
            | Environment.contains name (buildTypeConstructors build) = Just "type"
            | Environment.contains name (buildAliases build) = Just "type alias"
            | otherwise = Nothing
      case existingKind of
        Just k -> lift $ lift $ do
          currentPath <- gets compilerCurrentPath
          tellErrors [DuplicateTypeName name k (ErrorLocation (principalPath currentPath) loc)]
          throwError PreflightFailure
        Nothing -> do
          insertNameEntry (NTrait name)
          insertExportedName name
          insertTrait name entry
    DImport _ (Path ["Builtin$"]) _ ->
      pure ()
    DImport _ path imports -> do
      Build{..} <- lift $ lift $ importedBuild path
      forM_ imports $
        \case
          TypeImport loc name names
            | name `elem` buildExportedNames ->
                case Environment.lookup name buildTraits of
                  Nothing ->
                    case Environment.lookup name buildTypeConstructors of
                      Just TypeConstructorEntry{} -> do
                        qualifiedInstanceNames buildNames names (typeInstances name buildInstances)
                      Nothing ->
                        pure ()
                  Just TraitEntry{..} -> do
                    insertNameEntry (NTrait name)
                    insertTrait name TraitEntry{..}
                    qualifiedInstanceNames buildNames names (traitInstances name buildInstances)
            | otherwise ->
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors [ImportNotInModule name path (ErrorLocation (principalPath currentPath) loc)]
          _ ->
            pure ()
    DNamespaceImport _ _ ->
      pure ()
    _ ->
      pure ()
 where
  qualifiedInstanceNames buildNames names instances =
    forM_ instances $
      \(traitName, instanceMap) ->
        forM_ (Map.toList instanceMap) $
          \(t, InstanceEntry{..}) -> do
            insertInstance traitName t InstanceEntry{..}
            let members =
                  if ["*"] == names
                    then Map.keys instanceEntryTypeSchemes
                    else names `intersect` Map.keys instanceEntryTypeSchemes
            forM_ members $
              \member -> do
                let instanceName = instanceLabel (Trait traitName instanceEntryType) member
                forM_ (Environment.lookupWithDefault mempty instanceName buildNames) $
                  \case
                    info@(NName n s) -> do
                      insertNameEntry info
                      _ <- lift $ lift $ insertNameC n s
                      pure ()
                    _ ->
                      pure ()

{- | Step 5: Collect trait interface members.

Depends on traits being defined (Step 4).
-}
collectTraitsInterface :: (Monad m, Monoid a) => Definition a Kind t -> PrepareM a m ()
collectTraitsInterface =
  \case
    DTrait loc name TraitDefinition{..} ->
      forM_ traitDefinitionInterface $
        \TraitDefinitionInterfaceEntry{..} -> do
          let Forall{..} = traitDefinitionInterfaceEntryScheme
          let usedConstructors = collectTypeConstructorNames schemeTypeBody
          build <- get
          forM_ (Set.toList usedConstructors) $ \ctor -> do
            unless
              ( Environment.contains ctor (buildTypeConstructors build)
                  || Environment.contains ctor (buildTraits build)
                  || Environment.contains ctor (buildAliases build)
              )
              $ do
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors
                    [ NameNotInScope
                        ctor
                        (ErrorLocation (principalPath currentPath) loc)
                    ]
                  throwError PreflightFailure
          (s, _) <-
            instantiateScheme
              ( Forall
                  schemeTypeVariables
                  [Trait name (TVariable traitDefinitionParameter)]
                  schemeTypeBody
              )
          let normalizedScheme = normalizeScheme s
          insertNameEntry (NName traitDefinitionInterfaceEntryName normalizedScheme)
          _ <- lift $ lift $ insertNameC traitDefinitionInterfaceEntryName normalizedScheme

          insertExportedMember name traitDefinitionInterfaceEntryName
    DImport _ (Path ["Builtin$"]) _ ->
      pure ()
    DImport loc path imports -> do
      Build{..} <- lift $ lift $ importedBuild path
      forM_ imports $
        \case
          TypeImport _ name members
            | name `elem` buildExportedNames ->
                case Environment.lookup name buildTraits of
                  Nothing ->
                    pure ()
                  Just TraitEntry{..} -> do
                    forM_ names' $
                      \case
                        member | member `elem` buildExportedMembers -> do
                          forM_ (Environment.lookupWithDefault mempty member buildNames) $
                            \case
                              info@(NName _ s) -> do
                                modify (insertBuildNameEntry info)
                                _ <- lift $ lift $ insertNameC member s
                                pure ()
                              _ -> do
                                pure ()
                        _ ->
                          pure ()
                   where
                    names'
                      | ["*"] == members = Environment.names traitEntryInterface
                      | otherwise = members
            | otherwise ->
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors [ImportNotInModule name path (ErrorLocation (principalPath currentPath) loc)]
          _ ->
            pure ()
    DNamespaceImport _ _ ->
      pure ()
    _ ->
      pure ()

traitInstances :: Name -> Environment (InstanceMap a) -> [(Name, InstanceMap a)]
traitInstances name instances = filter ((==) name . fst) (Environment.toList instances)

typeInstances :: Name -> Environment (InstanceMap (InstanceEntry a)) -> [(Name, InstanceMap (InstanceEntry a))]
typeInstances name instances = second (instancesForType name) <$> Environment.toList instances

instancesForType :: Name -> InstanceMap (InstanceEntry a) -> InstanceMap (InstanceEntry a)
instancesForType name = Map.filter isType
 where
  isType InstanceEntry{..} =
    Just name == headConstructor instanceEntryType

traitDefinitionInterfaceEntryToPair :: TraitDefinitionInterfaceEntry Kind -> (Name, Scheme Parameter Kind (Type Parameter Kind))
traitDefinitionInterfaceEntryToPair TraitDefinitionInterfaceEntry{..} = (traitDefinitionInterfaceEntryName, traitDefinitionInterfaceEntryScheme)

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Imports
Description: Import collection and qualified name resolution

Implements Step 8 (import collection), Step 10 (qualified name resolution),
and qualified name generation for instance members.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Imports (
  collectImports,
  qualifiedImports,
  generateQualifiedInstanceNames,
  resolveShortModuleName,
) where

import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build (Build (..), InstanceMap, insertBuildNameEntry)
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Config (CompilerConfig (..), configPackageNamespaces)
import Coal.Compiler.Error
import Coal.Compiler.Journal (tellErrors)
import Coal.Compiler.KindEnvironment (importedBuild)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad (
  PrepareM,
  insertDataConstructor,
  insertExportedMember,
  insertExportedName,
  insertNameEntry,
 )
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Traits (traitInstances, typeInstances)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types
import Coal.Compiler.Stack
import Coal.Compiler.State
import Coal.Language
import Coal.Language.Definition (Definition (..))
import Coal.Language.Module (ExportList (..))
import Coal.Language.Module.Export (Export (..), includesMember, includesName)
import Coal.Language.Module.Import (Import (..))
import Coal.Language.Module.Path (Path (..), principalPath)
import Coal.Language.Type.Scheme (IndexedScheme, schemeTraits)
import Coal.TypeSystem.Parameterized (Parameterized (instantiateTypeIndexes), ToIndexed (toIndexed))
import Coal.TypeSystem.Substitution (normalizeScheme)
import Control.Monad (foldM_, unless, when)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (ReaderT, ask)
import Control.Monad.State (StateT, get, gets, modify)
import Control.Monad.Trans (lift)
import Data.Data (Data)
import Data.List (intersect)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Extras (Name, foldM, for, forM, forM_, second, traverse_, (<.>))
import Extras.Control.Monad (concatForM)

{- | Resolve the short (pre-prefix) module name for an installed package.

Reverses the package namespace map to recover e.g. "Containers.Map" from
"CoalContainers.Containers.Map". Used by both 'collectImports' and
'qualifiedImports'.
-}
resolveShortModuleName :: (Monad m) => Path -> PrepareM a m (Maybe Name)
resolveShortModuleName path = do
  namespaces <- lift $ lift $ gets (configPackageNamespaces . compilerConfig)
  let fullPathName = principalPath path
      reverseNsMap =
        Map.fromList
          [ (ns <> "." <> m, m)
          | (_, ns, mods) <- namespaces
          , m <- mods
          ]
      shortPathMaybe = Map.lookup fullPathName reverseNsMap
  pure shortPathMaybe

{- | Step 8: Collect imports from other modules.

Depends on all prior phases completing in the imported modules.
-}
collectImports :: (Monad m, Monoid a) => Definition a Kind () -> PrepareM a m ()
collectImports =
  \case
    DImport _ (Path ["Builtin$"]) _ ->
      pure ()
    DImport loc path imports -> do
      Build{..} <- lift $ lift $ importedBuild path
      forM_ imports $
        \case
          NameImport iloc name
            | name `elem` buildExportedNames || name `elem` buildExportedMembers -> do
                forM_ (Environment.lookupWithDefault mempty name buildNames) $
                  \case
                    info@(NName _ s) -> do
                      modify (insertBuildNameEntry info)
                      lift $ lift $ insertNewName name iloc s
                    _ -> do
                      pure ()
            | otherwise ->
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors [ImportNotInModule name path (ErrorLocation (principalPath currentPath) iloc)]
          TypeImport _ name _
            | name `elem` buildExportedNames ->
                forM_ (Environment.lookupWithDefault mempty name buildNames) $
                  \case
                    info@NType{} ->
                      modify (insertBuildNameEntry info)
                    info@NTrait{} ->
                      modify (insertBuildNameEntry info)
                    info@NTypeAlias{} ->
                      modify (insertBuildNameEntry info)
                    _ ->
                      pure ()
            | otherwise ->
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors [ImportNotInModule name path (ErrorLocation (principalPath currentPath) loc)]
    DNamespaceImport _ path -> do
      Build{..} <- lift $ lift $ importedBuild path
      shortPrefix <- resolveShortModuleName path
      forM_ (buildExportedNames <> buildExportedMembers) $
        \exportedName ->
          forM_ (Environment.lookupWithDefault mempty exportedName buildNames) $
            \case
              NName name s -> do
                let registerConstructor qualifier qualifiedCtor =
                      forM_ (Environment.lookup name buildDataConstructors) $ \entry ->
                        insertDataConstructor
                          qualifiedCtor
                          entry
                            { dataConstructorEntryName = qualifiedCtor
                            , dataConstructorEntryConstructorSet =
                                Set.map (qualifier <.>) (dataConstructorEntryConstructorSet entry)
                            }
                modify (insertBuildNameEntry (NName (qualifiedName name) s))
                _ <- lift $ lift $ insertNameC (qualifiedName name) s
                registerConstructor (principalPath path) (qualifiedName name)
                forM_ shortPrefix $ \sp -> do
                  let sn = sp <.> name
                  modify (insertBuildNameEntry (NName sn s))
                  _ <- lift $ lift $ insertNameC sn s
                  registerConstructor sp sn
                  pure ()
              NType name k ->
                modify (insertBuildNameEntry (NType (qualifiedName name) k))
              NTrait name ->
                modify (insertBuildNameEntry (NTrait (qualifiedName name)))
              NTypeAlias name ->
                modify (insertBuildNameEntry (NTypeAlias (qualifiedName name)))
              NPlaceholder{} ->
                pure ()
     where
      qualifiedName name = principalPath path <> "." <> name
    _ ->
      pure ()

insertNewName :: (Monad m) => Name -> a -> IndexedScheme -> CompilerT a m ()
insertNewName name loc s = do
  r <- insertNameC name s
  unless r $ do
    currentPath <- gets compilerCurrentPath
    tellErrors [NameAlreadyDefined name (ErrorLocation (principalPath currentPath) loc)]
    throwError PreflightFailure

{- | Generate qualified name mappings for imported definitions.

Processes import statements and creates a mapping from local names to their
fully qualified names (e.g., "map" -> "List.map").
-}
qualifiedImports :: (Monad m, Monoid a) => Build a -> Definition a k t -> PrepareM a m [(Name, Name)]
qualifiedImports Build{..} =
  \case
    DImport _ path imports ->
      concatForM imports $
        \case
          NameImport _ name -> do
            nsb <- concatForM (Environment.lookupWithDefault mempty name buildNames) $
              \case
                (NName _ s) -> do
                  concatForM (schemeTraits s) $
                    \Trait{..} -> do
                      if Path ["Builtin$"] == path
                        then pure []
                        else do
                          Build
                            { buildTraits = importTraits
                            , buildNames = importNames
                            , buildInstances = importInstances
                            , buildExportedNames = importExportedNames
                            , buildQualifiedNames = importQualifiedNames
                            } <-
                            lift $ lift $ importedBuild path
                          case Environment.lookup traitName importTraits of
                            Just TraitEntry{..} -> do
                              let entries = Environment.names traitEntryInterface
                                  ns1 = [(n, Environment.lookupWithDefault (principalPath path <.> n) n importQualifiedNames) | n <- entries]
                              ns2 <- generateQualifiedInstanceNames path importNames importExportedNames (traitInstances traitName importInstances)
                              pure (ns1 <> ns2)
                            _ ->
                              pure mempty
                _ ->
                  pure mempty
            nsi <-
              if Path ["Builtin$"] == path
                then pure []
                else do
                  Build{buildInstances = importInstances, buildQualifiedNames = importQualifiedNames} <-
                    lift $ lift $ importedBuild path
                  let instanceMemberNames = [instanceLabel (Trait traitName instanceEntryType) member | (traitName, instanceMap) <- Environment.toList importInstances, (_, InstanceEntry{..}) <- Map.toList instanceMap, member <- Map.keys instanceEntryTypeSchemes]
                  pure $
                    concatMap
                      ( \iname -> case Environment.lookup iname importQualifiedNames of
                          Just qname -> [(iname, qname)]
                          Nothing -> [(iname, principalPath path <.> iname)]
                      )
                      instanceMemberNames
            return $
              [(name, principalPath path <.> name)]
                <> nsb
                <> nsi
          TypeImport _ name names ->
            case Environment.lookup name buildTypeConstructors of
              Just entry@TypeConstructorEntry{..} -> do
                let available
                      | isCotype entry || ["*"] == names = typeConstructorEntryDataConstructors
                      | otherwise = names `intersect` typeConstructorEntryDataConstructors
                    ns1 = [(n, principalPath path <.> n) | n <- available]
                Build{buildInstances = importInstances, buildExportedNames = buildExportedNames'} <- lift $ lift $ importedBuild path
                ns2 <- generateQualifiedInstanceNames path buildNames buildExportedNames' (typeInstances name importInstances)
                pure (ns1 <> ns2)
              _ ->
                case Environment.lookup name buildTraits of
                  Just TraitEntry{..} -> do
                    Build
                      { buildInstances = importInstances
                      , buildExportedNames = buildExportedNames'
                      , buildQualifiedNames = importQualifiedNames
                      } <-
                      lift $ lift $ importedBuild path
                    let entries = Environment.names traitEntryInterface
                        members = if ["*"] == names then entries else names `intersect` entries
                        ns1 = [(n, Environment.lookupWithDefault (principalPath path <.> n) n importQualifiedNames) | n <- members]
                    ns2 <- generateQualifiedInstanceNames path buildNames buildExportedNames' (traitInstances name importInstances)
                    pure (ns1 <> ns2)
                  _ ->
                    pure mempty
    DNamespaceImport _ path -> do
      Build
        { buildExportedNames = exportedNames
        , buildExportedMembers = exportedMembers
        , buildNames = importNames
        , buildInstances = importInstances
        } <-
        lift $ lift $ importedBuild path
      shortPathMaybe <- resolveShortModuleName path
      let fullPathName = principalPath path
          fullEntry name = qualified name path
      n1 <- concatForM (Set.toList (exportedNames <> exportedMembers)) $ \name -> do
        let shortEntries =
              case shortPathMaybe of
                Just sp -> [(sp <> "." <> name, fullEntry name)]
                Nothing -> []
        pure ((fullEntry name, fullEntry name) : shortEntries)
      n2 <- generateQualifiedInstanceNames path importNames buildExportedNames (Environment.toList importInstances)
      pure (n1 <> n2)
    _ ->
      pure mempty

qualified :: Name -> Path -> Name
qualified name path = principalPath path <> "." <> name

{- | Generate qualified names for trait instance members.

Given a list of trait instances, this function creates qualified name mappings
for all instance member implementations.
-}
generateQualifiedInstanceNames ::
  (Monad m) =>
  Path ->
  Environment [NameEntry] ->
  Set Name ->
  [(Name, InstanceMap (InstanceEntry a))] ->
  PrepareM a m [(Name, Name)]
generateQualifiedInstanceNames path nameEnv exportedNames instances =
  concatForM instances $
    \(traitName, instanceMap) ->
      concatForM (Map.toList instanceMap) $
        \(_, InstanceEntry{..}) -> do
          concatForM (Map.keys instanceEntryTypeSchemes) $
            \member -> do
              let instanceName = instanceLabel (Trait traitName instanceEntryType) member
              if instanceName `Set.member` exportedNames
                then concatForM (Environment.lookupWithDefault mempty instanceName nameEnv) $
                  \case
                    NName n _ -> do
                      pure [(n, principalPath path <.> n)]
                    NPlaceholder n -> do
                      pure [(n, principalPath path <.> n)]
                    _ ->
                      pure mempty
                else pure mempty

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

import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Common.FreeVars (freeIn, notConstructor)
import Coal.Common.Label (Label, labelName)
import Coal.Compiler.Build
import qualified Coal.Compiler.Build as Build
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Builtin.Instances (builtinInstances)
import Coal.Compiler.Builtin.Modules (builtinModulesPaths)
import Coal.Compiler.Builtin.Names (builtinNames)
import Coal.Compiler.Config (CompilerConfig (..))
import Coal.Compiler.Error
import Coal.Compiler.Journal (listenErrors, tellErrors)
import Coal.Compiler.Metadata (Metadata (..))
import Coal.Compiler.Pass (Pass (..))
import Coal.Compiler.Pass.PhaseTypeChecking.TypeVariables (collectTypeConstructorNames, collectTypeVarNames)
import Coal.Compiler.Stack
import Coal.Compiler.State
import Coal.Language
import Coal.Language.Module.Export (Export (..), includesMember, includesName)
import Coal.Language.Module.Import (Import (..))
import Coal.Language.Module.Path (Path (..), principalPath)
import Coal.TypeSystem.Kind.Error (KindError (..))
import Coal.TypeSystem.Parameterized (Parameterized (instantiateTypeIndexes), ToIndexed (toIndexed))
import Coal.TypeSystem.Substitution (apply, normalizeScheme)
import qualified Coal.TypeSystem.Substitution as Substitution
import Control.Monad (foldM_, unless, when)
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (ReaderT, ask, local, runReaderT)
import Control.Monad.State (StateT, execStateT, get, gets, modify)
import Control.Monad.Trans (lift)
import Control.Monad.Writer (Writer, execWriter, tell)
import Data.Data (Data)
import Data.Generics.Uniplate.Data (transformM)
import Data.List (intersect)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set, (\\))
import qualified Data.Set as Set
import Data.Text (isPrefixOf)
import Data.Tuple.Extra (uncurry3)
import Extras (Name, foldM, for, forM, forM_, second, traverse_, (<.>))
import Extras.Control.Monad (concatForM)

--passPrepareBuild :: (MonadIO m) => Pass Metadata m (Module Metadata Kind ()) (Module Metadata Kind ())
--passPrepareBuild = Pass{runPass = passImpl}
--
--passImpl :: (MonadIO m) => Module Metadata Kind () -> CompilerT Metadata m (Module Metadata Kind ())
--passImpl m = do
--  (_, errors) <- listenErrors (prepareBuild m)
--  unless (null errors) (throwError PreflightFailure)
--  return m
--
--insertNameEntry :: (Monad m) => NameEntry -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertNameEntry entry = modify (Build.insertBuildNameEntry entry)
--
--insertDataConstructor :: (Monad m) => Name -> DataConstructorEntry a -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertDataConstructor name entry = modify (Build.insertBuildDataConstructor name entry)
--
--insertTypeConstructor :: (Monad m) => Name -> TypeConstructorEntry a -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertTypeConstructor name entry = modify (Build.insertBuildTypeConstructor name entry)
--
--insertCodataField :: (Monad m) => Name -> CodataFieldEntry a -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertCodataField name entry = modify (Build.insertBuildCodataField name entry)
--
--insertFold :: (Monad m) => Name -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertFold name = modify (Build.insertBuildFold name)
--
--insertTrait :: (Monad m) => Name -> TraitEntry a -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertTrait name entry = modify (Build.insertBuildTrait name entry)
--
--insertInstance :: (Monad m) => Name -> IndexedType -> InstanceEntry a -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertInstance name t entry = modify (Build.insertBuildInstance name t entry)
--
--insertExportedName :: (Monad m) => Name -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertExportedName name
--  | name `elem` builtinNames =
--      pure ()
--  | otherwise = do
--      exportList <- ask
--      case exportList of
--        ExportAll ->
--          insertName
--        Exports exports
--          | exports `includesName` name ->
--              insertName
--        _ ->
--          pure ()
-- where
--  insertName = modify (Build.insertBuildExportedName name)
--
--{- | Record @member@ — a data constructor or trait interface member of @owner@ —
--as exported when the export list selects it.
--
--Members are matched against their owning type rather than by name alone, so a
--member that shares its name with the type is still only exported when it is
--actually listed.  See 'exportsMember'.
---}
--insertExportedMember :: (Monad m) => Name -> Name -> ReaderT (ExportList a) (StateT (Build a) m) ()
--insertExportedMember owner member
--  | member `elem` builtinNames =
--      pure ()
--  | otherwise = do
--      exportList <- ask
--      case exportList of
--        ExportAll ->
--          insertName
--        Exports exports
--          | includesMember exports owner member ->
--              insertName
--        _ ->
--          pure ()
-- where
--  insertName = modify (Build.insertBuildExportedMember member)

prepareBuild :: (Monad m, Monoid a, Data a) => Module a Kind () -> PrepareM a m ()
prepareBuild Module{..} =
  updateCurrentBuildC $
    \build ->
      execStateT
        (runReaderT (prepareDefinitions moduleDefinitions) moduleExportList)
        build
          { buildPath = modulePath
          }

prepareDefinitions :: (Monad m, Monoid a, Data a) => [Definition a Kind ()] -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
prepareDefinitions defs = do
  -- Insert built-in type and data constructors that are always available
  -- These are compiler-provided primitives for lists and natural numbers
  insertNameEntry (NType "List" (KArrow KType KType))
  insertTypeConstructor "List" $
    TypeConstructorEntry
      { typeConstructorEntryMetadata = mempty
      , typeConstructorEntryName = "List"
      , typeConstructorEntryKind = KArrow KType KType
      , typeConstructorEntryDataConstructors = ["::", "mempty"]
      , typeConstructorEntryMembers = ["::", "mempty"]
      }
  insertNameEntry (NName "Zero" (Forall mempty mempty (TIntrinsic INat)))
  insertDataConstructor "Zero" $
    DataConstructorEntry
      { dataConstructorEntryMetaData = mempty
      , dataConstructorEntryName = "Zero"
      , dataConstructorEntryConstructor =
          DataConstructor
            { constructorName = "Zero"
            , constructorArity = 0
            , constructorScheme = Forall mempty mempty (TIntrinsic INat)
            }
      , dataConstructorEntryConstructorSet = Set.fromList ["Zero", "Succ"]
      }
  insertNameEntry (NName "Succ" (Forall mempty mempty (TIntrinsic INat `TArrow` TIntrinsic INat)))
  insertDataConstructor "Succ" $
    DataConstructorEntry
      { dataConstructorEntryMetaData = mempty
      , dataConstructorEntryName = "Succ"
      , dataConstructorEntryConstructor =
          DataConstructor
            { constructorName = "Succ"
            , constructorArity = 1
            , constructorScheme = Forall mempty mempty (TIntrinsic INat `TArrow` TIntrinsic INat)
            }
      , dataConstructorEntryConstructorSet = Set.fromList ["Zero", "Succ"]
      }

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

{- |
Generate qualified names for trait instance members.

Given a list of trait instances, this function creates qualified name mappings
for all instance member implementations. For example, if a trait \"Show\" has a
member \"show\" and there's an instance for type \"Int\", this generates a mapping
from the instance member name (e.g., \"Show$Int$show\") to its qualified form.

This is used in import resolution to ensure instance members from imported modules
are properly qualified.
-}
generateQualifiedInstanceNames ::
  (Monad m) =>
  Path ->
  Environment [NameEntry] ->
  Set Name ->
  [(Name, InstanceMap (InstanceEntry a))] ->
  ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) [(Name, Name)]
generateQualifiedInstanceNames path nameEnv exportedNames instances =
  concatForM instances $
    \(traitName, instanceMap) ->
      concatForM (Map.toList instanceMap) $
        \(_, InstanceEntry{..}) -> do
          concatForM (Map.keys instanceEntryTypeSchemes) $
            \member -> do
              let instanceName = instanceLabel (Trait traitName instanceEntryType) member
              -- Only qualify instance members that are actually exported by this
              -- module. Instances imported from other modules are not exported
              -- (they remain accessible via the defining module's namespace).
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

{- |
Generate qualified name mappings for imported definitions.

This function processes import statements and creates a mapping from local names
to their fully qualified names (e.g., "map" -> "List.map"). This is crucial for:
- Name resolution during type inference
- Preventing name conflicts between imports
- Supporting qualified access to imported definitions

The function handles three import types:
1. NameImport: Single name import (e.g., @import List.map@)
   - Maps the name to its qualified form
   - Also maps any trait members if the name has trait constraints
   - Also maps trait instance members

2. TypeImport: Type/trait import with optional member list (e.g., @import List.List(::, mempty)@)
   - Maps data constructors or trait members
   - Handles wildcard (*) to import all members
   - Maps instance members for the type/trait

3. NamespaceImport: Import entire module namespace (e.g., @import namespace List@)
   - Maps all exported names with namespace prefix
   - Result: @List.map@, @List.filter@, etc.
-}
qualifiedImports :: (Monad m) => Build a -> Definition a k t -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) [(Name, Name)]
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
                              -- Trait member accessors (e.g. @Coal.Functor.map@) are
                              -- defined in the module that declares the trait, which is
                              -- not necessarily the module the constrained name was
                              -- imported from (e.g. @lift_free : f<a> -> Free<f, a> with
                              -- (Functor<f>)@ is imported from @Coal.Monad.Free@). Resolve
                              -- each member through the imported module's
                              -- @buildQualifiedNames@, which carries the correct
                              -- defining-module prefix; fall back to the import path
                              -- when the imported module has no entry.
                              let entries = Environment.names traitEntryInterface
                                  ns1 = [(n, Environment.lookupWithDefault (principalPath path <.> n) n importQualifiedNames) | n <- entries]

                              ns2 <- generateQualifiedInstanceNames path importNames importExportedNames (traitInstances traitName importInstances)

                              pure (ns1 <> ns2)
                            _ ->
                              pure mempty
                _ ->
                  pure mempty

            -- Importing any value from a module should also qualify its
            -- instance implementation names. Otherwise unconstrained imports
            -- (e.g. head) can miss required instance symbols at lowering time.
            -- Use the imported module's buildQualifiedNames to get the correct
            -- qualified names for instance members. This handles the case where
            -- the imported module re-exports instances from other modules: the
            -- re-exported instance members will already have the correct (defining
            -- module's) prefix in buildQualifiedNames.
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
                -- A cotype's hidden constructor is imported unconditionally, so it
                -- must always be qualified; for a data type the qualified set is
                -- the (member-list-selected) constructors.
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
                    -- As above for 'NameImport': qualify trait member accessors via
                    -- the imported module's 'buildQualifiedNames' so that members of a
                    -- re-exported (but not locally declared) trait resolve to the
                    -- defining module rather than to this import path.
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
      namespaces <- lift $ lift $ gets (configPackageNamespaces . compilerConfig)
      let fullPathName = principalPath path
          -- Reverse the package namespace map to recover the short (pre-prefix)
          -- module name for installed packages.  E.g. given namespace prefix
          -- "CoalContainers", "CoalContainers.Containers.Map" → "Containers.Map".
          -- This allows intra-package code that still uses the short prefix
          -- (e.g. Containers.Map.insert) to resolve correctly after the import
          -- path has been rewritten to the fully-qualified form.
          reverseNsMap =
            Map.fromList
              [ (ns <> "." <> m, m)
              | (_, ns, mods) <- namespaces
              , m <- mods
              ]
          shortPathMaybe = Map.lookup fullPathName reverseNsMap
      n1 <- concatForM (Set.toList (exportedNames <> exportedMembers)) $ \name -> do
        let fullEntry = qualified name path
            shortEntries =
              case shortPathMaybe of
                Just sp -> [(sp <> "." <> name, fullEntry)]
                Nothing -> []
        pure ((fullEntry, fullEntry) : shortEntries)
      n2 <- generateQualifiedInstanceNames path importNames buildExportedNames (Environment.toList importInstances)
      pure (n1 <> n2)
    _ ->
      pure mempty

qualified :: Name -> Path -> Name
qualified name path = principalPath path <> "." <> name

{- | Map each trait defined in a module to the names of its interface members.

Used by 'expandExports' to resolve the wildcard member list of a trait export
(@Trait@ -> @Trait(member1, member2, ...)@).
-}
traitInterfaces :: [Definition a Kind ()] -> Map Name [Name]
traitInterfaces defs =
  Map.fromList
    [ (name, traitDefinitionInterfaceEntryName <$> traitDefinitionInterface)
    | DTrait _ name TraitDefinition{..} <- defs
    ]

{- | Resolve wildcard export member lists to explicit member lists.

An export of the form @T@ parses as @TypeExport loc T ["*"]@ (mirroring a
wildcard import); @T()@ parses as @TypeExport loc T []@ and an explicit list is
left untouched.  This pass turns the wildcard into the concrete member set:

- data types: all of their constructor names
- traits: all of their interface member names
- type aliases: no members

Running this before data constructors are collected is what makes the export
list gate constructor visibility.
-}
expandExports :: (Monad m) => Map Name [Name] -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) (ExportList a)
expandExports traitInterfaces' = do
  exportList <- ask
  Build{buildTypeConstructors, buildAliases} <- get
  case exportList of
    ExportAll ->
      return ExportAll
    Exports exports -> do
      newExports <-
        forM exports $
          \case
            TypeExport loc name ["*"] -> do
              case Environment.lookup name buildTypeConstructors of
                -- Data types: export all of their constructor names; codata
                -- types: export all of their field names.
                Just TypeConstructorEntry{..} ->
                  return (TypeExport loc name typeConstructorEntryMembers)
                Nothing ->
                  case Environment.lookup name buildAliases of
                    -- Type aliases have no members of their own
                    Just _ ->
                      return (TypeExport loc name mempty)
                    Nothing ->
                      case Map.lookup name traitInterfaces' of
                        -- Traits: export all of their interface member names
                        Just members ->
                          return (TypeExport loc name members)
                        Nothing -> do
                          lift $ lift $ do
                            path <- gets compilerCurrentPath
                            tellErrors [MissingType name path (ErrorLocation (principalPath path) loc)]
                          return (TypeExport loc name mempty)
            e ->
              return e
      return
        (Exports newExports)

{- | The constructors an import's member list refers to.

The wildcard @["*"]@ refers to every constructor of the type; an explicit list
refers to exactly the constructors it names (whether or not they exist).
-}
requestedConstructors :: [Name] -> [Name] -> [Name]
requestedConstructors ["*"] available = available
requestedConstructors ctors _ = ctors

{- | Constructors requested explicitly by an import that the exporting module
does not export.

A wildcard import requests nothing explicitly (it takes whatever is exported),
so it yields no errors; only an explicit request for a non-exported constructor
is a violation.
-}
unexportedConstructors :: [Name] -> [Name] -> Set Name -> [Name]
unexportedConstructors ["*"] _ _ = []
unexportedConstructors ctors available exported =
  [ctor | ctor <- ctors, ctor `elem` available, not (ctor `Set.member` exported)]

{- | Whether a type constructor entry is a cotype.

A cotype desugars to a single hidden constructor whose name is @\"$Cotype_\"
prefixed with the cotype name (see 'cotypeConstructor').  The user-visible
\"members\" of a cotype are its fields, which live in 'typeConstructorEntryMembers'
rather than in 'typeConstructorEntryDataConstructors'.
-}
isCotype :: TypeConstructorEntry a -> Bool
isCotype TypeConstructorEntry{..} =
  case typeConstructorEntryDataConstructors of
    [ctor] -> "$Cotype_" `isPrefixOf` ctor
    _ -> False

{- | Abort with 'DuplicateTypeName' when @name@ is already in scope as a type,
trait, or type alias; return normally otherwise.

Shared by @DType@ and @DCotype@ in 'collectTypeConstructors'. The analogous
guard in 'collectTraits' and the import path in 'insertTypeName' are kept
separate (they differ in ordering and in whether they respect the export set).
-}
checkIfExistingKind ::
  (Monad m) =>
  a ->
  Name ->
  ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
checkIfExistingKind loc name = do
  build <- get
  let existingKind
        | Environment.contains name (buildTypeConstructors build) = Just "type"
        | Environment.contains name (buildTraits build) = Just "trait"
        | Environment.contains name (buildAliases build) = Just "type alias"
        | otherwise = Nothing
  case existingKind of
    Just k ->
      lift $ lift $ do
        currentPath <- gets compilerCurrentPath
        tellErrors [DuplicateTypeName name k (ErrorLocation (principalPath currentPath) loc)]
        throwError PreflightFailure
    Nothing ->
      pure ()

collectTypeConstructors :: (Monad m) => Map Name Path -> Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) (Map Name Path)
collectTypeConstructors importSources =
  \case
    DCotype loc name CotypeDefinition{..} -> do
      checkIfExistingKind loc name
      -- Check for unbound type variables in the codata fields. A field scheme
      -- quantifies exactly the cotype's own parameters, so a variable is bound
      -- iff it is declared on the cotype.
      let declaredParams = Set.fromList (parameterName <$> cotypeDefinitionParameters)
      forM_ cotypeDefinitionFields $ \CodataField{..} -> do
        let schemeVars = Set.map parameterName (schemeTypeVariables fieldScheme)
            allowedVars = declaredParams <> schemeVars
            usedVars = collectTypeVarNames (schemeTypeBody fieldScheme)
            unboundVars = usedVars Set.\\ allowedVars
        unless (Set.null unboundVars) $
          forM_ (Set.toList unboundVars) $ \var -> do
            lift $ lift $ do
              currentPath <- gets compilerCurrentPath
              tellErrors
                [ UnboundTypeVariable
                    var
                    name
                    (parameterName <$> cotypeDefinitionParameters)
                    (ErrorLocation (principalPath currentPath) loc)
                ]
              throwError PreflightFailure
      insertNameEntry (NType name kind)
      insertExportedName name
      insertTypeConstructor name entry
      forM_ cotypeDefinitionFields $ \CodataField{..} ->
        insertCodataField
          fieldName
          CodataFieldEntry
            { codataFieldEntryMetaData = loc
            , codataFieldEntryName = fieldName
            , codataFieldEntryCotypeName = name
            , codataFieldEntryCotypeParams = cotypeDefinitionParameters
            , codataFieldEntryScheme = fieldScheme
            }
      ctorEntry <- dataConstructorEntry loc (Set.fromList ["$Cotype_" <> name]) (cotypeConstructor name kind cotypeDefinitionParameters cotypeDefinitionFields)
      let ctorName = dataConstructorEntryName ctorEntry
      insertDataConstructor ctorName ctorEntry
      insertNameEntry (NName ctorName (constructorScheme (dataConstructorEntryConstructor ctorEntry)))
      return importSources
     where
      kind = foldKindOf KType cotypeDefinitionParameters
      entry =
        TypeConstructorEntry
          { typeConstructorEntryMetadata = loc
          , typeConstructorEntryName = name
          , typeConstructorEntryKind = kind
          , typeConstructorEntryDataConstructors = ["$Cotype_" <> name]
          , typeConstructorEntryMembers = for cotypeDefinitionFields fieldName
          }
    DType loc name TypeDefinition{..} -> do
      checkIfExistingKind loc name
      -- Check for unbound type variables in constructors
      -- Valid variables are those declared in the type definition parameters
      -- OR those quantified in the scheme itself (for existential types)
      let declaredParams = Set.fromList (parameterName <$> typeDefinitionParameters)
      forM_ typeDefinitionConstructors $ \ctor -> do
        let scheme_ = constructorScheme ctor
        let schemeVars = Set.map parameterName (schemeTypeVariables scheme_)
        let allowedVars = declaredParams <> schemeVars
        let usedVars = collectTypeVarNames (schemeTypeBody scheme_)
        let unboundVars = usedVars Set.\\ allowedVars
        -- Machine is a special builtin with an intentional existential type variable
        -- The 's' parameter is hidden (not a type parameter) but used in the constructor
        let isExistentialBuiltin = name == "Machine"
        unless (Set.null unboundVars || isExistentialBuiltin) $ do
          forM_ (Set.toList unboundVars) $ \var -> do
            lift $ lift $ do
              currentPath <- gets compilerCurrentPath
              tellErrors
                [ UnboundTypeVariable
                    var
                    name
                    (parameterName <$> typeDefinitionParameters)
                    (ErrorLocation (principalPath currentPath) loc)
                ]
              throwError PreflightFailure
      insertNameEntry (NType name kind)
      insertExportedName name
      insertTypeConstructor name entry
      return importSources
     where
      kind = foldKindOf KType typeDefinitionParameters
      entry =
        TypeConstructorEntry
          { typeConstructorEntryMetadata = loc
          , typeConstructorEntryName = name
          , typeConstructorEntryKind = kind
          , typeConstructorEntryDataConstructors =
              for typeDefinitionConstructors constructorName
          , typeConstructorEntryMembers =
              for typeDefinitionConstructors constructorName
          }

    -- Special case: Builtin$ is a compiler-internal module that should not be processed
    -- It's used for bootstrapping and its definitions are handled separately
    DImport _ (Path ["Builtin$"]) _ -> do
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
                found <- insertTypeName build loc name
                unless found $
                  lift $
                    lift $ do
                      currentPath <- gets compilerCurrentPath
                      tellErrors [MissingType name path (ErrorLocation (principalPath currentPath) loc)]
                -- Track this import
                return (Map.insert name path sources)
        | otherwise ->
            return sources
      _ ->
        return sources

insertTypeName :: (Monad m) => Build a -> a -> Name -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) Bool
insertTypeName Build{..} loc name =
  or <$> forM (Environment.lookupWithDefault mempty name buildNames) go
 where
  go =
    \case
      NType{} ->
        case Environment.lookup name buildTypeConstructors of
          Nothing -> do
            lift $ lift $ do
              path <- gets compilerCurrentPath
              tellErrors [MissingType name buildPath (ErrorLocation (principalPath path) loc)]
            return False
          Just entry -> do
            Build
              { buildTypeConstructors = curTCs
              , buildTraits = curTraits
              , buildAliases = curAliases
              , buildExportedNames = curExported
              } <-
              get
            if ( Environment.contains name curTCs
                   || Environment.contains name curTraits
                   || Environment.contains name curAliases
               )
              && Set.member name curExported
              then lift $ lift $ do
                path <- gets compilerCurrentPath
                tellErrors [DuplicateTypeName name "type" (ErrorLocation (principalPath path) loc)]
                throwError PreflightFailure
              else do
                insertTypeConstructor name entry
                return True
      NTrait{} ->
        case Environment.lookup name buildTraits of
          Nothing ->
            lift $ lift $ do
              path <- gets compilerCurrentPath
              tellErrors [MissingType name buildPath (ErrorLocation (principalPath path) loc)]
              return False
          Just entry -> do
            Build
              { buildTypeConstructors = curTCs
              , buildTraits = curTraits
              , buildAliases = curAliases
              , buildExportedNames = curExported
              } <-
              get
            if ( Environment.contains name curTraits
                   || Environment.contains name curTCs
                   || Environment.contains name curAliases
               )
              && Set.member name curExported
              then lift $ lift $ do
                path <- gets compilerCurrentPath
                tellErrors [DuplicateTypeName name "trait" (ErrorLocation (principalPath path) loc)]
                throwError PreflightFailure
              else do
                insertTrait name entry
                return True
      NTypeAlias{} ->
        case Environment.lookup name buildAliases of
          Nothing ->
            lift $ lift $ do
              path <- gets compilerCurrentPath
              tellErrors [MissingType name buildPath (ErrorLocation (principalPath path) loc)]
              return False
          Just AliasEntry{..} -> do
            forM_ (constructors aliasEntryType) (insertTypeName Build{..} loc)
            return True
      _ ->
        return False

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

dataConstructorEntry :: (Monad m) => a -> Set Name -> DataConstructor Parameter Kind (Type Parameter Kind) -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) (DataConstructorEntry a)
dataConstructorEntry loc constructorSet DataConstructor{..} = do
  (s, _) <- instantiateScheme constructorScheme
  pure $
    DataConstructorEntry
      { dataConstructorEntryMetaData = loc
      , dataConstructorEntryName = constructorName
      , dataConstructorEntryConstructor =
          DataConstructor
            { constructorScheme = normalizeScheme s
            , ..
            }
      , dataConstructorEntryConstructorSet = constructorSet
      }

{- | The hidden single constructor of a cotype.

A cotype @C<a, …>@ desugars to a single data constructor @$Cotype_C@ whose one
field is a record of thunks, one for each codata field @F@ (munged to @$_F@ and
wrapped in a @() ->@ delay):

> $Cotype_C : forall a …. { $_F : () -> φ, … } -> C<a, …>
-}
cotypeConstructor :: Name -> Kind -> [Parameter Kind] -> [CodataField Parameter Kind (Type Parameter Kind)] -> DataConstructor Parameter Kind (Type Parameter Kind)
cotypeConstructor name kind params fields =
  DataConstructor
    { constructorName = "$Cotype_" <> name
    , constructorArity = 1
    , constructorScheme = Forall (Set.fromList params) mempty (payloadType ~> cotypeType)
    }
 where
  cotypeType = case params of
    [] -> TConstructor kind name
    p : ps -> applyTypeArgs KType (TConstructor kind name) (TVariable <$> (p :| ps))
  payloadType = TRecord (TRow (foldr (\(n, t) acc -> RExtend n t acc) RNil thunkedFieldTypes))
  thunkedFieldTypes =
    [ ("$_" <> fieldName, TIntrinsic IUnit ~> schemeTypeBody fieldScheme)
    | CodataField{..} <- fields
    ]

collectTraits :: (Monad m) => Definition a Kind t -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectTraits =
  \case
    DTrait loc name TraitDefinition{..} -> do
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
     where
      entry =
        TraitEntry
          { traitEntryMetadata = loc
          , traitEntryName = name
          , traitEntryParameter = traitDefinitionParameter
          , traitEntryConstraints = traitDefinitionConstraints
          , traitEntryInterface = Environment.fromList (traitDefinitionInterfaceEntryToPair <$> traitDefinitionInterface)
          }
    -- Special case: Builtin$ module handling (see collectTypeConstructors)
    DImport _ (Path ["Builtin$"]) _ -> do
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
                        qualifiedInstanceNames (typeInstances name buildInstances)
                      Nothing ->
                        pure ()
                  Just TraitEntry{..} -> do
                    insertNameEntry (NTrait name)
                    insertTrait name TraitEntry{..}
                    qualifiedInstanceNames (traitInstances name buildInstances)
            | otherwise ->
                lift $ lift $ do
                  currentPath <- gets compilerCurrentPath
                  tellErrors [ImportNotInModule name path (ErrorLocation (principalPath currentPath) loc)]
           where
            qualifiedInstanceNames instances =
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
          _ ->
            pure ()
    -- Namespace imports are handled in collectImports and qualifiedImports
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

collectTraitsInterface :: (Monad m) => Definition a Kind t -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectTraitsInterface =
  \case
    DTrait loc name TraitDefinition{..} ->
      forM_ traitDefinitionInterface $
        \TraitDefinitionInterfaceEntry{..} -> do
          -- Check for undefined type constructors in the interface entry scheme
          -- Type constructors (uppercase names) must be defined in the module or imported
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

          -- The wildcard member list is resolved to the concrete interface
          -- member names by 'expandExports', so a bare trait export (@Trait@)
          -- still exports every member while @Trait()@ exports none.  Matching is
          -- scoped to the trait itself, so a member that shares its name with the
          -- trait is not exported by @Trait()@.
          insertExportedMember name traitDefinitionInterfaceEntryName
    -- Special case: Builtin$ module handling (see collectTypeConstructors)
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
                    forM_ names $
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
                    names
                      | ["*"] == members = Environment.names traitEntryInterface
                      | otherwise = members
            | otherwise ->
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

collectPlaceholders :: (Monad m) => Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectPlaceholders =
  \case
    DFunction _ name _ -> do
      insertNameEntry (NPlaceholder name)
      insertExportedName name
    DLet _ name _ -> do
      insertNameEntry (NPlaceholder name)
      insertExportedName name
    DFold _ name _ -> do
      insertNameEntry (NPlaceholder name)
      insertExportedName name
    _ ->
      pure ()

instantiateScheme :: (Monad m) => Scheme Parameter Kind (Type Parameter Kind) -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) (IndexedScheme, [(Name, TypeIndex Kind)])
instantiateScheme Forall{..} =
  lift $ lift $ do
    env <- instantiateTypeIndexes schemeTypeVariables
    s <-
      flip runReaderT (Environment.fromList env) $
        Forall
          <$> toIndexed schemeTypeVariables
          <*> toIndexed schemeTraits
          <*> toIndexed schemeTypeBody
    return (s, env)

instantiateType :: (Monad m) => Type Parameter Kind -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) IndexedType
instantiateType t = lift $ lift $ runReaderT (toIndexed t) mempty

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

collectImports :: (Monad m) => Definition a Kind () -> ReaderT (ExportList a) (StateT (Build a) (CompilerT a m)) ()
collectImports =
  \case
    -- Special case: Builtin$ module handling (see collectTypeConstructors)
    DImport _ (Path ["Builtin$"]) _ -> do
      pure ()
    DImport loc path imports -> do
      Build{..} <- lift $ lift $ importedBuild path
      forM_ imports $
        \case
          NameImport iloc name
            -- A name import may refer to a plain value/type name or to an
            -- exported member (a trait interface member such as @map@, or a
            -- lower-case constructor such as @mempty@).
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
      namespaces <- lift $ lift $ gets (configPackageNamespaces . compilerConfig)
      let qualifiedName name = principalPath buildPath <.> name
          fullPathName = principalPath buildPath
          -- Reverse the package namespace map to find the short (pre-prefix) path.
          -- E.g. "CoalContainers.Containers.Map" → "Containers.Map".
          -- This allows intra-package code that still references the short prefix
          -- (e.g. Containers.Map.insert) to resolve correctly in compilerNameStore.
          reverseNsMap =
            Map.fromList
              [ (ns <> "." <> m, m)
              | (_, ns, mods) <- namespaces
              , m <- mods
              ]
          shortPrefix = Map.lookup fullPathName reverseNsMap
      forM_ (buildExportedNames <> buildExportedMembers) $
        \exportedName ->
          forM_ (Environment.lookupWithDefault mempty exportedName buildNames) $
            \case
              NName name s -> do
                -- Data constructors are resolved by name from
                -- 'buildDataConstructors' (see 'lookupDataConstructor'), and the
                -- exhaustiveness checker compares the pattern names against the
                -- entry's sibling set, so a qualified constructor reference needs
                -- its own entry under the qualified name, with the sibling set
                -- qualified the same way.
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
                registerConstructor (principalPath buildPath) (qualifiedName name)
                -- Also register the short-form name so that intra-package code
                -- using the pre-prefix path (e.g. Containers.Map.insert) resolves.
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
    _ ->
      pure ()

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

insertNewName :: (Monad m) => Name -> a -> IndexedScheme -> CompilerT a m ()
insertNewName name loc s = do
  r <- insertNameC name s
  unless r $ do
    currentPath <- gets compilerCurrentPath
    tellErrors [NameAlreadyDefined name (ErrorLocation (principalPath currentPath) loc)]
    throwError PreflightFailure

{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types
Description: Type constructor collection and export expansion

Implements Steps 1–2 of the PrepareBuild pass:

1. **Type constructor collection**: Gathers all type definitions (@DType@ and
   @DCotype@) with their kinds, and processes type/trait imports from other
   modules (tracking import sources to detect conflicts).
2. **Export expansion**: Resolves wildcard export member lists (@Type(*)@ ->
   @Type(A, B, C)@) to explicit member lists. Runs after type constructors are
   registered and before data constructors are collected, so the export list
   gates constructor visibility.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Types (
  collectTypeConstructors,
  checkIfExistingKind,
  insertTypeName,
  dataConstructorEntry,
  expandExports,
  traitInterfaces,
  requestedConstructors,
  unexportedConstructors,
  instantiateScheme,
  isCotype,
) where

import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build (Build (..))
import qualified Coal.Compiler.Build as Build
import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Builtin.Names (builtinNames)
import Coal.Compiler.Error
import Coal.Compiler.Journal (tellErrors)
import Coal.Compiler.KindEnvironment (importedBuild)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Builtins (insertBuiltins)
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad (
  PrepareM,
  insertCodataField,
  insertDataConstructor,
  insertExportedName,
  insertNameEntry,
  insertTrait,
  insertTypeConstructor,
 )
import Coal.Compiler.Pass.PhaseTypeChecking.TypeVariables (collectTypeConstructorNames, collectTypeVarNames)
import Coal.Compiler.Stack
import Coal.Compiler.State
import Coal.Language
import Coal.Language.Codata.Field (CodataField (..))
import Coal.Language.Definition (CotypeDefinition (..), Definition (..), TypeDefinition (..))
import Coal.Language.Module (ExportList (..))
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
import Control.Monad.State (StateT, get, gets, modify)
import Control.Monad.Trans (lift)
import Data.Data (Data)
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

-- | Step 0: Insert built-in type and data constructors (List, Zero, Succ).
insertBuiltinsStep :: (Monad m, Monoid a) => PrepareM a m ()
insertBuiltinsStep = insertBuiltins

{- | Step 1: Collect type constructors.

Must happen first because data constructors reference their parent type.
Tracks import sources to detect conflicts (same name from different modules).
-}
collectTypeConstructors :: (Monad m, Monoid a) => Map Name Path -> Definition a Kind () -> PrepareM a m (Map Name Path)
collectTypeConstructors importSources =
  \case
    DCotype loc name CotypeDefinition{..} -> do
      checkIfExistingKind loc name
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
      let declaredParams = Set.fromList (parameterName <$> typeDefinitionParameters)
      forM_ typeDefinitionConstructors $ \ctor -> do
        let scheme_ = constructorScheme ctor
        let schemeVars = Set.map parameterName (schemeTypeVariables scheme_)
        let allowedVars = declaredParams <> schemeVars
        let usedVars = collectTypeVarNames (schemeTypeBody scheme_)
        let unboundVars = usedVars Set.\\ allowedVars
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
                return (Map.insert name path sources)
        | otherwise ->
            return sources
      _ ->
        return sources

insertTypeName :: (Monad m) => Build a -> a -> Name -> PrepareM a m Bool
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
  PrepareM a m ()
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
expandExports :: (Monad m) => Map Name [Name] -> PrepareM a m (ExportList a)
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

A cotype desugars to a single hidden constructor whose name is @"$Cotype_"@
prefixed with the cotype name (see 'cotypeConstructor').  The user-visible
"members" of a cotype are its fields, which live in 'typeConstructorEntryMembers'
rather than in 'typeConstructorEntryDataConstructors'.
-}
isCotype :: TypeConstructorEntry a -> Bool
isCotype TypeConstructorEntry{..} =
  case typeConstructorEntryDataConstructors of
    [ctor] -> "$Cotype_" `isPrefixOf` ctor
    _ -> False

dataConstructorEntry :: (Monad m) => a -> Set Name -> DataConstructor Parameter Kind (Type Parameter Kind) -> PrepareM a m (DataConstructorEntry a)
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

instantiateScheme :: (Monad m) => Scheme Parameter Kind (Type Parameter Kind) -> PrepareM a m (IndexedScheme, [(Name, TypeIndex Kind)])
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

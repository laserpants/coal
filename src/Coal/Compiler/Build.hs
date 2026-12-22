{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}

{- |
Module: Coal.Compiler.Build
Description: Build state and environment management for the Coal compiler

This module defines the Build data structure, which serves as the central
repository for compiler state during compilation. It accumulates information
about types, names, instances, and dependencies as modules are processed.

The Build structure contains:
- Name environments for value and type bindings
- Type constructor and data constructor registries
- Trait and instance databases
- Qualified name mappings
- Kernel IR type information
- Module dependencies and compilation artifacts
-}
module Coal.Compiler.Build (
  -- * Types
  Build (..),
  InstanceMap,

  -- * Build construction
  emptyBuild,

  -- * Path and hash operations
  setBuildPath,
  setBuildBitcode,
  setBuildKernelInterface,
  setBuildHash,
  setBuildConfigHash,
  insertHash,

  -- * Name entry operations
  overBuildNames,
  insertBuildNameEntry,
  removeBuildNamePlaceholder,
  replaceBuildNameEntry,

  -- * Export operations
  insertBuildExportedName,
  insertBuildExportedMember,

  -- * Data constructor operations
  overBuildDataConstructors,
  insertBuildDataConstructor,

  -- * Type constructor operations
  insertBuildTypeConstructor,

  -- * Fold operations
  insertBuildFold,
  insertBuildFoldExprDeps,
  insertBuildFoldPatternDeps,

  -- * Trait operations
  insertBuildTrait,

  -- * Instance operations
  insertBuildInstance,

  -- * Type alias operations
  insertBuildAlias,

  -- * Codata field operations
  insertBuildCodataField,

  -- * Qualified names
  setQualifiedNames,

  -- * Utility functions
  extractTypeEnvironment,
) where

import Coal.Common.Environment (Environment (..))
import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build.Hash256 (Hash256 (..))
import Coal.Compiler.Build.NameEntry
import Coal.Kernel.Language.Interface (ObjectInterface)
import Coal.Language (IndexedScheme, IndexedType)
import Coal.Language.Module.Path (Path (..))
import Control.Monad.State (execState, modify)
import Crypto.Hash (hash)
import Data.Binary (Binary)
import Data.ByteString (ByteString)
import Data.List (nubBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Extras (Name, Set, forM_)
import GHC.Generics (Generic)

-- -----------------------------------------------------------------------------

-- * Types

type InstanceMap a = Map IndexedType a

{- | Build state containing all accumulated compiler information.

The Build structure is the main accumulator for compiler state, storing
information collected during compilation phases:

- 'buildPath': Current module path being compiled
- 'buildNames': Environment mapping names to their entries (values, types, traits, etc.)
- 'buildExportedNames': Set of names exported from the module
- 'buildExportedMembers': Set of exported data constructors and trait interface members
- 'buildFolds': Set that contains the names of all fold definitions
- 'buildFoldExprDeps': Map from fold name to expression-level dependencies
- 'buildFoldPatternDeps': Map from fold name to @-pattern (structural recursion) dependencies
- 'buildDataConstructors': Data constructor information
- 'buildTypeConstructors': Type constructor information (arities, kinds)
- 'buildTraits': Trait (typeclass) definitions
- 'buildInstances': Trait instance implementations, indexed by trait name and type
- 'buildAliases': Type alias definitions
- 'buildDependencies': List of module dependencies
- 'buildQualifiedNames': Mapping from unqualified to qualified names
- 'buildBitcode': LLVM bitcode output (if generated)
- 'buildHash': Source hash for incremental compilation
- 'buildConfigHash': Configuration hash for cache invalidation on config changes
- 'buildKernelNames': Kernel IR type environment
- 'buildKernelIRTypes': LLVM IR type mappings
- 'buildKernelConstructors': Constructor tag mappings
-}
data Build a = Build
  { buildPath :: Path
  , buildNames :: Environment [NameEntry]
  , buildExportedNames :: Set Name
  , buildExportedMembers :: Set Name
  , buildFolds :: Set Name
  , buildFoldExprDeps :: Map Name (Set Name)
  , buildFoldPatternDeps :: Map Name (Set Name)
  , buildDataConstructors :: Environment (DataConstructorEntry a)
  , buildTypeConstructors :: Environment (TypeConstructorEntry a)
  , buildTraits :: Environment (TraitEntry a)
  , buildInstances :: Environment (InstanceMap (InstanceEntry a))
  , buildAliases :: Environment (AliasEntry a)
  , buildCodataFields :: Environment (CodataFieldEntry a)
  , buildDependencies :: [Path]
  , buildQualifiedNames :: Environment Name
  , buildBitcode :: Maybe ByteString
  , buildHash :: Maybe Hash256
  , buildConfigHash :: Maybe Hash256
  , buildKernelInterface :: Map Name ObjectInterface
  }
  deriving (Show, Eq, Ord, Generic, Functor, Foldable, Traversable)

instance (Binary a) => Binary (Build a)

-- -----------------------------------------------------------------------------

-- * Build construction

-- | Create an empty Build with all fields initialized to default values
emptyBuild :: Build a
emptyBuild =
  Build
    { buildPath = Path []
    , buildNames = mempty
    , buildExportedNames = mempty
    , buildExportedMembers = mempty
    , buildFolds = mempty
    , buildFoldExprDeps = mempty
    , buildFoldPatternDeps = mempty
    , buildDataConstructors = mempty
    , buildTypeConstructors = mempty
    , buildTraits = mempty
    , buildInstances = mempty
    , buildAliases = mempty
    , buildCodataFields = mempty
    , buildDependencies = mempty
    , buildQualifiedNames = mempty
    , buildBitcode = Nothing
    , buildHash = Nothing
    , buildConfigHash = Nothing
    , buildKernelInterface = mempty
    }

-- -----------------------------------------------------------------------------

-- * Path and hash operations

-- | Update the current module path
setBuildPath :: Path -> Build a -> Build a
setBuildPath newBuildPath Build{..} =
  Build
    { buildPath = newBuildPath
    , ..
    }

-- | Set the LLVM bitcode output
setBuildBitcode :: ByteString -> Build a -> Build a
setBuildBitcode newBuildBitcode Build{..} =
  Build
    { buildBitcode = Just newBuildBitcode
    , ..
    }

-- | Set the serialized kernel module interface used for cross-module codegen
setBuildKernelInterface :: Map Name ObjectInterface -> Build a -> Build a
setBuildKernelInterface newBuildKernelInterface Build{..} =
  Build
    { buildKernelInterface = newBuildKernelInterface
    , ..
    }

-- | Set the source hash for incremental compilation
setBuildHash :: Hash256 -> Build a -> Build a
setBuildHash newBuildHash Build{..} =
  Build
    { buildHash = Just newBuildHash
    , ..
    }

-- | Compute and set the source hash from source text
insertHash :: Text -> Build a -> Build a
insertHash source = setBuildHash (Hash256 (hash (Text.encodeUtf8 source)))

-- | Set the configuration hash for cache invalidation
setBuildConfigHash :: Hash256 -> Build a -> Build a
setBuildConfigHash newBuildConfigHash Build{..} =
  Build
    { buildConfigHash = Just newBuildConfigHash
    , ..
    }

-- -----------------------------------------------------------------------------

-- * Name entry operations

-- | Apply a function to the name environment
overBuildNames :: (Environment [NameEntry] -> Environment [NameEntry]) -> Build a -> Build a
overBuildNames f Build{..} =
  Build
    { buildNames = f buildNames
    , ..
    }

{- | Check if two name entries refer to the same name.

Used for deduplication when inserting name entries. Two entries are considered
equal if they have the same constructor and the same name, regardless of their
associated data (schemes, types, etc.).
-}
isSameNameEntry :: NameEntry -> NameEntry -> Bool
isSameNameEntry a b =
  case (a, b) of
    (NName n1 _, NName n2 _)
      | n1 == n2 -> True
    (NType n1 _, NType n2 _)
      | n1 == n2 -> True
    (NTrait n1, NTrait n2)
      | n1 == n2 -> True
    (NTypeAlias n1, NTypeAlias n2)
      | n1 == n2 -> True
    (NPlaceholder n1, NPlaceholder n2)
      | n1 == n2 -> True
    (_, _) ->
      False

-- | Insert a name entry, deduplicating if an equivalent entry already exists
insertBuildNameEntry :: NameEntry -> Build a -> Build a
insertBuildNameEntry entry =
  overBuildNames (Environment.adjust (nubBy isSameNameEntry) name . Environment.insertWith (<>) name [entry])
 where
  name = nameOf entry

-- | Remove a placeholder entry for a given name
removeBuildNamePlaceholder :: Name -> Build a -> Build a
removeBuildNamePlaceholder name =
  overBuildNames (Environment.adjust (filter (/= NPlaceholder name)) name)

-- | Replace an existing name entry with a new one, removing any placeholder
replaceBuildNameEntry :: NameEntry -> Build a -> Build a
replaceBuildNameEntry entry =
  removeBuildNamePlaceholder name . insertBuildNameEntry entry
 where
  name = nameOf entry

-- -----------------------------------------------------------------------------

-- * Export operations

-- | Apply a function to the exported names set
overBuildExportedNames :: (Set Name -> Set Name) -> Build a -> Build a
overBuildExportedNames f Build{..} =
  Build
    { buildExportedNames = f buildExportedNames
    , ..
    }

-- | Mark a name as exported from the module
insertBuildExportedName :: Name -> Build a -> Build a
insertBuildExportedName name = overBuildExportedNames (Set.insert name)

-- | Apply a function to the exported members set
overBuildExportedMembers :: (Set Name -> Set Name) -> Build a -> Build a
overBuildExportedMembers f Build{..} =
  Build
    { buildExportedMembers = f buildExportedMembers
    , ..
    }

{- | Mark @name@ as an exported /member/ of the module.

Members are data constructors and trait interface members.  They are tracked
separately from 'buildExportedNames' because a member can share its name with
its owning type (@type Thing = Thing(int32)@): keeping the two sets apart lets
an importer distinguish "the type @Thing@ is exported" from "the constructor
@Thing@ is exported".
-}
insertBuildExportedMember :: Name -> Build a -> Build a
insertBuildExportedMember name = overBuildExportedMembers (Set.insert name)

-- -----------------------------------------------------------------------------

-- * Data constructor operations

-- | Apply a function to the data constructor environment
overBuildDataConstructors :: (Environment (DataConstructorEntry a) -> Environment (DataConstructorEntry a)) -> Build a -> Build a
overBuildDataConstructors f Build{..} =
  Build
    { buildDataConstructors = f buildDataConstructors
    , ..
    }

-- | Register a data constructor
insertBuildDataConstructor :: Name -> DataConstructorEntry a -> Build a -> Build a
insertBuildDataConstructor name = overBuildDataConstructors . Environment.insert name

-- -----------------------------------------------------------------------------

-- * Type constructor operations

-- | Apply a function to the type constructor environment
overBuildTypeConstructors :: (Environment (TypeConstructorEntry a) -> Environment (TypeConstructorEntry a)) -> Build a -> Build a
overBuildTypeConstructors f Build{..} =
  Build
    { buildTypeConstructors = f buildTypeConstructors
    , ..
    }

-- | Register a type constructor
insertBuildTypeConstructor :: Name -> TypeConstructorEntry a -> Build a -> Build a
insertBuildTypeConstructor name = overBuildTypeConstructors . Environment.insert name

-- -----------------------------------------------------------------------------

-- * Fold operations

-- | Apply a function to the fold environment
overBuildFolds :: (Set Name -> Set Name) -> Build a -> Build a
overBuildFolds f Build{..} =
  Build
    { buildFolds = f buildFolds
    , ..
    }

-- | Register a top-level fold
insertBuildFold :: Name -> Build a -> Build a
insertBuildFold name = overBuildFolds (Set.insert name)

{- | Record the expression-level dependencies of a top-level fold.

A fold's @-patterns may validly reference other top-level folds (structural
recursion, bounded by pattern matching). Those references are not part of this
map. Any reference that appears in the fold's clause /expression/ bodies is an
ordinary (potentially cyclic) call and is recorded so that the call-cycle
checker may reject expression-level recursion among folds.
-}
insertBuildFoldExprDeps :: Name -> Set Name -> Build a -> Build a
insertBuildFoldExprDeps name deps Build{..} =
  Build
    { buildFoldExprDeps = Map.insert name deps buildFoldExprDeps
    , ..
    }

{- | Record the @-pattern (structural recursion) dependencies of a top-level
fold.

A fold's clause /patterns/ may reference other top-level folds through
@-patterns (a fold name applied in a guarded constructor position, e.g.
@encode_array@). Such references are structural recursion calls: the invoked
fold is applied to a subterm bound by destructuring, so they are the only kind
of call edge that may legitimately form a cycle. They are recorded separately
from 'insertBuildFoldExprDeps' so that the call-cycle checker can allow purely
structural cycles while rejecting mixed ones.
-}
insertBuildFoldPatternDeps :: Name -> Set Name -> Build a -> Build a
insertBuildFoldPatternDeps name deps Build{..} =
  Build
    { buildFoldPatternDeps = Map.insert name deps buildFoldPatternDeps
    , ..
    }

-- -----------------------------------------------------------------------------

-- * Trait operations

-- | Apply a function to the trait environment
overBuildTraits :: (Environment (TraitEntry a) -> Environment (TraitEntry a)) -> Build a -> Build a
overBuildTraits f Build{..} =
  Build
    { buildTraits = f buildTraits
    , ..
    }

-- | Register a trait definition
insertBuildTrait :: Name -> TraitEntry a -> Build a -> Build a
insertBuildTrait name = overBuildTraits . Environment.insert name

-- -----------------------------------------------------------------------------

-- * Instance operations

-- | Apply a function to the instance environment
overBuildInstances :: (Environment (InstanceMap (InstanceEntry a)) -> Environment (InstanceMap (InstanceEntry a))) -> Build a -> Build a
overBuildInstances f Build{..} =
  Build
    { buildInstances = f buildInstances
    , ..
    }

{- | Register a trait instance implementation.
Instances are indexed by trait name and implementing type, allowing efficient
lookup during dictionary resolution.
-}
insertBuildInstance :: Name -> IndexedType -> InstanceEntry a -> Build a -> Build a
insertBuildInstance name t entry = overBuildInstances (Environment.alter (Just . f) name)
 where
  f =
    \case
      Nothing ->
        Map.singleton t entry
      Just m ->
        Map.insert t entry m

-- -----------------------------------------------------------------------------

-- * Type alias operations

-- | Apply a function to the type alias environment
overBuildAliases :: (Environment (AliasEntry a) -> Environment (AliasEntry a)) -> Build a -> Build a
overBuildAliases f Build{..} =
  Build
    { buildAliases = f buildAliases
    , ..
    }

-- | Register a type alias definition
insertBuildAlias :: Name -> AliasEntry a -> Build a -> Build a
insertBuildAlias name = overBuildAliases . Environment.insert name

overBuildCodataFields :: (Environment (CodataFieldEntry a) -> Environment (CodataFieldEntry a)) -> Build a -> Build a
overBuildCodataFields f Build{..} =
  Build
    { buildCodataFields = f buildCodataFields
    , ..
    }

-- | Register a codata field (destructor), mapping it to its owning cotype.
insertBuildCodataField :: Name -> CodataFieldEntry a -> Build a -> Build a
insertBuildCodataField name = overBuildCodataFields . Environment.insert name

-- -----------------------------------------------------------------------------

-- * Qualified names

-- | Set the mapping from unqualified to qualified names
setQualifiedNames :: Environment Name -> Build a -> Build a
setQualifiedNames names Build{..} =
  Build
    { buildQualifiedNames = names
    , ..
    }

-- -----------------------------------------------------------------------------

-- * Utility functions

{- | Extract the type environment (value name to type scheme mappings).
Collects all value bindings (NName entries) from the name environment,
creating a mapping from names to their type schemes. This is used during
type checking and inference to look up the types of values.
-}
extractTypeEnvironment :: Build a -> Environment IndexedScheme
extractTypeEnvironment Build{..} =
  flip execState mempty $ do
    forM_ (concat $ Environment.elems buildNames) $
      \case
        NName name s ->
          modify (Environment.insert name s)
        _ ->
          pure ()

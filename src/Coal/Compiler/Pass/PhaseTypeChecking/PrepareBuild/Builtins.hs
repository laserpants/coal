{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Builtins (
  insertBuiltins,
) where

import Coal.Compiler.Build.NameEntry
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad
import Coal.Language
import qualified Data.Set as Set

insertBuiltins :: (Monad m, Monoid a) => PrepareM a m ()
insertBuiltins = do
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

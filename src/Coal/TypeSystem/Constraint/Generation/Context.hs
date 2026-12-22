{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}

module Coal.TypeSystem.Constraint.Generation.Context (
  ConstraintsGenContext (..),
  overConstraintsGenMonomorphicSet,
  emptyConstraintsGenContext,
) where

import Coal.Common.Environment (Environment (..))
import Coal.Language (CodataField, DataConstructor (..), IndexedType, Kind, Parameter, Type, TypeIndex)
import Coal.TypeSystem.Constraint (Monomorphic (..))

data ConstraintsGenContext g o a t = ConstraintsGenContext
  { constraintsGenContextMonomorphicSet :: Monomorphic (o a)
  , constraintsGenContextDataConstructors :: Environment (DataConstructor TypeIndex Kind IndexedType)
  , constraintsGenContextTypeConstructors :: Environment Kind
  , constraintsGenContextCodataFields :: Environment (Type Parameter Kind, CodataField Parameter Kind (Type Parameter Kind))
  }
  deriving (Show, Eq, Ord)

emptyConstraintsGenContext :: (Ord (o a)) => ConstraintsGenContext g o a t
emptyConstraintsGenContext =
  ConstraintsGenContext
    { constraintsGenContextMonomorphicSet = mempty
    , constraintsGenContextDataConstructors = mempty
    , constraintsGenContextTypeConstructors = mempty
    , constraintsGenContextCodataFields = mempty
    }

{-# INLINE overConstraintsGenMonomorphicSet #-}
overConstraintsGenMonomorphicSet :: (Monomorphic (o a) -> Monomorphic (o a)) -> ConstraintsGenContext g o a t -> ConstraintsGenContext g o a t
overConstraintsGenMonomorphicSet fn ConstraintsGenContext{..} =
  ConstraintsGenContext
    { constraintsGenContextMonomorphicSet = fn constraintsGenContextMonomorphicSet
    , ..
    }

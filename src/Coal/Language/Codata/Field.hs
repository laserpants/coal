{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE StrictData #-}

{- |
Module: Coal.Language.Codata.Field

Codata field representation.
-}
module Coal.Language.Codata.Field (CodataField (..)) where

import Coal.Language.Type.Scheme (Scheme (..))
import Data.Binary (Binary)
import Data.Data (Data, Typeable)
import Extras (Name)
import GHC.Generics (Generic)

-- | Codata field
data CodataField o k t = CodataField
  { fieldName :: Name
  , fieldScheme :: Scheme o k t
  }
  deriving
    ( Show
    , Eq
    , Ord
    , Read
    , Foldable
    , Data
    , Typeable
    , Generic
    )

instance (Binary t, Binary (o k)) => Binary (CodataField o k t)

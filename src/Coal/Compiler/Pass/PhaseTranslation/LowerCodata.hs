{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Codata value lowering.

Desugars each codata value into a single-constructor data value whose payload
is a record of thunks:

@
{ F = e, … }  →  $Cotype_C({ $_F = fn(()) => e, … })
@

Field selection (the destructor) then forces the thunk by matching the hidden
constructor and applying the selected field to unit:

@
x.F  →  match(x) { | $Cotype_C(r) => r.$_F(()) }
@

The hidden constructor @$Cotype_C@ keeps the nominal cotype type (so recursion
through the cotype still type-checks and lowers), while selecting a field later
forces the thunk. This pass runs after type inference, so the cotype name is
read from the value's own type annotation.
-}
module Coal.Compiler.Pass.PhaseTranslation.LowerCodata (
  passLowerCodata,
) where

import qualified Coal.Common.Environment as Environment
import Coal.Common.Label (Label (..))
import Coal.Common.Supply (freshName, supplied)
import Coal.Compiler.Build (Build (..))
import Coal.Compiler.Build.NameEntry (DataConstructorEntry (..))
import Coal.Compiler.Pass (Pass (..))
import Coal.Compiler.Stack (CompilerT, getCurrentBuildC)
import Coal.Language
import Data.Char (isUpper)
import Data.Data (Data)
import Data.Generics.Uniplate.Data (transformBiM)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Extras (Dictionary, Name)

passLowerCodata :: (Monad m, Data a) => Pass a m (Module a Kind IndexedType) (Module a Kind IndexedType)
passLowerCodata = Pass{runPass = transformBiM lowerCodata}

lowerCodata :: (Monad m, Data a) => Expression a Kind IndexedType -> CompilerT a m (Expression a Kind IndexedType)
lowerCodata =
  \case
    ECodata loc t fields ->
      pure $
        let thunkedFields = Map.mapKeys ("$_" <>) (Map.map (makeThunk loc) fields)
            payloadType = codataRecordType thunkedFields
            ctorName = codataConstructorName t
            ctor = EConstructor loc (Label (payloadType ~> t) ctorName)
            record = ERecord loc payloadType thunkedFields Nothing
         in EApplication loc t ctor (record :| [])
    ESelect loc (Label t name) e
      | isUpper (Text.head name) -> do
          Build{buildDataConstructors = ctors} <- getCurrentBuildC
          let ctorName = codataConstructorName (typeOf e)
          case Environment.lookup ctorName ctors of
            Nothing ->
              pure (ESelect loc (Label t name) e)
            Just (DataConstructorEntry _ _ (DataConstructor _ _ ctorScheme) _) -> do
              binder <- supplied (freshName "codata")
              let payloadType = constructorArgType (schemeTypeBody ctorScheme)
                  recordVar = EVariable loc (Label payloadType binder)
                  thunkType = TIntrinsic IUnit ~> t
                  getField = ESelect loc (Label thunkType ("$_" <> name)) recordVar
                  body = EApplication loc t getField (ELiteral loc LUnit :| [])
                  clause = EClause loc (PConstructor loc (Label (typeOf e) ctorName) [PVariable loc (Label payloadType binder)]) (CPlain loc [] body :| [])
               in pure (EMatch loc t e (clause :| []))
    e ->
      pure e

-- | Wrap a field value in a unit-thunk: @fn(()) => e@.
makeThunk :: a -> Expression a Kind IndexedType -> Expression a Kind IndexedType
makeThunk loc e = ELambda loc (PLiteral loc LUnit :| []) e

codataConstructorName :: IndexedType -> Name
codataConstructorName t = "$Cotype_" <> fromMaybe (error "codata value has no head constructor") (headConstructor t)

-- | The structural record type of a codata value's thunked fields.
codataRecordType :: (Data a) => Dictionary (Expression a Kind IndexedType) -> IndexedType
codataRecordType fields = TRecord (TRow (fromDictionary (typeOf <$> fields) RNil))

-- | The payload (record) type taken by a cotype's hidden constructor.
constructorArgType :: IndexedType -> IndexedType
constructorArgType (TArrow arg _) = arg
constructorArgType _ = error "cotype constructor does not take a single argument"

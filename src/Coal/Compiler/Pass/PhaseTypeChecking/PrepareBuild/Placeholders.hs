{-# LANGUAGE LambdaCase #-}

{- |
Module: Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Placeholders
Description: Placeholder collection

Implements Step 9 of the PrepareBuild pass:

9. **Placeholder collection**: Creates entries for definitions that will be
   type-checked later.
-}
module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Placeholders (
  collectPlaceholders,
) where

import Coal.Compiler.Build.NameEntry (NameEntry (..))
import Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Monad (
  PrepareM,
  insertExportedName,
  insertNameEntry,
 )
import Coal.Language.Definition (Definition (..))
import Coal.Language.Type.Kind (Kind (..))

{- | Step 9: Collect function/let placeholders.

Creates entries for definitions that will be type-checked later.
-}
collectPlaceholders :: (Monad m) => Definition a Kind () -> PrepareM a m ()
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

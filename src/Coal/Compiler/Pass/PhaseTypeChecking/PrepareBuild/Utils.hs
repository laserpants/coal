module Coal.Compiler.Pass.PhaseTypeChecking.PrepareBuild.Utils (
  importedBuild,
) where

import qualified Coal.Common.Environment as Environment
import Coal.Compiler.Build (Build (..), emptyBuild)
import Coal.Compiler.Stack (CompilerT)
import Coal.Compiler.State (compilerModules)
import Coal.Language.Module.Path (Path (..), principalPath)
import Control.Monad.State (gets)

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

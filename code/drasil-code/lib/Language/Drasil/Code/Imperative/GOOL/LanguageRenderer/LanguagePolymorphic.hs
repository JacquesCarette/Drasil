module Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.LanguagePolymorphic (
  -- * Common Syntax
  makefile, noRunIfLib
) where

import Drasil.FileHandling (FileLayout)
import Drasil.GOOL (ProgData)

import Drasil.Metadata.Software.FileNames (makefileName)

import Language.Drasil.Choices (ImplementationType(..))
import Language.Drasil.Code.Imperative.Build.AST (BuildConfig, Runnable,
  DocConfig)
import Language.Drasil.Code.Imperative.Build.Import (buildMakefile)
import Language.Drasil.SoftwareDossier.SoftwareDossierSym (sdsFromData)
import Language.Drasil.Code.SourceManifest (SourceManifest)

-- | Defines a Makefile.
makefile :: (Applicative r) => Maybe BuildConfig -> Maybe Runnable ->
  Maybe DocConfig -> SourceManifest -> ProgData -> r FileLayout
makefile bc r d s p = sdsFromData makefileName (buildMakefile d bc r s p)

-- | Changes a 'Runnable' to 'Nothing' if the user chose 'Library' for the 'ImplementationType'.
noRunIfLib :: ImplementationType -> Maybe Runnable -> Maybe Runnable
noRunIfLib Library _ = Nothing
noRunIfLib Program r = r

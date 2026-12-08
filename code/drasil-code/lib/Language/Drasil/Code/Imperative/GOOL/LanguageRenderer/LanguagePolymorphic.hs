module Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.LanguagePolymorphic (
  -- * Common Syntax
  makefile, noRunIfLib, doxDocConfig,
  docIfEnabled
) where

import Drasil.FileHandling (FileLayout)
import Drasil.GOOL (ProgData)

import Drasil.Metadata.Software.FileNames (doxConfigName, makefileName)

import Language.Drasil.Choices (Comments, ImplementationType(..))
import Language.Drasil.Code.Imperative.Build.AST (BuildConfig, Runnable,
  DocConfig, doxygenDocConfig)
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

-- | A DocConfig for Doxygen documentation.
doxDocConfig :: DocConfig
doxDocConfig = doxygenDocConfig doxConfigName

-- | Returns Nothing if no comments are enabled.
docIfEnabled :: [Comments] -> DocConfig -> Maybe DocConfig
docIfEnabled [] _ = Nothing
docIfEnabled _ d = Just d

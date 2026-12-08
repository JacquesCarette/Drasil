module Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.LanguagePolymorphic (
  -- * Common Syntax
  doxConfig, readMe, makefile, noRunIfLib, doxDocConfig,
  docIfEnabled
) where

import Text.PrettyPrint.HughesPJ (Doc)

import Drasil.FileHandling (FileLayout)
import Drasil.GOOL (ProgData)

import Drasil.Metadata.Software.FileNames (doxConfigName, makefileName,
  readMeName)

import Language.Drasil.Choices (Comments, ImplementationType(..), Verbosity)
import Language.Drasil.Code.Imperative.Doxygen.Import (makeDoxConfig)
import Language.Drasil.Code.Imperative.Build.AST (BuildConfig, Runnable,
  DocConfig, doxygenDocConfig)
import Language.Drasil.Code.Imperative.Build.Import (buildMakefile)
import Language.Drasil.SoftwareDossier.SoftwareDossierSym (
    SoftwareDossierSym(unReprDoc), sdsFromData)
import Language.Drasil.Code.SourceManifest (SourceManifest)
import Language.Drasil.Code.Imperative.README.Core (ReadMeInfo(..), makeReadMe)

-- | Defines a Doxygen configuration file.
doxConfig :: (SoftwareDossierSym r, Applicative r) => r Doc -> String ->
  SourceManifest -> Verbosity -> r FileLayout
doxConfig opt pName s v = sdsFromData doxConfigName (makeDoxConfig pName s
  (unReprDoc opt) v)

-- | Defines a markdown file.
readMe :: (Applicative r) => ReadMeInfo -> r FileLayout
readMe rmi= sdsFromData readMeName (makeReadMe rmi)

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

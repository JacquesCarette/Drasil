{-# LANGUAGE QuasiQuotes #-}

-- | Defines a package extension for GOOL, with functions for packaging a GOOL
-- program in a full "Software Dossier" (i.e., with non-source-code files).
module Language.Drasil.SoftwareDossier.SoftwareDossierSym (
  -- Typeclasses
  SoftwareDossierSym(..),
  -- Functions
  sdsFromData
) where

import Text.PrettyPrint.HughesPJ (Doc)

import Drasil.FileHandling (FileLayout, file, ps)
import Drasil.GOOL (ProgData)

import Language.Drasil.Choices (Comments, ImplementationType, Verbosity)
import Language.Drasil.Code.Imperative.README.Core (ReadMeInfo(..))
import Language.Drasil.Code.SourceManifest (SourceManifest)

-- | Members of this class must have a doxygen configuration, ReadMe file,
-- omptimize doxygen document, information necessary for a makefile, and
-- auxiliary helper documents
class SoftwareDossierSym r where
  doxConfig :: String -> SourceManifest -> Verbosity -> Maybe (r FileLayout)
  readMe ::  ReadMeInfo -> r FileLayout

  optimizeDox :: r Doc

  makefile :: [FilePath] -> ImplementationType -> [Comments] -> SourceManifest ->
    ProgData -> r FileLayout

  unReprDoc :: r Doc -> Doc

sdsFromData :: Applicative r => FilePath -> Doc -> r FileLayout
sdsFromData fp d = pure $ file [ps|{fp}|] d

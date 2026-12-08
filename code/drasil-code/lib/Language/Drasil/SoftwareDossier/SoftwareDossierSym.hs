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

import Language.Drasil.Choices (ImplementationType)
import Language.Drasil.Code.Imperative.Build.AST (DocConfig)
import Language.Drasil.Code.SourceManifest (SourceManifest)

-- | Members of this class must have a doxygen configuration, ReadMe file,
-- omptimize doxygen document, information necessary for a makefile, and
-- auxiliary helper documents
class SoftwareDossierSym r where
  makefile :: [FilePath] -> ImplementationType -> Maybe DocConfig -> SourceManifest ->
    ProgData -> r FileLayout

sdsFromData :: Applicative r => FilePath -> Doc -> r FileLayout
sdsFromData fp d = pure $ file [ps|{fp}|] d

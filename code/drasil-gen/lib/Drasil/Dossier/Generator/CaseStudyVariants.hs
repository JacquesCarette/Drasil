{-# LANGUAGE QuasiQuotes #-}
-- | Case study variants.
--
-- Each case study is expected to generate files in a specific pattern that the
-- main `code/Makefile` expects for (a) testing and (b) website deployment.
module Drasil.Dossier.Generator.CaseStudyVariants
  ( caseStudyMainSRS,
    caseStudyMainSRSWCode,
    caseStudyMainSRSWCodeZoo,
  )
where

import Control.Lens ((^.))
import GHC.IO.Encoding (setLocaleEncoding, utf8)

import Drasil.FileHandling (FileLayout, OverwritePolicy(..), directory, localPath, ps,
  writeFiles)
import Drasil.SRS (SRSDecl, SmithEtAlSRS, genSmithEtAlSrs, typeCheckSI)
import Language.Drasil.Code (Choices)
import Drasil.System (HasProjectName(..))

import Drasil.Dossier.Generator.Code (genCode, genCodeZoo)

-- | Internal: Set system locale encoding to UTF-8.
setSystemLocale :: IO ()
setSystemLocale = setLocaleEncoding utf8

{-# DEPRECATED setSystemLocale
  "Use `concretizeAndWrite` instead of directly setting system locale before file-writing." #-}

-- | Internal: Generate documents and construct the SRS directory layout
-- structure (and debug data) for an example.
writeSmithEtAlSrs :: SmithEtAlSRS -> SRSDecl -> String -> IO [FileLayout]
writeSmithEtAlSrs syst srsDecl srsFileName = do
  typeCheckSI syst -- FIXME: This should be done on `System` creation *or* chunk creation!
  pure $ genSmithEtAlSrs syst srsDecl srsFileName

-- | A case study that only outputs an SRS in each of our supported variants.
caseStudyMainSRS :: SmithEtAlSRS -> SRSDecl -> String -> IO ()
caseStudyMainSRS syst srsDecl srsFileName = do
  setSystemLocale
  let exampleName = syst ^. projRepoName
  docLayouts <- writeSmithEtAlSrs syst srsDecl srsFileName
  writeFiles OverwriteAllowed localPath $ directory [ps|{exampleName}|] docLayouts

-- | A case study that outputs both an SRS in each of our supported variants as
-- well as a single chosen software artifact in optionally many programming
-- languages.
caseStudyMainSRSWCode :: SmithEtAlSRS -> SRSDecl -> String -> Choices -> IO ()
caseStudyMainSRSWCode syst srsDecl srsFileName choices = do
  setSystemLocale
  let exampleName = syst ^. projRepoName
  docLayouts <- writeSmithEtAlSrs syst srsDecl srsFileName
  srcLayout <- genCode syst choices
  writeFiles OverwriteAllowed localPath $ directory [ps|{exampleName}|] $ srcLayout : docLayouts

-- | The same as 'caseStudyMainSRSWCode', except it also produces a
-- JupyterNotebook-based lesson plan.
caseStudyMainSRSWCodeZoo :: SmithEtAlSRS -> SRSDecl -> String -> [Choices] -> IO ()
caseStudyMainSRSWCodeZoo syst srsDecl srsFileName choices = do
  setSystemLocale
  let exampleName = syst ^. projRepoName
  docLayouts <- writeSmithEtAlSrs syst srsDecl srsFileName
  zooLayouts <- genCodeZoo syst choices
  let layout = directory [ps|{exampleName}|] $ docLayouts <> zooLayouts
  writeFiles OverwriteAllowed localPath layout

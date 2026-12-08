{-# LANGUAGE QuasiQuotes #-}

-- | Generates the rest of the software dossier; other than the code itself, the
-- files that normally accompany it (Makefile, sample input, README, and Doxygen
-- configuration).
module Language.Drasil.Code.Imperative.Dossier (
  genDossier
) where

import Control.Lens ((^.))
import Control.Monad.State (get)
import Data.Maybe (catMaybes)

import Drasil.Code.Printers.Plain (oneLineSentenceDoc)
import Drasil.FileHandling (FileLayout, file, ps)
import Drasil.GOOL (ProgData)
import Drasil.Metadata.Software.FileNames (doxConfigName, readMeName,
  sampleInputName)
import Drasil.System (HasProjectName(..), HasSystemMeta(..))
import Language.Drasil (foldlSent, fullName)

import Language.Drasil.Choices (SoftwareDossierFile(ReadME))
import Language.Drasil.CodeSpec (HasCodeSpec(configFiles))
import Language.Drasil.Code.Imperative.Build.AST (DocConfig(..))
import Language.Drasil.Code.Imperative.Build.Import (genMakefile)
import Language.Drasil.Code.Imperative.Doxygen.Import (OptimizeChoice,
  doxygenDocConfig, makeDoxConfig, yes, no)
import Language.Drasil.Code.Imperative.DrasilState (DrasilState(..), GenState,
  HasChoices(..), getDoxOutput, getSoftwareDossierFiles)
import Language.Drasil.Code.Imperative.Modules (genSampleInput)
import Language.Drasil.Code.Imperative.README.Core (ReadMeInfo(..),
  renderReadMe)
import Language.Drasil.Code.Lang (Lang(..))
import qualified Language.Drasil.Code.Lang as L (langName, langVersion,
  langInvalidOS)
import Language.Drasil.Code.SourceManifest (SourceManifest)

-- | Generates the files that accompany a generated program: a Makefile, plus a
-- sample input file, README and Doxygen configuration, each subject to the
-- user's choices.
genDossier :: Lang -> SourceManifest -> ProgData -> GenState [FileLayout]
genDossier l s pd = do
  g <- get
  (d, docCfg) <- genDoxygen l s
  let m = genMakefile l (libPaths g) (g ^. implType) docCfg s pd
  i <- genSampleInput
  rm <- genReadMe l
  pure $ m : catMaybes [i, rm, d]

-- | Doxygen @OPTIMIZE_OUTPUT_*@ setting for languages supported by Doxygen.
doxOptimizeFor :: Lang -> Maybe OptimizeChoice
doxOptimizeFor Python = Just yes
doxOptimizeFor Java   = Just yes
doxOptimizeFor CSharp = Just no
doxOptimizeFor Cpp    = Just no
doxOptimizeFor _      = Nothing

-- | Generates a Doxygen configuration file (when comments are enabled and the
-- target language supports Doxygen) and the corresponding 'DocConfig' for the
-- build system.
genDoxygen :: Lang -> SourceManifest -> GenState (Maybe FileLayout, Maybe DocConfig)
genDoxygen l s = do
  g <- get
  pure $ if null (g ^. commented)
    then (Nothing, Nothing)
    else case doxOptimizeFor l of
      Just opt ->
        ( Just $ file [ps|{doxConfigName}|] (makeDoxConfig (g ^. projAbrv) s opt (getDoxOutput g))
        , Just $ doxygenDocConfig doxConfigName
        )
      Nothing -> (Nothing, Just $ DocConfig [] [])

-- | Generates a README.md file if ReadME is enabled in the relevant 'Choices'.
genReadMe :: Lang -> GenState (Maybe FileLayout)
genReadMe l = do
  g <- get
  pure $ if ReadME `elem` getSoftwareDossierFiles g
    then Just $ file [ps|{readMeName}|] (renderReadMe $ genReadMe0 l g)
    else Nothing

genReadMe0 :: Lang -> DrasilState -> ReadMeInfo
genReadMe0 l g = ReadMeInfo {
    langName = L.langName l,
    langVersion = L.langVersion l,
    invalidOS = L.langInvalidOS l,
    implementType = g ^. implType,
    extLibNV = extLibNames g,
    extLibFP = libPaths g,
    contributors = fullName <$> (g ^. authors),
    configFP = g ^. configFiles,
    caseName = g ^. projAbrv,
    examplePurpose = renderSent (g ^. purpose),
    exampleDescr = renderSent (g ^. background),
    exampleMotivation = renderSent (g ^. motivation),
    exampleScope = renderSent (g ^. scope),
    folderNum = getVal g,
    inputOutput = (sampleInputName, "output.txt") -- FIXME: This needs a more permanent solution
  }
  where
    pinfo = printfo g
    -- FIXME: The below code does `Doc -> String` conversion. What it should be
    -- doing is `Sentence -> Spec` conversion. The Markdown renderer later used
    -- to convert the `ReadMeInfo` into a final `Doc` can deal with the rest.
    renderSent s = show $ oneLineSentenceDoc pinfo (foldlSent s)

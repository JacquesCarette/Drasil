{-# LANGUAGE QuasiQuotes #-}

-- | This module defines structures and functions for handling README files,
-- which are used as auxiliary documentation files for the system.
module Language.Drasil.Code.Imperative.README.Core (
  genReadMe
) where

import Prelude hiding ((<>))
import Control.Lens ((^.))
import Control.Monad.State (get)
import Data.List.NonEmpty (nonEmpty, toList)
import Text.PrettyPrint.HughesPJ (Doc)

import Drasil.Code.Printers.Plain (oneLineSentenceDoc)
import Drasil.FileHandling (FileLayout, file, ps)
import Drasil.FileHandling.Legacy (RelativeFile, relFileToStr)
import Drasil.Metadata.Software.FileNames (readMeName, sampleInputName)
import Drasil.System (HasProjectName(..), HasSystemMeta(..))
import Language.Drasil (foldlSent, fullName)
import Language.Drasil.Code.Imperative.DrasilState (DrasilState(..), GenState,
  HasChoices(..), getSoftwareDossierFiles)
import Language.Drasil.Code.Imperative.README.Render (makeMd, introInfo, verInfo, unsupOS,
    extLibSec, instDoc, endNote, whatInfo)

import Language.Drasil.Choices (ImplementationType(..), SoftwareDossierFile(ReadME))
import Language.Drasil.CodeSpec (HasCodeSpec(configFiles))
import qualified Language.Drasil.Code.Lang as L
import Language.Drasil.Mod (Name, Version)

-- | Language name.
type LangAbbrev = String
-- | Programming language version.
type LangVers = String
-- | Case name.
type CaseName = String
-- | Purpose of example
type ExamplePurpose = String
-- | Description of example
type ExampleDescr = String
-- | Motivation of example
type ExampleMotivation = String
-- | Scope of example
type ExampleScope = String
-- | File contributors
type Contributor = String
-- | Input File
type InFile = String
-- | Output File
type OutFile = String

-- | Holds all information needed to create a README file.
data ReadMeInfo = ReadMeInfo {
  langName :: LangAbbrev,
  langVersion :: LangVers,
  invalidOS :: Maybe String,
  implementType :: ImplementationType,
  extLibNV :: [(Name, Version)],
  extLibFP :: [FilePath],
  contributors :: [Contributor],
  configFP :: [RelativeFile],
  caseName :: CaseName,
  examplePurpose :: ExamplePurpose,
  exampleDescr :: ExampleDescr,
  exampleMotivation :: ExampleMotivation,
  exampleScope :: ExampleScope,
  folderNum :: Int,
  inputOutput :: (InFile, OutFile)
}

-- | Generates a README file.
renderReadMe :: ReadMeInfo -> Doc
renderReadMe ReadMeInfo {
        langName = progLang,
        langVersion = progLangVers,
        invalidOS = unsupportedOSs,
        implementType = imptype,
        extLibNV = extLibns,
        extLibFP = extLibfp,
        contributors = auths,
        configFP = configFPs,
        caseName = name,
        examplePurpose = purp,
        exampleDescr = descr,
        exampleMotivation = motiv,
        exampleScope = sc,
        folderNum = number,
        inputOutput = inoutf} =
    makeMd [introInfo name auths (fieldEmptySTR motiv)
      (fieldEmptySTR purp),
    whatInfo (fieldEmptySTR descr) (fieldEmptySTR sc),
    makeInstr imptype (relFileToStr <$> configFPs) name inoutf,
    verInfo progLang progLangVers,
    unsupOS unsupportedOSs,
    extLibSec extLibns extLibfp,
    endNote number auths] -- add date information to end note for license

-- | Helper for encoding the type of program (either library or controller-based) in a README file.
makeInstr :: ImplementationType -> [FilePath] -> String -> (String, String) -> Maybe Doc
makeInstr Library _ _ _ = Nothing
makeInstr Program cfp n inOutf = instDoc cfp n inOutf

-- |Helper that checks if the field is empty; allowing optional content
-- rendering in a README file
fieldEmptySTR :: String -> Maybe String
fieldEmptySTR = fmap toList . nonEmpty

-- | Generates a README.md file if ReadME is enabled in the relevant 'Choices'.
genReadMe :: L.Lang -> GenState (Maybe FileLayout)
genReadMe l = do
  g <- get
  pure $ if ReadME `elem` getSoftwareDossierFiles g
    then Just $ file [ps|{readMeName}|] (renderReadMe $ genReadMe0 l g)
    else Nothing

genReadMe0 :: L.Lang -> DrasilState -> ReadMeInfo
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
    -- FIXME: The below code does `Doc -> String` conversion.
    renderSent s = show $ oneLineSentenceDoc pinfo (foldlSent s)

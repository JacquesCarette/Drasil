{-# LANGUAGE QuasiQuotes #-}
module Drasil.Generator.Code (
  -- * Generators
  genCode, genCodeZoo,
  -- * Internal Functions
  codedHRName, codedDirName
) where

import Prelude hiding (id)
import Control.Lens ((^.))
import Data.Char (toLower)
import Data.List (intercalate)
import Data.Time.Clock (getCurrentTime, utctDay)
import Data.Time.Calendar (showGregorian)

import Drasil.FileHandling (FileLayout, directory, ps)
import Drasil.GOOL (unJC, javaProg, unPC, pyProg, unCSC, csProg, unCPPSC,
  cppSProg, unCPPHC, cppHProg, unSC, swiftProg, CodeType(..), ProgData, OOProg,
  unLC, LoggingRepr(unLR))
import Drasil.GProc (unJLC, jlProg, unMLC, mlProg, ProcProg, NativeVector)
import Language.Drasil (Space(..), Expr)
import Language.Drasil.Code (getSampleData, generateCode, generateCodeCpp,
  generateCodeProc, generator, readWithDataDesc, sampleInputDD,
  Architecture(impType, modularity),
  Choices(Choices, maps, lang, architecture, optFeats, dataInfo),
  ConstantRepr(..), ConstantStructure(..),
  DataInfo(constRepr, inputStructure, constStructure), ImplementationType(..),
  LogConfig(logging), Logging(LogVar), Maps(spaceMatch), Modularity(..),
  OptionalFeatures(logConfig), SpaceMatch, Structure(..),
  Lang(Julia, Java, Python, CSharp, Cpp, Swift, Matlab),
  HasAbstractICOProgram(extInputs), CodeSpec, SomeProgGenerator(..))
import Drasil.SRS (SmithEtAlSRS)
import Drasil.System (HasProjectName(..))

import Drasil.Generator.Code.CodeSpec (srs2CodeSpec)

genLangCode :: Lang -> Choices -> CodeSpec -> IO FileLayout
genLangCode Java = genCall Java unJC javaProg
genLangCode Python = genCall Python unPC pyProg
genLangCode CSharp = genCall CSharp unCSC csProg
genLangCode Cpp = genCallCpp
genLangCode Swift = genCall Swift unSC swiftProg
genLangCode Julia = genCallProc Julia (jlProg . unJLC)
genLangCode Matlab = genCallProc Matlab (mlProg . unMLC)

genCall
  ::
    ( Monad progRepr
    , OOProg progRepr prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
    )
  => Lang
  -> (forall a. progRepr a -> a)
  -> (prg -> ProgData)
  -> Choices
  -> CodeSpec
  -> IO FileLayout
genCall lng unProgRepr makeProgData chs spec = do
  time <- showGregorian . utctDay <$> getCurrentTime
  samples <- readSampleData chs spec
  let loggingOpts = logging $ logConfig $ optFeats chs
  let realUnProgRepr = if LogVar `elem` loggingOpts
        then SomeProgGenerator (makeProgData . unLR . unProgRepr . unLC)
        else SomeProgGenerator (makeProgData . unProgRepr)
  pure $ generateCode lng realUnProgRepr (generator lng time samples chs spec)

genCallCpp
  :: Choices
  -> CodeSpec
  -> IO FileLayout
genCallCpp chs spec = do
  time <- showGregorian . utctDay <$> getCurrentTime
  samples <- readSampleData chs spec
  let loggingOpts = logging $ logConfig $ optFeats chs
      realUnSrcRepr = if LogVar `elem` loggingOpts
        then SomeProgGenerator (cppSProg . unLR . unCPPSC . unLC)
        else SomeProgGenerator (cppSProg . unCPPSC)
      realUnHdrRepr = if LogVar `elem` loggingOpts
        then SomeProgGenerator (cppHProg . unLR . unCPPHC . unLC)
        else SomeProgGenerator (cppHProg . unCPPHC)
  pure $ generateCodeCpp realUnSrcRepr realUnHdrRepr (generator Cpp time samples chs spec)

genCallProc
  ::
    ( ProcProg progRepr prg file mod mthd vis param bod block stmt var scope val binder typ
    , NativeVector progRepr val typ
    )
  => Lang
  -> (progRepr prg -> ProgData)
  -> Choices
  -> CodeSpec
  -> IO FileLayout
genCallProc lng unProgRepr chs spec = do
  time <- showGregorian . utctDay <$> getCurrentTime
  samples <- readSampleData chs spec
  pure $ generateCodeProc lng unProgRepr (generator lng time samples chs spec)

readSampleData :: Choices -> CodeSpec -> IO [Expr]
readSampleData chs spec =
  case getSampleData chs of
    Just sd -> readWithDataDesc sd $ sampleInputDD (spec ^. extInputs)
    Nothing -> pure []

-- | Generate an ICO-style executable software artifact.
genCode :: SmithEtAlSRS -> Choices -> IO FileLayout
genCode syst chs = directory [ps|src|] <$> traverse (\l -> genLangCode l chs spec) (lang chs)
  where
    spec :: CodeSpec
    spec = srs2CodeSpec syst chs

genCodeZoo :: SmithEtAlSRS -> [Choices] -> IO [FileLayout]
genCodeZoo syst = mapM $ \chcs -> do
    let dir = codedDirName syst chcs
    layout <- genCode syst chcs
    pure $ directory [ps|{dir}|] [layout]

-- | Human-readable name for coded variants (e.g. "Projectile_U_P_NoL_U_WI_V_D").
codedHRName :: (HasProjectName sys) => sys -> Choices -> String
codedHRName sys Choices {
  architecture = a,
  optFeats = o,
  dataInfo = d,
  maps = m} =
  intercalate "_" $ sys ^. projAbrv :
    [codedMod $ modularity a, codedImpTp $ impType a, codedLog $ logging $ logConfig o,
    codedStruct $ inputStructure d, codedConStruct $ constStructure d,
    codedConRepr $ constRepr d, codedSpaceMatch $ spaceMatch m]

-- | Lowercase folder name for a "zoo" of executable softifacts (e.g. "projectile_u_p_nol_u_wi_v_d").
codedDirName :: (HasProjectName sys) => sys -> Choices -> String
codedDirName sys chcs = toLower <$> codedHRName sys chcs

codedMod :: Modularity -> String
codedMod Unmodular = "U"
codedMod Modular = "M"

codedImpTp :: ImplementationType -> String
codedImpTp Program = "P"
codedImpTp Library = "L"

codedLog :: [Logging] -> String
codedLog [] = "NoL"
codedLog _ = "L"

codedStruct :: Structure -> String
codedStruct Bundled = "B"
codedStruct Unbundled = "U"

codedConStruct :: ConstantStructure -> String
codedConStruct Inline = "I"
codedConStruct WithInputs = "WI"
codedConStruct (Store s) = codedStruct s

codedConRepr :: ConstantRepr -> String
codedConRepr Var = "V"
codedConRepr Const = "C"

codedSpaceMatch :: SpaceMatch -> String
codedSpaceMatch sm = case sm Real of
  [Double, Float] -> "D"
  [Float, Double] -> "F"
  _ -> error "Unexpected SpaceMatch for Projectile"

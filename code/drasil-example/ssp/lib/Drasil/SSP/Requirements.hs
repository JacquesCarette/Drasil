module Drasil.SSP.Requirements (funcReqs, funcReqTables, nonFuncReqs) where

import qualified Data.List.NonEmpty as NE

import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.SRS (mkInputPropsTable, mkMaintainableNFR, mkCorrectNFR,
  mkUnderstandableNFR, mkReusableNFR)
import Drasil.SRS.Concepts (datCon, propCorSol)

import Data.List.Extras (mkTable)

import Data.Drasil.Concepts.Computation (inDatum)
import Data.Drasil.Concepts.Documentation (datum, funcReqDom, input_, name_,
  output_, physicalConstraint, symbol_, user, value, propOfCorSol)
import Data.Drasil.Concepts.Physics (twoD)

import Drasil.SSP.Defs (crtSlpSrf, slope, slpSrf)
import Drasil.SSP.IMods (fctSfty, nrmShrFor, intsliceFs, crtSlpId)
import Drasil.SSP.Unitals (constF, coords, fs, fsMin, intNormForce,
  intShrForce, inputs, xMaxExtSlip, xMaxEtrSlip, xMinExtSlip, xMinEtrSlip,
  yMaxSlip, yMinSlip)

{-Functional Requirements-}

funcReqs :: [ConceptInstance]
funcReqs = [readAndStore, verifyInput, determineCritSlip, verifyOutput,
  displayInput, displayGraph, displayFS, displayNormal, displayShear,
  writeToFile]

funcReqTables :: [LabelledContent]
funcReqTables = [inputDataTable, inputsToOutputTable]

readAndStore, verifyInput, determineCritSlip, verifyOutput, displayInput,
  displayGraph, displayFS, displayNormal, displayShear,
  writeToFile :: ConceptInstance

readAndStore = cic "readAndStore" ( foldlSent [
  "Read the", plural input_ `sC` "shown in the table",
  namedRef inputDataTable "Required Inputs" `sC` "and store the", plural datum])
  "Read-and-Store" funcReqDom

verifyInput = cic "verifyInput" ( foldlSent [
  "Verify that the", plural inDatum, "lie within the",
  namedRef (datCon [] []) (plural physicalConstraint)])
  "Verify-Input" funcReqDom

determineCritSlip = cic "determineCritSlip" ( foldlSent [
  "Determine the", phrase crtSlpSrf, "for the", phrase input_,
  phrase slope `sC` "corresponding to the minimum", phrase fs `sC`
  "by using", usingIMs, "to calculate the", phrase fs, "for a",
  phrase slpSrf `S.and_` "using", refS crtSlpId, "to find the",
  phrase slpSrf, "that minimizes it"])
  "Determine-Critical-Slip-Surface" funcReqDom

verifyOutput = cic "verifyOutput" ( foldlSent [
  "Verify that the", phrase fsMin `S.and_` phrase crtSlpSrf, "satisfy the",
  plural physicalConstraint, "shown in", namedRef (propCorSol [] []) (titleize' propOfCorSol)])
  "Verify-Output" funcReqDom

displayInput = cic "displayInput" ( foldlSent [
  "Display as", phrase output_, D.toSent (phraseNP (the user)) <> "-supplied",
  plural input_, "listed in", refS inputsToOutputTable])
  "Display-Input" funcReqDom

displayGraph = cic "displayGraph" ( foldlSent [
  "Display", phrase crtSlpSrf `S.the_ofThe` short twoD, phrase slope `sC`
  "as determined from", refS crtSlpId `sC` "graphically"])
  "Display-Graph" funcReqDom

displayFS = cic "displayFS" ( foldlSent [
  "Display", phrase value `S.the_ofThe` phrase fs, "for the",
  phrase crtSlpSrf `sC` "as determined from", usingIMs])
  "Display-Factor-of-Safety" funcReqDom

displayNormal = cic "displayNormal" ( foldlSent [
  "Using", usingIMs `sC` "calculate and graphically display the",
  plural intNormForce]) "Display-Interslice-Normal-Forces" funcReqDom

displayShear = cic "displayShear" ( foldlSent [
  "Using", usingIMs `sC` "calculate and graphically display the",
  plural intShrForce]) "Display-Interslice-Shear-Forces" funcReqDom

writeToFile = cic "writeToFile" ( foldlSent [
  "Provide the option of writing the output result data, as given in",
  foldlList Comma List (refS <$> [displayInput, displayGraph, displayFS,
  displayNormal, displayShear]) `sC` "to a file"]) "Write-Results-To-File"
  funcReqDom

usingIMs :: Sentence
usingIMs = foldlList Comma List $ refS <$> [fctSfty, nrmShrFor, intsliceFs]

------------------
inputDataTable :: LabelledContent
inputDataTable = mkInputPropsTable (coords NE.<| inputs)

inputsToOutput :: [DefinedQuantityDict]
inputsToOutput = [constF, xMaxExtSlip, xMaxEtrSlip, xMinExtSlip,
  xMinEtrSlip, yMaxSlip, yMinSlip]

inputsToOutputTable :: LabelledContent
inputsToOutputTable = llccTab "inputsToOutputTable" $
  Table [titleize symbol_, titleize name_] (mkTable [ch, phrase] inputsToOutput)
  (atStart' input_ +:+ "to be Returned as" +:+ titleize output_) True

{-Nonfunctional Requirements-}
nonFuncReqs :: [ConceptInstance]
nonFuncReqs = [correct, understandable, reusable, maintainable]

correct :: ConceptInstance
correct = mkCorrectNFR "correct" "Correctness"

understandable :: ConceptInstance
understandable = mkUnderstandableNFR "understandable" "Understandability"

reusable :: ConceptInstance
reusable = mkReusableNFR "reusable" "Reusability"

maintainable :: ConceptInstance
maintainable = mkMaintainableNFR "maintainable" 10 "Maintainability"

module Drasil.GlassBR.Requirements (funcReqs, funcReqsTables, inReqDesc, nonfuncReqs) where

import Control.Lens ((^.))

import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Development as D
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import qualified Language.Drasil.Sentence.Combinators as S

import Data.Drasil.Concepts.Computation (inValue)
import Data.Drasil.Requirements (portable)
import Data.Drasil.Concepts.Documentation (characteristic, condition,
  datumConstraint, funcReqDom, message, output_, system,
  type_, value)
import Data.Drasil.Concepts.Math (calculation)
import Data.Drasil.Concepts.PhysicalProperties (dimension)
import Data.Drasil.Concepts.Software (errMsg)

import Drasil.SRS (inReqWTab, mkQRTuple, mkQRTupleRef, mkValsSourceTable,
  mkMaintainableNFR, mkCorrectNFR, mkVerifiableNFR,
  mkUnderstandableNFR, mkReusableNFR)
import Drasil.SRS.Concepts (datCon)

import Theory.Drasil (DataDefinition)

import Drasil.GlassBR.Assumptions (assumpSV, assumpGL, assumptionConstants)
import Drasil.GlassBR.Concepts (glass, blast, notSafe, safeMessage)
import Drasil.GlassBR.DataDefs (aspRat, glaTyFac, hFromt, loadDFDD, standOffDis)
import Drasil.GlassBR.IMods (iMods, pbIsSafe, lrIsSafe)
import Drasil.GlassBR.Unitals (isSafeLR, isSafePb, loadSF, pbTolfail, inputs)

{--Functional Requirements--}

funcReqs :: [ConceptInstance]
funcReqs = [inputValues, sysSetValsFollowingAssumps, checkInputWithDataCons,
  outputValsAndKnownValues, checkGlassSafety, outputValues]

funcReqsTables :: [LabelledContent]
funcReqsTables = [inputValuesTable, sysSetValsFollowingAssumpsTable, outputValuesTable]

sysSetValsFollowingAssumps, checkInputWithDataCons,
  outputValsAndKnownValues, checkGlassSafety, outputValues :: ConceptInstance

sysSetValsFollowingAssumps = cic "sysSetValsFollowingAssumps" sysSetValsFollowingAssumpsDesc "System-Set-Values-Following-Assumptions" funcReqDom
checkInputWithDataCons     = cic "checkInputWithDataCons"     checkInputWithDataConsDesc     "Check-Input-with-Data_Constraints"       funcReqDom
outputValsAndKnownValues   = cic "outputValsAndKnownValues"   outputValsAndKnownValuesDesc   "Output-Values-and-Known-Values"          funcReqDom
checkGlassSafety           = cic "checkGlassSafety"           checkGlassSafetyDesc           "Check-Glass-Safety"                      funcReqDom
outputValues               = cic "outputValues"               outputValuesDesc               "Output-Values"                           funcReqDom

inReqDesc, sysSetValsFollowingAssumpsDesc, checkInputWithDataConsDesc, outputValsAndKnownValuesDesc, checkGlassSafetyDesc :: Sentence

inReqDesc = foldlList Comma List [D.toSent $ pluralNP (NP.the (combineNINI glass dimension)),
  D.toSent $ phraseNP (type_ `of_` glass), phrase pbTolfail,
  D.toSent $ pluralNP (characteristic `the_ofThePS` blast)]

sysSetValsFollowingAssumpsDesc = foldlSent [D.toSent $ atStartNP (the system), "shall set the known",
    plural value, "as described in the table for", namedRef sysSetValsFollowingAssumpsTable "Required Assignments"]

inputValues :: ConceptInstance
inputValuesTable :: LabelledContent
(inputValues, inputValuesTable) = inReqWTab (Just inReqDesc) inputs

sysSetValsFollowingAssumpsTable :: LabelledContent
sysSetValsFollowingAssumpsTable =
  mkValsSourceTable
    (mkQRTupleRef r2AQs r2ARs <> mkQRTuple r2DDs)
    "ReqAssignments"
    "Required Assignments"
  where
    r2AQs = loadSF : fmap dqdWr (take 4 assumptionConstants)
    r2ARs = assumpGL : replicate 4 assumpSV
    r2DDs = [loadDFDD, hFromt, glaTyFac, standOffDis, aspRat]

--FIXME:should constants, LDF, and LSF have some sort of field that holds
-- the assumption(s) that're being followed? (Issue #349)

checkInputWithDataConsDesc = foldlSent [D.toSent $ atStartNP (the system), "shall check the entered",
  plural inValue, "to ensure that they do not exceed the" +:+. namedRef (datCon [] []) (plural datumConstraint),
  "If any" `S.ofThe` plural inValue, "are out" `S.of_` "bounds" `sC`
  "an", phrase errMsg, "is displayed" `S.andThe` plural calculation, "stop"]

outputValsAndKnownValuesDesc = foldlSent [titleize output_, D.toSent $ pluralNP (the inValue),
  "from", refS inputValues `S.andThe` "known", plural value,
  "from", refS sysSetValsFollowingAssumps]

checkGlassSafetyDesc = foldlSent_ ["If", eS $ sy isSafePb $&& sy isSafeLR,
  sParen ("from" +:+ refS pbIsSafe `S.and_` refS lrIsSafe) `sC`
  phrase output_, D.toSent $ phraseNP (the message), quote (safeMessage ^. defn),
  "If the", phrase condition, "is false, then", phrase output_,
  D.toSent $ phraseNP (the message), quote (notSafe ^. defn)]

outputValuesDesc :: Sentence
outputValuesDesc = foldlSent [titleize output_, D.toSent $ pluralNP (the value), "from the table for", namedRef outputValuesTable "Required Outputs"]

outputValuesTable :: LabelledContent
outputValuesTable = mkValsSourceTable (mkQRTuple iMods <> mkQRTuple r6DDs) "ReqOutputs"
                              ("Required" +:+ titleize' output_)
  where
    r6DDs :: [DataDefinition]
    r6DDs = [glaTyFac, hFromt, aspRat]

{--Nonfunctional Requirements--}

nonfuncReqs :: [ConceptInstance]
nonfuncReqs = [correct, verifiable, understandable, reusable, maintainable, portable]

correct :: ConceptInstance
correct = mkCorrectNFR "correct" "Correctness"

verifiable :: ConceptInstance
verifiable = mkVerifiableNFR "verifiable" "Verifiability"

understandable :: ConceptInstance
understandable = mkUnderstandableNFR "understandable" "Understandability"

reusable :: ConceptInstance
reusable = mkReusableNFR "reusable" "Reusability"

maintainable :: ConceptInstance
maintainable = mkMaintainableNFR "maintainable" 10 "Maintainability"

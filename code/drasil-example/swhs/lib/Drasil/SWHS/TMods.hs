module Drasil.SWHS.TMods (PhaseChange(Liquid), consThermE, latentHtE,
  nwtnCooling, sensHtE, sensHtETemplate, tMods) where

import Control.Lens ((^.))
import qualified Data.List.NonEmpty as NE

import Drasil.Database (mkUid)
import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Development as D
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Sentence.Combinators as S

import Data.Drasil.Concepts.Documentation (system)
import Data.Drasil.Concepts.Math (equation, rate, rOfChng)
import Data.Drasil.Concepts.Physics (mechEnergy)
import Data.Drasil.Concepts.Thermodynamics (heatTrans, lawConsEnergy,
  lawConvCooling, phaseChange, thermalEnergy)

import Data.Drasil.Quantities.Math (gradient)
import Data.Drasil.Quantities.PhysicalProperties (density, mass)
import Data.Drasil.Quantities.Physics (energy, time)
import Data.Drasil.Quantities.Thermodynamics (boilPt, heatCapSpec,
  htFlux, latentHeat, meltPt, sensHeat, temp)

import Theory.Drasil (ConstraintSet, mkConstraintSet,
  TheoryModel, tm, equationalModel', equationalConstraints',
  ModelKind, equationalModel)

import Drasil.SWHS.Assumptions (assumpHTCC, assumpTEO)
import Drasil.SWHS.Concepts (transient)
import Drasil.SWHS.DataDefs (ddMeltFrac)
import Drasil.SWHS.References
import Drasil.SWHS.Unitals (deltaT, htCapL, htCapS, htCapV, htTransCoeff,
  meltFrac, tau, tempEnv, thFluxVect, volHtGen)

tMods :: [TheoryModel]
tMods = [consThermE, sensHtE, latentHtE, nwtnCooling]

-------------------------
-- Theoretical Model 1 --
-------------------------
consThermE :: TheoryModel
consThermE = tm (equationalConstraints' consThermECS) [dRef consThemESrc]
  "consThermE" consThermENotes

consThermECS :: ConstraintSet ModelExpr
consThermECS = mkConstraintSet (mkUid "consThermECS")
  (nounPhraseSP "Conservation of thermal energy") (lawConsEnergy ^. defn) rels
  where rels = NE.fromList [consThermERel]

consThermERel :: ModelExpr
consThermERel = negVec (sy gradient) $. sy thFluxVect $+ sy volHtGen $=
  sy density $* sy heatCapSpec $* pderiv (sy temp) time

consThermENotes :: [Sentence]
consThermENotes = foldlSent <$> [
  ["The above", phrase equation, "gives the", phrase lawConsEnergy,
   "for", phrase transient, phrase heatTrans, "in a given material"],
  ["For this", phrase equation, "to apply" `sC` "other forms" `S.of_`
   phrase energy `sC` "such as", phrase mechEnergy `sC` "are assumed",
   "to be negligible" `S.inThe` phrase system, sParen (refS assumpTEO)]]

-------------------------
-- Theoretical Model 2 --
-------------------------
sensHtE :: TheoryModel
sensHtE = sensHtETemplate AllPhases sensHtEdesc

data PhaseChange = AllPhases
                 | Liquid

sensHtETemplate :: PhaseChange -> Sentence -> TheoryModel
sensHtETemplate pc desc = tm (equationalModel' qd)
  [dRef sensHtESrc] "sensHtE" [desc]
    where
      qd = sensHtEQD pc eqn desc
      eqn = sensHtEEqn pc

sensHtEQD :: PhaseChange -> ModelExpr -> Sentence -> ModelQDef
sensHtEQD pc eqn desc = fromEqnSt' (mkUid "sensHeat") np desc (symbol sensHeat) (sensHeat ^. typ) eqn
  where np = nounPhraseSP ("Sensible heat energy" <> case pc of
                                                       Liquid -> " (no state change)"
                                                       AllPhases -> "")

sensHtEEqn :: PhaseChange -> ModelExpr
sensHtEEqn pChange = case pChange of
  Liquid -> liquidFormula
  AllPhases -> incompleteCase [(sy htCapS $* sy mass $* sy deltaT,
      sy temp $< sy meltPt), (liquidFormula, sy meltPt $< sy temp $<
      sy boilPt), (sy htCapV $* sy mass $*
      sy deltaT, sy boilPt $< sy temp)]
  where
    liquidFormula = sy htCapL $* sy mass $* sy deltaT

--When to call with C? When to call with U, S, Sy, etc? Sometimes confusing.

--Figured out why so many were defn and others were term. The unitals
-- were implemented incorrectly.
sensHtEdesc :: Sentence
sensHtEdesc = foldlSent [
  atStart sensHeat <> "ing occurs as long as the material does not reach a",
  phrase temp, "where a", phrase phaseChange, ("occurs" !.), D.toSent (atStartNP (a_ phaseChange)),
  "occurs if" +:+. (eS (sy temp $= sy boilPt) `S.or_` eS (sy temp $= sy meltPt)),
  "If this" `S.is` "the case" `sC` "refer to", refS latentHtE]

--How to have new lines in the description?
--Can't have relation and eqn chunks together since they are called in a list
----You can, you just can't map "Definition" over a list
---- you have to do each separately
--How to have multiple possible equations?
--How to have conditions in the equation section?

-------------------------
-- Theoretical Model 3 --
-------------------------
latentHtE :: TheoryModel
latentHtE = tm latentHtEMK [dRef latHtESrc] "latentHtE" latentHtENotes

latentHtEMK :: ModelKind ModelExpr
latentHtEMK = equationalModel "latentHtETM"
  (nounPhraseSP "Latent heat energy") latentHtEFD

latentHtEFD :: ModelQDef
latentHtEFD = mkFuncDefByQ latentHeat [time] latentHtEExpr

latentHtEExpr :: ModelExpr
latentHtEExpr = defint (eqSymb tau) (exactDbl 0) (sy time) (deriv (apply1 latentHeat tau) tau)

latentHtENotes :: [Sentence]
latentHtENotes = foldlSent <$> [
  [ch latentHeat `S.isThe` "change" `S.in_` phrase thermalEnergy,
   sParen (phrase latentHeat +:+ phrase energy)],
  [eS' latentHtEFD `S.isThe` phrase rOfChng `S.of_` ch latentHeat `S.wrt`
   phrase time, ch tau],
  [ch time `S.isThe` phrase time, "elapsed" `sC` "as long as the",
   phrase phaseChange `S.is` "not complete"],
  ["status" `S.the_ofTheC` phrase phaseChange, "depends on the",
   phrase meltFrac, sParen ("from" +:+ refS ddMeltFrac)],
  [atStart latentHeat <> "ing stops when all material has changed to the new phase"]]

-------------------------
-- Theoretical Model 4 --
-------------------------
nwtnCooling :: TheoryModel
nwtnCooling = tm nwtnCoolingMK [dRefInfo incroperaEtAl2007 $ Page [8]]
  "nwtnCooling" nwtnCoolingNotes

nwtnCoolingMK :: ModelKind ModelExpr
nwtnCoolingMK = equationalModel "nwtnCoolingTM"
  (nounPhraseSP "Newton's law of cooling") nwtnCoolingFD

nwtnCoolingFD :: ModelQDef
nwtnCoolingFD = mkFuncDefByQ htFlux [time] nwtnCoolingExpr

nwtnCoolingExpr :: ModelExpr
nwtnCoolingExpr = sy htTransCoeff $* apply1 deltaT time

nwtnCoolingNotes :: [Sentence]
nwtnCoolingNotes = foldlSent <$> [
  [atStart lawConvCooling +:+. "describes convective cooling from a surface" +:
   ("The law" `S.is` "stated as"), "the", phrase rate `S.of_` "heat loss from a body" `S.is`
   "proportional" `S.toThe` "difference in", plural temp, "between the body and its surroundings"],
  [ch htTransCoeff `S.is` "assumed to be independent" `S.of_` ch temp,
   sParen ("from" +:+ refS assumpHTCC)],
  [E (defines (apply1 deltaT time) (apply1 temp time $- apply1 tempEnv time)) `S.isThe`
   "time-dependant thermal gradient between the environment and the object"]]

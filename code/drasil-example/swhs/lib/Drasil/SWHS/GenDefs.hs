module Drasil.SWHS.GenDefs (genDefs, htFluxWaterFromCoil, htFluxPCMFromWater,
  rocTempSimp, rocTempSimpDeriv, rocTempSimpRC) where

import Data.Drasil.Citations (koothoor2013)
import Data.Drasil.Concepts.Math (rOfChng, unit_)
import Data.Drasil.Concepts.Thermodynamics (lawConvCooling)
import Data.Drasil.Quantities.Math (uNormalVect, surface, gradient)
import Data.Drasil.Quantities.PhysicalProperties as QPP (vol, mass, density)
import Data.Drasil.Quantities.Physics as QP (time)
import Data.Drasil.Quantities.Thermodynamics as QT (heatCapSpec, temp)
import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Language.Drasil.Sentence.Combinators as S
import Theory.Drasil (GenDefn, gd, gdNoRefs, deModel', equationalModel', Derivation,
  mkDerivName, RelationConcept, makeRC)
import Data.List.Extras (weave)

import Drasil.SWHS.Assumptions (assumpCWTAT, assumpLCCCW, assumpLCCWP,
  assumpTPCAV, assumpDWPCoV, assumpSHECoV, assumpTHCCoT)
import Drasil.SWHS.Concepts (coil, gaussDiv, phaseChangeMaterial)
import Drasil.SWHS.References (lightstone2012)
import Drasil.SWHS.TMods (consThermE, nwtnCooling)
import Drasil.SWHS.Unitals (coilHTC, htFluxC, htFluxIn, htFluxOut, htFluxP,
  inSA, outSA, pcmHTC, tempC, tempPCM, tempW, thFluxVect, volHtGen)

-------------------------
-- General Definitions --
-------------------------

--FIXME: genDefs, nwtnCoolingGD, and rocTempSimpGD were added--
--since referencing implementation for RelationConcept hasn't--
--stabilized yet (since RelationConcept isn't an instance of --
--the Referable class.                                       --
genDefs :: [GenDefn]
genDefs = [rocTempSimp, htFluxWaterFromCoil, htFluxPCMFromWater]

rocTempSimp :: GenDefn
rocTempSimp = gdNoRefs (deModel' rocTempSimpRC) (Nothing :: Maybe UnitDefn)
  (Just $ rocTempSimpDeriv rocTempDerivConsFlxSWHS
   [assumpCWTAT, assumpTPCAV, assumpDWPCoV, assumpSHECoV])
  "rocTempSimp" [{-Notes-}]

rocTempSimpRC :: RelationConcept
rocTempSimpRC = makeRC "rocTempSimpRC" (nounPhraseSP $ "Simplified rate " <>
  "of change of temperature") EmptyS rocTempSimpRel

rocTempSimpRel :: ModelExpr
rocTempSimpRel = sy QPP.mass $* sy QT.heatCapSpec $*
  deriv (sy QT.temp) QP.time $= (sy htFluxIn $* sy inSA $-
  (sy htFluxOut $* sy outSA)) $+ (sy volHtGen $* sy QPP.vol)

----

htFluxWaterFromCoil :: GenDefn
htFluxWaterFromCoil = gd (equationalModel' htFluxWaterFromCoilQD) (getUnit htFluxC) Nothing
  [dRef koothoor2013] "htFluxWaterFromCoil"
  [newtonLawNote htFluxC assumpLCCCW coil, refS assumpTHCCoT]

htFluxWaterFromCoilQD :: ModelQDef
htFluxWaterFromCoilQD = mkQuantDef htFluxC htFluxWaterFromCoilExpr

htFluxWaterFromCoilExpr :: ModelExpr
htFluxWaterFromCoilExpr = sy coilHTC $* (sy tempC $- apply1 tempW time)

--Can't include info in description beyond definition of variables?
----

htFluxPCMFromWater :: GenDefn
htFluxPCMFromWater = gd (equationalModel' htFluxPCMFromWaterQD) (getUnit htFluxP) Nothing
  [dRef lightstone2012] "htFluxPCMFromWater"
  [newtonLawNote htFluxP assumpLCCWP phaseChangeMaterial]

htFluxPCMFromWaterQD :: ModelQDef
htFluxPCMFromWaterQD = mkQuantDef htFluxP htFluxPCMFromWaterExpr

htFluxPCMFromWaterExpr :: ModelExpr
htFluxPCMFromWaterExpr = sy pcmHTC $* (apply1 tempW time $- apply1 tempPCM time)

newtonLawNote :: Quantity q => q -> ConceptInstance -> ConceptChunk -> Sentence
newtonLawNote u a c = foldlSent [ch u `S.is` "found by assuming that",
  phrase lawConvCooling, "applies" +:+. sParen (refS a), "This law",
  sParen ("defined" `S.in_` refS nwtnCooling) `S.is` "used on",
  D.toSent (phraseNP (surface `the_ofThe` c))]

------------------------------------
-- General Definitions Derivation --
------------------------------------

rocTempSimpDeriv :: Sentence -> [ConceptInstance] -> Derivation
rocTempSimpDeriv s a = mkDerivName ("simplified" +:+ D.toSent (phraseNP (rOfChng `of_` temp)))
  (weave (rocTempSimpDerivSent s a) $ eS <$> rocTempSimpDerivEqns)

rocTempSimpDerivSent :: Sentence -> [ConceptInstance] -> [Sentence]
rocTempSimpDerivSent s a = foldlSentCol <$> [rocTempDerivInteg, rocTempDerivGauss,
  rocTempDerivArbVol, rocTempDerivConsFlx s a, rocTempDerivDens]

rocTempDerivInteg :: [Sentence]
rocTempDerivInteg = ["Integrating", refS consThermE, "over a",
  phrase vol, sParen (ch vol) `sC` "we have"]

rocTempDerivGauss :: [Sentence]
rocTempDerivGauss = ["Applying", titleize gaussDiv `S.toThe` "first term over",
  (phrase surface +:+ ch surface `S.the_ofThe` phrase vol) `sC` "with",
  ch thFluxVect, "as the", phrase thFluxVect, "for the",
  phrase surface `S.and_` ch uNormalVect, "as a", phrase unit_,
  "outward", phrase uNormalVect, "for a", phrase surface]

rocTempDerivArbVol :: [Sentence]
rocTempDerivArbVol = ["We consider an arbitrary" +:+. phrase vol,
  D.toSent (atStartNP (the volHtGen)) `S.is` "assumed constant. Then", eqN 1, "can be written as"]

rocTempDerivConsFlx :: Sentence -> [ConceptInstance] -> [Sentence]
rocTempDerivConsFlx s assumps = ["Where",
  foldlList Comma List (ch <$> [htFluxIn, htFluxOut, inSA, outSA]),
  "are defined in the" +:+. "description row above", s, "Assuming",
  foldlList Comma List (ch <$> [density, QT.heatCapSpec, QT.temp]),
  "are constant over the", phrase vol `sC` "which is true in our case by",
  foldlList Comma List (refS <$> assumps) `sC` "we have"]

rocTempDerivConsFlxSWHS :: Sentence
rocTempDerivConsFlxSWHS = foldlSent ["The integral over the", phrase surface,
  "could be simplified because the thermal flux" `S.is` "assumed constant over",
  ch inSA `S.and_` ch outSA `S.and_` eS (exactDbl 0), "on all other" +:+. plural surface,
  "Outward flux" `S.is` "considered positive"]

rocTempDerivDens :: [Sentence]
rocTempDerivDens = ["Using the fact that", ch density <> "=" <> ch mass <>
  "/" <> ch vol `sC` eqN 2, "can be written as"]

-- TODO: Move the below expressions to a new Expressions.hs file.

rocTempDerivIntegEq, rocTempDerivGaussEq, rocTempDerivArbVolEq,
  rocTempDerivConsFlxEq, rocTempDerivDensEq :: ModelExpr

rocTempDerivIntegEq = neg (intAll (eqSymb vol) (sy gradient $. sy thFluxVect)) $+
  intAll (eqSymb vol) (sy volHtGen) $=
  intAll (eqSymb vol) (sy density
  $* sy QT.heatCapSpec $* pderiv (sy QT.temp) time)

rocTempDerivGaussEq = neg (intAll (eqSymb surface) (sy thFluxVect $. sy uNormalVect)) $+
  intAll (eqSymb vol) (sy volHtGen) $=
  intAll (eqSymb vol)
  (sy density $* sy QT.heatCapSpec $* pderiv (sy QT.temp) time)

rocTempDerivArbVolEq = (sy htFluxIn $* sy inSA $- (sy htFluxOut $*
  sy outSA)) $+ (sy volHtGen $* sy vol) $=
  intAll (eqSymb vol) (sy density $* sy QT.heatCapSpec $* pderiv (sy QT.temp) time)

rocTempDerivConsFlxEq = sy density $* sy QT.heatCapSpec $* sy vol $* deriv
  (sy QT.temp) time $= (sy htFluxIn $* sy inSA $- (sy htFluxOut $*
  sy outSA)) $+ (sy volHtGen $* sy vol)

rocTempDerivDensEq = sy mass $* sy QT.heatCapSpec $* deriv (sy QT.temp)
  time $= (sy htFluxIn $* sy inSA $- (sy htFluxOut
  $* sy outSA)) $+ (sy volHtGen $* sy vol)

rocTempSimpDerivEqns :: [ModelExpr]
rocTempSimpDerivEqns = [rocTempDerivIntegEq, rocTempDerivGaussEq, rocTempDerivArbVolEq, rocTempDerivConsFlxEq,
  rocTempDerivDensEq]

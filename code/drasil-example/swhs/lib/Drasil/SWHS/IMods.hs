module Drasil.SWHS.IMods (iMods, eBalanceOnWtr, eBalanceOnWtrDerivDesc1,
  eBalanceOnWtrDerivDesc3, eBalanceOnPCM, heatEInWtr, heatEInPCM, instModIntro) where

import Control.Lens((^.))

import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import qualified Language.Drasil.Sentence.Combinators as S
import Theory.Drasil (InstanceModel, im, imNoDeriv, qwC, qwUC, deModel',
  equationalModel, ModelKind, Derivation, mkDerivName, RelationConcept, makeRC)
import Data.List.Extras (weave)

import Data.Drasil.Citations

import Data.Drasil.Concepts.Documentation (assumption, condition, constraint,
  goal, input_, solution, output_)
import Data.Drasil.Concepts.Math (change, equation, ode, rightSide, rOfChng)
import Data.Drasil.Concepts.PhysicalProperties (liquid, solid)
import Data.Drasil.Concepts.Thermodynamics (boiling, heat,
  heatTrans, melting, phaseChange)
import Data.Drasil.Quantities.Math (surArea)
import Data.Drasil.Quantities.PhysicalProperties (mass, vol)
import Data.Drasil.Quantities.Physics (energy, time)
import Data.Drasil.Quantities.Thermodynamics (boilPt, heatCapSpec, htFlux,
  latentHeat, sensHeat, temp)
import Data.Drasil.SI_Units (centigrade, joule)

import Drasil.SWHS.Assumptions (assumpCTNOD, assumpSITWP, assumpPIS, assumpWAL,
  assumpPIT, assumpNIHGBWP, assumpVCMPN, assumpNGSP, assumpAPT, assumpTHCCoL,
  assumpCWTAT, assumpTPCAV)
import Drasil.SWHS.Concepts (coil, phsChgMtrl, tank, water)
import Drasil.SWHS.DataDefs (ddHtFusion, ddMeltFrac, balanceDecayRate,
  balanceDecayTime, balanceSolidPCM, balanceLiquidPCM)
import Drasil.SWHS.Derivations
import Drasil.SWHS.GenDefs (htFluxWaterFromCoil, htFluxPCMFromWater, rocTempSimp)
import Drasil.SWHS.Goals (waterTempGS, pcmTempGS, waterEnergyGS, pcmEnergyGS)
import Drasil.SWHS.TMods (sensHtE, latentHtE)
import Drasil.SWHS.Unitals (coilHTC, coilSA, eta, htFluxC, htFluxP, htCapLP,
  htCapSP, htCapW, htFusion, latentEP, meltFrac, pcmE, pcmHTC, pcmInitMltE,
  pcmMass, pcmSA, pcmVol, tInitMelt, tauLP, tauSP, tauW, tempC, tempInit,
  tempMeltP, tempPCM, tempW, timeFinal, volHtGen, watE, wMass, wVol)

iMods :: [InstanceModel]
iMods = [eBalanceOnWtr, eBalanceOnPCM, heatEInWtr, heatEInPCM]

---------
-- IM1 --
---------
eBalanceOnWtr :: InstanceModel
eBalanceOnWtr = im (deModel' eBalanceOnWtrRC)
  [qwUC wMass, qwUC htCapW, qwUC coilHTC, qwUC pcmSA, qwUC pcmHTC, qwUC coilSA
  ,qwUC tempPCM, qwUC timeFinal, qwC tempC $ UpFrom (Exc, sy tempInit)
  ,qwUC tempInit]
  -- [sy tempInit $< sy tempC]
  tempW []
  -- [0 $<= sy time $<= sy timeFinal]
  [dRef koothoor2013] (Just eBalanceOnWtrDeriv) "eBalanceOnWtr" balWtrDesc

eBalanceOnWtrRC :: RelationConcept
eBalanceOnWtrRC = makeRC "eBalanceOnWtrRC" (nounPhraseSP $ "Energy balance on " <>
  "water to find the temperature of the water") (tempW ^. defn) balWtrRel
  -- eBalanceOnWtrL

-- TODO: Clean this up properly once we have a better way of intermixing Expr & ModelExpr in files
balWtrRel :: ModelExpr
balWtrRel = deriv (sy tempW) time $= express balWtrExpr

balWtrExpr :: Expr
balWtrExpr = recip_ (sy tauW) $* ((sy tempC $- apply1 tempW time) $+
  (sy eta $* (apply1 tempPCM time $- apply1 tempW time)))

balWtrDesc :: [Sentence]
balWtrDesc = foldlSent <$> [
  [eS' tempPCM `S.is` "defined by", refS eBalanceOnPCM],
  [D.toSent (atStartNP (the input_)), phrase constraint, eS $ sy tempInit $<= sy tempC,
   "comes from", refS assumpCTNOD],
  [ch tauW `S.is` "calculated from", refS balanceDecayRate],
  [ch eta  `S.is` "calculated from", refS balanceDecayTime],
  ["The initial", plural condition, "for the", short ode `S.are`
   eS (apply tempW [exactDbl 0] $= apply tempPCM [exactDbl 0] $= sy tempInit) `follows` assumpSITWP],
  ["The", short ode, "applies as long as the", phrase water `S.is` EmptyS `S.in_`
   phrase liquid, "form" `sC` exprWUnit (realInterval tempW (Bounded (Exc, exactDbl 0) (Exc, exactDbl 100))) centigrade,
   "where", exprWUnit (exactDbl 0) centigrade `S.and_`
   exprWUnit (exactDbl 100) centigrade `S.are` D.toSent (pluralNP (NP.the ((melting `and_`
   boilPt) `of_PSNPNI` water))) `sC` "respectively",
   fromSources [assumpWAL, assumpAPT]]]

----------------------------------------------
--    Derivation of eBalanceOnWtr           --
----------------------------------------------
-- type Derivation = [Sentence]
eBalanceOnWtrDeriv :: Derivation
eBalanceOnWtrDeriv = mkDerivName (D.toSent (phraseNP (the energy)) +:+ "balance on water")
  (weave eBalanceOnWtrDerivSentences $ eS <$> eBalanceOnWtrDerivEqnsIM1)

eBalanceOnWtrDerivSentences :: [Sentence]
eBalanceOnWtrDerivSentences = [eBalanceOnWtrDerivDesc1 htTransEnd overAreas extraAssumps assumpNIHGBWP,
  eBalanceOnWtrDerivDesc2, eBalanceOnWtrDerivDesc3, eBalanceOnWtrDerivDesc4,
  eBalanceOnWtrDerivDesc5, eBalanceOnWtrDerivDesc6, eBalanceOnWtrDerivDesc7 eq2]

eBalanceOnWtrDerivDesc1 :: Sentence -> Sentence-> Sentence -> ConceptInstance -> Sentence
eBalanceOnWtrDerivDesc1 htEnd oa ea htA = foldlSentCol [
  "To find the", phrase rOfChng `S.of_` eS' tempW `sC`
  "we look at the", phrase energy, "balance on" +:+. phrase water, D.toSent (atStartNP (the vol)),
  "being considered" `S.isThe` D.toSent (phraseNP (vol `of_` water)) `S.inThe`
  phrase tank, eS' wVol `sC` "which has", phrase mass +:+. (eS' wMass `S.and_`
  phrase heatCapSpec `sC` eS' htCapW), atStart heatTrans, "occurs in the",
  phrase water, "from the", phrase coil, "as", eS' htFluxC,
  sParen (refS htFluxWaterFromCoil) +:+ htEnd `sC` EmptyS +:+. oa, ea, "No", phrase heatTrans, "occurs to", "outside" `S.the_ofThe`
  phrase tank `sC` "since it has been assumed to be perfectly insulated" +:+.
  sParen (refS assumpPIT), "Since the", phrase assumption `S.is` "made that no internal heat" `S.is` "generated" +:+.
  (sParen (refS htA) `sC` eS (sy volHtGen $= exactDbl 0)),
  "Therefore" `sC` D.toSent (phraseNP (the equation)) `S.for`
  refS rocTempSimp, "can be written as"]

htTransEnd :: Sentence
htTransEnd = foldlSent_ ["and from the", phrase water, "into the",
  short phsChgMtrl, "as", ch htFluxP, sParen (refS htFluxPCMFromWater)]

overAreas :: Sentence
overAreas = "over areas" +:+ ch coilSA `S.and_` ch pcmSA `sC` "respectively"

extraAssumps :: Sentence
extraAssumps = foldlSent ["The thermal flux" `S.is` "constant over", ch coilSA `sC`
  "since", D.toSent (phraseNP (temp `the_ofThe` coil)) `S.is` "assumed to not vary along its length",
  sParen (refS assumpTHCCoL) `sC` EmptyS `S.andThe` "thermal flux" `S.is` "constant over",
  ch pcmSA `sC` "since", phrase temp `S.the_ofThe` short phsChgMtrl `S.isThe`
  "same throughout its", phrase vol, sParen (refS assumpTPCAV) `S.andThe`
  phrase water `S.is` "fully mixed", sParen (refS assumpCWTAT)]

eBalanceOnWtrDerivDesc2 :: Sentence
eBalanceOnWtrDerivDesc2 = foldlSentCol ["Using", refS htFluxWaterFromCoil `S.for`
  ch htFluxC `S.and_` refS htFluxPCMFromWater `S.for` ch htFluxP `sC` "this can be written as"]

eBalanceOnWtrDerivDesc3 :: Sentence
eBalanceOnWtrDerivDesc3 = foldlSentCol ["Dividing", eqN 2, "by", eS' eq1 `sC` "we obtain"]

eBalanceOnWtrDerivDesc4 :: Sentence
eBalanceOnWtrDerivDesc4 = foldlSentCol ["Factoring the negative sign out" `S.of_`
  ("second term" `S.the_ofThe` (phrase rightSide +:+ sParen (short rightSide)))
  `S.of_` eqN 3 `S.and_` "multiplying it by", ch coilHTC, ch coilSA, "/", ch coilHTC,
  ch coilSA, "yields"]

-- TODO: Typo. Not fixing immediately because I want to keep stable diffs empty for this PR.
eBalanceOnWtrDerivDesc5 :: Sentence
eBalanceOnWtrDerivDesc5 = "Rearranging this" +:+ phrase equation +: "gives us"

eBalanceOnWtrDerivDesc6 :: Sentence
eBalanceOnWtrDerivDesc6 = substitute [balanceDecayRate, balanceDecayTime]

eBalanceOnWtrDerivDesc7 :: Expr -> Sentence
eBalanceOnWtrDerivDesc7 eq22 = foldlSentCol ["Finally, factoring out", eS' eq22 `sC`
  "we" `S.are` "left with the governing", short ode]

eq1, eq2 :: Expr
eq1 = sy wMass $* sy htCapW
eq2 = recip_ $ sy tauW

---------
-- IM2 --
---------
eBalanceOnPCM :: InstanceModel
eBalanceOnPCM = im (deModel' eBalanceOnPCMRC) [qwC tempMeltP $ UpFrom (Exc, sy tempInit)
  , qwUC timeFinal, qwUC tempInit, qwUC pcmSA
  , qwUC pcmHTC, qwUC pcmMass, qwUC htCapSP, qwUC htCapLP]
  tempPCM []
  [dRef koothoor2013] (Just eBalanceOnPCMDeriv) "eBalanceOnPCM" balPCMNotes

eBalanceOnPCMRC :: RelationConcept
eBalanceOnPCMRC = makeRC "eBalanceOnPCMRC" (nounPhraseSP
  "Energy Balance on PCM to find temperature of PCM")
  (tempPCM ^. defn) balPCMRel -- eBalanceOnPCML

balPCMRel :: ModelExpr
balPCMRel = deriv (sy tempPCM) time $= balPCMExpr

balPCMExpr :: PExpr
balPCMExpr = completeCase [case1, case2, case3]
  where case1 = (recip_ (sy tauSP) $* (apply1 tempW time $-
          apply1 tempPCM time), realInterval tempPCM (UpTo (Exc, sy tempMeltP)))
        case2 = (recip_ (sy tauLP) $* (apply1 tempW time $-
          apply1 tempPCM time), realInterval tempPCM (UpFrom (Exc,sy tempMeltP)))
        case3 = (exactDbl 0, sy tempPCM $= sy tempMeltP $&& realInterval meltFrac (Bounded (Exc, exactDbl 0) (Exc, exactDbl 1)))

balPCMNotes :: [Sentence]
balPCMNotes = foldlSent <$> [
  [ch tempW `S.is` "defined by", refS eBalanceOnWtr],
  [D.toSent (atStartNP (the input_)), phrase constraint, eS $ sy tempInit $<= sy tempMeltP,
   "comes from", refS assumpPIS],
  [D.toSent (atStartNP (the temp)), "remains constant at", ch tempMeltP `sC`
   "even with the heating", sParen "or cooling" `sC` "until the",
   phrase phaseChange, "has occurred for all" `S.of_` "the material; that" `S.is`
   "as long as" +:+. eS (realInterval meltFrac $ Bounded (Exc, exactDbl 0) (Exc, exactDbl 1)), ch meltFrac,
   fromSource ddMeltFrac `S.is`
   "determined as part" `S.ofThe` phrase heat, phrase energy `S.inThe`
   short phsChgMtrl `sC` "as given" `S.in_` sParen (refS heatEInPCM)],
  [ch tauSP `S.is` "calculated" `S.in_` refS balanceSolidPCM],
  [ch tauLP `S.is` "calculated" `S.in_` refS balanceLiquidPCM],
  ["The initial", plural condition, "for the", short ode `S.are`
   eS (apply tempW [exactDbl 0] $= apply tempPCM [exactDbl 0] $= sy tempInit) `follows` assumpSITWP]] -- TODO: fix typing

 ----------------------------------------------
--    Derivation of eBalanceOnPCM          --
----------------------------------------------
eBalanceOnPCMDeriv :: Derivation
eBalanceOnPCMDeriv = mkDerivName (D.toSent (phraseNP (the energy)) +:+
  "balance" `S.onThe` "PCM during sensible heating phase")
  (weave eBalanceOnPCMDerivSentences (eS <$> eBalanceOnPCMDerivEqnsIM2)
  <> [eBalanceOnPCMDerivDesc5, eBalanceOnPCMDerivDesc6, eBalanceOnPCMDerivDesc7])

eBalanceOnPCMDerivSentences :: [Sentence]
eBalanceOnPCMDerivSentences = [eBalanceOnPCMDerivDesc1, eBalanceOnPCMDerivDesc2,
  eBalanceOnPCMDerivDesc3, eBalanceOnPCMDerivDesc4]

eBalanceOnPCMDerivDesc1 :: Sentence
eBalanceOnPCMDerivDesc1 = foldlSentCol [
  "To find the", phrase rOfChng `S.of_` ch tempPCM `sC` "we look at the",
  phrase energy, "balance on the" +:+. short phsChgMtrl, "The", phrase vol,
  "being considered" `S.isThe` phrase pcmVol +:+. sParen (ch pcmVol),
  "The derivation that follows" `S.is` "initially" `S.for` "the solid" +:+. short phsChgMtrl,
  "The" +:+. (phrase pcmMass `S.is` ch pcmMass `S.andThe` phrase htCapSP `S.is` ch htCapSP),
  D.toSent (atStartNP (the htFluxP)) `S.is` ch htFluxP, sParen (refS htFluxPCMFromWater),
  "over", phrase pcmSA +:+. ch pcmSA, "The thermal flux" `S.is` "constant over",
  ch pcmSA `sC` "since", phrase temp `S.the_ofThe` short phsChgMtrl `S.isThe`
  "same throughout its", phrase vol, sParen (refS assumpTPCAV) `S.andThe`
  phrase water `S.is` "fully mixed" +:+. sParen (refS assumpCWTAT),
  "There is no", phrase htFlux, phrase output_, "from the" +:+. short phsChgMtrl,
  "Assuming no volumetric", phrase heat, "generation per unit", phrase vol,
  sParen (refS assumpNIHGBWP) `sC` eS (sy volHtGen $= exactDbl 0) `sC`
  "the equation for", refS rocTempSimp, "can be written as"]

eBalanceOnPCMDerivDesc2 :: Sentence
eBalanceOnPCMDerivDesc2 = foldlSentCol ["Using", refS htFluxPCMFromWater `S.for`
  ch htFluxP `sC` "this", phrase equation, "can be written as"]

eBalanceOnPCMDerivDesc3 :: Sentence
eBalanceOnPCMDerivDesc3 = foldlSentCol ["Dividing by", ch pcmMass, ch htCapSP, "we obtain"]

eBalanceOnPCMDerivDesc4 :: Sentence
eBalanceOnPCMDerivDesc4 = substitute [balanceSolidPCM]

eBalanceOnPCMDerivDesc5 :: Sentence
eBalanceOnPCMDerivDesc5 = foldlSent [
  eqN 4, "applies for the", phrase solid +:+. short phsChgMtrl, "In the case where all" `S.ofThe`
  short phsChgMtrl `S.is` "melted" `sC` "the same derivation applies" `sC` "except that",
  htCapSP `isReplacedBy` htCapLP `sC` "and thus" +:+. (tauSP `isReplacedBy` tauLP),
  "Although a small change in", phrase surArea, "would be expected with", phrase melting `sC`
  "this is not included" `sC` "since the", phrase vol, "change" `S.ofThe` short phsChgMtrl,
  "with", phrase melting `S.is` "assumed to be negligible", sParen (refS assumpVCMPN)]
  where isReplacedBy a b = ch a `S.is` "replaced by" +:+ ch b

eBalanceOnPCMDerivDesc6 :: Sentence
eBalanceOnPCMDerivDesc6 = foldlSent [
  "In the case where", eS' eq6_1 `S.and_` "not all" `S.ofThe` short phsChgMtrl `S.is`
  "melted" `sC` "the", phrase tempPCM +:+. "does not change", "Therefore" `sC` eq6_2]

eBalanceOnPCMDerivDesc7 :: Sentence
eBalanceOnPCMDerivDesc7 = foldlSent [
  "This derivation does not consider", phrase boiling `S.the_ofThe` short phsChgMtrl `sC`
  "as the PCM" `S.is` "assumed to either be in a", phrase solid, "state or a",
  phrase liquid, "state", sParen (refS assumpNGSP)]

eq6_1 :: Expr
eq6_1 = sy tempPCM $= sy tempMeltP
eq6_2 :: Sentence
eq6_2 = foldlSent_ ["d", ch tempPCM, "/ d", ch time, "= 0"]
{-
eq6_2 :: Expr
eq6_2 = (deriv (sy tempPCM) time) $= 0
-}

---------
-- IM3 --
---------
heatEInWtr :: InstanceModel
heatEInWtr = imNoDeriv heatEInWtrMK
  [qwUC tempInit, qwUC wMass, qwUC htCapW, qwUC wMass]
  watE [] [dRef koothoor2013]
  "heatEInWtr" htWtrNotes

heatEInWtrMK :: ModelKind Expr
heatEInWtrMK = equationalModel "heatEInWtrIM"
  (nounPhraseSP "Heat energy in the water") heatEInWtrFD

heatEInWtrFD :: SimpleQDef
heatEInWtrFD = mkFuncDefByQ watE [time] htWtrExpr

htWtrExpr :: Expr
htWtrExpr = sy htCapW $* sy wMass $*
  (apply1 tempW time $- sy tempInit)

htWtrNotes :: [Sentence]
htWtrNotes = foldlSent <$> [
  ["The above", phrase equation `S.is` "derived using", refS sensHtE],
  [D.toSent (atStartNP (NP.the (change `in_`temp))) `S.isThe` "difference between the",
  (introduceVar tempW `sC` ("at" +:+ phrase time +:+ chWithUnit time))
    `S.andThe` introduceVar tempInit],
  ["This", phrase equation, "applies as long as",
   eS (realInterval tempW (Bounded (Exc, exactDbl 0) (Exc, exactDbl 100))) <>
  unitSym tempW, sParen $ refS assumpWAL `sC` refS assumpAPT]]

---------
-- IM4 --
---------
heatEInPCM :: InstanceModel
heatEInPCM = imNoDeriv (deModel' heatEInPCMRC) [qwC tempMeltP $ UpFrom (Exc, sy tempInit)
  , qwUC timeFinal, qwUC tempInit, qwUC pcmSA, qwUC pcmHTC
  , qwUC pcmMass, qwUC htCapSP, qwUC htCapLP, qwUC tempPCM, qwUC htFusion, qwUC tInitMelt]
  pcmE
  [] [dRef koothoor2013]
  "heatEInPCM" htPCMNotes

heatEInPCMRC :: RelationConcept
heatEInPCMRC = makeRC "heatEInPCMRC" (nounPhraseSP "Heat energy in the PCM")
  (pcmE ^. defn) htPCMRel

htPCMRel :: Relation
htPCMRel = sy pcmE $= completeCase [case1, case2, case3]
  where case1 = (sy htCapSP $* sy pcmMass $* (apply1 tempPCM time $-
          sy tempInit), realInterval tempPCM (UpTo (Exc, sy tempMeltP)))

        case2 = (sy pcmInitMltE $+ (sy htFusion $* sy pcmMass) $+
          (sy htCapLP $* sy pcmMass $* (apply1 tempPCM time $-
          sy tempMeltP)), realInterval tempPCM (UpFrom (Exc, sy tempMeltP)))

        case3 = (sy pcmInitMltE $+ apply1 latentEP time,
          sy tempPCM $= sy tempMeltP $&& realInterval meltFrac (Bounded (Exc, exactDbl 0) (Exc, exactDbl 1)))

htPCMNotes :: [Sentence]
htPCMNotes = foldlSent <$> [
  ["The above", phrase equation `S.is` "derived using",
   refS sensHtE `S.and_` refS latentHtE],
  [ch pcmE, "for the", phrase solid, short phsChgMtrl `S.is` "found using",
   refS sensHtE `S.for` phrase sensHeat <> "ing, with",
   D.toSent (phraseNP (heatCapSpec `the_ofThe` solid)), short phsChgMtrl `sC` chWithUnit htCapSP `S.andThe` phrase change `S.inThe`
   short phsChgMtrl, phrase temp, "from the", introduceVar tempInit],
  [ch pcmE, "for the melted", short phsChgMtrl, sParen (eS (sy tempPCM $> sy pcmInitMltE)),
   "is found using", refS sensHtE `S.for` D.toSent (phraseNP (sensHeat `ofThe` liquid)),
   short phsChgMtrl, "plus the", phrase energy, "when", phrase melting, "starts" `sC`
   "plus", (phrase energy +:+ "required to melt all") `S.the_ofThe` short phsChgMtrl],
  [D.toSent (atStartNP (the energy)), "required to melt all" `S.ofThe` short phsChgMtrl `S.is`
   exprWUnit (sy htFusion $* sy pcmMass) joule,
   fromSource ddHtFusion],
  [D.toSent (atStartNP (NP.the (change `in_` temp))) `S.is`
   exprWUnit (sy tempPCM $- sy tempMeltP) centigrade],
  [ch pcmE, "during", phrase melting `S.ofThe` short phsChgMtrl `S.is` "found using the",
   phrase energy, "required at", "instant" +:+
   phrase melting `S.the_ofThe` short phsChgMtrl, "begins" `sC` ch pcmInitMltE, "plus the",
   phrase latentHeat, phrase energy, "added" `S.toThe` short phsChgMtrl `sC`
   chWithUnit latentEP, "since the", phrase time, "when",
   phrase melting, "began", chWithUnit tInitMelt],
  [D.toSent (atStartNP (NP.the (combineNINI heat energy))) `S.for` phrase boiling `S.ofThe` short phsChgMtrl,
   "is not detailed" `sC` "since the", short phsChgMtrl `S.is` "assumed to either be in a",
   phrase solid `S.or_` phrase liquid, "state", sParen (refS assumpNGSP),
   sParen (refS assumpPIS)]]

-----------
-- Intro --
-----------

instModIntro :: Sentence
instModIntro = foldlSent [D.toSent $ atStartNP' (the goal), foldlList Comma List
  (refS <$> [waterTempGS, pcmTempGS, waterEnergyGS, pcmEnergyGS]) `S.are`
  "solved by" +:+. foldlList Comma List (refS
  <$> [eBalanceOnWtr, eBalanceOnPCM, heatEInWtr, heatEInPCM]), D.toSent (atStartNP' (the solution))
  `S.for` refS eBalanceOnWtr `S.and_`
  refS eBalanceOnPCM `S.are` "coupled since the", plural solution
  `S.for` ch tempW `S.and_` ch tempPCM +:+. "depend on one another",
  refS heatEInWtr, "can be solved once", refS eBalanceOnWtr +:+.
  "has been solved", D.toSent (atStartNP' (the solution)) `S.of_` refS eBalanceOnPCM `S.and_`
  refS heatEInPCM `S.are` "also coupled" `sC` "since the",
  phrase tempPCM `S.andThe` phrase pcmE, "depend" `S.onThe` phrase phaseChange]

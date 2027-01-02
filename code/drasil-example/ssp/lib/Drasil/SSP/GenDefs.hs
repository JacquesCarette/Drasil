module Drasil.SSP.GenDefs (normForcEq, bsShrFEq, resShr, mobShr,
  normShrR, generalDefinitions,
  normForcEqGD, bsShrFEqGD, resShrGD, mobShrGD, normShrRGD, momentEqlGD,
  mobShearWOGD, resShearWOGD, srfWtrFGD) where

import Prelude hiding (sin, cos, tan)

import qualified Data.List.NonEmpty as NE

import Drasil.Database (mkUid)
import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Development as D
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.SRS.Concepts as SRS (physSyst)

import Data.Drasil.SI_Units (metre, newton)
import Data.Drasil.Concepts.Documentation (analysis, assumption, component,
  constant, definition, method_, value)
import Data.Drasil.Concepts.Math (equation, zDir)
import Data.Drasil.Concepts.Physics (twoD)
import Data.Drasil.Concepts.SolidMechanics (normForce, shearForce)
import Data.Drasil.Quantities.Math (area)
import Data.Drasil.Quantities.PhysicalProperties (len, specWeight)
import Data.Drasil.Quantities.Physics (displacement, force, height,
  pressure, torque, weight)
import Data.Drasil.Theories.Physics (weightGD, hsPressureGD, torqueDD)

import Theory.Drasil

import Data.List.Extras (weave)

import Drasil.SSP.Assumptions (assumpFOSL, assumpSLH, assumpSP, assumpSLI,
  assumpINSFL, assumpPSC, assumpSBSBISL, assumpWIBE, assumpWISE, assumpNESSS,
  assumpHFSM)
import Drasil.SSP.BasicExprs (eqlExpr, eqlExprN, momExpr)
import Drasil.SSP.DataDefs (intersliceWtrF, angleA, angleB, lengthB, lengthLb,
  lengthLs, slcHeight, normStressDD, tangStressDD, ratioVariation)
import Drasil.SSP.Defs (intrslce, slice, slope, slopeSrf, slpSrf, soil,
  soilPrpty, waterTable)
import Drasil.SSP.Figures (figForceActing)
import Drasil.SSP.References (chen2005, fredlund1977, karchewski2012)
import Drasil.SSP.TMods (factOfSafety, equilibrium, mcShrStrgth, effStress)
import Drasil.SSP.Unitals (baseAngle, baseHydroForce, baseLngth, baseWthX,
  dryWeight, earthqkLoadFctr, effCohesion, fricAngle, fs, genericA, genericM,
  genericSpWght, impLoadAngle, intNormForce, intShrForce, index, inxi, inxiM1,
  midpntHght, mobShrI, momntArm, normToShear, nrmFSubWat, rotForce, satWeight,
  scalFunc, shearFNoIntsl, shrResI, shrStress, totNrmForce, shearRNoIntsl,
  slcWght, sliceHght, sliceHghtW, slipHght, slopeHght, surfHydroForce,
  surfAngle, surfLngth, surfLoad, watrForce, waterHght, waterWeight, dryVol,
  satVol, yi, zcoord)

-------------------------
-- General Definitions --
-------------------------
generalDefinitions :: [GenDefn]
generalDefinitions = [normForcEqGD, bsShrFEqGD, resShrGD, mobShrGD,
 effNormFGD, resShearWOGD, mobShearWOGD, normShrRGD, momentEqlGD, weightGD,
 sliceWghtGD, hsPressureGD, baseWtrFGD, srfWtrFGD]

normForcEqGD, bsShrFEqGD, resShrGD, mobShrGD, effNormFGD, resShearWOGD,
  mobShearWOGD, normShrRGD, momentEqlGD, sliceWghtGD, baseWtrFGD,
  srfWtrFGD :: GenDefn
normForcEqGD = gd (othModel' normForcEq) (getUnit totNrmForce)   (Just nmFEqDeriv)
  [dRef chen2005]                      "normForcEq"  [nmFEqDesc]
bsShrFEqGD   = gd (othModel' bsShrFEq)   (getUnit mobShrI)       (Just bShFEqDeriv)
  [dRef chen2005]                      "bsShrFEq"    [bShFEqDesc]
resShrGD     = gd (othModel' resShr)     (getUnit shrResI)       (Just resShrDeriv)
  [dRef chen2005]                      "resShr"      [resShrDesc]
mobShrGD     = gd (othModel' mobShr)     (getUnit mobShrI)       (Just mobShrDeriv)
  [dRef chen2005]                      "mobShr"      [mobShrDesc]
effNormFGD   = gd (othModel' effNormF)   (getUnit nrmFSubWat)    (Just effNormFDeriv)
  [dRef chen2005]                      "effNormF"    [effNormFDesc]
resShearWOGD = gd (othModel' resShearWO) (getUnit shearRNoIntsl) Nothing
  (dRef <$> [chen2005, karchewski2012]) "resShearWO"  [resShearWODesc]
mobShearWOGD = gd (othModel' mobShearWO) (getUnit shearFNoIntsl) Nothing
  (dRef <$> [chen2005, karchewski2012]) "mobShearWO"  [mobShearWODesc]
normShrRGD   = gd (equationalModel' normShrR)   (getUnit intShrForce)   Nothing
  [dRef chen2005]                      "normShrR"    [nmShrRDesc]
momentEqlGD  = gd momentEqlModel        (Just newton)            (Just momEqlDeriv)
  [dRef chen2005]                      "momentEql"   [momEqlDesc]
sliceWghtGD  = gd (othModel' sliceWght)  (getUnit slcWght)       (Just sliceWghtDeriv)
  [dRef fredlund1977]                  "sliceWght"   [sliceWghtNotes]
baseWtrFGD   = gd (othModel' baseWtrF)   (getUnit baseHydroForce) (Just bsWtrFDeriv)
  [dRef fredlund1977]                  "baseWtrF"    [bsWtrFNotes]
srfWtrFGD    = gd (othModel' srfWtrF)    (getUnit surfHydroForce) (Just srfWtrFDeriv)
  [dRef fredlund1977]                  "srfWtrF"     [srfWtrFNotes]
--
normForcEq :: RelationConcept
normForcEq = makeRC "normForcEq" (nounPhraseSP "normal force equilibrium")
  nmFEqDesc nmFEqRel

nmFEqRel :: Relation
nmFEqRel = inxi totNrmForce $= eqlExprN cos sin
  (\x y -> x $- inxiM1 intShrForce $+ inxi intShrForce $+ y)

nmFEqDesc :: Sentence
nmFEqDesc = foldlSent ["This equation satisfies", refS equilibrium +:+.
  "in the normal direction", foldlList Comma List
  [slcWght `definedIn'''` sliceWghtGD, surfHydroForce `definedIn'''` srfWtrFGD,
  surfAngle `definedIn'''` angleB, baseAngle `definedIn'''` angleA]]

nmFEqDeriv :: Derivation
nmFEqDeriv = mkDerivNoHeader [foldlSent [atStart normForcEq `S.is`
  "derived from the free body diagram" `S.of_`
  (refS figForceActing `S.in_` refS (SRS.physSyst [] []))]]

--
bsShrFEq :: RelationConcept
bsShrFEq = makeRC "bsShrFEq" (nounPhraseSP "base shear force equilibrium")
  bShFEqDesc bShFEqRel

bShFEqRel :: Relation
bShFEqRel = inxi mobShrI $= eqlExpr sin cos
  (\x y -> x $- inxiM1 intShrForce $+ inxi intShrForce $+ y)

bShFEqDesc :: Sentence
bShFEqDesc = foldlSent ["This equation satisfies", refS equilibrium +:+.
  "in the shear direction", foldlList Comma List [slcWght `definedIn'''` sliceWghtGD,
  surfHydroForce `definedIn'''` srfWtrFGD, surfAngle `definedIn'''` angleB,
  baseAngle `definedIn'''` angleA]]

bShFEqDeriv :: Derivation
bShFEqDeriv = mkDerivNoHeader [foldlSent [atStart bsShrFEq `S.is`
  "derived from the free body diagram" `S.of_`
  (refS figForceActing `S.in_` refS (SRS.physSyst [] []))]]
--
shrResEqn :: Expr
shrResEqn = inxi nrmFSubWat $* tan (inxi fricAngle) $+ (inxi effCohesion $*
  inxi baseLngth)

resShr :: RelationConcept
resShr = makeRC "resShr" (nounPhraseSP "resistive shear force")
  resShrDesc resShrRel -- genDef3Label

resShrRel :: Relation
resShrRel = inxi shrResI $= shrResEqn

resShrDesc :: Sentence
resShrDesc = foldlSent [baseLngth `definedIn'''` lengthLb]

resShrDeriv :: Derivation
resShrDeriv = mkDerivNoHeader [foldlSent ["Derived by substituting",
  refS normStressDD `S.and_` refS tangStressDD, "into the Mohr-Coulomb", phrase shrStress `sC`
  refS mcShrStrgth `sC` "and multiplying both sides" `S.ofThe` phrase equation,
  "by", D.toSent (phraseNP (genericA `the_ofThe` slice)) `S.in_`
  "the shear-" <> ch zcoord +:+. "plane", "Since", D.toSent (phraseNP (the slope)),
  "is assumed to extend infinitely in", D.toSent (phraseNP (the zDir)),
  sParen (refS assumpPSC) `sC` "the resulting", plural force,
  "are expressed per", phrase metre, "in the" +:+. phrase zDir, "The",
  getTandS fricAngle `S.andThe` getTandS effCohesion `S.are` "not indexed by",
  ch index, "because they are assumed to be isotropic",
  sParen (refS assumpSLI) `S.andThe` phrase soil `S.is` "assumed to be",
  "homogeneous" `sC` "with", phrase constant, plural soilPrpty, "throughout",
  sParen (refS assumpSLH `sC` refS assumpSP)]]

--
mobShr :: RelationConcept
mobShr = makeRC "mobShr" (nounPhraseSP "mobilized shear force")
           mobShrDesc mobShrRel

mobShrRel :: Relation
mobShrRel = inxi mobShrI $= inxi shrResI $/ sy fs $= shrResEqn $/ sy fs

mobShrDesc :: Sentence
mobShrDesc = (baseLngth `definedIn'''` lengthLb !.)

mobShrDeriv :: Derivation
mobShrDeriv = mkDerivNoHeader [foldlSent_ [atStart' mobShrI `S.is` "derived by dividing",
  phrase definition `S.the_ofThe` ch shrResI, "from", refS resShrGD,
  "by", D.toSent (phraseNP (definition `the_ofThe` fs)), "from" +:+. refS factOfSafety,
  "The", getTandS fs, "is not indexed by", ch index,
  "because it" `S.is` "assumed to be", phrase constant `S.for` "the entire",
  phrase slpSrf +:+. sParen (refS assumpFOSL)]]

--
effNormF :: RelationConcept
effNormF = makeRC "effNormF"
  (nounPhraseSP "effective normal force") effNormFDesc effNormFRel

effNormFRel :: Relation
effNormFRel = inxi nrmFSubWat $= inxi totNrmForce $- inxi baseHydroForce

effNormFDesc :: Sentence
effNormFDesc = (baseHydroForce `definedIn'''` baseWtrFGD !.)

effNormFDeriv :: Derivation
effNormFDeriv = mkDerivNoHeader [foldlSent [
  "Derived by substituting", refS normStressDD, "into",
  refS effStress `S.and_` "multiplying both sides of", D.toSent (phraseNP (the equation)),
  "by", D.toSent (phraseNP (genericA `the_ofThe` slice)), "in the shear-" <>
  ch zcoord +:+. "plane", "Since", D.toSent (phraseNP (the slope)),
  "is assumed to extend infinitely in", D.toSent (phraseNP (the zDir)),
  sParen (refS assumpPSC) `sC` "the resulting", plural force,
  "are expressed per", phrase metre, "in", D.toSent (phraseNP (the zDir))]]

--

normShrR :: ModelQDef
normShrR = mkQuantDef intShrForce nmShrRExpr

nmShrRExpr :: PExpr
nmShrRExpr = sy normToShear $* sy scalFunc $* sy intNormForce

nmShrRDesc :: Sentence
nmShrRDesc = foldlSent ["Mathematical representation of the primary",
  phrase assumption, "for the Morgenstern-Price", phrase method_ +:+.
  sParen (refS assumpINSFL), scalFunc `definedIn'''` ratioVariation]

--
resShearWO :: RelationConcept
resShearWO = makeRC "resShearWO"
  (nounPhraseSP "resistive shear force, without interslice normal and shear forces") resShearWODesc resShearWORel

resShearWORel :: Relation
resShearWORel = inxi shearRNoIntsl $=
  ((inxi slcWght $+ (inxi surfHydroForce $* cos (inxi surfAngle))) $*
  cos (inxi baseAngle) $+ (neg (inxi watrForce) $+ inxiM1 watrForce $+
  (inxi surfHydroForce $* sin (inxi surfAngle)) $* sin (inxi baseAngle) $-
  inxi baseHydroForce) $* tan (inxi fricAngle) $+ (inxi effCohesion $*
  inxi baseLngth))

resShearWODesc :: Sentence
resShearWODesc = (foldlList Comma List [slcWght `definedIn'''` sliceWghtGD,
  surfHydroForce `definedIn'''` srfWtrFGD,
  surfAngle `definedIn'''` angleB,
  baseAngle `definedIn'''` angleA,
  watrForce `definedIn'''` intersliceWtrF,
  baseHydroForce `definedIn'''` baseWtrFGD,
  baseLngth `definedIn'''` lengthLb] !.)

--
--
mobShearWO :: RelationConcept
mobShearWO = makeRC "mobShearWO"
  (nounPhraseSP "mobilized shear force, without interslice normal and shear forces") mobShearWODesc mobShearWORel

mobShearWORel :: Relation
mobShearWORel = inxi shearFNoIntsl $= ((inxi slcWght $+ (inxi surfHydroForce $*
  cos (inxi surfAngle))) $* sin (inxi baseAngle) $- ((neg (inxi watrForce) $+
  inxiM1 watrForce $+ (inxi surfHydroForce $* sin (inxi surfAngle))) $* cos (inxi baseAngle)))

mobShearWODesc :: Sentence
mobShearWODesc = (foldlList Comma List [slcWght `definedIn'''` sliceWghtGD,
  surfHydroForce `definedIn'''` srfWtrFGD,
  surfAngle `definedIn'''` angleB,
  baseAngle `definedIn'''` angleA,
  watrForce `definedIn'''` intersliceWtrF] !.)

--
momentEqlModel :: ModelKind ModelExpr
momentEqlModel = equationalConstraints' $
  mkConstraintSet (mkUid "momentEql") (nounPhraseSP "moment equilibrium") momEqlDesc $
  NE.fromList [express momEqlExpr]

momEqlExpr :: Expr
momEqlExpr = exactDbl 0 $= momExpr (\ x y -> x $+
  (half (inxi baseWthX) $* (inxi intShrForce $+ inxiM1 intShrForce)) $+ y)

momEqlDesc :: Sentence
momEqlDesc = foldlSent ["This", phrase equation, "satisfies",
  refS equilibrium, "for the net" +:+. phrase genericM,
  foldlList Comma List [baseWthX `definedIn'''` lengthB,
  baseAngle `definedIn'''` angleA,
  slcWght `definedIn'''` sliceWghtGD,
  midpntHght `definedIn'''` slcHeight,
  surfHydroForce `definedIn'''` srfWtrFGD,
  surfAngle `definedIn'''` angleB]]

momEqlDeriv :: Derivation
momEqlDeriv = mkDerivNoHeader (weave momEqlDerivSentences momEqlDerivEqns)

momEqlDerivSentences :: [Sentence]
momEqlDerivSentences = foldlSentCol <$> [momEqlDerivTorqueSentence,
  momEqlDerivMomentSentence, momEqlDerivNormaliSentence,
  momEqlDerivNormaliM1Sentence, momEqlDerivWateriSentence,
  momEqlDerivWateriM1Sentence, momEqlDerivSheariSentence,
  momEqlDerivSheariM1Sentence, momEqlDerivSeismicIntSentence,
  momEqlDerivSeismicSentence, momEqlDerivSeismicWSentence,
  momEqlDerivHydroSentence, momEqlDerivExtSentence, momEqlDerivFinalSentence]

momEqlDerivEqns :: [Sentence]
momEqlDerivEqns = eS <$> [momEqlDerivTorqueEqn, momEqlDerivMomentEqn,
  momEqlDerivNormaliEqn, momEqlDerivNormaliM1Eqn, momEqlDerivWateriEqn,
  momEqlDerivWateriM1Eqn, momEqlDerivSheariEqn,
  momEqlDerivSheariM1Eqn, momEqlDerivSeismicIntEqn,
  momEqlDerivSeismicEqn, momEqlDerivSeismicWEqn,
  momEqlDerivHydroEqn, momEqlDerivExtEqn,
  momEqlDerivFinalEqn]

momEqlDerivTorqueSentence, momEqlDerivMomentSentence,
  momEqlDerivNormaliSentence, momEqlDerivNormaliM1Sentence,
  momEqlDerivWateriSentence, momEqlDerivWateriM1Sentence,
  momEqlDerivSheariSentence, momEqlDerivSheariM1Sentence,
  momEqlDerivSeismicIntSentence, momEqlDerivSeismicSentence,
  momEqlDerivSeismicWSentence, momEqlDerivHydroSentence,
  momEqlDerivExtSentence, momEqlDerivFinalSentence :: [Sentence]

momEqlDerivTorqueEqn, momEqlDerivMomentEqn,
  momEqlDerivNormaliEqn, momEqlDerivNormaliM1Eqn, momEqlDerivWateriEqn,
  momEqlDerivWateriM1Eqn, momEqlDerivSheariEqn,
  momEqlDerivSheariM1Eqn, momEqlDerivSeismicIntEqn,
  momEqlDerivSeismicEqn, momEqlDerivSeismicWEqn,
  momEqlDerivHydroEqn, momEqlDerivExtEqn,
  momEqlDerivFinalEqn :: PExpr

momEqlDerivTorqueSentence = [atStart genericM, "is equal to",
  phrase torque `sC` "so", D.toSent (phraseNP (the equation)), "from", refS torqueDD,
  "will be used to calculate", plural genericM]

momEqlDerivMomentSentence = ["Considering one dimension, with",
  plural genericM, "in the clockwise direction as positive and",
  plural genericM, "in the counterclockwise direction as negative" `sC`
  "and replacing", D.toSent (phraseNP (the torque)), "symbol with", D.toSent (phraseNP (the genericM)),
  "symbol,", D.toSent (phraseNP (the equation)), "simplifies to"]

momEqlDerivNormaliSentence = ["where", ch rotForce `S.isThe`
  phrase rotForce `S.and_` ch momntArm `S.isThe` phrase momntArm `sC`
  "or the distance between", D.toSent (phraseNP (the force)) `S.andThe` "axis about" +:+.
  "which the rotation acts",
  "To represent", D.toSent (phraseNP (the momentEqlGD)) `sC` D.toSent (pluralNP (the genericM)),
  "from each", phrase force, "acting on a", phrase slice +:+.
  "must be considered and added together", D.toSent (atStartNP' (the force)),
  "acting on a", phrase slice, "are all shown in" +:+.
  refS figForceActing,
  "The midpoint of the base" `S.ofA` phrase slice, "is considered as the",
  "axis of rotation, from which", D.toSent (phraseNP (the momntArm)) +:+. "is measured",
  "Considering first", D.toSent (phraseNP (NP.the (combineNINI intrslce normForce))),
  "acting on", phrase slice, "interface", ch index `sC`
  D.toSent (phraseNP (the genericM)), "is negative because", D.toSent (phraseNP (the force)),
  "tends to rotate", D.toSent (phraseNP (the slice)), "in a counterclockwise",
  "direction" `sC` "and", D.toSent (phraseNP (the momntArm)) `S.is` D.toSent (phraseNP (height `the_ofThe`
  force)), "plus the difference" `S.in_` "height between the base at",
  phrase slice, "interface", ch index `S.andThe` "base at the midpoint of",
  phrase slice +:+. ch index,
  "Thus,", D.toSent (phraseNP (the genericM)), "is expressed as"]

momEqlDerivNormaliM1Sentence = ["For the", eS (sy index $- int 1) <> "th",
  phrase slice, "interface" `sC` D.toSent (phraseNP (the genericM)) `S.is`
  "similar but" `S.inThe` "opposite direction"]

momEqlDerivWateriSentence = ["Next,", D.toSent (phraseNP (the intrslce)), "normal water",
  phrase force +:+. "is considered", "This", phrase force, "is zero at",
  D.toSent (phraseNP (height `the_ofThe` waterTable)) `sC` "then increases linearly towards",
  "base" `S.the_ofThe` phrase slice, "due to the increasing water" +:+.
  phrase pressure, "For such a triangular distribution" `sC` "the resultant",
  phrase force +:+. ("acts at one-third" `S.ofThe` "height"), "Thus, for the",
  phrase intrslce, "normal water", phrase force, "acting on", phrase slice,
  "interface", ch index `sC` D.toSent (phraseNP (the genericM)), "is"]

momEqlDerivWateriM1Sentence = [D.toSent (atStartNP (the genericM)), "for the",
  phrase intrslce, "normal water", phrase force, "acting on", phrase slice,
  "interface", eS (sy index $- int 1), "is"]

momEqlDerivSheariSentence = [D.toSent (atStartNP (the intrslce)), phrase shearForce,
  "at", phrase slice, "interface", ch index, "tends to rotate in the",
  "clockwise direction, and", D.toSent (phraseNP (NP.the (momntArm `isThe` len))),
  "from", D.toSent (phraseNP (the slice)), "edge to", D.toSent (phraseNP (the slice)), "midpoint" `sC`
  "equivalent to half" `S.of_` ("width" `S.the_ofThe` phrase slice) `sC` "so the",
  phrase genericM, "is"]

momEqlDerivSheariM1Sentence = [D.toSent (atStartNP (NP.the (combineNINI intrslce shearForce))),
  "at", phrase slice, "interface", eS (sy index $- int 1), "also tends to",
  "rotate in the clockwise direction" `sC` "and has the same", phrase momntArm `sC`
  "so", D.toSent (phraseNP (the genericM)), "is"]

-- FIXME: Once differentials are expressible in Expr (issue #1407), change "sy yi" to the differential dy. "ch yi" actually means y and should stay as-is.
momEqlDerivSeismicIntSentence = ["Seismic", plural force, "act over the",
  "entire height of the" +:+. phrase slice, "For each horizontal segment"
  `S.ofThe` phrase slice `sC` "the seismic", phrase force `S.is`
  eS (sy earthqkLoadFctr $* inxi slcWght), "where", eS (inxi slcWght),
  "can be expressed as", eS (sy genericSpWght $* inxi baseWthX $* sy yi),
  "using", refS weightGD, "where", eS' yi, "is the height of" +:+.
  "the segment under consideration", "The corresponding", phrase momntArm `S.is`
  ch yi `sC` "the height from the base" `S.of_` D.toSent (phraseNP (the slice)) +:+.
  "to the segment under consideration", "In reality,", D.toSent (pluralNP (the force)),
  "near the surface" `S.of_` D.toSent (phraseNP (the soil)), "mass are slightly different",
  "due to the slope" `S.ofThe` "surface" `sC` "but this difference is assumed to be",
  "negligible" +:+. sParen (refS assumpNESSS), "The resultant",
  phrase genericM, "from", D.toSent (pluralNP (the force)), "on all of the segments",
  "with an equivalent resultant", phrase momntArm, "is determined by",
  "taking the integral over" +:+. D.toSent (phraseNP (NP.the (combineNINI slice height))),
  D.toSent (atStartNP' (the force)),
  "tend to rotate" `S.inThe` "counterclockwise direction" `sC` "so the",
  phrase genericM, "is negative"]

momEqlDerivSeismicSentence = ["Solving the definite integral yields"]

momEqlDerivSeismicWSentence = ["Using", refS weightGD,
  "again to express", eS (sy genericSpWght $* inxi baseWthX $* inxi midpntHght),
  "as", eS (inxi slcWght) `sC` D.toSent (phraseNP (the genericM)), "is"]

momEqlDerivHydroSentence = ["The surface hydrostatic", phrase force,
  "acts into the midpoint" `S.ofThe` "surface of", D.toSent (phraseNP (the slice)) +:+.
  sParen (refS assumpHFSM),
  "Thus, the vertical", D.toSent (phraseNP (component `ofThe` force)),
  "acts directly towards the point of rotation" `sC` "and has a",
  phrase genericM +:+. "of zero", "The horizontal", D.toSent (phraseNP (component
  `ofThe` force)), "tends to rotate" `S.in_` "a clockwise direction" `S.and_`
  D.toSent (phraseNP (the momntArm)), "is the entire height of the" +:+. phrase slice,
  "Thus,", D.toSent (phraseNP (the genericM)), "is"]

momEqlDerivExtSentence = ["The external", phrase force, "again acts into",
  "midpoint" `S.the_ofThe` phrase slice, "surface" `sC` "so the vertical",
  phrase component, "does not contribute to", D.toSent (phraseNP (the genericM)) `sC`
  "and", D.toSent (phraseNP (the momntArm)), "is again the entire height of the" +:+.
  phrase slice, D.toSent (atStartNP (the genericM)), "is"]

momEqlDerivFinalSentence = ["The base hydrostatic", D.toSent (phraseNP (force `and_`
  slice)), phrase weight, "both act in the direction" `S.ofThe` "point of",
  "rotation", sParen (refS assumpHFSM) `sC` "therefore both have",
  plural genericM +:+. "of zero", "Thus, all of", D.toSent (pluralNP (the genericM)) +:+.
  "have been determined", D.toSent (atStartNP (the momentEqlGD)) `S.is`
  "then represented by the sum of all", plural genericM]

momEqlDerivTorqueEqn = sy torque $= cross (sy displacement) (sy force)

momEqlDerivMomentEqn = sy genericM $= sy rotForce $* sy momntArm

momEqlDerivNormaliEqn = neg (inxi intNormForce) $* (inxi sliceHght $+
  (half (inxi baseWthX) $* tan (inxi baseAngle)))

momEqlDerivNormaliM1Eqn = inxiM1 intNormForce $* (inxiM1 sliceHght $-
  (half (inxi baseWthX) $* tan (inxi baseAngle)))

momEqlDerivWateriEqn = neg (inxi watrForce) $* (frac 1 3 $* inxi sliceHghtW $+
  (half (inxi baseWthX) $* tan (inxi baseAngle)))

momEqlDerivWateriM1Eqn = inxiM1 watrForce $* (frac 1 3 $* inxiM1 sliceHghtW $+
  (half (inxi baseWthX) $* tan (inxi baseAngle)))

momEqlDerivSheariEqn = inxi intShrForce $* half (inxi baseWthX)

momEqlDerivSheariM1Eqn = inxiM1 intShrForce $* half (inxi baseWthX)

momEqlDerivSeismicIntEqn = neg $ defint (eqSymb yi) (exactDbl 0) (inxi midpntHght)
  (sy earthqkLoadFctr $* sy genericSpWght $* inxi baseWthX $* sy yi)

momEqlDerivSeismicEqn = neg $ sy earthqkLoadFctr $* sy genericSpWght $*
  inxi baseWthX $* half (square (inxi midpntHght))

momEqlDerivSeismicWEqn = neg $ sy earthqkLoadFctr $* inxi slcWght $*
  half (inxi midpntHght)

momEqlDerivHydroEqn = inxi surfHydroForce $* sin (inxi surfAngle) $*
  inxi midpntHght

momEqlDerivExtEqn = inxi surfLoad $* sin (inxi impLoadAngle) $* inxi midpntHght

momEqlDerivFinalEqn = exactDbl 0 $= momExpr (\ x y -> x $+
  (half (inxi baseWthX) $* (inxi intShrForce $+ inxiM1 intShrForce)) $+ y)

--

sliceWght :: RelationConcept
sliceWght = makeRC "sliceWght" (nounPhraseSP "slice weight") sliceWghtNotes
  sliceWghtEqn

sliceWghtEqn :: Expr
sliceWghtEqn = inxi slcWght $= inxi baseWthX $* oneHalf $* completeCase [case1, case2, case3]
  where case1 = (((inxi slopeHght $- inxi slipHght) $+
          (inxiM1 slopeHght $- inxiM1 slipHght)) $* sy satWeight,
          (inxi waterHght $> inxi slopeHght) $||
          (inxiM1 waterHght $> inxiM1 slopeHght))
        case2 = (((inxi slopeHght $- inxi waterHght) $+
          (inxiM1 slopeHght $- inxiM1 waterHght)) $* sy dryWeight $+
          (((inxi waterHght $- inxi slipHght) $+
          (inxiM1 waterHght $- inxiM1 slipHght)) $* sy satWeight),
          (inxi slopeHght $>= inxi waterHght $>= inxi slipHght) $&&
          (inxiM1 slopeHght $>= inxiM1 waterHght $>= inxiM1 slipHght))
        case3 = (((inxi slopeHght $- inxi slipHght) $+
          (inxiM1 slopeHght $- inxiM1 slipHght)) $* sy dryWeight,
          (inxi waterHght $< inxi slipHght) $||
          (inxiM1 waterHght $< inxiM1 slipHght))

sliceWghtNotes :: Sentence
sliceWghtNotes = foldlSent ["This", phrase equation, "is based on the",
  phrase assumption, "that the surface and the base" `S.ofA` phrase slice,
  "are straight lines" +:+. sParen (refS assumpSBSBISL), "The",
  getTandS dryWeight `S.andThe` getTandS satWeight, "are not indexed by",
  ch index, "because", D.toSent (phraseNP (the soil)), "is assumed to be homogeneous" `sC`
  "with", D.toSent (pluralNP (combineNINI constant soilPrpty)), "throughout" +:+.
  sParen (refS assumpSLH), baseWthX `definedIn'''` lengthB]

sliceWghtDeriv :: Derivation
sliceWghtDeriv = mkDerivNoHeader (weave sliceWghtDerivSentences sliceWghtDerivEqns)

sliceWghtDerivEqns :: [Sentence]
sliceWghtDerivEqns = eS <$> [sliceWghtDerivSatCaseWeightEqn,
  sliceWghtDerivSatCaseSliceEqn, sliceWghtDerivDryCaseWeightEqn,
  sliceWghtDerivDryCaseSliceEqn, sliceWghtDerivMixCaseWeightEqn,
  sliceWghtDerivMixCaseSliceEqn]

sliceWghtDerivSentences :: [Sentence]
sliceWghtDerivSentences = foldlSentCol <$> [sliceWghtDerivSatCaseIntroSentence,
  sliceWghtDerivSatCase2DSentence, sliceWghtDerivDryCaseIntroSentence,
  sliceWghtDerivDryCase2DSentence, sliceWghtDerivMixCaseIntroSentence,
  sliceWghtDerivMixCase2DSentence]

sliceWghtDerivSatCaseIntroSentence, sliceWghtDerivSatCase2DSentence,
  sliceWghtDerivDryCaseIntroSentence, sliceWghtDerivDryCase2DSentence,
  sliceWghtDerivMixCaseIntroSentence,
  sliceWghtDerivMixCase2DSentence :: [Sentence]

sliceWghtDerivSatCaseWeightEqn, sliceWghtDerivSatCaseSliceEqn,
  sliceWghtDerivDryCaseWeightEqn, sliceWghtDerivDryCaseSliceEqn,
  sliceWghtDerivMixCaseWeightEqn, sliceWghtDerivMixCaseSliceEqn :: PExpr

sliceWghtDerivSatCaseIntroSentence = ["For the case where the",
  phrase waterTable, "is above", D.toSent (phraseNP (the slopeSrf)) `sC`
  D.toSent (phraseNP (the slcWght)), "come from", phrase weight `S.the_ofThe` "saturated" +:+.
  phrase soil,
  "Substituting", plural value, "for saturated", phrase soil, "into the",
  D.toSent (phraseNP (equation `for` weight)), "from", refS weightGD,
  "yields"]

sliceWghtDerivSatCase2DSentence = ["Due to", refS assumpPSC `sC`
  "only two dimensions are considered, so", D.toSent (pluralNP (the area)) `S.of_`
  "saturated", phrase soil, "are considered instead of the" +:+.
  phrase satVol,
  "Any given", phrase slice +:+. "has a trapezoidal shape",
  D.toSent (atStartNP (the area)) `S.ofA` "trapezoid" `S.is` "the average of",
  plural len `S.the_ofThe` "parallel sides multiplied by", D.toSent (phraseNP (the len)) +:+.
  "between the parallel sides", "The parallel sides in this case are the",
  phrase intrslce, "edges and", D.toSent (phraseNP (the len)), "between them" `S.isThe`
  "width of the" +:+. phrase slice, "Thus" `sC` D.toSent (phraseNP (the slcWght)),
  "are defined as"]

sliceWghtDerivSatCaseWeightEqn = inxi slcWght $= inxi satVol $* sy satWeight

sliceWghtDerivSatCaseSliceEqn = inxi slcWght $= inxi baseWthX $* oneHalf $*
  ((inxi slopeHght $- inxi slipHght) $+ (inxiM1 slopeHght $- inxiM1 slipHght)) $* sy satWeight

sliceWghtDerivDryCaseIntroSentence = ["For the case where the",
  phrase waterTable, "is below", D.toSent (phraseNP (the slpSrf)) `sC`
  D.toSent (phraseNP (the slcWght)), "come from", phrase weight `S.the_ofThe` "dry" +:+. phrase soil,
  "Substituting", plural value, "for dry", phrase soil, "into the",
  D.toSent (phraseNP (equation `for` weight)), "from", refS weightGD,
  "yields"]

sliceWghtDerivDryCase2DSentence = [refS assumpPSC, "again allows for",
  D.toSent (phraseNP (combineNINI twoD analysis)), "so", D.toSent (pluralNP (the area)) `S.of_` "dry",
  phrase soil, "are considered instead of the" +:+. phrase dryVol,
  "The trapezoidal", phrase slice,
  "shape" `S.is` "the same as in the previous case" `sC` "so", D.toSent (phraseNP (the slcWght)),
  "are defined as"]

sliceWghtDerivDryCaseWeightEqn = inxi slcWght $= inxi dryVol $* sy dryWeight

sliceWghtDerivDryCaseSliceEqn = inxi slcWght $= inxi baseWthX $* oneHalf $*
  ((inxi slopeHght $- inxi slipHght) $+ (inxiM1 slopeHght $- inxiM1 slipHght)) $* sy dryWeight

sliceWghtDerivMixCaseIntroSentence = ["For the case where the",
  phrase waterTable, "is between", D.toSent (phraseNP (NP.the (slopeSrf `and_`
  slpSrf))) `sC` D.toSent (phraseNP (the slcWght)), "are the sums of",
  plural weight `S.the_ofThe` "dry portions" `S.and_` plural weight `S.ofThe`
  "saturated portions of the" +:+. phrase soil,
  "Substituting", plural value, "for dry and saturated", phrase soil,
  "into", D.toSent (phraseNP (NP.the (equation `for` weight))),
  "from", refS weightGD, "and adding them together yields"]

sliceWghtDerivMixCase2DSentence = [refS assumpPSC, "again allows for",
  D.toSent (phraseNP (combineNINI twoD analysis)), "so", D.toSent (pluralNP (the area)) `S.of_` "dry",
  phrase soil `S.and_` plural area `S.of_` "saturated", phrase soil,
  "are considered instead of the" +:+. D.toSent (phraseNP (dryVol `and_` satVol)),
  D.toSent (atStartNP (the waterTable)) `S.is` "assumed to only intersect a", phrase slice,
  "surface or base at a", phrase slice, "edge",
  sParen (refS assumpWISE `sC` refS assumpWIBE) `sC` "so the" +:+.
  "dry and saturated portions each have trapezoidal shape", "For the dry",
  "portion, the parallel sides of the trapezoid are", D.toSent (pluralNP (the len)),
  "between", D.toSent (phraseNP (NP.the (slopeSrf `and_` waterTable))), "at the",
  phrase slice +:+. "edges", "For the saturated portion" `sC` "the parallel",
  "sides of the trapezoid are", D.toSent (pluralNP (the len)), "between the",
  D.toSent (phraseNP (waterTable `and_` slpSrf)), "at", D.toSent (phraseNP (the slice)) +:+.
  "edges", "Thus" `sC` D.toSent (phraseNP (the slcWght)), "are defined as"]

sliceWghtDerivMixCaseWeightEqn = inxi slcWght $= inxi dryVol $* sy dryWeight $+
  (inxi satVol $* sy satWeight)

sliceWghtDerivMixCaseSliceEqn = inxi slcWght $= (inxi baseWthX $* oneHalf $*
  (((inxi slopeHght $- inxi waterHght) $+
  (inxiM1 slopeHght $- inxiM1 waterHght)) $* sy dryWeight $+
  (((inxi waterHght $- inxi slipHght) $+
  (inxiM1 waterHght $- inxiM1 slipHght)) $* sy satWeight)))

--

baseWtrF :: RelationConcept
baseWtrF = makeRC "baseWtrF" (nounPhraseSP "base hydrostatic force")
  bsWtrFNotes bsWtrFEqn

bsWtrFEqn :: Expr
bsWtrFEqn = inxi baseHydroForce $= inxi baseLngth $* sy waterWeight $* oneHalf $*
  completeCase [case1, case2]
  where case1 = ((inxi waterHght $- inxi slipHght) $+
          (inxiM1 waterHght $- inxiM1 slipHght),
          (inxi waterHght $> inxi slipHght) $||
          (inxiM1 waterHght $> inxiM1 slipHght))
        case2 = (exactDbl 0, (inxi waterHght $<= inxi slipHght) $&&
          (inxiM1 waterHght $<= inxiM1 slipHght))

bsWtrFNotes :: Sentence
bsWtrFNotes = foldlSent ["This", phrase equation, "is based on the",
  phrase assumption, "that the base" `S.ofA` phrase slice,
  "is a straight line" +:+. sParen (refS assumpSBSBISL),
  baseLngth `definedIn'''` lengthLb]

bsWtrFDeriv :: Derivation
bsWtrFDeriv = mkDerivNoHeader (weave bsWtrFDerivSentences bsWtrFDerivEqns <>
  bsWtrFDerivEndSentence)

bsWtrFDerivEqns :: [Sentence]
bsWtrFDerivEqns = eS <$> [bsWtrFDerivWeightEqn, bsWtrFDerivHeightEqn,
  bsWtrFDerivSliceEqn]

bsWtrFDerivSentences :: [Sentence]
bsWtrFDerivSentences = foldlSentCol <$> [bsWtrFDerivIntroSentence,
  bsWtrFDerivHeightSentence, bsWtrFDeriv2DSentence]

bsWtrFDerivIntroSentence, bsWtrFDerivHeightSentence, bsWtrFDeriv2DSentence,
  bsWtrFDerivEndSentence :: [Sentence]

bsWtrFDerivWeightEqn, bsWtrFDerivHeightEqn, bsWtrFDerivSliceEqn :: PExpr

bsWtrFDerivIntroSentence = [D.toSent (atStartNP (the baseHydroForce)), "come from the",
  "hydrostatic", phrase pressure, "exerted by the water above the base of",
  "each" +:+. phrase slice,
  D.toSent (atStartNP (the equation)), "for hydrostatic", phrase pressure,
  "from", refS hsPressureGD, "is"]

bsWtrFDerivHeightSentence = [D.toSent (atStartNP (the specWeight)), "in this case is",
  "the" +:+. getTandS waterWeight,
  D.toSent (atStartNP (the height)), "in this case" `S.is` "the height from", D.toSent (phraseNP (the slice)),
  "base to the" +:+. phrase waterTable,
  "This", phrase height, "is measured from", "midpoint" `S.the_ofThe`
  phrase slice, "because the resultant hydrostatic", phrase force,
  "is assumed to act at", D.toSent (phraseNP (the slice)), "midpoint" +:+.
  sParen (refS assumpHFSM),
  D.toSent (atStartNP (the height)), "at the midpoint" `S.is` "the average of the",
  phrase height, "at", phrase slice, "interface", ch index `S.andThe`
  phrase height, "at", phrase slice, "interface", eS (sy index $- int 1)]

bsWtrFDeriv2DSentence = ["Due to", refS assumpPSC `sC`
  "only two dimensions" `S.are` "considered" `sC` "so", D.toSent (phraseNP (the baseHydroForce)),
  "are expressed as", plural force +:+. "per meter",
  D.toSent (atStartNP' (the pressure)), "acting on", D.toSent (pluralNP (the slice)), "can thus be converted",
  "to", phrase baseHydroForce, "by multiplying by the corresponding",
  D.toSent (phraseNP (len `ofThe` slice)), "base", eS (inxi baseLngth) `sC`
  "assuming", D.toSent (phraseNP (the waterTable)), "does not intersect a", phrase slice,
  "base except at a", phrase slice, "edge" +:+.
  sParen (refS assumpWIBE),
  "Thus, in the case where", D.toSent (phraseNP (height `the_ofThe` waterTable)),
  "is above", D.toSent (phraseNP (height `the_ofThe` slpSrf)) `sC`
  D.toSent (phraseNP (the baseHydroForce)), "are defined as"]

bsWtrFDerivEndSentence = [foldlSent ["This", phrase equation `S.is`
  "the non-zero case of" +:+. "this general definition",
  "The zero case is when", D.toSent (phraseNP (height `the_ofThe` waterTable)),
  "is below", D.toSent (phraseNP (height `the_ofThe` slpSrf)) `sC` "so there is no",
  "hydrostatic", phrase force]]

bsWtrFDerivWeightEqn = sy pressure $= sy specWeight $* sy height

bsWtrFDerivHeightEqn = oneHalf $* ((inxi waterHght $- inxi slipHght) $+ (inxiM1 waterHght $- inxiM1 slipHght))

bsWtrFDerivSliceEqn = inxi baseHydroForce $= inxi baseLngth $* sy waterWeight $*
  bsWtrFDerivHeightEqn

--

srfWtrF :: RelationConcept
srfWtrF = makeRC "srfWtrF" (nounPhraseSP "surface hydrostatic force")
  srfWtrFNotes srfWtrFEqn

srfWtrFEqn :: Relation
srfWtrFEqn = inxi surfHydroForce $= inxi surfLngth $* sy waterWeight $* oneHalf $*
  completeCase [case1, case2]
  where case1 = ((inxi waterHght $- inxi slopeHght) $+
          (inxiM1 waterHght $- inxiM1 slopeHght),
          (inxi waterHght $> inxi slopeHght) $||
          (inxiM1 waterHght $> inxiM1 slopeHght))
        case2 = (exactDbl 0, (inxi waterHght $<= inxi slopeHght) $&&
          (inxiM1 waterHght $<= inxiM1 slopeHght))

srfWtrFNotes :: Sentence
srfWtrFNotes = foldlSent ["This", phrase equation, "is based on the",
  phrase assumption, "that the surface of a", phrase slice,
  "is a straight line" +:+. sParen (refS assumpSBSBISL),
  surfLngth `definedIn'''` lengthLs]

srfWtrFDeriv :: Derivation
srfWtrFDeriv = mkDerivNoHeader (weave srfWtrFDerivSentences srfWtrFDerivEqns <>
  srfWtrFDerivEndSentence)

srfWtrFDerivEqns :: [Sentence]
srfWtrFDerivEqns = eS <$> [srfWtrFDerivWeightEqn, srfWtrFDerivHeightEqn,
  srfWtrFDerivSliceEqn]

srfWtrFDerivSentences :: [Sentence]
srfWtrFDerivSentences = foldlSentCol <$> [srfWtrFDerivIntroSentence,
  srfWtrFDerivHeightSentence, srfWtrFDeriv2DSentence]

srfWtrFDerivIntroSentence, srfWtrFDerivHeightSentence, srfWtrFDeriv2DSentence,
  srfWtrFDerivEndSentence :: [Sentence]

srfWtrFDerivWeightEqn, srfWtrFDerivHeightEqn, srfWtrFDerivSliceEqn :: PExpr

srfWtrFDerivIntroSentence = [D.toSent (atStartNP (the surfHydroForce)), "come from the",
  "hydrostatic", phrase pressure, "exerted by the water above the surface",
  "of each" +:+. phrase slice,
  D.toSent (atStartNP (the equation)), "for hydrostatic", phrase pressure, "from",
  refS hsPressureGD, "is"]

srfWtrFDerivHeightSentence = [D.toSent (atStartNP (the specWeight)), "in this case is",
  "the" +:+. getTandS waterWeight,
  D.toSent (atStartNP (the height)), "in this case" `S.is` "the height from", D.toSent (phraseNP (the slice)),
  "surface to the" +:+. phrase waterTable,
  "This", phrase height `S.is` "measured from", "midpoint" `S.the_ofThe`
  phrase slice, "because the resultant hydrostatic", phrase force,
  "is assumed to act at", D.toSent (phraseNP (the slice)), "midpoint" +:+.
  sParen (refS assumpHFSM),
  D.toSent (atStartNP (the height)), "at the midpoint" `S.is` "the average" `S.ofThe`
  phrase height, "at", phrase slice, "interface", ch index `S.andThe`
  phrase height, "at", phrase slice, "interface", eS (sy index $- int 1)]

srfWtrFDeriv2DSentence = ["Due to", refS assumpPSC `sC`
  "only two dimensions" `S.are` "considered" `sC` "so", D.toSent (phraseNP (the surfHydroForce)),
  "are expressed as", plural force +:+. "per meter", "The",
  plural pressure, "acting on", D.toSent (pluralNP (the slice)), "can thus be converted",
  "to", phrase surfHydroForce, "by multiplying by the corresponding",
  phrase len `S.of_` D.toSent (phraseNP (the slice)), "surface", eS (inxi surfLngth) `sC`
  "assuming", D.toSent (phraseNP (the waterTable)), "does not intersect a", phrase slice,
  "surface except at a", phrase slice, "edge" +:+.
  sParen (refS assumpWISE),
  "Thus, in the case where", D.toSent (phraseNP (height `the_ofThe` waterTable)),
  "is above", D.toSent (phraseNP (height `the_ofThe` slopeSrf)) `sC`
  D.toSent(phraseNP (the surfHydroForce)), "are defined as"]

srfWtrFDerivEndSentence = [foldlSent ["This" +:+ phrase equation `S.is`
  "the non-zero case.",
  "The zero case is when", D.toSent (phraseNP (height `the_ofThe` waterTable)),
  "is below", D.toSent (phraseNP (height `the_ofThe` slopeSrf)) `sC` "so there is no",
  "hydrostatic", phrase force]]

srfWtrFDerivWeightEqn = sy pressure $= sy specWeight $* sy height

srfWtrFDerivHeightEqn = oneHalf $* ((inxi waterHght $- inxi slopeHght) $+ (inxiM1 waterHght $- inxiM1 slopeHght))

srfWtrFDerivSliceEqn = inxi surfHydroForce $= inxi surfLngth $* sy waterWeight $*
  srfWtrFDerivHeightEqn

module Drasil.SSP.Assumptions (
  assumptions, assumpSLH, assumpINSFL, assumpENSL, assumpSF, assumpSL,
  assumpSBSBISL, assumpFOSL, assumpSP, assumpSLI, assumpPSC, assumpWIBE,
  assumpWISE, assumpNESSS, assumpHFSM, assumpSSC, assumpES
) where

import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.SSP.Defs (plnStrn, slpSrf, slopeSrf, slope,
  soil, soilPrpty, intrslce, slice, waterTable)
import Drasil.SSP.Unitals (baseHydroForce, effCohesion, fricAngle, intNormForce,
  intShrForce, normToShear, numbSlices, scalFunc, shrStress, slipDist, slipHght,
  surfHydroForce, surfLoad, xi, zcoord)
import Drasil.SSP.References (morgenstern1965)

import Data.Drasil.Concepts.Documentation (analysis, assumpDom, assumption,
  condition, constant, effect, interface)
import Data.Drasil.Concepts.Physics (stress, twoD)
import Data.Drasil.Concepts.Math (unit_)
import Data.Drasil.Quantities.Math (surface)
import Data.Drasil.Quantities.Physics (force, position)

assumptions :: [ConceptInstance]
assumptions = [assumpSSC, assumpFOSL, assumpSLH, assumpSP, assumpSLI,
  assumpINSFL, assumpPSC, assumpENSL, assumpSBSBISL, assumpES, assumpSF,
  assumpSL, assumpWIBE, assumpWISE, assumpNESSS, assumpHFSM]

assumpSSC, assumpFOSL, assumpSLH, assumpSP, assumpSLI, assumpINSFL,
  assumpPSC, assumpENSL, assumpSBSBISL, assumpES, assumpSF,
  assumpSL, assumpWIBE, assumpWISE, assumpNESSS, assumpHFSM :: ConceptInstance

assumpSSC = cic "assumpSSC" monotonicF "Slip-Surface-Concave" assumpDom
assumpFOSL = cic "assumpFOS" slopeS "Factor-of-Safety" assumpDom
assumpSLH = cic "assumpSLH" homogeneousL "Soil-Layer-Homogeneous" assumpDom
assumpSP = cic "assumpSP" propertiesS "Soil-Properties" assumpDom
assumpSLI = cic "assumpSLI" isotropicP "Soil-Layers-Isotropic" assumpDom
assumpINSFL = cic "assumpINSFL" linearS "Interslice-Norm-Shear-Forces-Linear" assumpDom
assumpPSC = cic "assumpPSC" planeS "Plane-Strain-Conditions" assumpDom
assumpENSL = cic "assumpENSL" largeN "Effective-Norm-Stress-Large" assumpDom
assumpSBSBISL = cic "assumpSBSBISL" straightS "Surface-Base-Slice-between-Interslice-Straight-Lines" assumpDom
assumpES = cic "assumpES" edgeS "Edge-Slices" assumpDom
assumpSF = cic "assumpSF" seismicF "Seismic-Force" assumpDom
assumpSL = cic "assumpSL" surfaceL "Surface-Load" assumpDom
assumpWIBE = cic "assumpWIBE" waterBIntersect "Water-Intersects-Base-Edge"
  assumpDom
assumpWISE = cic "assumpWISE" waterSIntersect "Water-Intersects-Surface-Edge"
  assumpDom
assumpNESSS = cic "assumpNESSS" negligibleSlopeEffect
  "Negligible-Effect-Surface-Slope-Seismic" assumpDom
assumpHFSM = cic "assumpHFSM" hydrostaticFMidpoint
  "Hydrostatic-Force-Slice-Midpoint" assumpDom

monotonicF, slopeS, homogeneousL, isotropicP, linearS, planeS, largeN,
  straightS, propertiesS, edgeS, seismicF, surfaceL, waterBIntersect,
  waterSIntersect, negligibleSlopeEffect, hydrostaticFMidpoint :: Sentence

monotonicF = foldlSent [D.toSent (atStartNP (the slpSrf)),
  "is concave" `S.wrt` (D.toSent (phraseNP (the slopeSrf)) !.), "The",
  sParen (ch slipDist `sC` ch slipHght), "coordinates" `S.ofA`
  phrase slpSrf, "follow a concave up function"]

slopeS = foldlSent ["The factor of safety" `S.is` "assumed to be", phrase constant,
  "across the entire", phrase slpSrf]

homogeneousL = foldlSent [D.toSent (atStartNP (the soil)), "mass is homogeneous" `sC`
  "with consistent", plural soilPrpty, "throughout"]

propertiesS = foldlSent [D.toSent (atStartNP' (the soilPrpty)), "are independent" `S.of_` "dry or saturated",
  plural condition `sC` "with the exception" `S.of_` phrase unit_, "weight"]

isotropicP = foldlSent [D.toSent (atStartNP (the soil)), "mass is treated as if the",
  D.toSent (phraseNP (effCohesion `and_` fricAngle)), "are isotropic properties"]

linearS = foldlSent ["Following the", phrase assumption `S.of_` "Morgenstern",
  "and Price", sParen (refS morgenstern1965) `sC`
  D.toSent (phraseNP (intNormForce `and_` intShrForce)),
  "have a proportional relationship" `sC` "depending on a proportionality",
  phrase constant, sParen (ch normToShear), "and a function",
  sParen (ch scalFunc), "describing variation depending on", ch xi,
  phrase position]

planeS = foldlSent [D.toSent (atStartNP (NP.the (slope `and_` slpSrf))),
  "extends far into and out of the geometry" +:+. sParen (ch zcoord +:+
  "coordinate"), "This implies", D.toSent (pluralNP (combineNINI plnStrn condition)) `sC`
  "making", short twoD, phrase analysis, "appropriate"]

largeN = foldlSent ["The effective normal", phrase stress,
  "is large enough that the", phrase shrStress, "to effective normal",
  phrase stress, "relationship can be approximated as a linear relationship"]

straightS = foldlSent [D.toSent (atStartNP (the surface)), "and base of a",
  phrase slice, "are approximated as straight lines"]

edgeS = foldlSent [D.toSent (atStartNP (the intrslce)), plural force,
  "at the 0th" `S.and_` ch numbSlices <> "th", phrase intrslce,
  plural interface, "are zero"]

seismicF = foldlSent ["There is no seismic", phrase force, "acting on the", phrase slope]

surfaceL = foldlSent ["There is no imposed", phrase surface, "load" `sC`
  "and therefore no", phrase surfLoad `sC` "acting on the", phrase slope]

waterBIntersect = foldlSent [D.toSent (atStartNP (the waterTable)), "only intersects",
  "the base" `S.ofA` phrase slice, "at an edge" `S.ofThe` phrase slice]

waterSIntersect = foldlSent [D.toSent (atStartNP (the waterTable)), "only intersects",
  D.toSent (phraseNP (the slopeSrf)), "at the edge" `S.ofA` phrase slice]

negligibleSlopeEffect = foldlSent [D.toSent (atStartNP (the effect))
  `S.ofThe` "slope" `S.ofThe` D.toSent (phraseNP (surface `ofThe` soil)) `S.onThe` "seismic",
  phrase force `S.is` "assumed to be negligible"]

hydrostaticFMidpoint = foldlSent ["The resultant", phrase surfHydroForce,
  "act into the midpoint of each", phrase slice, "surface" `S.andThe`
  "resultant", phrase baseHydroForce, "act into the midpoint of each",
  phrase slice, "base"]

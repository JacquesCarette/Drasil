module Drasil.SSP.Unitals (module Drasil.SSP.Unitals, fs) where --export all of it

import Control.Lens ((^.))
import Data.List.NonEmpty (NonEmpty((:|)))
import qualified Data.List.NonEmpty as NE

import Language.Drasil
import Language.Drasil.ShortHands
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.Database (mkUid)
import Drasil.SSP.Defs (fs, slpSrf, minim, maxim, waterTable, slope, xCoords, yCoords)

import Data.Drasil.Constraints (gtZeroConstr)
import Data.Drasil.SI_Units (degree, metre, m_3, newton, pascal, specificWeight)

import Data.Drasil.Units.Physics (forcePerMeterU)

import Data.Drasil.Concepts.Math (cartesian, xCoord, xDir, yCoord, yDir,
  zCoord, zDir)
import Data.Drasil.Concepts.Physics (gravity)

import Data.Drasil.Quantities.Math (area, pi_, unitVectj, surface)
import Data.Drasil.Quantities.PhysicalProperties (density, mass, specWeight,
  vol, len)
import Data.Drasil.Quantities.Physics (acceleration, displacement, distance,
  force, gravitationalAccel, height, moment2D, position, pressure, subX, subY, subZ,
  supMax, supMin, torque, velocity, weight, positionVec, time)
import Data.Drasil.Quantities.SolidMechanics (elastMod, nrmStrss, stffness)

symbols :: [DefinedQuantityDict]
symbols = coords : NE.toList inputs <> NE.toList outputs
  <> units <> unitless

---------------------------
-- Imported UnitalChunks --
---------------------------
{-
SM.mobShear, SM.shearRes <- currently not used
SM.poissnsR, SM.elastMod <- Used to make UncertQ
-}
genericF = force
genericA = area
genericM = moment2D

-- FIXME: These need to be imported here because they are used in generic TMs/GDs that SSP also imports. Automate this?
genericV = vol
genericW = weight
genericSpWght = specWeight
accel = acceleration
genericMass = mass
gravAccel = gravitationalAccel
dens = density
genericH = height
genericP = pressure
genericR = displacement
genericT = torque
posVec = positionVec

-------------
-- HELPERS --
-------------
wiif :: String
wiif = "without the influence of interslice forces"

--------------------------------
-- START OF CONSTRAINEDCHUNKS --
--------------------------------

constrained :: [ConstrConcept]
constrained = coordsCon : fmap cnstrw' (NE.toList inputsWUncrtn) <> [fsCon]

inputsWUncrtn :: NE.NonEmpty UncertQ
inputsWUncrtn = slopeDistUnc :| [slopeHghtUnc, waterDistUnc, waterHghtUnc,
  xMaxExtSlipUnc, xMaxEtrSlipUnc, xMinExtSlipUnc, xMinEtrSlipUnc, yMaxSlipUnc,
  yMinSlipUnc, effCohesionUnc, fricAngleUnc, dryWeightUnc, satWeightUnc, waterWeightUnc]

inputsNoUncrtn :: NE.NonEmpty DefinedQuantityDict
inputsNoUncrtn = constF :| []

inputs :: NE.NonEmpty DefinedQuantityDict
inputs = (slopeDist :| [slopeHght, waterDist, waterHght, xMaxExtSlip,
  xMaxEtrSlip, xMinExtSlip, xMinEtrSlip, yMaxSlip, yMinSlip, effCohesion,
  fricAngle, dryWeight, satWeight, waterWeight]) <> inputsNoUncrtn

outputs :: NE.NonEmpty DefinedQuantityDict
outputs = NE.singleton fs

{-
monotonicIn :: [Constraint]  --FIXME: Move this?
monotonicIn = [physRange $ \_ -> -- FIXME: Hack with "index" !
  (idx xi (sy index) $< idx xi (sy index + 1) $=> idx yi (sy index) $< idx yi (sy index + 1))]
-}

slopeDist, slopeHght, waterDist, waterHght, xMaxExtSlip, xMaxEtrSlip,
  xMinExtSlip, xMinEtrSlip, yMaxSlip, yMinSlip, effCohesion, fricAngle,
  dryWeight, satWeight, waterWeight :: DefinedQuantityDict
slopeDistUnc, slopeHghtUnc, waterDistUnc, waterHghtUnc, xMaxExtSlipUnc,
  xMaxEtrSlipUnc, xMinExtSlipUnc, xMinEtrSlipUnc, yMaxSlipUnc, yMinSlipUnc,
  effCohesionUnc, fricAngleUnc, dryWeightUnc, satWeightUnc, waterWeightUnc :: UncertQ

{-Intput Variables-}
--FIXME: add (x,y) when we can index or make related unitals
--FIXME: add constraints to coordinate unitals when that is possible (constraints currently in the Notes section of the crtSlpId IM instead)

slopeDist = quant (mkUid "x_slope,i") ((xCoords ^. term) `NP.of_` the slope)
  (plural xCoord `S.of_` "points on the soil slope")
  (sub (vec lX) lSlope) (Vect Real) metre

slopeDistUnc = uq (constrained' slopeDist [] (exactDbl 0)) defaultUncrt

slopeHght = quant (mkUid "y_slope,i") ((yCoords ^. term) `NP.of_` the slope)
  (plural yCoord `S.of_` "points on the soil slope")
  (sub (vec lY) lSlope) (Vect Real) metre

slopeHghtUnc = uq (constrained' slopeHght [] (exactDbl 0)) defaultUncrt

waterDist = quant (mkUid "x_wt,i") ((xCoords ^. term) `NP.of_` the waterTable)
  "x-positions of the water table"
  (sub (vec lX) lWatTab) (Vect Real) metre

waterDistUnc = uq (constrained' waterDist [] (exactDbl 0)) defaultUncrt

waterHght = quant (mkUid "y_wt,i") ((yCoords ^. term) `NP.of_` the waterTable)
  "heights of the water table"
  (sub (vec lY) lWatTab) (Vect Real) metre

waterHghtUnc = uq (constrained' waterHght [] (exactDbl 0)) defaultUncrt

xMaxExtSlip = quant (mkUid "x_slip^maxExt") (compoundPhrase (cn "maximum exit") (xCoord ^. term))
  ("the maximum potential" +:+ phrase xCoord `S.for` "the exit point" `S.ofA` "slip surface")
  (sup (sub lX lSlip) lMaxExt) Real metre

xMaxExtSlipUnc = uq (constrained' xMaxExtSlip [] (exactDbl 100)) defaultUncrt

xMaxEtrSlip = quant (mkUid "x_slip^maxEtr")
  (compoundPhrase (cn "maximum entry") (xCoord ^. term))
  ("the maximum potential" +:+ phrase xCoord `S.for` "the entry point" `S.ofA` "slip surface")
  (sup (sub lX lSlip) lMaxEtr) Real metre

xMaxEtrSlipUnc = uq (constrained' xMaxEtrSlip [] (exactDbl 20)) defaultUncrt

xMinExtSlip = quant (mkUid "x_slip^minExt")
  (compoundPhrase (cn "minimum exit") (xCoord ^. term))
  ("the minimum potential" +:+ phrase xCoord `S.for` "the exit point" `S.ofA` "slip surface")
  (sup (sub lX lSlip) lMinExt) Real metre

xMinExtSlipUnc = uq (constrained' xMinExtSlip [] (exactDbl 50)) defaultUncrt

xMinEtrSlip = quant (mkUid "x_slip^minEtr") (compoundPhrase (cn "minimum entry") (xCoord ^. term))
  ("the minimum potential" +:+ phrase xCoord `S.for` "the entry point" `S.ofA` "slip surface")
  (sup (sub lX lSlip) lMinEtr) Real metre

xMinEtrSlipUnc = uq (constrained' xMinEtrSlip [] (exactDbl 0)) defaultUncrt

yMaxSlip = quant (mkUid "y_slip^max") (compoundNC maxim yCoord ^. term)
  ("the maximum potential" +:+ phrase yCoord `S.of_` "a point on a slip surface")
  (supMax (sub lY lSlip)) Real metre

yMaxSlipUnc = uq (constrained' yMaxSlip [] (exactDbl 30)) defaultUncrt

yMinSlip = quant (mkUid "y_slip^min") (compoundNC minim yCoord ^. term)
  ("the minimum potential" +:+ phrase yCoord `S.of_` "a point on a slip surface")
  (supMin (sub lY lSlip)) Real metre

yMinSlipUnc = uq (constrained' yMinSlip [] (exactDbl 0)) defaultUncrt

effCohesion = quant (mkUid "c'") (cn "effective cohesion")
  "the internal pressure that sticks particles of soil together"
  (prime $ variable "c") Real pascal

effCohesionUnc = uq (constrained' effCohesion [gtZeroConstr] (exactDbl 10000)) defaultUncrt

fricAngle = quant (mkUid "varphi'") (cn "effective angle of friction")
  (S $ "the angle of inclination with respect to the horizontal axis of " <>
  "the Mohr-Coulomb shear resistance line") --http://www.geotechdata.info
  (prime vPhi) Real degree

fricAngleUnc = uq (constrained' fricAngle
  [physRange $ Bounded (Exc, exactDbl 0) (Exc, exactDbl 90)]
  (exactDbl 25)) defaultUncrt

dryWeight = quant (mkUid "gamma") (cn "soil dry unit weight")
  "the weight of a dry soil/ground layer divided by the volume of the layer"
  (sub lGamma lDry) Real specificWeight

dryWeightUnc = uq (constrained' dryWeight [gtZeroConstr]
  (exactDbl 20000)) defaultUncrt

satWeight = quant (mkUid "gamma_sat") (cn "soil saturated unit weight")
  "the weight of saturated soil/ground layer divided by the volume of the layer"
  (sub lGamma lSat) Real specificWeight

satWeightUnc = uq (constrained' satWeight [gtZeroConstr]
  (exactDbl 20000)) defaultUncrt

waterWeight = quant (mkUid "gamma_w") (cn "unit weight of water")
  "the weight of one cubic meter of water"
  (sub lGamma lW) Real specificWeight

waterWeightUnc = uq (constrained' waterWeight [gtZeroConstr]
  (exactDbl 9800)) defaultUncrt

constF :: DefinedQuantityDict
constF = quantNoUnit (mkUid "const_f") (nounPhraseSP "decision on f")
  (S ("a Boolean decision on which form of f the user desires: constant if true," <>
  " or half-sine if false")) (variable "const_f") Boolean

{-Output Variables-} --FIXME: See if there should be typical values
coords :: DefinedQuantityDict
fsCon, coordsCon :: ConstrConcept
fsCon = constrained' fs [gtZeroConstr] (exactDbl 1)

fsMin :: DefinedQuantityDict -- This is a hack to remove the use of indexing for 'min'.
fsMin = quantNoUnit (mkUid "fsMin") (cn "minimum factor of safety")
  "the minimum factor of safety associated with the critical slip surface"
  (supMin (eqSymb fs)) Real
-- Once things are converted to the new style of instance models, this will
-- be removed/fixed.

coords = quant (mkUid "(x,y)") (cn "cartesian position coordinates")
  (symbolS lY +:+ "is considered parallel to the direction of the force of" +:+
   phrase gravity `S.and_` symbolS lX +:+ "is considered perpendicular to" +:+ symbolS lY)
  lCoords Real metre

coordsCon = constrainedNRV' coords []

---------------------------
-- START OF UNITALCHUNKS --
---------------------------

units :: [DefinedQuantityDict]
units = [accel, genericMass, genericF, genericA, genericM, genericV,
  genericW, genericSpWght, gravAccel, dens, genericH, genericP, genericR,
  genericT, nrmShearNum, nrmShearDen, slipHght, xi, yi, zcoord, critCoords,
  slipDist, mobilizedShear, resistiveShear, mobShrI, shrResI, shearFNoIntsl,
  shearRNoIntsl, slcWght, watrForce, intShrForce, baseHydroForce,
  surfHydroForce, totNrmForce, nrmFSubWat, surfLoad, baseAngle, surfAngle,
  impLoadAngle, baseWthX, baseLngth, surfLngth, midpntHght,
  porePressure, sliceHght, sliceHghtW, fx, fy, fn, ft, nrmForceSum, watForceSum,
  sliceHghtRight, sliceHghtLeft, intNormForce, shrStress, totNormStress, tangStress,
  effectiveStress, effNormStress, dryVol, satVol, rotForce, momntArm, posVec,
  time, surface, len, distance, elastMod, nrmStrss, stffness, position, velocity]

accel, genericMass, genericF, genericA, genericM, genericV, genericW,
  genericSpWght, gravAccel, dens, genericH, genericP, genericR, genericT,
  nrmShearNum, nrmShearDen, slipDist, slipHght, xi, yi, zcoord, critCoords,
  mobilizedShear, mobShrI, sliceHght, sliceHghtW, shearFNoIntsl, shearRNoIntsl,
  slcWght, watrForce, resistiveShear, shrResI, intShrForce, baseHydroForce,
  surfHydroForce, totNrmForce, nrmFSubWat, surfLoad, baseAngle, surfAngle,
  impLoadAngle, baseWthX, baseLngth, surfLngth, midpntHght, fx, fy, fn, ft,
  nrmForceSum, watForceSum, sliceHghtRight, sliceHghtLeft, porePressure,
  intNormForce, shrStress, totNormStress, tangStress, effectiveStress,
  effNormStress, dryVol, satVol, rotForce, momntArm, posVec :: DefinedQuantityDict

{-FIXME: Many of these need to be split into term, defn pairs as
         their defns are mixed into the terms.-}

intNormForce = quant (mkUid "G_i") (cn "interslice normal forces")
  ("the forces per meter" `S.inThe` phrase zDir +:+
   "exerted between each pair" `S.of_` "adjacent slices")
  (vec cG) (Vect Real) forcePerMeterU

slipHght = quant (mkUid "y_slip,i") (yCoords `ofThe` slpSrf)
  "heights of the slip surface"
  (sub (vec lY) lSlip) (Vect Real) metre

slipDist = quant (mkUid "x_slip,i") (xCoords `ofThe` slpSrf)
  (plural xCoord `S.of_` "points on the slip surface")
  (sub (vec lX) lSlip) (Vect Real) metre

xi = quant (mkUid "x_i") (xCoord ^. term)
  (D.toSent $ phraseNP (NP.the (xCoord `inThe` cartesian))) lX Real metre

yi = quant (mkUid "y_i") (yCoord ^. term)
  (D.toSent $ phraseNP (NP.the (yCoord `inThe` cartesian))) lY Real metre

zcoord = quant (mkUid "z") (zCoord ^. term)
  (D.toSent (phraseNP (NP.the (zCoord `inThe` cartesian)))) lZ Real metre

-- FIXME: the 'symbol' for this should not have { and } embedded in it.
-- They have been removed now, but we need a reasonable notation.
critCoords = quant (mkUid "(xcs,ycs)") (cn "critical slip surface coordinates")
  ("the set" `S.of_` D.toSent (pluralNP (xCoord `and_PP` yCoord)) +:+
   "that describe the vertices" `S.ofThe` "critical slip surface")
  (smash [sub (vec lX) lCSlip, label ",", sub (vec lY) lCSlip]) Real metre

mobilizedShear = quant (mkUid "mobilizedShear") (cn' "mobilized shear force")
  ("the shear force" `S.inThe` "direction" `S.of_` "potential motion") cS Real newton

resistiveShear = quant (mkUid "resistiveShear") (cn' "resistive shear force")
  ("the Mohr Coulomb frictional force that describes the limit" `S.of_`
    phrase mobilizedShear +:+ "that can be withstood before failure")
  cP Real newton

mobShrI = quant (mkUid "mobShrFs") (cn' "mobilized shear force")
  (D.toSent (phraseNP (the mobilizedShear)) +:+ "per meter" `S.inThe` phrase zDir +:+
   "for each slice")
  (vec cS) Real forcePerMeterU --FIXME: DUE TO ID THIS WILL SHARE THE SAME SYMBOL AS CSM.mobShear
              -- This is fine for now, as they are the same concept, but when this
              -- symbol is used, it is usually indexed at i. That is handled in
              -- Expr.

shrResI = quant (mkUid "shrRes") (cn "resistive shear forces")
  ("the Mohr Coulomb frictional forces per meter" `S.inThe` phrase zDir +:+
   "for each slice that describe the limit" `S.of_` phrase mobilizedShear +:+
   "the slice can withstand before failure")
  (vec cP) Real forcePerMeterU --FIXME: DUE TO ID THIS WILL SHARE THE SAME SYMBOL AS CSM.shearRes
              -- This is fine for now, as they are the same concept, but when this
              -- symbol is used, it is usually indexed at i. That is handled in
              -- Expr.

shearFNoIntsl = quant (mkUid "T_i") (cn ("mobilized shear forces " <> wiif))
  (D.toSent (pluralNP (the mobilizedShear)) +:+ "per meter" +:+ S wiif `S.inThe`
   phrase zDir `S.for` "each slice")
  (vec cT) (Vect Real) forcePerMeterU

shearRNoIntsl = quant (mkUid "R_i") (cn ("resistive shear forces " <> wiif))
  (D.toSent (pluralNP (the resistiveShear)) +:+ "per meter" +:+ S wiif `S.inThe`
   phrase zDir `S.for` "each slice")
  (vec cR) (Vect Real) forcePerMeterU

slcWght = quant (mkUid "W_i") (cn "weights")
  ("the downward force per meter" `S.inThe` phrase zDir +:+
   "on each slice caused by" +:+ phrase gravity)
  (vec cW) (Vect Real) forcePerMeterU

watrForce = quant (mkUid "H_i") (cn "interslice normal water forces")
  ("the normal water forces per meter" `S.inThe` phrase zDir +:+
   "exerted" `S.inThe` phrase xDir +:+ "between each pair" `S.of_` "adjacent slices")
  (vec cH) (Vect Real) forcePerMeterU

intShrForce = quant (mkUid "X_i") (cn "interslice shear forces")
  ("the shear forces per meter" `S.inThe` phrase zDir +:+ "exerted between adjacent slices")
  (vec cX) (Vect Real)forcePerMeterU

baseHydroForce = quant (mkUid "U_b,i") (cn "base hydrostatic forces")
  ("the forces per meter" `S.inThe` phrase zDir +:+ "from water pressure within each slice")
  (sub (vec cU) lBase) (Vect Real) forcePerMeterU

surfHydroForce = quant (mkUid "U_t,i") (cn "surface hydrostatic forces")
  ("the forces per meter" `S.inThe` phrase zDir +:+ "from water pressure acting" +:+
   "into each slice from standing water" `S.onThe` "slope surface")
  (sub (vec cU) lSurface) (Vect Real) forcePerMeterU

totNrmForce = quant (mkUid "N_i") (cn "normal forces")
  ("the total reactive forces per meter" `S.inThe` phrase zDir +:+
   "for each slice" `S.ofA` "soil surface subject to a body resting on it")
  (vec cN) (Vect Real) forcePerMeterU

nrmFSubWat = quant (mkUid "N'_i") (cn "effective normal forces")
  ("the forces per meter" `S.inThe` phrase zDir `S.for` "each slice" `S.ofA` "soil surface" `sC`
   "subtracting pore water reactive force from total reactive force")
  (vec (prime $ variable "N")) (Vect Real) forcePerMeterU

surfLoad = quant (mkUid "Q_i") (cn "external forces")
  ("the forces per meter" `S.inThe` phrase zDir +:+
   "acting into the surface from the midpoint" `S.of_` "each slice")
  (vec cQ) (Vect Real) forcePerMeterU

baseAngle = quant (mkUid "alpha_i") (cn "base angles")
  ("the angles between the base" `S.of_` "each slice and the horizontal")
  (vec lAlpha) (Vect Real) degree

surfAngle = quant (mkUid "beta_i") (cn "surface angles")
  ("the angles between the surface" `S.of_` "each slice and the horizontal")
  (vec lBeta) (Vect Real) degree

impLoadAngle = quant (mkUid "omega_i") (cn "imposed load angles")
  ("the angles between the external force acting into the surface" `S.of_` "each slice and the vertical")
  (vec lOmega) (Vect Real) degree

baseWthX = quant (mkUid "b_i") (cn "base width of slices")
  ("the width" `S.of_` "each slice" `S.inThe` phrase xDir)
  (vec lB) (Vect Real) metre

baseLngth = quant (mkUid "l_b,i") (cn "total base lengths of slices")
  "the lengths of each slice in the direction parallel to the slope of the base"
  (sub (vec cL) lB) (Vect Real) metre

surfLngth = quant (mkUid "l_s,i") (cn "surface lengths of slices")
  ("the lengths" `S.of_` "each slice" `S.inThe` "direction parallel" `S.toThe` "slope" `S.ofThe` "surface")
  (sub (vec cL) lS) (Vect Real) metre

midpntHght = quant (mkUid "h_i")
  (compoundPhrase (yDir ^. term) (cn "heights of slices"))
  ("the heights" `S.inThe` phrase yDir +:+ "from the base" `S.of_` "each slice" `S.toThe`
   "slope surface" `sC` "at the" +:+ phrase xDir +:+ "midpoint" `S.ofThe` "slice")
  (vec lH) (Vect Real) metre

porePressure = quant (mkUid "u") (cn "pore pressure")
  "the pressure that comes from water within the soil" lU Real pascal

shrStress = quant (mkUid "tau_i") (cn "shear strength")
  ("the strength" `S.ofA` "material against shear failure") (sup lTau (label "f")) Real pascal

sliceHght = quant (mkUid "h_z,i") (cn "heights of interslice normal forces")
  (D.toSent (pluralNP (height `inThePS` yDir)) `S.the_ofThe` "interslice normal forces on each slice")
  (subZ (vec lH)) Real metre

sliceHghtW = quant (mkUid "h_z,w,i") (cn "heights of the water table")
  ("the heights" `S.inThe` phrase yDir +:+ "from the base" `S.of_` "each slice" `S.toThe` "water table")
  (sub (vec lH) lHeights) Real metre

nrmShearNum = quant (mkUid "C_num,i") (cn "proportionality constant numerator")
  (S $ "values for each slice that sum together to form the numerator of the " <>
  "interslice normal to shear force proportionality constant")
  (sub (vec cC) lNum) (Vect Real) newton

nrmShearDen = quant (mkUid "C_den,i") (cn "proportionality constant denominator")
  (S $ "values for each slice that sum together to form the denominator of the " <>
  "interslice normal to shear force proportionality constant")
  (sub (vec cC) lDen) (Vect Real) newton

fx = quant (mkUid "fx") (xCoord `ofThe` force)
  ("the force acting" `S.inThe` phrase xDir) (subX cF) Real newton

fy = quant (mkUid "fy") (yCoord `ofThe` force)
  ("the force acting" `S.inThe` phrase yDir) (subY cF) Real newton

fn = quant (mkUid "F_n") (cn "total normal force") ("component" `S.ofA` "force" `S.inThe` "normal direction")
  (sub cF (label "n")) Real newton

ft = quant (mkUid "F_t") (cn "tangential force") ("component" `S.ofA` "force" `S.inThe` "tangential direction")
  (sub cF (label "t")) Real newton

nrmForceSum = quant (mkUid "F_x^G") (cn "sums of the interslice normal forces")
  ("the sums" `S.ofThe` "normal forces acting on each pair" `S.of_` "adjacent interslice boundaries")
  (sup (subX (vec cF)) lNorm) Real newton

watForceSum = quant (mkUid "F_x^H") (cn "sums of the interslice normal water forces")
  ("the sums" `S.ofThe` "normal water forces acting on each pair" `S.of_` "adjacent interslice boundaries")
  (sup (subX (vec cF)) lNormWat) Real newton

sliceHghtRight = quant (mkUid "h^R") (cn "heights of the right side of slices")
  ("the heights" `S.ofThe` "right side" `S.of_` "each slice" `sC` "assuming slice surfaces have negative slope")
  (sup (vec lH) lRight) (Vect Real) metre

sliceHghtLeft = quant (mkUid "h^L") (cn "heights of the left side of slices")
  ("the heights" `S.ofThe` "left side" `S.of_` "each slice" `sC` "assuming slice surfaces have negative slope")
  (sup (vec lH) lLeft) (Vect Real) metre

totNormStress = quant (mkUid "sigma") (cn' "total normal stress")
  ("the total force per area acting" `S.onThe` "soil mass") lSigma Real pascal

tangStress = quant (mkUid "tau") (cn' "tangential stress")
  "the shear force per unit area" lTau Real pascal

effectiveStress = quant (mkUid "sigma'") (cn' "effective stress")
  ("the stress in a soil mass that is effective in causing volume changes " <>
   "and mobilizes the shear strength arising from friction; represents the " <>
   "average stress carried by the soil skeleton")
  (prime lSigma) Real pascal

effNormStress = quant (mkUid "sigmaN'") (nounPhraseSP "effective normal stress")
  ("the normal stress in a soil mass that is effective in causing volume " <>
   "changes; represents the average normal stress carried by the soil skeleton")
  (prime $ sub lSigma cN) Real pascal

dryVol = quant (mkUid "V_dry") (cn "volumes of dry soil")
  ("the amount" `S.of_` "space occupied by dry soil" `S.for` "each slice")
  (sub (vec cV) lDry) Real m_3

satVol = quant (mkUid "V_sat") (cn "volumes of saturated soil")
  ("the amount" `S.of_` "space occupied by saturated soil" `S.for` "each slice")
  (sub (vec cV) lSat) Real m_3

rotForce = quant (mkUid "F_rot") (cn "force causing rotation")
  ("a force" `S.inThe` "direction" `S.of_` "rotation") (sub cF lRot) Real newton

momntArm = quant (mkUid "r") (cn' "length of the moment arm")
  "the distance between a force causing rotation and the axis of rotation"
  lR Real metre

----------------------
-- Unitless Symbols --
----------------------

unitless :: [DefinedQuantityDict]
unitless = [earthqkLoadFctr, normToShear, scalFunc, numbSlices, minFunction,
  mobShrC, shrResC, index, pi_, varblV, fsMin, dqdWr unitVectj]

earthqkLoadFctr, normToShear, scalFunc, numbSlices,
  minFunction, mobShrC, shrResC, index, varblV :: DefinedQuantityDict

earthqkLoadFctr = quantNoUnit (mkUid "K_c") (nounPhraseSP "seismic coefficient")
  ("the proportionality factor of force that weight pushes outwards; " <>
   "caused by seismic earth movements")
  (sub cK lCoeff) Real

normToShear = quantNoUnit (mkUid "lambda") (nounPhraseSP "proportionality constant")
  "the ratio of the interslice normal to the interslice shear force"
  lLambda Real

scalFunc = quantNoUnit (mkUid "f_i")
  (nounPhraseSP "interslice normal to shear force ratio variation function")
  ("a function" `S.of_` D.toSent (phraseNP (distance `inThe` xDir)) +:+
   "that describes the variation" `S.ofThe` "interslice normal to shear ratio")
  (vec lF) Real

-- As we're going to subtract from this, can't type it 'Natural'.
numbSlices = quantNoUnit (mkUid "n") (nounPhraseSP "number of slices")
  "the number of slices into which the slip surface is divided"
  lN Integer

-- horrible hack, but it's only used once, so...
minFunction = quantNoUnit (mkUid "Upsilon") (nounPhraseSP "minimization function")
  "generic minimization function or algorithm"
  cUpsilon (mkFunction (replicate 10 Real) Real)

mobShrC = quantNoUnit (mkUid "Psi")
  (nounPhraseSP "second function for incorporating interslice forces into shear force")
  (S ("the function for converting mobile shear " <> wiif <>
   ", to a calculation considering the interslice forces"))
  (vec cPsi) (Vect Real)

shrResC = quantNoUnit (mkUid "Phi")
  (nounPhraseSP "first function for incorporating interslice forces into shear force")
  (S ("the function for converting resistive shear " <> wiif <>
   ", to a calculation considering the interslice forces"))
  (vec cPhi) (Vect Real)

--------------------
-- Index Function --
--------------------

varblV = quantNoUnit (mkUid "varblV") (nounPhraseSP "local index")
  "used as a bound variable index in calculations"
  lV Natural

-- As we do arithmetic on index, must type it 'Integer' right now
index = quantNoUnit (mkUid "index") (nounPhraseSP "index")
  "a number representing a single slice"
  lI Integer

-- FIXME: move to drasil-lang
indx1 :: (ExprC r, LiteralC r, Quantity a) => a -> r
indx1 a = idx (sy a) (int 1)

indxn :: (ExprC r, Quantity a) => a -> r
indxn a = idx (sy a) (sy numbSlices)

inxi, inxiP1, inxiM1 :: (ExprC r, LiteralC r, Quantity e) => e -> r
inxiP1 e = inx e 1
inxi   e = inx e 0
inxiM1 e = inx e (-1)

inx :: (ExprC r, LiteralC r, Quantity e) => e -> Integer -> r
inx e n
  | n < 0     = idx (sy e) (sy index $- int (-n))
  | n == 0    = idx (sy e) (sy index)
  | otherwise = idx (sy e) (sy index $+ int n)

sum1toN :: (ExprC r, LiteralC r) => r -> r
sum1toN = defsum (eqSymb index) (int 1) (sy numbSlices)

-- Labels

lBase, lCoeff, lCoords, lCSlip, lDen, lDry, lHeights, lLeft, lMaxEtr, lMaxExt,
  lMinEtr, lMinExt, lNorm, lNormWat, lNum, lRight, lRot, lSafety, lSat, lSlip,
  lSlope, lSurface, lWatTab :: Symbol
lBase    = label "b"
lCoeff   = label "c"
lCoords  = label "(x,y)"
lCSlip   = label "cs"
lDen     = label "den"
lDry     = label "dry"
lHeights = label "z,w"
lLeft    = label "L"
lMaxEtr  = label "maxEtr"
lMaxExt  = label "maxExt"
lMinEtr  = label "minEtr"
lMinExt  = label "minExt"
lNorm    = label "G"
lNormWat = label "H"
lNum     = label "num"
lRight   = label "R"
lRot     = label "rot"
lSafety  = label "S"
lSat     = label "sat"
lSlip    = label "slip"
lSlope   = label "slope"
lSurface = label "g"
lWatTab  = label "wt"

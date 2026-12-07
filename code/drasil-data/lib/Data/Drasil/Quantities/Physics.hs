-- | Assigns symbols and units (quantities) to physical concepts.
module Data.Drasil.Quantities.Physics where

import Language.Drasil
import Control.Lens ((^.))
import Language.Drasil.Display (Symbol(Concat, Atop), Decoration(Delta))
import Language.Drasil.ShortHands
import qualified Language.Drasil.Sentence.Combinators as S
import Language.Drasil.Chunk.Concept.NamedCombinators (combineNINI, inThe, of_)
import Data.Drasil.Concepts.Math (axis, cartesian, point, xComp, xDir, yComp, yDir)
import qualified Data.Drasil.Concepts.Physics as CP (angular,
  linear, rigidBody, stress)
import qualified Data.Drasil.Quantities.PhysicalProperties as QPP (mass)
import Drasil.Database (mkUid)

import Data.Drasil.SI_Units (joule, metre, newton, pascal, radian, second, hertz)
import Data.Drasil.Units.Physics (accelU, angAccelU, angVelU, gravConstU,
    impulseU, momtInertU, torqueU, velU)

restitutionCoef :: DefinedQuantityDict
restitutionCoef = quantNoUnit' (mkUid "restitutionCoef") (cn "coefficient of restitution")
  (S "a measure of the restitution of a collision between two objects")
  (const $ sub cC (label "R")) Real

strain, cohesion :: ConceptChunk
strain = cncpt''' (mkUid "strain") (cn' "strain")
  (S "a measure of deformation representing the" +:+ phrase displacement +:+
   S "between particles in the body relative to a reference length")
  --definition of strain used in SSP, can be made clearer
cohesion = cncpt''' (mkUid "cohesion") (cn "cohesion")
  (S "an attractive" +:+ phrase force +:+ S "between adjacent particles that holds the matter together")
-- | Collects all physical quantities defined in this file for easy use in Drasil.
physicscon :: [DefinedQuantityDict]
physicscon = [acceleration, angularAccel, angularDisplacement, angularVelocity,
  chgInVelocity, constAccel, constAccelV, displacement, distance, energy, frequency,
  fSpeed, fVel, force, gravitationalAccel, gravitationalConst, gravitationalMagnitude,
  height, iPos, iSpeed, ixSpeed, iySpeed, iVel, impulseS, impulseV, ixPos, ixVel, iyPos,
  iyVel, kEnergy, linearAccel, linearDisplacement, linearVelocity, momentOfInertia,
  position, potEnergy, pressure, scalarAccel, scalarPos, speed, time, torque, velocity,
  weight, xAccel, xConstAccel, xDist, xPos, xVel, yAccel, yConstAccel, yDist,
  yPos, yVel,momentum, moment, moment2D, fOfGravity, positionVec, tension,
  angularFrequency, period, chgMomentum]

-- * Physical Quantities (With Units)

acceleration, angularAccel, angularDisplacement, angularVelocity, chgInVelocity,
  constAccel, constAccelV, displacement, distance, energy, fSpeed, fVel, force,
  gravitationalAccel, gravitationalConst, gravitationalMagnitude, height, iPos,
  iSpeed, ixSpeed, iySpeed, iVel, impulseS, impulseV, ixPos, ixVel, iyPos, iyVel,
  kEnergy, linearAccel, linearDisplacement, linearVelocity, momentOfInertia, position,
  potEnergy, pressure, scalarAccel, scalarPos, speed, time, torque, velocity, weight,
  xAccel, xConstAccel, xDist, xPos, xVel, yAccel, yConstAccel, yDist, yPos,
  yVel, momentum, moment, moment2D, fOfGravity, positionVec, tension, angularFrequency,
  period, frequency, chgMomentum :: DefinedQuantityDict

acceleration           = quant (mkUid "acceleration") (cn' "acceleration")
                           (S "the rate of change of a body's" +:+ phrase velocity)
                           (Concat [vec lA, label "(", lT, label ")"]) (Vect Real) accelU
angularAccel           = quant (mkUid "angularAcceleration") (combineNINI CP.angular acceleration)
                          (S "the rate of change of angular velocity")
                          lAlpha Real angAccelU
angularDisplacement    = quant (mkUid "angularDisplacement") (combineNINI CP.angular displacement)
                           (S "the angle through which an object moves on a circular path")
                           lTheta Real radian
angularFrequency       = quant (mkUid "angularFrequency") (cn "angular frequency")
                           (S "the frequency of a periodic process, wave system etc, per unit time.")
                           cOmega Real second
angularVelocity        = quant (mkUid "angularVelocity") (combineNINI CP.angular velocity)
                          (S "the rate of change of angular position of a rotating body")
                          lOmega Real angVelU
chgInVelocity          = quant (mkUid "chgInVelocity") (cn desc)
                           (S "the " +:+ S desc +:+ phrase CP.rigidBody)
                           (Atop Delta $ vec lV) Real velU
  where desc = "change in velocity"
constAccel             = quant (mkUid "constantAcceleration") (cn "constant acceleration")
                           (S "a one-dimensional acceleration that is constant")
                           (sup lA lC) Real accelU
displacement           = quant (mkUid "displacement") (cn' "displacement")
                           (S "the change in" +:+ (position ^. defn))
                           (vec lU) Real metre
distance               = quant (mkUid "distance") (cn' "distance")
                           (S "the interval measured along a path connecting two locations")
                           lD Real metre
energy                 = quant (mkUid "energy") (cn "energy")
                           (S "power derived from the utilization of physical or chemical resources")
                           cE Real joule
force                  = quant (mkUid "force") (cn' "force")
                           (S "an interaction that tends to produce change in the motion of an object")
                           (vec cF) (Vect Real) newton
frequency              = quant (mkUid "frequency") (cn' "frequency")
                           (S "the number of occurrences of a repeating event per unit of time")
                           lF Real hertz
gravitationalAccel     = quant (mkUid "gravitationalAccel") (cn "gravitational acceleration")
                           (S "the approximate acceleration due to gravity on Earth at sea level")
                           (vec lG) Real accelU
gravitationalConst     = quant (mkUid "gravitationalConst") (cn "gravitational constant")
                           (S "the empirical physical constant used to show the force between two objects caused by gravity")
                           cG Real gravConstU
gravitationalMagnitude = quant (mkUid "gravitationalMagnitude") (cn "magnitude of gravitational acceleration")
                           (S "the magnitude of the approximate acceleration due to gravity on Earth at sea level")
                           lG Real accelU
height                 = quant (mkUid "height") (cn' "height")
                           (S "the" +:+ phrase distance +:+ S "above a reference point for a point of interest")
                           lH Real metre
impulseS               = quant (mkUid "impulseS") (cn "impulse (scalar)")
                           (S "a force acting briefly on a body and producing a finite change of momentum")
                           lJ Real impulseU
impulseV               = quant (mkUid "impulseV") (cn "impulse (vector)")
                           (S "a force acting briefly on a body and producing a finite change of momentum in a given direction")
                           (vec cJ) Real impulseU
kEnergy                = quant (mkUid "kEnergy") (cn "kinetic energy")
                           (S "measure" `S.the_ofThe` phrase energy +:+ S "a body possesses due to its motion")
                           (cK <> cE) Real joule
linearAccel            = quant (mkUid "linearAcceleration") (combineNINI CP.linear acceleration)
                           (S "the rate of change of velocity without a change in direction")
                           (Concat [lA, label "(", lT, label ")"]) Real accelU
linearDisplacement     = quant (mkUid "linearDisplacement") (combineNINI CP.linear displacement)
                           (S "movement in one direction along a single axis")
                           (Concat [lU, label "(", lT, label ")"]) Real metre
linearVelocity         = quant (mkUid "linearVelocity") (combineNINI CP.linear velocity)
                           (S "the speed of a moving object, dependent on the perspective taken")
                           (Concat [lV, label "(", lT, label ")"]) Real velU
momentOfInertia        = quant (mkUid "momentOfInertia") (cn "moment of inertia")
                           (S "a quantity expressing a body's tendency to resist angular acceleration")
                           (vec cI) Real momtInertU
chgMomentum            = quant (mkUid "chgMomentum") (cn' "change in momentum")
                           (S "The rate of change of a body's" +:+ phrase impulseV)
                           (cDelta <> vec cP) Real impulseU

momentum               = quant (mkUid "momentum") (cn "momentum")
                           (S "the quantity of motion" `S.of_` S "a moving body, measured as a product" `S.of_`
                             (phrase QPP.mass `S.and_` phrase velocity))
                           (vec cP) Real impulseU
moment                 = quant (mkUid "moment") (cn' "moment")
                           (S "A measure of the tendency of a body to rotate about a specific" +:+ phrase point `S.or_` phrase axis)
                           (vec cM) Real torqueU
moment2D               = quant (mkUid "moment2D") (cn' "moment")
                           (S "A measure of the tendency of a body to rotate about a specific" +:+ phrase point `S.or_` phrase axis)
                           cM Real torqueU
-- FIXME: moment2D should eventually be a specialization of moment, not separately defined
period                 = quant (mkUid "period") (cn' "period")
                           (S "the" +:+ phrase time +:+ S "required for one complete cycle of vibration to pass a given point.")
                           cT Real second
position               = quant (mkUid "position") (cn' "position")
                           (S "an object's location relative to a reference point")
                           (Concat [vec lP, label "(", lT, label ")"]) Real metre
positionVec            = quant (mkUid "positionVec") (cn' "position vector")
                           (S "a vector from the origin" `S.ofThe` phrase cartesian +:+ S "defined"
                              `S.toThe` phrase point +:+ S "where the" +:+ phrase force +:+ S "is applied")
                           (vec lR) (Vect Real) metre
potEnergy              = quant (mkUid "potEnergy") (cn "potential energy")
                           (S "measure" `S.the_ofThe` phrase energy +:+ S "held by an object because of its" +:+ phrase position)
                           (cP <> cE) Real joule
pressure               = quant (mkUid "pressure") (cn' "pressure")
                           (S "a" +:+ phrase force +:+ S "exerted over an area")
                           lP Real pascal
speed                  = quant (mkUid "speed") (cn' "speed")
                           (S "magnitude" `S.the_ofThe` phrase velocity +:+ S "vector")
                           lV Real velU
scalarAccel            = quant (mkUid "scalarAccel") (cn' "scalar acceleration")
                           (S "magnitude" `S.the_ofThe` phrase acceleration +:+ S "vector")
                           lA Real accelU
scalarPos              = quant (mkUid "scalarPos") (cn' "scalar position")
                           (S "magnitude" `S.the_ofThe` phrase position +:+ S "vector")
                           lP Real metre
tension                = quant (mkUid "tension") (cn' "tension")
                           (S "a" +:+ phrase CP.stress +:+ S "that causes displacement of the body away from its center")
                           (vec cT) Real newton
time                   = quant (mkUid "time") (cn' "time")
                           (S "the indefinite continued progress of existence and events in the past, present, and future regarded as a whole")
                           lT Real second
torque                 = quant (mkUid "torque") (cn' "torque")
                           (S "a twisting force that tends to cause rotation")
                           (vec lTau) (Vect Real) torqueU
velocity               = quant (mkUid "velocity") (cnIES "velocity")
                           (S "the rate of change of a body's" +:+ phrase position)
                           (Concat [vec lV, label "(", lT, label ")"]) (Vect Real) velU
weight                 = quant (mkUid "weight") (cn' "weight")
                           (S "the gravitational force acting on an object")
                           cW Real newton
fOfGravity             = quant (mkUid "fOfGravity") (cn "force of gravity")
                           (S "the force exerted by gravity on an object")
                           (sub (vec cF) (vec lG)) Real newton

-- Variants of distance, speed, and scalar acceleration
-- FIXME: Add variants of vector forms?
-- FIXME: Pull out commonalities?

xDist = quant (mkUid "xDist") (distance `inThe` xDir)
  (titleize distance `S.inThe` phrase xDir) (subX lR) Real metre
yDist = quant (mkUid "yDist") (distance `inThe` yDir)
  (titleize distance `S.inThe` phrase yDir) (subY lR) Real metre

iPos = quant (mkUid "iPos") (cn "initial position")
  (S "The" +:+ phrase position +:+ S "at the body's initial point")
  (sup lP initial) Real metre
xPos = quant (mkUid "xPos") (xComp `of_` position)
  (S "The" +:+ NP (xComp `of_` position)) (subX lP) Real metre
yPos = quant (mkUid "yPos") (yComp `of_` position)
  (S "The" +:+ NP (yComp `of_` position)) (subY lP) Real metre

ixPos = quant (mkUid "ixPos") (xComp `of_` iPos)
  (S "The" +:+ NP (xComp `of_` iPos)) (sup (subX lP) initial) Real metre
iyPos = quant (mkUid "iyPos") (yComp `of_` iPos)
  (S "The" +:+ NP (yComp `of_` iPos)) (sup (subY lP) initial) Real metre

fSpeed = quant (mkUid "fSpeed") (cn "final speed")
  (S "The" +:+ phrase speed +:+ S "at the body's final point") (sup lV final) Real velU
iSpeed = quant (mkUid "iSpeed") (cn "initial speed")
  (S "The" +:+ phrase speed +:+ S "at the body's initial point")
  (sup lV initial) Real velU

ixSpeed = quant (mkUid "ixSpeed") (xComp `of_` iSpeed)
  (S "The" +:+ NP (xComp `of_` iSpeed)) (sub lU initial) Real velU -- temporary use for avoiding having too many superscripts
iySpeed = quant (mkUid "iySpeed") (yComp `of_` iSpeed)
  (S "The" +:+ NP (yComp `of_` iSpeed)) (sub lW initial) Real velU -- temporary use for avoiding having too many superscripts

fVel = quant (mkUid "fVel") (cn "final velocity")
  (S "The" +:+ phrase velocity +:+ S "at the body's final point") (sup (vec lV) final) Real velU
iVel = quant (mkUid "iVel") (cn "initial velocity")
  (S "The" +:+ phrase velocity +:+ S "at the body's initial point")
  (sup (vec lV) initial) Real velU
xVel = quant (mkUid "xVel") (xComp `of_` velocity)
  (S "The" +:+ NP (xComp `of_` velocity)) (subX lV) Real velU
yVel = quant (mkUid "yVel") (yComp `of_` velocity)
  (S "The" +:+ NP (yComp `of_` velocity)) (subY lV) Real velU

ixVel = quant (mkUid "ixVel") (xComp `of_` iVel)
  (S "The" +:+ NP (xComp `of_` iVel)) (sup (subX lV) initial) Real velU
iyVel = quant (mkUid "iyVel") (yComp `of_` iVel)
  (S "The" +:+ NP (yComp `of_` iVel)) (sup (subY lV) initial) Real velU

xAccel = quant (mkUid "xScalAcc") (xComp `of_` acceleration)
  (S "The" +:+ NP (xComp `of_` acceleration)) (subX lA) Real accelU
yAccel = quant (mkUid "yScalAcc") (yComp `of_` acceleration)
  (S "The" +:+ NP (yComp `of_` acceleration)) (subY lA) Real accelU

constAccelV = quant (mkUid "constAccelV") (cn "constant acceleration vector")
  (S "The" +:+ phrase constAccel +:+ S "vector") (sup (vec lA) constant) Real accelU
xConstAccel = quant (mkUid "xConstAccel") (xComp `of_` constAccel)
  (S "The" +:+ NP (xComp `of_` constAccel)) (sup (subX lA) constant) Real accelU
yConstAccel = quant (mkUid "yConstAccel") (yComp `of_` constAccel)
  (S "The" +:+ NP (yComp `of_` constAccel)) (sup (subY lA) constant) Real accelU

constant, final, initial :: Symbol
constant = label "c"
final    = label "f"
initial  = label "i"

-- * Helpers

-- Helpers for common modifiers
subMax, subMin, subX, subY, subZ, supMax, supMin :: Symbol -> Symbol
subMax s = sub s (label "max")
subMin s = sub s (label "min")
subX   s = sub s (label "x")
subY   s = sub s (label "y")
subZ   s = sub s (label "z")
supMax s = sup s (label "max")
supMin s = sup s (label "min")

-- * Constants

gravitationalConstValue :: ConstQDef
gravitationalConstValue = mkQuantDef gravitationalConst (dbl 6.6743E-11)
--(dbl 6.673 * 10E-11)
--(dbl 0.00000000006673)
gravitationalAccelConst :: ConstQDef
gravitationalAccelConst = mkQuantDef gravitationalMagnitude (dbl 9.8)

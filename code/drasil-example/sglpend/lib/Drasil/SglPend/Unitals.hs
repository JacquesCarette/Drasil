module Drasil.SglPend.Unitals (
  inputs, outputs, inConstraints, outConstraints, symbols, lenRod, xForce, yForce,
  initialPendAngle, pendDisplacementAngle
) where

import Data.List.NonEmpty (NonEmpty((:|)))
import qualified Data.List.NonEmpty as NE

import Drasil.Database (mkUid)
import Language.Drasil
import qualified Language.Drasil.Development as D
import Language.Drasil.ShortHands
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Drasil.NaturalLanguage.English.NounPhrase.Combinators as NP
import Data.Drasil.Constraints (gtZeroConstr)
import Data.Drasil.Quantities.PhysicalProperties as QPP (len, mass)
import Data.Drasil.SI_Units (metre, newton, radian)
import qualified Data.Drasil.Quantities.Physics as QP (position, iPos, ixPos, xPos, force, velocity,
  angularVelocity, angularAccel, gravitationalAccel, gravitationalConst, weight, tension, acceleration, yAccel,
  xAccel, yVel, xVel, iyPos, yPos, time, torque, momentOfInertia, angularDisplacement,
  angularFrequency, frequency, period, displacement)
import Data.Drasil.Concepts.Physics (pendulum)
import Data.Drasil.Concepts.Math as CM (angle, iAngle)
import Data.Drasil.Quantities.Math as QM (pi_)
import Drasil.DblPend.Concepts (rod, horizontalForce, verticalForce)
import Drasil.DblPend.Unitals (lRod)

symbols:: [DefinedQuantityDict]
symbols = unitalChunks <> unitless <> NE.toList inputs

inputs :: NE.NonEmpty DefinedQuantityDict
inputs = lenRod :| [QPP.mass, QP.angularAccel, pendDisplacementAngle, initialPendAngle]

outputs :: NE.NonEmpty DefinedQuantityDict
outputs = NE.singleton pendDisplacementAngle

unitalChunks :: [DefinedQuantityDict]
unitalChunks = [QPP.len, QP.force, QP.iPos, QP.ixPos, QP.xPos, QP.yPos,
   QP.angularVelocity, QP.gravitationalAccel, QP.tension, QP.acceleration,
   QP.yAccel, QP.xAccel, QP.yVel, QP.xVel, QP.iyPos, QP.time, QP.velocity, QP.position, QP.torque,
   QP.momentOfInertia, QP.angularDisplacement, xForce, yForce,
   QP.angularFrequency, QP.frequency, QP.period, QP.gravitationalConst, QP.weight, QP.displacement]

lenRod, xForce, yForce, pendDisplacementAngle, initialPendAngle :: DefinedQuantityDict

lenRod = quant (mkUid "l_rod") (cn "length of the rod")
        (D.toSent $ phraseNP (len `the_ofThe` rod))
        (sub cL lRod) Real metre

-- TODO: This information is duplicated by DblPend, which is a temporary hack
xForce = quant (mkUid "F_x") (horizontalForce `onThe` pendulum)
        (S "the horizontal force acting on the pendulum")
        (sub cF lX) Real newton

yForce = quant (mkUid "F_y") (verticalForce `onThe` pendulum)
        (S "the vertical force acting on the pendulum")
        (sub cF lY) Real newton

pendDisplacementAngle = quant (mkUid "pendDisplacementAngle") (cn "displacement angle of the pendulum")
        (D.toSent $ phraseNP (angle `the_ofThe` pendulum))
        (sub lTheta lP) Real radian
        -- (sub lTheta lP) (mkFunction [Real] Real) radian

initialPendAngle = quant (mkUid "initialPendAngle") (cn "initial pendulum angle")
        (D.toSent $ phraseNP (NP.the (CM.iAngle `of_` pendulum)))
        (sub lTheta lI) Real radian

unitless :: [DefinedQuantityDict]
unitless = [QM.pi_]

-----------------------
-- CONSTRAINT CHUNKS --
-----------------------
lenRodCons, pendDisplacementAngleOutCons, angAccelOutCons, initialPendAngleCons :: ConstrConcept

inConstraints :: [UncertQ]
inConstraints = (`uq` defaultUncrt) <$> [lenRodCons, initialPendAngleCons]

outConstraints :: [UncertQ]
outConstraints = (`uq` defaultUncrt) <$> [angAccelOutCons, pendDisplacementAngleOutCons]

lenRodCons                   = constrained' lenRod                [gtZeroConstr] (dbl 44.2)
initialPendAngleCons         = constrained' initialPendAngle      [gtZeroConstr] (dbl 2.1)
pendDisplacementAngleOutCons = constrained' pendDisplacementAngle [gtZeroConstr] (dbl 2.1)
angAccelOutCons              = constrained' QP.angularAccel       [gtZeroConstr] (exactDbl 0)

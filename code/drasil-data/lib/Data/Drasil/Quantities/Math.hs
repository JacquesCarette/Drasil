-- | Assigns a symbol and possibly units (quantities) to mathematical quantities.
module Data.Drasil.Quantities.Math where

import Language.Drasil
import Language.Drasil.Chunk.Concept.NamedCombinators (combineNINI)
import Drasil.Database (mkUid)
import Language.Drasil.Display (Symbol(Atop), Decoration(Magnitude))
import Language.Drasil.ShortHands

import Control.Lens ((^.))
import qualified Data.Drasil.Concepts.Math as CM (norm, surface)
import Data.Drasil.Concepts.Math (euclidSpace, normal, perp, unit_, vector)
import Data.Drasil.SI_Units (metre, m_2, radian)

-- * May Not Have Units

mathquants :: [DefinedQuantityDict]
mathquants = [gradient, normalVect, dqdWr unitVect, perpVect,
  pi_, posInf, negInf, euclidNorm]

mathunitals :: [DefinedQuantityDict]
mathunitals = [area, diameter, surface, surArea, orientation]

gradient, normalVect, unitVectBase, unitVectjBase, euclidNorm, perpVect,
  pi_, posInf, negInf, uNormalVect :: DefinedQuantityDict

gradient    = quantNoUnit' (mkUid "gradient")      (cn' "gradient")
  (S "degree of steepness of a graph at any point")
  (const lNabla) Real
normalVect  = quantNoUnit' (mkUid "normal vector") (combineNINI normal vector)
  (S "unit outward normal vector for a surface")
  (const $ vec lN) Real
uNormalVect = quantNoUnit' (mkUid "normal vector") (combineNINI normal vector)
  (S "unit outward normal vector for a surface")
  (const $ vec $ hat lN) Real
unitVectBase  = quantNoUnit' (mkUid "unit_vect")     (combineNINI unit_ vector)
  (S "a vector that has a magnitude of one")
  (const $ vec $ hat lI) Real
unitVectjBase = quantNoUnit' (mkUid "unit_vect")     (combineNINI unit_ vector)
  (S "a vector that has a magnitude of one")
  (const $ vec $ hat lJ) Real
perpVect    = quantNoUnit' (mkUid "perp_vect")     (combineNINI perp vector)
  (S "vector perpendicular or 90 degrees to another vector")
  (const $ vec lN) Real
pi_    = quantNoUnit' (mkUid "pi")     (cn' "ratio of circumference to diameter for any circle")
           (S "The ratio of a circle's circumference to its diameter")
           (staged lPi (variable "pi")) Real
posInf = quantNoUnit' (mkUid "PosInf") (cn' "Positive Infinity")
           (S "the limit of a sequence or function that eventually exceeds any prescribed bound")
           (staged lPosInf (variable "posInf")) Real
negInf = quantNoUnit' (mkUid "NegInf") (cn' "Negative Infinity")
           (S "Opposite of positive infinity")
           (staged lNegInf (variable "posInf")) Real
euclidNorm  = quantNoUnit' (mkUid "euclidNorm")    (combineNINI euclidSpace CM.norm)
  (S "euclidean norm")
  (const $ Atop Magnitude $ vec lD) Real

-- | The unit vectors, with the axiom that their magnitude is one attached.
unitVect, unitVectj :: ConstrConcept
unitVect  = withMagnitudeOne unitVectBase
unitVectj = withMagnitudeOne unitVectjBase

-- | Attaches the constraint |v| = 1 to a vector quantity.
withMagnitudeOne :: DefinedQuantityDict -> ConstrConcept
withMagnitudeOne v = constrainedNRV' v [physEqn $ norm (sy v) $= exactDbl 1]
-- * With Units

area, diameter, surface, surArea, orientation :: DefinedQuantityDict

area        = quant (mkUid "area") (cn' "area")
  (S "a part of an object or surface") cA Real m_2
diameter    = quant (mkUid "diameter") (cn' "diameter")
  (S ("Any straight line segment that passes through the center of the circle" <>
      "and whose endpoints lie on the circle.")) lD Real metre
surface     = quant (mkUid "surfaceQuant") (CM.surface ^. term) (CM.surface ^. defn) cS Real m_2
surArea     = quant (mkUid "surArea") (combineNINI surface area)
  (S "a measure of the total area that the surface of the object occupies") cA Real m_2
orientation = quant (mkUid "orientation") (cn' "orientation")
  (S "the relative physical position or direction of something") lPhi Real radian

-- * Constants

piConst :: ConstQDef
piConst = mkQuantDef pi_ (dbl 3.14159265)

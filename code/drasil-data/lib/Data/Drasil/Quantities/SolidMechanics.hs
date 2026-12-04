-- | Assigns symbols and units (quantities) to mechanics-related concepts.
module Data.Drasil.Quantities.SolidMechanics where

import Language.Drasil
import Language.Drasil.ShortHands (cE, cK, lSigma, lNu)

import Drasil.Database (mkUid)
import qualified Data.Drasil.Concepts.Physics as CP (stress)
import qualified Data.Drasil.Quantities.Physics as QP (strain)
import Data.Drasil.SI_Units (pascal)
import Data.Drasil.Units.SolidMechanics (stiffnessU)

-- * With Units

elastMod, nrmStrss, stffness :: DefinedQuantityDict

elastMod = quant (mkUid "elastMod") (cn "elastic modulus")
  (S "the ratio of the" +:+ phrase CP.stress +:+
  S "exerted on a body to the resulting" +:+ phrase QP.strain)
  cE Real pascal
stffness = quant (mkUid "stffness") (cn "stiffness")
  (S "the extent a body resists" +:+ phrase QP.strain)
  cK Real stiffnessU
nrmStrss = quant (mkUid "nrmStrss") (cn "normal stress")
  (S "the" +:+ phrase CP.stress +:+ S "exerted perpendicular to the plane of the object")
  lSigma Real pascal

-- * Without Units

poissnsR :: DefinedQuantityDict
poissnsR = quantNoUnit' (mkUid "poissnsR") (nounPhraseSP "Poisson's ratio")
  (S "the ratio of perpendicular" +:+ phrase QP.strain +:+ S "to parallel" +:+ phrase QP.strain)
  (const lNu) Real

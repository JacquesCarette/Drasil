module Drasil.SWHSNoPCM.IMods (eBalanceOnWtr, iMods, instModIntro, eBalanceOnWtrRC) where

import Control.Lens ((^.))
import Data.List.NonEmpty (NonEmpty((:|)), singleton)

import Data.Drasil.Citations (koothoor2013)
import Data.Drasil.Concepts.Documentation (goal)
import Data.Drasil.Concepts.Math (equation)
import Data.Drasil.Concepts.PhysicalProperties (liquid)
import Data.Drasil.Concepts.Thermodynamics (melting)
import Data.Drasil.Quantities.Physics (energy, time)
import Data.Drasil.Quantities.Thermodynamics (boilPt)
import Data.Drasil.SI_Units (centigrade)
import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Language.Drasil.Sentence.Combinators as S
import Theory.Drasil (InstanceModel, im, qwC, qwUC, newDEModel',
  Derivation, mkDerivName, DifferentialModel, makeASystemDE)
import Data.List.Extras (weave)

-- other parts of SHWS
import Drasil.SWHS.Concepts (water)
import Drasil.SWHS.DataDefs (balanceDecayRate)
import Drasil.SWHS.GenDefs (htFluxWaterFromCoil)
import Drasil.SWHS.IMods (eBalanceOnWtrDerivDesc1, eBalanceOnWtrDerivDesc3, heatEInWtr)
import Drasil.SWHS.Unitals (coilHTC, coilSA, htCapW, htFluxC, tauW, tempC,
  tempInit, tempW, tempWCon, timeFinal, wMass)

-- local
import Drasil.SWHSNoPCM.Assumptions (assumpNIHGBW, assumpWAL)
import Drasil.SWHSNoPCM.Goals (waterTempGS, waterEnergyGS)
import Drasil.SWHSNoPCM.Derivations (eBalanceOnWtrDerivEqns)

iMods :: [InstanceModel]
iMods = [eBalanceOnWtr, heatEInWtr]

---------
-- IM1 --
---------
-- FIXME: comment on reference?
eBalanceOnWtr :: InstanceModel
eBalanceOnWtr = im (newDEModel' eBalanceOnWtrRC)
  [qwC tempC $ UpFrom (Inc, sy tempInit)
  , qwUC tempInit, qwUC timeFinal, qwUC coilSA, qwUC coilHTC, qwUC htCapW, qwUC wMass]
  tempW []
  --Tw(0) cannot be presented, there is one more constraint Tw(0) = Tinit
  [dRefInfo koothoor2013 $ RefNote "with PCM removed"]
  (Just eBalanceOnWtrDeriv) "eBalanceOnWtr" balWtrNotes

eBalanceOnWtrRC :: DifferentialModel
eBalanceOnWtrRC =
  makeASystemDE
    time
    tempWCon
    coeffs
    unknowns
    constants
    "eBalanceOnWtrRC"
    (nounPhraseSP $ "Energy balance on " <> "water to find the temperature of the water")
    (tempW ^. defn)
    where coeffs = singleton (exactDbl 1 :| [recip_ (sy tauW)])
          unknowns = [1, 0]
          constants = singleton $ recip_ (sy tauW) $* sy tempC

balWtrNotes :: [Sentence]
balWtrNotes = foldlSent <$> [
  [ch tauW `S.is` S "calculated from", refS balanceDecayRate],
  [S "The above", phrase equation, S "applies as long as the", phrase water,
   S "is in", phrase liquid, S "form" `sC` exprWUnit (realInterval tempW $ Bounded (Exc, exactDbl 0) (Exc, exactDbl 100)) centigrade,
   S "where", exprWUnit (exactDbl 0) centigrade `S.and_` exprWUnit (exactDbl 100) centigrade,
   S "are the", D.toSent (pluralNP ((melting `and_`
   boilPt) `of_PSNPNI` water)) `sC` S "respectively", sParen (refS assumpWAL)]]

----------------------------------------------
--    Derivation of eBalanceOnWtr           --
----------------------------------------------
eBalanceOnWtrDeriv :: Derivation
eBalanceOnWtrDeriv = mkDerivName (D.toSent (phraseNP (the energy)) +:+ S "balance on water")
  (weave eBalanceOnWtrDerivSentences $ eS <$> eBalanceOnWtrDerivEqns)

eBalanceOnWtrDerivSentences :: [Sentence]
eBalanceOnWtrDerivSentences = [eBalanceOnWtrDerivDesc1 EmptyS (S "over area" +:+ ch coilSA) EmptyS assumpNIHGBW,
  eBalanceOnWtrDerivDesc2, eBalanceOnWtrDerivDesc3, eBalanceOnWtrDerivDesc4]

eBalanceOnWtrDerivDesc2 :: Sentence
eBalanceOnWtrDerivDesc2 = foldlSentCol [S "Using", refS htFluxWaterFromCoil `S.for`
  ch htFluxC `sC` S "this can be written as"]

eBalanceOnWtrDerivDesc4 :: Sentence
eBalanceOnWtrDerivDesc4 = substitute [balanceDecayRate]

-----------
-- Intro --
-----------

instModIntro :: Sentence
instModIntro = foldlSent [D.toSent (atStartNP (the goal)), refS waterTempGS,
  S "is met by", refS eBalanceOnWtr `S.andThe` phrase goal,
  refS waterEnergyGS, S "is met by", refS heatEInWtr]

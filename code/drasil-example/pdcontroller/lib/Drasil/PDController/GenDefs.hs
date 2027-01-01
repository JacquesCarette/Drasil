module Drasil.PDController.GenDefs (
  genDefns, gdPowerPlant
) where

import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Development as D
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Sentence.Combinators as S

import Data.Drasil.Citations ( pidWiki )
import Data.Drasil.Quantities.PhysicalProperties (mass)
import Data.Drasil.Concepts.Math (equation)

import Theory.Drasil (GenDefn, gd, othModel', RelationConcept, makeRC)

import Drasil.PDController.Unitals
import Drasil.PDController.Assumptions
import Drasil.PDController.Concepts
import Drasil.PDController.References
import Drasil.PDController.TModel

genDefns :: [GenDefn]
genDefns = [gdPowerPlant]

----------------------------------------------

gdPowerPlant :: GenDefn
gdPowerPlant
  = gd (othModel' gdPowerPlantRC) (Nothing :: Maybe UnitDefn) Nothing
      [dRef pidWiki, dRef abbasi2015]
      "gdPowerPlant"
      [gdPowerPlantNote]

gdPowerPlantRC :: RelationConcept
gdPowerPlantRC
  = makeRC "gdPowerPlantRC"
      (ccTransferFxn `the_ofThe` powerPlant)
      EmptyS
      gdPowerPlantEqn

gdPowerPlantEqn :: Expr
gdPowerPlantEqn
  = recip_ (square (sy dqdFreqDomain) $+ sy dqdFreqDomain $+ exactDbl 20)

gdPowerPlantNote :: Sentence
gdPowerPlantNote
  = foldlSent
      [D.toSent (atStartNP (ccTransferFxn `the_ofThe` secondOrderSystem)),
         fromSource tmSOSystem,
         "is reduced to this equation by substituting the",
         phrase mass, "(m) to 1 Kg", fromSource aMass `sC`
         D.toSent (phraseNP (the ccDampingCoeff)), sParen (symbolS symDampingCoeff),
         "to 1", fromSource aDampingCoeff `sC` EmptyS
         `S.andThe` phrase ccStiffCoeff, sParen (symbolS symStifnessCoeff),
         "to 20" +:+. fromSource aStiffnessCoeff,
       D.toSent (atStartNP (the equation)) `S.is` "converted" `S.toThe` phrase ccFrequencyDomain,
         "by applying the", atStart ccLaplaceTransform +:+. fromSource tmLaplace,
       "Additionally, there" `S.are` "no external disturbances" `S.toThe` "power plant",
         fromSource aExtDisturb]

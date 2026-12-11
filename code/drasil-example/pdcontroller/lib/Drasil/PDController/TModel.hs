module Drasil.PDController.TModel (
  theoreticalModels,
  tmLaplace, tmSOSystem, tmInvLaplace
) where

import Control.Lens ((^.))

import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil as DrasilLang
import Language.Drasil.Chunk.Concept.NamedCombinators
import qualified Language.Drasil.Development as D
import qualified Language.Drasil.Sentence.Combinators as S

import Drasil.Database (mkUid)
import Data.Drasil.Citations(laplaceWiki)
import Data.Drasil.Quantities.PhysicalProperties (mass)
import Data.Drasil.Quantities.Physics (time)
import Data.Drasil.Quantities.Math (posInf, negInf)

import Theory.Drasil (TheoryModel, tm, othModel', RelationConcept, makeRC)

import Drasil.PDController.Assumptions
import Drasil.PDController.Concepts
import Drasil.PDController.References
import Drasil.PDController.Unitals

theoreticalModels :: [TheoryModel]
theoreticalModels = [tmLaplace, tmInvLaplace, tmSOSystem]

tmLaplace :: TheoryModel
tmLaplace =
  tm (othModel' laplaceRC) [dRef laplaceWiki] "laplaceTransform" [laplaceDesc]

laplaceRC :: RelationConcept
laplaceRC = makeRC (mkUid "laplaceRC") (cn' "Laplace Transform") EmptyS laplaceRel

laplaceRel :: Relation
laplaceRel
  = sy dqdLaplaceTransform $=
      defint (eqSymb time) (sy negInf) (sy posInf) (sy dqdFxnTDomain
      $* DrasilLang.exp (neg (sy dqdFreqDomain) $* sy time))

laplaceDesc :: Sentence
laplaceDesc
  = foldlSent
      [(S "Bilateral Laplace Transform" !.),
       D.toSent (atStartNP (theGen (\ x -> atStartNP' (x ^. term)) ccLaplaceTransform)),
         S "are typically inferred from a pre-computed table of", titleize' ccLaplaceTransform,
         sParen (refS laplaceWiki)]

--------

tmInvLaplace :: TheoryModel
tmInvLaplace = tm (othModel' invlaplaceRC) [dRef laplaceWiki]
  "invLaplaceTransform" [invLaplaceDesc]

invlaplaceRC :: RelationConcept
invlaplaceRC
  = makeRC (mkUid "invLaplaceRC") (cn' "Inverse Laplace Transform") EmptyS invLaplaceRel

invLaplaceRel :: Relation
invLaplaceRel = sy dqdFxnTDomain $= sy dqdInvLaplaceTransform

invLaplaceDesc :: Sentence
invLaplaceDesc
  = foldlSent
      [(S "Inverse Laplace Transform of F(S)" !.),
       S "The Inverse Laplace transforms are",
         S "typically inferred from a pre-computed table" `S.of_` S "Laplace Transforms",
         sParen (refS laplaceWiki)]

--------

tmSOSystem :: TheoryModel
tmSOSystem =
  tm (othModel' tmSOSystemRC) [dRef abbasi2015] "tmSOSystem" [soSystemDesc]

tmSOSystemRC :: RelationConcept
tmSOSystemRC
  = makeRC (mkUid "tmSOSystemRC") (cn' "Second Order Mass-Spring-Damper System") EmptyS
      soSystemRel

soSystemRel :: Relation
soSystemRel
  = exactDbl 1
    $/ (sy mass $* square (sy dqdFreqDomain)
    $+ (sy dqdDampingCoeff $* sy dqdFreqDomain)
    $+ sy dqdStiffnessCoeff)

soSystemDesc :: Sentence
soSystemDesc
  = foldlSent
      [D.toSent (atStartNP (the ccTransferFxn)),
        fromSource apwrPlantTxFnx
        `S.ofA` phrase secondOrderSystem,
        sParen (S "mass-spring-damper"),
        S "is characterized by this equation"]

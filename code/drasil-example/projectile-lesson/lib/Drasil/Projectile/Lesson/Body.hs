module Drasil.Projectile.Lesson.Body (si, nbDecl) where

import Language.Drasil
import Language.Drasil.Document
import Drasil.Database (ChunkDB)
import Drasil.Dossier.Generator (withCommonKnowledge)
import Drasil.LessonPlan (LessonPlan, mkLessonPlan, LsnDesc, LsnChapter(..))
import Drasil.System (mkSystemMeta)

import qualified Data.Drasil.Quantities.Physics as Qs (iSpeed, ixSpeed, iySpeed,
  speed, constAccel, gravitationalAccel, xAccel, yAccel, time, ixPos, iyPos,
  xPos, yPos, ixVel, iyVel, xVel, yVel, scalarPos, iPos, height, acceleration,
  velocity, position, distance, force)
import qualified Data.Drasil.Concepts.Physics as CCs (motion,
  verticalMotion, gravity)

import Data.Drasil.People (spencerSmith)

import Drasil.Projectile.Concepts (ideaDicts, defs)
import Drasil.Projectile.Expressions (equations)

import Drasil.Projectile.Lesson.CaseProb (caseProbCont, caseProbSecs, figures)
import Drasil.Projectile.Lesson.Example (exampleContent, horiz_velo)
import Drasil.Projectile.Lesson.LearnObj (learnObjContext)
import Drasil.Projectile.Lesson.MetaConcepts (projName)
import Drasil.Projectile.Lesson.Review (reviewSecs)

nbDecl :: LsnDesc
nbDecl = [
    LearnObj [learnObjContext],
    Review [] reviewSecs,
    CaseProb caseProbCont caseProbSecs,
    Example exampleContent,
    BibSec
  ]

si :: LessonPlan
si = mkLessonPlan $
  mkSystemMeta projName [spencerSmith] [] [] [] [] symbMap

symbMap :: ChunkDB
symbMap = withCommonKnowledge projName [] symbols ideaDicts [] conceptChunks [] [] []
  [] [] [] [] labelledContent

conceptChunks :: [ConceptChunk]
conceptChunks = defs <> [CCs.motion, CCs.verticalMotion, CCs.gravity]

symbols :: [DefinedQuantityDict]
symbols = [horiz_velo, Qs.iSpeed, Qs.ixSpeed, Qs.iySpeed, Qs.speed, Qs.constAccel,
  Qs.gravitationalAccel, Qs.xAccel, Qs.yAccel, Qs.time, Qs.ixPos, Qs.iyPos,
  Qs.xPos, Qs.yPos, Qs.ixVel, Qs.iyVel, Qs.xVel, Qs.yVel, Qs.scalarPos,
  Qs.iPos, Qs.height, Qs.acceleration, Qs.velocity, Qs.position, Qs.distance,
  Qs.force]

labelledContent :: [LabelledContent]
labelledContent = equations <> figures

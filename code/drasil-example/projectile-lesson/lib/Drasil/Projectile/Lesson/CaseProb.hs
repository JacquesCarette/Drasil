module Drasil.Projectile.Lesson.CaseProb (
  caseProbCont, caseProbSecs, figures
) where

import qualified Data.Drasil.Concepts.Physics as CP (motion,
  verticalMotion, gravity)
import Data.Drasil.Units.Physics (accelU)
import Data.Drasil.Concepts.Math (component, direction, equation, xDir, yAxis)
import Drasil.Projectile.Concepts (projectile, projMotion)
import Drasil.Projectile.Expressions (horizPos, horizVel, lcrectNoTime,
  lcrectPos, lcrectVel, vertNoTime, vertPos, vertVel)
import Drasil.Projectile.Lesson.Figures (figCSandA)
import Drasil.Projectile.Lesson.Example (horiz_velo)
import Data.Drasil.Quantities.Physics (iSpeed, ixSpeed, iySpeed, speed,
  constAccel, gravitationalAccel, xAccel, yAccel, time,
  ixPos, iyPos, xPos, yPos, ixVel, iyVel, xVel, yVel, acceleration, velocity,
  position, force)
import Data.Drasil.Concepts.Documentation (coordinate, procedure)
import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.ShortHands
import qualified Language.Drasil.Sentence.Combinators as S
import Data.Drasil.SI_Units (s_2)

figures :: [LabelledContent]
figures = [figCSandA]

caseProbCont :: [Contents]
caseProbCont = []

caseProbSecs :: [Section]
caseProbSecs = [motProjSec]

motProjSec :: Section
motProjSec = section "Motion of a Projectile"
  [motionContextP1, LlC figCSandA, motionContextP2]
  [horizMotSec, vertMotSec, summarySec]
  (makeSecRef "motProj" "MotProj")

horizMotSec :: Section
horizMotSec = section "Horizontal Motion"
  [hMintro, horizMotionEqn1, horizMotionEqn2, horizMotionEqn3, hMconcl]
  []
  (makeSecRef "horizMot" "HorizMot")

vertMotSec :: Section
vertMotSec = section "Vertical Motion"
  [vMintro, vertMotionEqn1, vertMotionEqn2, vertMotionEqn3, vMconcl]
  []
  (makeSecRef "vertMot" "VertMot")

summarySec :: Section
summarySec = section "Summary"
  [summary]
  [procAlyss]
  (makeSecRef "summary" "Smry")

procAlyss :: Section
procAlyss = section "Procedure for Analysis"
  [procforAnls]
  [step1Sec, step2Sec, step3Sec, step4Sec, step5Sec]
  (makeSecRef "analysisProc" "AnalysisProc")

step1Sec :: Section
step1Sec = section "Step 1: Coordinate System"
  [stepOneCont]
  []
  (makeSecRef "step5" "S5")

step2Sec :: Section
step2Sec = section "Step 2: Identify Knowns"
  [stepTwoCont]
  []
  (makeSecRef "step5" "S5")

step3Sec :: Section
step3Sec = section "Step 3: Identify Unknowns"
  [stepThreeCont]
  []
  (makeSecRef "step5" "S5")

step4Sec :: Section
step4Sec = section "Step 4: Kinematic Equations"
  [stepFourCont]
  [step41Sec, step42Sec]
  (makeSecRef "step5" "S5")

step41Sec :: Section
step41Sec = section "Step 4.1: Horizontal Motion"
  [horizMotionEqn1, horizMotionEqn1Sent, horizMotionEqn2]
  []
  (makeSecRef "step4.1" "S4.1")

step42Sec :: Section
step42Sec = section "Step 4.2: Vertical Motion"
  [verMotionCont, vertMotionEqn1, vertMotionEqn2, vertMotionEqn3]
  []
  (makeSecRef "step4.2" "S4.2")

step5Sec :: Section
step5Sec = section "Step 5: Solve for Unknowns"
  [stepFiveCont]
  []
  (makeSecRef "step5" "S5")

motionContextP1, motionContextP2 :: Contents
motionContextP1
  = foldlSP
      ["The free flight", phrase CP.motion `S.ofA` phrase projectile,
        "is often studied in terms" `S.of_` "its rectangular components" `sC` "since the",
        phrasePoss projectile, phrase acceleration +:+. ("always acts" `S.inThe` "vertical direciton"),
       "To illustrate the kinematic analysis" `sC` "consider a ", phrase projectile,
         "launched at point", sParen (symbolS lX `sC` symbolS lY),
         "as shown in" +:+. refS figCSandA,
       "The path" `S.is` "defined in the", symbolS lX `sDash` symbolS lY, "plane such that the initial",
         phrase velocity, "is", eS (sy iSpeed) <> ", having components",
         eS (sy ixSpeed) `S.and_` eS (sy iySpeed),
       "When air resistance is neglected, the only", phrase force, "acting on the",
         phrase projectile, S"is its weight" `sC` "which causes the", phrase projectile,
         "to have a *constant downward acceleration* of approximately",
         eS (sy constAccel $= sy gravitationalAccel $= dbl 9.81), Sy (usymb accelU) `S.or_`
         eS (sy gravitationalAccel $= dbl 32.2), Sy (usymb accelinftU)]

motionContextP2
  = foldlSP_
      ["The equations" `S.for` "rectilinear kinematics given above", refS lcrectVel, "are in one dimension.",
       "These equations can be applied for both the", phrase CP.verticalMotion `S.andThe`
       phrase horiz_velo <> ", as follows:"]

hMintro, hMconcl, vMintro, vMconcl, summary :: Contents
hMintro = foldlSP_ [
            "For", phrase projMotion +:+ "the", phrase acceleration,
            "in the horizontal direction is and equal to zero" +:+.
            sParen(eS (sy xAccel $= exactDbl 0)), motionSent]
hMconcl = foldlSP [
            "Since the", phrase acceleration, "in the" +:+ phrase xDir,
            sParen (eS (sy xAccel)), "is zero" `sC` "the horizontal component of ", phrase velocity,
            "always remains constant during" +:+. phrase CP.motion,
            "In addition to knowing this" `sC` "we have one more equation"]

vMintro = foldlSP_ [
            "Since the positive", phrase yAxis, "is directed upward, the", phrase acceleration,
            "in the vertical direction is" +:+. eS (sy yAccel $= neg (sy gravitationalAccel)), motionSent]
vMconcl = foldlSP [
            "Recall that the last equation can be formulated" `S.onThe` "basis of eliminating the",
            phrase time +:+ eS (sy time), "between the first two equations" `sC` "and therefore only ",
            "two of the above three equations" `S.are` "independent of one another"]

summary = foldlSP ["In addition to knowing that the horizontal component" `S.of_` phrase velocity,
                   "is constant [Hibbler doesn't say this, but it seems necessary for completeness],",
                   "problems involving the", phrase CP.motion `S.ofA` phrase projectile +:
                   "can have at most three unknowns since only three independent equations can be written",
                   "that is" `sC` "one equation" `S.inThe` "horizontal direction and two" `S.inThe` "vertical direction.",
                   "Once", eS (sy xVel)  `S.and_` eS (sy yVel),  "are obtained, the resultant",
                   phrase velocity +:+ eS (sy speed), "which is always tangent to the path,",
                   "is defined by the vector sum as shown in", refS figCSandA]

procforAnls :: Contents
procforAnls = foldlSP ["Free-flight", phrase projMotion, "problems can be solved using the following", phrase procedure]

stepOneCont, stepTwoCont, stepThreeCont, stepFourCont, horizMotionEqn1, horizMotionEqn1Sent, horizMotionEqn2, horizMotionEqn3,
  vertMotionEqn1, vertMotionEqn2, vertMotionEqn3, verMotionCont, stepFiveCont :: Contents
stepOneCont = enumBulletU $ foldlSent
  <$> [["Establish the fixed", symbolS lX `sC` symbolS lY, phrase coordinate +:+. ("axes and sketch the trajectory" `S.ofThe` "particle"),
    "Between any *two points*" `S.onThe` "path specify the given problem data and the *three unknowns*.",
    "In all cases the", phrase acceleration `S.of_` phrase CP.gravity +:+. "acts downward",
    "The particle's initial and final", plural velocity +:+ "should be represented in terms of their",
    symbolS lX `S.and_` symbolS lY, plural component],
  ["Remember that positive and negative", phrase position `sC` phrase velocity, "," `S.and_`
    phrase acceleration, plural component +:+ "always act in accordance with their associated",
    phrase coordinate +:+ plural direction],
  ["The two points that are selected should be significant points where something about the",
    phrase CP.motion `S.ofThe` "particle is known. Potential significant points include the initial point",
    "of launching the", phrase projectile `S.andThe` "final point where it lands." +:+
    "The landing point often has a known", symbolS lY +:+ "value"],
  ["The variables" `S.inThe` plural equation, "may need to be changed to match the notation" `S.ofThe` "specific problem.",
    "For instance" `sC` "a distinction may need to be made between the", symbolS lX, phrase coordinate `S.of_` "points", symbolS cA `S.and_` symbolS cB,
    "via notation like"]]

stepTwoCont = foldlSP ["Using the notation" `S.for` "the problem in question" `sC` "write out the known variables and their values.",
  "The known variables will be a subset of the following:" +:+. ((eS (sy ixPos) `sC` eS (sy xPos)) `sC` (eS (sy iyPos) `sC` eS (sy yPos)) `sC`
  (eS (sy ixVel) `sC` eS (sy xVel)) `sC` (eS (sy iyVel) `sC` eS (sy yVel)) `S.and_` symbolS lT),
  "The knowns should be written" `S.inThe` "notation adopted" `S.for` "the particular problem"]

stepThreeCont = foldlSP ["Each problem will have at most 4 unknowns that need to be determined" `sC` "selected from the variables listed in the Step 2 that are not known." +:+.
  ("The number of relevant unknowns will usually be less than 4" `sC` "since questions will often focus on one or two unknowns"),
  "As an example" `sC` "the equation that horizontal", phrase velocity +:+. "is constant is so trivial that most problems will not look for this as an unknown",
  "The unknowns should be written" `S.inThe` "notation adopted" `S.for` "the particular problem"]

stepFourCont = foldlSP ["Depending upon the known data and what is to be determined" `sC` "a choice should be made as to which four of the following five equations" +:+
  "should be applied between the two points" `S.onThe` "path to obtain the most direct solution to the problem"]

horizMotionEqn1 = foldlSP_ ["From equation" +: refS lcrectVel, eS horizVel]
horizMotionEqn1Sent = foldlSP_ [sParen ("The *velocity* in the horizontal" `S.or_` symbolS lX +:+ phrase direction +:+ "is *constant*")]
horizMotionEqn2 = foldlSP_ ["From equation" +: refS lcrectPos, eS horizPos]
horizMotionEqn3 = foldlSP_ ["From equation" +: refS lcrectNoTime, eS horizVel]

vertMotionEqn1 = foldlSP_ ["From equation" +: refS lcrectVel, eS vertVel]
vertMotionEqn2 = foldlSP_ ["From equation" +: refS lcrectPos, eS vertPos]
vertMotionEqn3 = foldlSP_ ["From equation" +: refS lcrectNoTime, eS vertNoTime]

verMotionCont = foldlSP ["In the vertical" `S.or_` symbolS lY, phrase direction, "*only two*" `S.ofThe` "following three equations",
  sParen ("using" +:+ eS (sy yAccel $= neg (sy gravitationalAccel))) +:+. "can be used for solution",
  sParen ("The sign" `S.of_` symbolS lG +:+ "will change to positive if the positive" +:+ symbolS lY +:+. "axis is downward"),
  "For example, if the particle's final velocity", eS (sy yVel), "is not needed" `sC` "then the first and third of these questions",
  sParen ("for" +:+ symbolS lY) +:+ "will not be useful"]

stepFiveCont = foldlSP ["Use the equations from Step 4" `sC` "together with the known values from Step 2 to find the unknown values from Step 3." +:+.
  "We can do this systematically by going through each equation and determining how many unknowns are in that equation",
  "Any equations with one unknown can be used to solve for that unknown directly"]

motionSent :: Sentence
motionSent = "This value can be substituted" `S.inThe` "equations for" +:+ phrase constAccel +:
             "given above (ref) to yield the following"

foot, accelinftU :: UnitDefn
foot = baseUnit "foot" (cn' "foot") "length" (label "ft")
accelinftU = compoundUnit "footAcceleration" (cn' "acceleration") "acceleration" $ foot /: s_2

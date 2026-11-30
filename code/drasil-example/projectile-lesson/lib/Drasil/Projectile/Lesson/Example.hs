module Drasil.Projectile.Lesson.Example (exampleContent, horiz_velo) where

import qualified Data.Drasil.Concepts.Physics as CP (gravity)
import Data.Drasil.Quantities.Physics (acceleration, height, gravitationalAccel, time, velocity)
import Data.Drasil.Units.Physics (velU)
import Language.Drasil.ShortHands (cR, lG)
import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Sentence.Combinators as S
import Drasil.Database (mkUid)
import Data.Drasil.Units.Physics (velU)
import Language.Drasil.ShortHands (cR, lG)
import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Sentence.Combinators as S
import Drasil.Database (mkUid)

exampleContent :: [Contents]
exampleContent = [exampleContextP1, codeC1, exampleContextP2, codeC2, exampleContextP3, codeC3]

exampleContextP1, exampleContextP2, exampleContextP3 :: Contents
exampleContextP1 = foldlSP_ [S "A sack slides off the ramp" `sC` S "shown in Figure.",
    S "We can ignore the physics" `S.ofThe` S "sack sliding down the ramp and just focus on its exit", phrase velocity +:+. S "from the ramp",
    S "There is initially no vertical component" `S.of_` phrase velocity `S.andThe` S "horizontal", phrase velocity, S "is:"]
exampleContextP2 = foldlSP_ [S "The", phrase height `S.ofThe` S "ramp from the floor is"]
exampleContextP3 = foldlSP_ [S "Task: Determine the", phrase time, S "needed for the sack to strike the floor and the range",
    P cR +:+. S "where sacks begin to pile up",
    S "The", phrase acceleration, S "due to", phrase CP.gravity, P lG +:+. S "is assumed to have the following value"]

codeC1, codeC2, codeC3 :: Contents
codeC1 = unlbldCode (sy horiz_velo $= exactDbl 17)
codeC2 = unlbldCode (sy height $= exactDbl 6)
codeC3 = unlbldCode (sy gravitationalAccel $= dbl 9.81)

horiz_velo :: DefinedQuantityDict
horiz_velo = quant (mkUid "horiz_velo") (cn "horizontal motion")
  (S "the result of the tendency of any object in motion to remain in motion at constant velocity")
  (variable "horiz_velo") Real velU

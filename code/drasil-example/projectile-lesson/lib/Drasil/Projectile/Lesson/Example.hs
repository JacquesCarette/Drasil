module Drasil.Projectile.Lesson.Example (exampleContent, horiz_velo) where

import qualified Data.Drasil.Concepts.Physics as CP (gravity)
import Data.Drasil.Quantities.Physics (acceleration, height, gravitationalAccel, time, velocity)
import Data.Drasil.Units.Physics (velU)
import Language.Drasil.ShortHands (cR, lG)
import Language.Drasil
import Language.Drasil.Document
import qualified Language.Drasil.Sentence.Combinators as S
import Drasil.Database (mkUid)

exampleContent :: [Contents]
exampleContent = [exampleContextP1, codeC1, exampleContextP2, codeC2, exampleContextP3, codeC3]

exampleContextP1, exampleContextP2, exampleContextP3 :: Contents
exampleContextP1 = foldlSP_ ["A sack slides off the ramp" `sC` "shown in Figure.",
    "We can ignore the physics" `S.ofThe` "sack sliding down the ramp and just focus on its exit", phrase velocity +:+. "from the ramp",
    "There is initially no vertical component" `S.of_` phrase velocity `S.andThe` "horizontal", phrase velocity, "is:"]
exampleContextP2 = foldlSP_ ["The", phrase height `S.ofThe` "ramp from the floor is"]
exampleContextP3 = foldlSP_ ["Task: Determine the", phrase time, "needed for the sack to strike the floor and the range",
    symbolS cR +:+. "where sacks begin to pile up",
    "The", phrase acceleration, "due to", phrase CP.gravity, symbolS lG +:+. "is assumed to have the following value"]

codeC1, codeC2, codeC3 :: Contents
codeC1 = unlbldCode (sy horiz_velo $= exactDbl 17)
codeC2 = unlbldCode (sy height $= exactDbl 6)
codeC3 = unlbldCode (sy gravitationalAccel $= dbl 9.81)

horiz_velo :: DefinedQuantityDict
horiz_velo = quant (mkUid "horiz_velo") (cn "horizontal motion")
  "the result of the tendency of any object in motion to remain in motion at constant velocity"
  (variable "horiz_velo") Real velU

-- | Defines concepts used in the field of math.
module Data.Drasil.Concepts.Math (
    module Data.Drasil.Concepts.Math
  , module Drasil.Metadata.Concepts.Math
  ) where

-- General Drasil
import Drasil.Database (mkUid)
import Language.Drasil hiding (norm, matrix)
import qualified Language.Drasil as D
import Language.Drasil.Chunk.Concept.NamedCombinators
import Language.Drasil.Document (fromSource)
import Language.Drasil.ShortHands (lX, lY, lZ)

-- Othr Vocabulary
import Drasil.Metadata.Domains (mathematics)
import Drasil.Metadata.Concepts.Math (equation, graph, parameter, unit_)
import Data.Drasil.Citations (cartesianWiki, lineSource, pointSource)
import qualified Language.Drasil.Sentence.Combinators as S

-- | Collects all math-related concepts.
mathcon :: [ConceptChunk]
mathcon = [amplitude, angle, axis, calculation, cartesian, centre, change, component,
  constraint, direction, equation, euclidSpace, graph, laplaceTransform, law, line, matrix,
  norm, normal, number, origin, parameter, perp, positive, negative,
  point, probability, rOfChng, rate, rightHand, shape, unit_, vector,
  xAxis, xCoord, xComp, xDir, yAxis, yCoord, yComp, yDir, zAxis, zCoord, zComp, zDir, iAngle]

-- | Collects all math-related common ideas (like a concept, but with no definition).
mathcon' :: [CI]
mathcon' = [de, leftSide, ode, pde, rightSide]

-- * Mathematical Concepts

amplitude, angle, axis, calculation, cartesian, centre, change, component, constraint,
  direction, euclidSpace, laplaceTransform, law, line, matrix, norm, normal,
  number, origin, perp, positive, negative, point, probability,
  rOfChng, rate, rightHand, shape, surface, vector, xAxis, xCoord, xComp, xDir,
  yAxis, yCoord,  yComp, yDir, zAxis, zCoord, zComp, zDir, iAngle :: ConceptChunk

amplitude   = cncpt''' (mkUid "amplitude")   (nounPhraseSP "amplitude")  "The peak deviation of a function from zero"
angle       = cncpt''' (mkUid "angle")       (cn' "angle")               "the amount of rotation needed to bring one line or plane into coincidence with another"
axis        = cncpt''' (mkUid "axis")        (cn' "axis")                "a fixed reference line for the measurement of coordinates"
calculation = cncpt''' (mkUid "calculation") (cn' "calculation")         "a mathematical determination of the size or number of something"
cartesian   = cncpt''' (mkUid "cartesian") (pn' "Cartesian coordinate system") $ D.S "a coordinate system that specifies each point uniquely in a plane by a set" `S.of_`
                                                                  D.S "numerical coordinates, which are the signed distances to the point from" +:+
                                                                  D.S "two fixed perpendicular oriented lines, measured in the same unit of length" +:+
                                                                  fromSource cartesianWiki
centre       = cncpt''' (mkUid "centre")        (cn' "centre")           "the middle point of an object"
change       = cncpt''' (mkUid "change")        (cn' "change")           "Difference between relative start and end states of an object"
component    = cncpt''' (mkUid "mathComponent") (nounPhrase "component" "components") ("The scalar quantity defining the contribution " <>
                                                                        "of a vector in one of the coordinate directions")
constraint   = cncpt''' (mkUid "mathConstraint") (cn' "constraint")      "A condition that the solution must satisfy"
direction    = cncpt''' (mkUid "direction")      (cn' "direction")       "'which way' a vector points, extending from the tail to the tip"
euclidSpace  = cncpt''' (mkUid "euclidSpace")    (cn' "Euclidean")       ("Denoting the system of geometry corresponding to the geometry of ordinary" <>
                                                                         "experience")
laplaceTransform = cncpt''' (mkUid "laplaceTransform") (cn' "laplace transform") ("An integral transform that converts a function of a real variable t "
                                                                         <> "(often time) to a function of a complex variable s (complex frequency)")
law          = cncpt''' (mkUid "law") (cn' "law")                        "a generalization based on a fact or event perceived to be recurrent"
line         = cncpt''' (mkUid "line")          (pn' "line")                       $ D.S "An interval between two points" +:+ fromSource lineSource
matrix       = cncpt''' (mkUid "matrix") (cnICES "matrix")               ("A rectangular array of quantities or expressions in rows and columns that" <>
                                                                         "is treated as a single entity and manipulated according to particular rules")
norm         = cncpt''' (mkUid "norm")         (cn' "norm")              "the positive length or size of a vector"
normal       = cncpt''' (mkUid "normal")       (cn' "normal" )           "an object that is perpendicular to a given object"
number       = cncpt''' (mkUid "number")       (cn' "number")            "a mathematical object used to count, measure, and label"
origin       = cncpt''' (mkUid "origin")       (cn' "origin")            "a fixed point of reference for the geometry of the surrounding space"
perp         = cncpt''' (mkUid "perp")         (cn' "perpendicular")     "At right angles"
positive     = cncpt''' (mkUid "positive")     (cn' "positive")          "greater than zero"
negative     = cncpt''' (mkUid "negative")     (cn' "negative")          "less than zero"
point        = cncpt''' (mkUid "point")     (pn' "point")                   $ D.S "An exact location, it has no size, only position" +:+
                                                                  fromSource pointSource
probability  = cncpt''' (mkUid "probability")  (cnIES "probability")     "The likelihood of an event to occur"
rate         = cncpt''' (mkUid "rate")         (cn' "rate")              "Ratio that compares two quantities having different units of measure"
rightHand    = cncpt''' (mkUid "rightHand")    (cn' "right-handed coordinate system") "A coordinate system where the positive z-axis comes out of the screen"
shape        = cncpt''' (mkUid "shape")        (cn' "shape")             "The outline of an area or figure"
surface      = cncpt''' (mkUid "surface")      (cn' "surface")           "The outer or topmost boundary of an object"
vector       = cncpt''' (mkUid "vector")       (cn' "vector")            "Object with magnitude and direction"

xAxis = cncpt''' (mkUid "xAxis") (nounPhraseSent $ npP lX .-. npS "-axis")   "the primary axis of a system of coordinates"
yAxis = cncpt''' (mkUid "yAxis") (nounPhraseSent $ npP lY .-. npS "-axis")   "the secondary axis of a system of coordinates"
zAxis = cncpt''' (mkUid "zAxis") (nounPhraseSent $ npP lZ .-. npS "-axis")   "the tertiary axis of a system of coordinates"

xCoord = cncpt''' (mkUid "xCoord") (nounPhraseSent $ npP lX .-. npS "-coordinate") "the location of the point on the x-axis"
yCoord = cncpt''' (mkUid "yCoord") (nounPhraseSent $ npP lY .-. npS "-coordinate") "the location of the point on the y-axis"
zCoord = cncpt''' (mkUid "zCoord") (nounPhraseSent $ npP lZ .-. npS "-coordinate") "the location of the point on the z-axis"

xComp = cncpt''' (mkUid "xComp") (nounPhraseSent $ npP lX .-. npS "-component") "the component of a vector in the x-direction"
yComp = cncpt''' (mkUid "yComp") (nounPhraseSent $ npP lY .-. npS "-component") "the component of a vector in the y-direction"
zComp = cncpt''' (mkUid "zComp") (nounPhraseSent $ npP lZ .-. npS "-component") "the component of a vector in the z-direction"

xDir = cncpt''' (mkUid "xDir") (nounPhraseSent $ npP lX .-. npS "-direction") "the direction aligned with the x-axis"
yDir = cncpt''' (mkUid "yDir") (nounPhraseSent $ npP lY .-. npS "-direction") "the direction aligned with the y-axis"
zDir = cncpt''' (mkUid "zDir") (nounPhraseSent $ npP lZ .-. npS "-direction") "the direction aligned with the z-axis"
iAngle = cncpt''' (mkUid "iAngle") (cn "initial angle")                   "The initial angle where the body is being displaced"

de, leftSide, ode, pde, rightSide :: CI
--FIXME: use nounphrase instead of cn'
de  = commonIdea (mkUid "de")  (cn' "differential equation")          "DE"  [mathematics]
ode = commonIdea (mkUid "ode") (cn' "ordinary differential equation") "ODE" [mathematics]
pde = commonIdea (mkUid "pde") (cn' "partial differential equation")  "PDE" [mathematics]

leftSide  = commonIdea (mkUid "leftSide")  (nounPhrase "left-hand side"  "left-hand sides" ) "LHS" [mathematics]
rightSide = commonIdea (mkUid "rightSide") (nounPhrase "right-hand side" "right-hand sides") "RHS" [mathematics]

--FIXME: COMBINATION HACK (all below)
-- do we really need fterms here? Would combineNINI work?
rOfChng = cncpt''' (mkUid "rOfChng")       (rate `of_` change) "ratio between a change in one variable relative to a corresponding change in another"

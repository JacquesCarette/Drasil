-- | Defines concepts used in computing.
module Data.Drasil.Concepts.Computation
  ( module Data.Drasil.Concepts.Computation
  , module Drasil.Metadata.Concepts.Computation
  ) where

import Language.Drasil (cn', commonIdea,
  ConceptChunk, CI, IdeaDict, idea', cncpt''')
import Language.Drasil.Chunk.Concept.NamedCombinators

import Data.Drasil.Concepts.Documentation (datum, input_, literacy, output_,
  quantity, type_, value, variable)
import Data.Drasil.Concepts.Math (parameter)
import Drasil.Metadata.Concepts.Computation (algorithm, defaultOSs)
import Drasil.Metadata.Domains (compScience)

absTolerance, relTolerance:: ConceptChunk
absTolerance = cncpt''' "absTolerance" (cn' "Absolute tolerance")
  "a fixed number that is used to make direct comparisons"
relTolerance = cncpt''' "relTolerance" (cn' "Relative tolerance")
  " maximum amount of error that the user is willing to allow in the solution"

-- | Collects all computing-related named chunks (not concept-level yet).
compcon :: [IdeaDict]
compcon = [application, computer, structure, dataStruct, dataType,
  inDatum, outDatum, inParam, inVar, inValue, inQty, computerLiteracy,
  computerApp] <> defaultOSs

application, computer, structure :: IdeaDict
os :: CI
------------------------------------------------------------------------------------
--  NC      |     |      id       |       term               |  abbreviation | domain
-------------------------------------------------------------------------------------s
application = idea' "application"    (cn' "application")
computer    = idea' "computer"       (cn' "computer")
structure   = idea' "structure"      (cn' "structure")
os          = commonIdea "os"        (cn' "operating system")    "OS"   [compScience]

dataStruct, dataType, inDatum, outDatum, inParam, inVar, inValue, inQty,
  computerLiteracy, computerApp :: IdeaDict

dataStruct       = compoundNCPSPP datum structure
dataType         = compoundNCPSPP datum type_
inDatum          = compoundNC input_ datum
outDatum         = compoundNC output_ datum
inParam          = compoundNC input_ parameter
inVar            = compoundNC input_ variable
inValue          = compoundNC input_ value
inQty            = compoundNC input_ quantity
computerLiteracy = compoundNC computer literacy
computerApp      = compoundNC computer application

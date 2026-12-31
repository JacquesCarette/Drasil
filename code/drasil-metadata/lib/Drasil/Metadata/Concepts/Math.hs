module Drasil.Metadata.Concepts.Math (equation, graph, parameter, unit_) where

import Language.Drasil (cn', ConceptChunk, cncpt''')

equation, graph, parameter, unit_ :: ConceptChunk
equation     = cncpt''' "equation"  (cn' "equation")
  "A statement that the values of two mathematical expressions are equal "
graph        = cncpt''' "graph"     (cn' "graph")
  "A diagram showing the relation between variable quantities"
parameter    = cncpt''' "parameter" (cn' "parameter")
  "a quantity whose value is selected depending on particular circumstances"
unit_        = cncpt''' "unit"      (cn' "unit") "Identity element"

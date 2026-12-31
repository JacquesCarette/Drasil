-- | Defines concepts used in computing, to be used internally.
module Drasil.Metadata.Concepts.Computation (algorithm, defaultOSs, linux,
  macOS, windows) where

import Language.Drasil (cn, cn', ConceptChunk, cncpt''', IdeaDict, idea')

algorithm :: ConceptChunk
algorithm = cncpt''' "algorithm" (cn' "algorithm")
  "a series of steps to be followed in calculations and problem-solving operations"

-- * Operating Systems

linux, macOS, windows :: IdeaDict
linux   = idea' "linux"   (cn "Linux")
macOS   = idea' "macOS"   (cn "macOS")
windows = idea' "windows" (cn "Windows")

-- | The operating systems that Drasil's generated software targets by default,
-- listed alphabetically.
defaultOSs :: [IdeaDict]
defaultOSs = [linux, macOS, windows]

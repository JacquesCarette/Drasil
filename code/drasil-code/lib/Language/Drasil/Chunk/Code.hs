-- | Defines chunk types for use in code generation.
module Language.Drasil.Chunk.Code (
  ccObjVar
) where

import Control.Lens ((^.))

import Language.Drasil

import Drasil.Code.CodeVar (CodeIdea(..), CodeVarChunk(..))

-- | Combine an Object-type 'CodeChunk' with another 'CodeChunk' to create a new
-- 'CodeChunk' which represents a field of the first. ex. @ccObjVar obj f = obj.f@.
ccObjVar :: CodeVarChunk -> CodeVarChunk -> CodeVarChunk
ccObjVar c1 c2 = checkObj (c1 ^. typ)
  where checkObj (Actor _) = CodeVC (codeChunk c2) (Just $ codeChunk c1)
        checkObj _ = error "First CodeChunk passed to ccObjVar must have Actor space"

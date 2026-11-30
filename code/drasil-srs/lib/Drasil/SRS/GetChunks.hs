-- | Utilities to get grab certain chunks (from 'Expr', 'Sentence', etc) by
-- 'UID' and dereference the chunk it refers to.
module Drasil.SRS.GetChunks (
  resolveAllVars, vars, findAllConcInstsUnder
) where

import qualified Data.Set as Set

import Language.Drasil
import Language.Drasil.Development (sdep)
import Language.Drasil.Document (ConceptInstance)
import Language.Drasil.ModelExpr.Development (meDep)
import Drasil.Database (ChunkDB, UID, findAll, findOrErr)

-- | Extract and resolve all referenced 'DefinedQuantityDict's in a 'ModelExpr'.
vars :: ModelExpr -> ChunkDB -> [DefinedQuantityDict]
vars e m = (`findOrErr` m) <$> meDep e

-- | Extract and resolve all referenced 'DefinedQuantityDict's in a 'Sentence'.
vars' :: Sentence -> ChunkDB -> [DefinedQuantityDict]
vars' a m = (`findOrErr` m) <$> Set.toList (sdep a)

-- | Extract and resolve all references to 'DefinedQuantityDict's in a list of
-- 'Sentence's and a list of 'ModelExpr's.
resolveAllVars :: [Sentence] -> [ModelExpr] -> ChunkDB -> [DefinedQuantityDict]
resolveAllVars s e c = concatMap (`vars'` c) s <> concatMap (`vars` c) e

-- | Find all 'ConceptInstance's whose domain is the given one, or is nested
-- (through parent domains, which are always 'ConceptChunk's) under it.
findAllConcInstsUnder :: UID -> ChunkDB -> [ConceptInstance]
findAllConcInstsUnder dom db = filter (isUnder . sDom . cdom) $ findAll db
  where
    isUnder :: UID -> Bool
    isUnder curr
      | curr == dom = True
      -- Check parent domain: MUST be a ConceptChunk as per current design.
      | otherwise = case cdom (findOrErr curr db :: ConceptChunk) of
          [] -> False
          ds -> isUnder (sDom ds)

-- | Defines functions for resolving UIDs to Symbolm and for 'looking up' a chunk's Symbol
module Language.Drasil.Resolve
  (toSymbol, lookupC, dqdsFromME, dqdsFromSent, resolveAllVars, findAllConcInstsUnder)
  where

import qualified Data.Set as Set

import Drasil.Database (ChunkDB, UID, UIDRef, findOrErr, findAll, raw, unhideOrErr)

import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict)
import Language.Drasil.Chunk.Concept.Core (ConceptChunk, cdom)
import Language.Drasil.Document.ConceptInstance (ConceptInstance)
import Language.Drasil.ModelExpr.Extract (meDep)
import Language.Drasil.ModelExpr.Lang (ModelExpr)
import Language.Drasil.Nugget.Stages (Stage(..))
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Nugget.Symbol.Constructors (codeSymb, eqSymb)
import Language.Drasil.Sentence (Sentence, sdep)

-- | Resolves every UID in a structure to its symbol at the given stage.
toSymbol :: Functor f => ChunkDB -> Stage -> f UID -> f Symbol
toSymbol c s = fmap (lookupC c s)

-- | Given the stage of the symbol, looks up a character/symbol
-- inside a chunk database that matches the given 'UID'.
lookupC :: ChunkDB -> Stage -> UID -> Symbol
lookupC cdb Equational     c = eqSymb   (findOrErr c cdb :: DefinedQuantityDict)
lookupC cdb Implementation c = codeSymb (findOrErr c cdb :: DefinedQuantityDict)

dqdsFromME :: ChunkDB -> ModelExpr -> [DefinedQuantityDict]
dqdsFromME cdb me = (`findOrErr` cdb) <$> meDep me

dqdsFromSent :: ChunkDB -> Sentence -> [DefinedQuantityDict]
dqdsFromSent cdb s = (`findOrErr` cdb) <$> Set.toList (sdep s)

-- | Extract and resolve all references to 'DefinedQuantityDict's in a list of
-- 'Sentence's and a list of 'ModelExpr's.
resolveAllVars :: ChunkDB -> [Sentence] -> [ModelExpr] -> [DefinedQuantityDict]
resolveAllVars c s e = concatMap (dqdsFromSent c) s <> concatMap (dqdsFromME c) e

-- | Find all 'ConceptInstance's whose domain is the given one, or is nested
-- (through parent domains, which are always 'ConceptChunk's) under it.
findAllConcInstsUnder :: ChunkDB -> UID -> [ConceptInstance]
findAllConcInstsUnder db dom = filter (any isUnder . cdom) $ findAll db
  where
    isUnder :: UIDRef ConceptChunk -> Bool
    isUnder curr
      | raw curr == dom = True
      -- Check parent domain: MUST be a ConceptChunk as per current design.
      | otherwise       = any isUnder $ cdom (unhideOrErr curr db)

-- | Defines functions for resolving UIDs to Symbolm and for 'looking up' a chunk's Symbol
module Language.Drasil.Resolve (toSymbol, lookupC) where

import Drasil.Database (ChunkDB, UID, findOrErr)

import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict)
import Language.Drasil.Nugget.Stages (Stage(..))
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Nugget.Symbol.Constructors (codeSymb, eqSymb)

-- | Resolves every UID in a structure to its symbol at the given stage.
toSymbol :: Functor f => ChunkDB -> Stage -> f UID -> f Symbol
toSymbol c s = fmap (lookupC c s)

-- | Given the stage of the symbol, looks up a character/symbol
-- inside a chunk database that matches the given 'UID'.
lookupC :: ChunkDB -> Stage -> UID -> Symbol
lookupC cdb Equational     c = eqSymb   (findOrErr c cdb :: DefinedQuantityDict)
lookupC cdb Implementation c = codeSymb (findOrErr c cdb :: DefinedQuantityDict)

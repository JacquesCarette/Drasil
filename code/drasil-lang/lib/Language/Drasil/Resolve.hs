-- | Defines functions for resolving UIDs to other types
module Language.Drasil.Resolve (toSymbol) where

import Drasil.Database (ChunkDB, UID)

import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Printing.ExprCommon (lookupC)

-- | Resolves every UID in a structure to its symbol at the given stage.
toSymbol :: Functor f => Stage -> ChunkDB -> f UID -> f Symbol
toSymbol s c = fmap (lookupC s c)


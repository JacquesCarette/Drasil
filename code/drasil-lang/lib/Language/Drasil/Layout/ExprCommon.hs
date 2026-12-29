-- | Layout helpers.
module Language.Drasil.Layout.ExprCommon (
  -- * Symbol and Term Resolution
  lookupC, lookupC'
) where

import Control.Lens ((^.))

import Drasil.Database (UID, ChunkDB, findOrErr)

import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict)
import Language.Drasil.Nugget.Stages (Stage(..))
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Nugget.Symbol.Constructors (codeSymb, eqSymb)

import Language.Drasil.Layout.Options (LayoutOptions, stg)

-- * Lookup/Term Resolution Functions

-- | Given the stage of the symbol, looks up a character/symbol
-- inside a chunk database that matches the given 'UID'.
lookupC :: ChunkDB -> Stage -> UID -> Symbol
lookupC cdb Equational     c = eqSymb   (findOrErr c cdb :: DefinedQuantityDict)
lookupC cdb Implementation c = codeSymb (findOrErr c cdb :: DefinedQuantityDict)

lookupC' :: ChunkDB -> LayoutOptions -> UID -> Symbol
lookupC' cdb pinfo = lookupC cdb (pinfo ^. stg)

-- | Printing helpers.
module Language.Drasil.Printing.ExprCommon (
  -- * Symbol and Term Resolution
  lookupC, lookupC'
) where

import Control.Lens ((^.))

import Drasil.Database (UID, ChunkDB, findOrErr)

import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict)
import Language.Drasil.Nugget.Stages (Stage(..))
import Language.Drasil.Nugget.Symbol (Symbol)
import Language.Drasil.Nugget.Symbol.Constructors (codeSymb, eqSymb)

import Language.Drasil.Printing.PrintingInformation (PrintingInformation, stg, sysdb)

-- * Lookup/Term Resolution Functions

-- | Given the stage of the symbol, looks up a character/symbol
-- inside a chunk database that matches the given 'UID'.
lookupC :: Stage -> ChunkDB -> UID -> Symbol
lookupC Equational     sm c = eqSymb   (findOrErr c sm :: DefinedQuantityDict)
lookupC Implementation sm c = codeSymb (findOrErr c sm :: DefinedQuantityDict)

lookupC' :: PrintingInformation -> UID -> Symbol
lookupC' pinfo = lookupC (pinfo ^. stg) (pinfo ^. sysdb)

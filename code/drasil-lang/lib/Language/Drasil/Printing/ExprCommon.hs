{-# OPTIONS_GHC -Wno-redundant-constraints #-}
-- | Printing helpers.
module Language.Drasil.Printing.ExprCommon (
  -- * Builders
  parens,
  -- * Symbol and Term Resolution
  lookupC, lookupC', lookupSymb
) where

import Control.Lens ((^.))

import Drasil.Database (UID, ChunkDB, findOrErr, UIDRef, IsChunk, raw)

import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict)
import Language.Drasil.Nugget.Stages (Stage(..))
import Language.Drasil.Nugget.Symbol (Symbol, HasSymbol)
import Language.Drasil.Nugget.Symbol.Constructors (codeSymb, eqSymb)

import qualified Drasil.Document.Layout.Internal as P
import Language.Drasil.Printing.PrintingInformation (PrintingInformation, stg, sysdb)

-- * Builders

-- | Surround an expression with parentheses.
parens :: P.Expr -> P.Expr
parens = P.Fenced P.Paren P.Paren

-- * Lookup/Term Resolution Functions

-- | Given the stage of the symbol, looks up a character/symbol
-- inside a chunk database that matches the given 'UID'.
lookupC :: Stage -> ChunkDB -> UID -> Symbol
lookupC Equational     sm c = eqSymb   (findOrErr c sm :: DefinedQuantityDict)
lookupC Implementation sm c = codeSymb (findOrErr c sm :: DefinedQuantityDict)

lookupC' :: PrintingInformation -> UID -> Symbol
lookupC' pinfo = lookupC (pinfo ^. stg) (pinfo ^. sysdb)

-- | Look up a symbol given a chunk database and a 'UID' associated with the
-- symbol. Hack: Always uses 'DefinedQuantityDict' as the chunk type to look up,
-- despite that not being the _actual type_ of the chunk being looked up.
--
-- Note: It is because of this function that that the
-- `-Wno-redundant-constraints` OPTIONS_GHC pragma is at the top of the file.
-- This is because we technically don't use `t` at all in the output expression.
-- It can technically be anything!
lookupSymb :: (IsChunk t, HasSymbol t Stage) => PrintingInformation -> UIDRef t -> Symbol
lookupSymb pinfo u = sytyF (pinfo ^. stg) (findOrErr (raw u) (pinfo ^. sysdb) :: DefinedQuantityDict)
  where sytyF Equational = eqSymb
        sytyF Implementation = codeSymb

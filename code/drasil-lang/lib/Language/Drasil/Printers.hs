module Language.Drasil.Printers (
  -- * Document
    makeDocument, makeProject
  -- * Printing Information and Options
  , LayoutOptions, piSys, notation, Notation(..), stg, bibURLStyle, BibURLStyle(..)
  -- * Basic layout
  , symbol, symbol', literal, expr, spec
  -- * Lower level layout routines that are generically useful
  , renderRealInt, unitLayout, unitLayoutDash
) where

import Control.Lens ((^.))

import Language.Drasil.Nugget.Notation (Notation(..))
import Language.Drasil.Layout.Document (makeDocument, makeProject)
import Language.Drasil.Layout.Expr (expr, renderRealInt)
import qualified Language.Drasil.Layout.Hacky as Hack
import Language.Drasil.Layout.Literal (literal)
import Language.Drasil.Layout.Options (LayoutOptions, piSys, notation, stg,
  bibURLStyle, BibURLStyle(..))
import qualified Language.Drasil.Layout.Sentence as LS
import Language.Drasil.Layout.Symbol (symbol, symbol')
import Language.Drasil.Layout.Units (unitLayoutDash, unitLayout)
import Language.Drasil.Sentence (Sentence)

import qualified Drasil.Document.Layout.Internal as P

-- Define this 'abbreviation' here for the sake of the external interface
spec :: Hack.LayoutOptions -> Sentence -> P.Spec
spec lo = LS.spec (lo ^. Hack.sysdb) (Hack.lo lo)


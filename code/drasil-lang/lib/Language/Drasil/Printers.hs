module Language.Drasil.Printers (
  -- * Document
    makeDocument, makeProject
  -- * Printing Information and Options
  , LayoutOptions, piSys, notation, Notation(..), stg, bibURLStyle, BibURLStyle(..)
  -- * Translators
  , symbol, symbol', literal, expr, spec
  -- * Lower level translators that are generically useful
  , renderRealInt
) where

import Control.Lens ((^.))

import Language.Drasil.Nugget.Notation (Notation(..))
import Language.Drasil.Layout.Document (makeDocument, makeProject)
import Language.Drasil.Layout.Expr (expr, renderRealInt)
import Language.Drasil.Layout.Literal (literal)
import qualified Language.Drasil.Layout.Hacky as Hack
import qualified Language.Drasil.Layout.Sentence as LS
import Language.Drasil.Layout.Symbol (symbol, symbol')
import Language.Drasil.Layout.Options (LayoutOptions, piSys, notation, stg,
  bibURLStyle, BibURLStyle(..))
import Language.Drasil.Sentence (Sentence)

import qualified Drasil.Document.Layout.Internal as P

-- Define this 'abbreviation' here for the sake of the external interface
spec :: Hack.LayoutOptions -> Sentence -> P.Spec
spec lo = LS.spec (lo ^. Hack.sysdb) (Hack.lo lo)


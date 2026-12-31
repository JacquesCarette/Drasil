-- | Contains functions for generating code comments that describe a chunk.
module Language.Drasil.Code.Imperative.Comments (
  renderTermAndUnit
) where

import Control.Lens ((^.))
import Control.Monad.State (get)
import Text.PrettyPrint.HughesPJ ((<+>), parens, render)

import Drasil.Code.CodeVar (CodeIdea(..), qc)
import Language.Drasil (phrase, MayHaveUnit(..), HasUnitSymbol(..))
import Language.Drasil.Code.Imperative.DrasilState (GenState, DrasilState(..))
import Drasil.Code.Printers.Plain (oneLineSentenceDoc, oneLineUnitDoc)

-- | For a named quantity, render its name and associated unit (when it exists)
-- in plaintext in the form: <term> (<unit>)
renderTermAndUnit :: (CodeIdea c) => c -> GenState String
renderTermAndUnit l = do
  g <- get
  let quant = codeChunk l ^. qc
      tm = oneLineSentenceDoc (printfo g) $ phrase quant
      unit = parens . oneLineUnitDoc . usymb <$> getUnit quant
  pure $ render $ maybe tm (tm <+>) unit

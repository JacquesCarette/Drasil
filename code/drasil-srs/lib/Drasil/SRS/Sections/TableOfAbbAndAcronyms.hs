-- | Standard code to make a table of abbreviations and acronyms.
module Drasil.SRS.Sections.TableOfAbbAndAcronyms
  (tableAbbAccGen, tableAbbAccRef) where

-- Generic Haskell
import Control.Lens ((^.))
import Data.List (sortOn)
import Data.String (fromString)

-- Generic Drasil
import Language.Drasil
import Language.Drasil.Document
import Language.Drasil.Development (toSent)
import Drasil.Database (HasUID(..))
import Data.List.Extras (mkTable)

-- Vocabulary
import Drasil.Metadata.Documentation (abbreviation, fullForm, abbAcc)

-- other docLang
import Drasil.SRS.Sections.ReferenceMaterial (emptySectSentPlu)

-- | Create a table of abbreviations from the given @(abbreviation, term)@ pairs.
-- If the list is empty, it will return a paragraph saying there are no
-- abbreviations or acronyms. It is assumed that the provided pairs are unique.
tableAbbAccGen :: [(String, NP)] -> LabelledContent
tableAbbAccGen [] = mkRawLC (Para [emptySectSentPlu [abbAcc]]) tableAbbAccRef
tableAbbAccGen ls = let rows = sortOn fst ls in
  mkRawLC (Table
  (titleize <$> [abbreviation, fullForm]) (mkTable
    [fromString . fst,
     toSent . titleizeNP . snd]
  rows)
  (titleize' abbAcc) True) tableAbbAccRef

-- | Table of abbreviations and acronyms reference.
tableAbbAccRef :: Reference
tableAbbAccRef = makeTabRef' $ abbAcc ^. uid

-- | Developing the expression language in Drasil. Re-export many things to
-- simplify external use.
module Language.Drasil.Development (
  -- * Development.Sentence
  toSent
  -- * NounPhrase
  , NounPhrase(phraseNP, pluralNP)
  -- * NounPhrase.Core
  , NPStruct
  -- Sentence.Extract
  , sdep, ideaDeps, lnames
) where

import Language.Drasil.Development.Sentence (toSent)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NounPhrase(..), NPStruct)
import Language.Drasil.Sentence (sdep, ideaDeps, lnames)

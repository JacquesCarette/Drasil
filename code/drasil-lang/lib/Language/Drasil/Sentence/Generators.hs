-- | Functions that create sentences from other data
module Language.Drasil.Sentence.Generators (
  fterms, getTandS
) where

import Control.Lens ((^.))

import Language.Drasil.Chunk.NamedIdea (NamedIdea(..))
import Language.Drasil.Classes (Quantity)
import Language.Drasil.Development.Sentence (phrase)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Sentence (Sentence,(+:+), ch)

-- | Apply a binary function to the terms of two named ideas, instead of to the named
-- ideas themselves. Ex. @fterms compoundPhrase t1 t2@ instead of
-- @compoundPhrase (t1 ^. term) (t2 ^. term)@.
fterms :: (NamedIdea c, NamedIdea d) => (NP -> NP -> t) -> c -> d -> t
fterms f a b = f (a ^. term) (b ^. term)

-- | Used when you want to say a term followed by its symbol. ex. "...using the Force F in...".
getTandS :: (Quantity a) => a -> Sentence
getTandS a = phrase a +:+ ch a

{-# Language TemplateHaskell #-}
-- | Define concept-related chunks. A concept is usually something that has
-- a term, definition, and comes from some domain of knowledge.
module Language.Drasil.Chunk.Concept.Core(
  -- * Classes
  ConceptDomain(cdom),
  -- * Concept-related Datatypes
  ConceptChunk(ConDict)
) where

import Control.Lens (makeLenses, (^.))
import qualified Data.Set as S (unions)

import Drasil.Database (UID, UIDRef, HasUID(..), HasChunkRefs(..))

import Language.Drasil.Chunk.NamedIdea (NamedIdea(term), Idea(getA))
import Language.Drasil.Classes (Definition(defn))
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Sentence (Sentence)

-- | Some concepts have a parent 'ConceptChunk'.
class ConceptDomain c where
  -- | Provides Getter for the optional parent concept.
  cdom :: c -> Maybe (UIDRef ConceptChunk)

-- | The 'ConceptChunk' datatype records a concept that contains a unique id ('UID'),
-- a term ('NP'), a definition ('Sentence'), an optional abbreviation ('Maybe String'),
-- and an associated domain of knowledge (['UID']).
--
-- Ex. The concept of "Accuracy" may be defined as the quality or state of being correct or precise.
data ConceptChunk = ConDict { _uu :: UID -- ^ The 'UID' of the concept.
                            , _np :: NP -- ^ The term for the concept.
                            , mabbr :: Maybe String -- ^ The optional abbreviation for the concept.
                            , _defn' :: Sentence -- ^ The definition of the concept.
                            , cdom' :: Maybe (UIDRef ConceptChunk) -- ^ Domain of the concept.
                            }
makeLenses ''ConceptChunk

-- | Equal if 'UID's are equal.
instance Eq            ConceptChunk where c1 == c2 = (c1 ^. uid) == (c2 ^. uid)
-- | Finds 'UID' of the 'ConceptChunk'.
instance HasUID        ConceptChunk where uid = uu
-- | Finds term ('NP') of the 'ConceptChunk'.
instance NamedIdea     ConceptChunk where term = np
-- | Finds the abbreviation of the 'ConceptChunk'.
instance Idea          ConceptChunk where getA = mabbr
-- | Finds definition of a 'ConceptChunk'.
instance Definition    ConceptChunk where defn = defn'
-- | Finds the domain of 'UID's of a 'ConceptChunk'.
instance ConceptDomain ConceptChunk where cdom = cdom'
-- | Finds the chunks referenced by a 'ConceptChunk': those in its term and
-- definition, and its domains.
instance HasChunkRefs  ConceptChunk where
  chunkRefs (ConDict _ _ _ defSent dom) =
    S.unions [chunkRefs defSent, chunkRefs dom]

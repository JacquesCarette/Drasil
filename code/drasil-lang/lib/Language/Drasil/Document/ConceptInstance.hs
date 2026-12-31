{-# Language TemplateHaskell #-}
module Language.Drasil.Document.ConceptInstance (
  ConceptInstance,
  cic,
  conceptType
) where

import Control.Lens (makeLenses, (^.), view)
import Data.Maybe (fromJust) -- normally an anti-pattern, but we want the error here
import qualified Data.Set as Set
import Data.String (fromString)

import Drasil.Database (UID, HasUID(..), HasChunkRefs(..), hide, nsUid, mkUid)

import Language.Drasil.Chunk.Concept.Core (ConceptChunk, ConceptDomain(cdom))
import Language.Drasil.Document.ShortName (HasShortName(..), ShortName, shortname')
import Language.Drasil.Chunk.NamedIdea (NamedIdea(term), Idea(getA))
import Language.Drasil.Classes (Definition(defn))
import Language.Drasil.Document.Labels ((+::+), name, raw,
  LblType(..), Referable(..), HasRefAddress(..))
import Language.Drasil.Sentence (Sentence)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP, pn)

-- | Contains a term, a definition, a reference address, a 'ShortName', and the
-- 'ConceptChunk' that is its domain.
-- It is a concept that can be referred to, or rather, a instance of where a concept is applied.
-- Often used in Goal Statements, Assumptions, Requirements, etc.
--
-- Ex. Something like the assumption that gravity is 9.81 m/s. When we write our equations,
-- we can then link this assumption so that we do not have to explicitly define
-- that assumption when needed to verify our work.
data ConceptInstance = ConInst { _ciuid :: UID
                               , _citerm :: NP
                               , _cidefn :: Sentence
                               , ra :: String
                               , shnm :: ShortName
                               , _conceptType :: ConceptChunk
                               }
makeLenses ''ConceptInstance

instance HasChunkRefs ConceptInstance where
  chunkRefs (ConInst _ _ df _ s d) = mconcat [chunkRefs df, chunkRefs s, d']
    where d' = Set.singleton (d ^. uid)

-- | Equal if 'UID's are equal.
instance Eq            ConceptInstance where c1 == c2 = (c1 ^. uid) == (c2 ^. uid)
-- | Finds the 'UID' of the 'ConceptInstance'.
instance HasUID        ConceptInstance where uid = ciuid
-- | Finds the term ('NP') of the 'ConceptInstance'.
instance NamedIdea     ConceptInstance where term = citerm
-- | Finds the definition of the 'ConceptInstance'.
instance Definition    ConceptInstance where defn = cidefn
-- | The domain of a 'ConceptInstance' is its concept type.
instance ConceptDomain ConceptInstance where cdom = Just . hide . view conceptType
-- | Finds the 'ShortName' contained in a 'ConceptInstance'.
instance HasShortName  ConceptInstance where shortname = shnm
-- | Finds the reference address contained in a 'ConceptInstance'.
instance HasRefAddress ConceptInstance where
  getRefAdd l = RP (raw (fromJust $ getA (l ^. conceptType)) +::+ raw ":" +::+ name) (ra l)
-- | Finds the reference information contained in a 'ConceptInstance'.
instance Referable     ConceptInstance where
  refAdd      = ra        -- Finds the reference address contained in a ConceptInstance.
  renderRef   = getRefAdd -- Finds the reference address but in a diferent form.

-- | Constructor for a 'ConceptInstance'. Takes in the Reference Address
-- ('String'), a definition ('Sentence'), a short name ('String'), and a domain
-- (for explicit tagging).
cic :: String -> Sentence -> String -> ConceptChunk -> ConceptInstance
cic u d sn = ConInst (nsUid "instance" $ mkUid u) (pn sn) d u (shortname' (fromString sn))

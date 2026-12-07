{-# Language TemplateHaskell #-}
-- | Contains the common idea type and respective constructors.
-- SHOULD BE DEPRECATED. Some of the uses (for program name) should have
-- its own chunk type. Others need examined.
module Language.Drasil.Chunk.CommonIdea (
  -- * Common Idea datatype
  CI,
  -- * Constructors
  commonIdea,
  -- * Functions
  prependAbrv
) where

import Control.Lens (makeLenses, (^.), view)
import qualified Data.Set as S (unions, fromList)

import Drasil.Database (UID, HasUID(uid), HasChunkRefs(..))

import Language.Drasil.Chunk.NamedIdea (IdeaDict, idea')
import Language.Drasil.Classes (NamedIdea(term), Idea(getA),
 CommonIdea(abrv))
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)

-- | The common idea (with 'NounPhrase') data type. It must have a 'UID',
-- 'NounPhrase' for its term, an abbreviation ('String'), and a domain (['UID']).
-- It is similar to 'IdeaDict' and 'IdeaDict' in the sense that these are for things worth naming,
-- but this type also carries an abbreviation and related domains of knowledge.
--
-- Ex. The term "Operating System" has the abbreviation "OS" and comes from the domain of computer science.
--
-- The nested 'IdeaDict' is internal to this module. 'commonIdea' builds it, and
-- the 'CI' takes its 'UID' and term from it. Do not export the nested field or
-- add a constructor that takes the nested chunk.
data CI = CI { _nc' :: IdeaDict, _ab :: String, cdom' :: [UID]}
makeLenses ''CI

-- | Finds 'UID' of the 'IdeaDict' used to make the 'CI'.
instance HasUID        CI where uid  = nc' . uid
-- | Finds term ('NP') of the 'IdeaDict' used to make the 'CI'.
instance NamedIdea     CI where term = nc' . term
-- | Finds the idea of a 'CI' (abbreviation).
instance Idea          CI where getA = Just . view ab
-- | Finds the idea of a 'CI' (abbreviation).
instance CommonIdea    CI where abrv = view ab
-- | Finds the chunks referenced by a 'CI': those in its 'IdeaDict' and its
-- domains.
instance HasChunkRefs  CI where
  chunkRefs ci = S.unions [chunkRefs (ci ^. nc'), S.fromList (cdom' ci)]

-- | The commonIdea smart constructor requires a chunk id ('String'), a
-- term ('NP'), an abbreviation ('String'), and a
-- list of 'IdeaDict' (should be domains).
-- Note: should be polymorphic in 'IdeaDict', but currently causes issues with
-- ambiguous type variables, punting for now.
commonIdea :: UID -> NP -> String -> [IdeaDict] -> CI
commonIdea x y z = CI (idea' x y) z . fmap (^.uid)

-- | Prepends the abbreviation from a 'CommonIdea' to a 'String'.
prependAbrv :: CommonIdea c => c -> String -> String
prependAbrv c s = abrv c <> (':' : s)

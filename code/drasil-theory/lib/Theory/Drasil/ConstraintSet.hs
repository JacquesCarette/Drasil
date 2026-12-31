{-# LANGUAGE TemplateHaskell #-}
-- | Defines types used in models and theories.
module Theory.Drasil.ConstraintSet (
  -- * Type
   ConstraintSet,
   -- * Constructors
   mkConstraintSet,
) where

import Control.Lens (makeLenses, (^.))
import qualified Data.List.NonEmpty as NE

import Language.Drasil
import Drasil.Database (UID, HasUID(..), HasChunkRefs(..))

-- | 'ConstraintSet's are sets of invariants that always hold for underlying domains.
--
-- The nested 'ConceptChunk' is internal to this module. 'mkConstraintSet' builds
-- it, and the 'ConstraintSet' takes its 'UID', term, and definition from it. Do
-- not export it or add a constructor that takes one.
data ConstraintSet e = CL {
  _con  :: ConceptChunk,
  _invs :: NE.NonEmpty e
}

makeLenses ''ConstraintSet

instance HasChunkRefs e => HasChunkRefs (ConstraintSet e) where
  chunkRefs cs = mconcat
    [ chunkRefs (cs ^. con)
    , chunkRefs (cs ^. invs)
    ]
  {-# INLINABLE chunkRefs #-}

-- | Finds the 'UID' of the 'ConstraintSet'.
instance HasUID        (ConstraintSet e) where uid  = con . uid
-- | Finds the term ('NP') of the 'ConstraintSet'.
instance HasChunkRefs e => NamedIdea (ConstraintSet e) where term = con . term
-- | Finds the idea of the 'ConstraintSet'.
instance HasChunkRefs e => Idea      (ConstraintSet e) where getA = getA . (^. con)
-- | Finds the definition of the 'ConstraintSet'.
instance Definition    (ConstraintSet e) where defn = con . defn
-- | The complete 'ModelExpr' of a ConstraintSet is the logical conjunction of
--   all the underlying relations (e.g., `a $&& b $&& ... $&& z`).
instance Express e => Express (ConstraintSet e) where
  mexpress = mexpress . (^. invs)
-- | Exposes all relations and an expectation of the type of a relation (Bool)
instance RequiresChecking (ConstraintSet Expr) Expr Space where
  requiredChecks cs = (,Boolean) <$> NE.toList (cs ^. invs)

-- | Smart constructor for building 'ConstraintSet's from a 'UID', term,
-- definition, and invariants.
mkConstraintSet :: UID -> NP -> Sentence -> NE.NonEmpty e -> ConstraintSet e
mkConstraintSet u trm dfn = CL (cncpt''' u trm dfn)

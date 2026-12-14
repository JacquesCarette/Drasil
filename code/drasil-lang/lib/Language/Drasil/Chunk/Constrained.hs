{-# Language TemplateHaskell #-}
-- | Add constraints and a reasonable value to chunks that are quantities.
module Language.Drasil.Chunk.Constrained (
  -- * Constrained Chunks
  -- ** From a Concept
  ConstrConcept(..),
  cnstrw', constrained', constrainedNRV', constrainedWithRationale, cuc'') where

import Control.Lens ((^.), makeLenses, view)
import qualified Data.Set as S (unions)

import Drasil.Database (HasUID(..), HasChunkRefs(..), UID)

import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict, dqdWr, quantAU)
import Language.Drasil.Chunk.NamedIdea (NamedIdea(term), Idea(getA))
import Language.Drasil.Chunk.UnitDefn (MayHaveUnit(getUnit), UnitDefn)
import Language.Drasil.Classes (Definition(defn), Concept, Quantity,
  Constrained(constraints), HasReasVal(reasVal))
import Language.Drasil.Constraint (ConstraintE)
import Language.Drasil.ExprClasses (Express(express))
import Language.Drasil.Expr.Lang (Expr)
import Language.Drasil.Expr.Class (sy)
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Nugget.Space (Space, HasSpace(..))
import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (HasSymbol(..), Symbol)
import Language.Drasil.ReasonableValue (ReasonableValue, reasonableValue)
import Language.Drasil.Sentence (Sentence)

-- | ConstrConcepts are conceptual symbolic quantities ('DefinedQuantityDict')
-- with 'Constraint's and maybe a reasonable value.
--
-- Ex. Measuring the length of a pendulum arm could be a concept that has some reasonable value
-- (between 1 cm and 2 m) and the constraint that the length cannot be a negative value.
data ConstrConcept = ConstrConcept { _uu         :: UID
                                   , _defq       :: DefinedQuantityDict
                                   , _constr'    :: [ConstraintE]
                                   , _reasV'     :: Maybe ReasonableValue
                                   }
makeLenses ''ConstrConcept

instance HasChunkRefs ConstrConcept where
  chunkRefs (ConstrConcept _ dq cs rv) = S.unions [chunkRefs dq, chunkRefs cs, chunkRefs rv]
  {-# INLINABLE chunkRefs #-}

-- | Finds 'UID' of the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance HasUID        ConstrConcept where uid = uu
-- | Finds term ('NP') of the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance NamedIdea     ConstrConcept where term = defq . term
-- | Finds the idea contained in the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance Idea          ConstrConcept where getA = getA . view defq
-- | Finds the 'Space' of the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance HasSpace      ConstrConcept where typ = defq . typ
-- | Finds the 'Symbol' of the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance HasSymbol     ConstrConcept Stage where symbol c = symbol (c^.defq)
-- | Finds definition of the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance Definition    ConstrConcept where defn = defq . defn
-- | Finds the 'Constraint's of a 'ConstrConcept'.
instance Constrained   ConstrConcept where constraints  = constr'
-- | Finds a reasonable value for the 'ConstrConcept'.
instance HasReasVal    ConstrConcept where reasVal      = reasV'
-- | Equal if 'UID's are equal.
instance Eq            ConstrConcept where c1 == c2 = (c1 ^. uid) == (c2 ^. uid)
-- | Finds the units of the 'DefinedQuantityDict' used to make the 'ConstrConcept'.
instance MayHaveUnit   ConstrConcept where getUnit = getUnit . view defq
-- | Convert the symbol of the 'ConstrConcept' to a 'ModelExpr'.
instance Express       ConstrConcept where express = sy

-- | Creates a 'ConstrConcept' with a quantitative concept, a list of 'Constraint's and an 'Expr'.
constrained' :: (Concept c, MayHaveUnit c, Quantity c) =>
  c -> [ConstraintE] -> Expr -> ConstrConcept
constrained' q cs rv = ConstrConcept (q ^. uid) (dqdWr q) cs $ Just $ reasonableValue rv Nothing

-- | Similar to 'constrained'', but defaults 'Maybe' 'Expr' to 'Nothing'.
constrainedNRV' :: (Concept c, MayHaveUnit c, Quantity c) =>
  c -> [ConstraintE] -> ConstrConcept
constrainedNRV' q cs = ConstrConcept (q ^. uid) (dqdWr q) cs Nothing

-- | Similar to 'constrained'', but with a rationale 'Sentence' explaining the reasonable value.
constrainedWithRationale :: (Concept c, MayHaveUnit c, Quantity c) =>
  c -> [ConstraintE] -> Expr -> Sentence -> ConstrConcept
constrainedWithRationale q cs rv r = ConstrConcept (q ^. uid) (dqdWr q) cs $ Just $ reasonableValue rv (Just r)

-- | Creates a constrained unitary chunk from a 'UID', term ('NP'), description ('Sentence'),
-- 'Stage'-dependent 'Symbol', unit, 'Space', 'Constraint's, and a reasonable value ('Expr').
cuc'' :: UID -> NP -> Sentence -> (Stage -> Symbol) -> UnitDefn
            -> Space -> [ConstraintE] -> Expr -> ConstrConcept
cuc'' u trm desc sym un space cs rv =
  ConstrConcept u (quantAU u trm desc Nothing sym space (Just un)) cs $ Just $ reasonableValue rv Nothing

-- | Similar to 'cnstrw', but types must also have a 'Concept'.
cnstrw' :: (Quantity c, Concept c, Constrained c, HasReasVal c, MayHaveUnit c) => c -> ConstrConcept
cnstrw' c = ConstrConcept (c ^. uid) (dqdWr c) (c ^. constraints) (c ^. reasVal)

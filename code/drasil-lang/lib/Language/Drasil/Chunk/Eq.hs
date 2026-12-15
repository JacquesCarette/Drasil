{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{-# LANGUAGE TemplateHaskell #-}
-- | Contains chunks related to adding an expression to a quantitative concept.
module Language.Drasil.Chunk.Eq (
  -- * Types
  QDefinition,
  -- * Constructors
  fromEqn, fromEqn', fromEqnSt,
  fromEqnSt', fromEqnSt'', mkQDefSt, mkQuantDef, mkQuantDef', mkQuantDefQd,
  mkFuncDef, mkFuncDef', mkFuncDefByQ,
  -- * Synonyms
  ConstQDef, SimpleQDef, ModelQDef
) where

import Control.Lens ((^.), view, makeLenses)
import Drasil.Database (UID, HasUID(..), HasChunkRefs(..), IsChunk, mkUid, nsUid)
import qualified Data.Set as Set

import Language.Drasil.Chunk.UnitDefn (MayHaveUnit(getUnit), UnitDefn)
import Language.Drasil.Chunk.NamedIdea (NamedIdea(term), Idea(getA))
import Language.Drasil.Classes (DefiningExpr(defnExpr), Definition(defn),
  Quantity, Concept)
import Language.Drasil.ExprClasses (Express(express))
import Language.Drasil.Chunk.DefinedQuantity (DefinedQuantityDict, DefinesQuantity(defLhs),
  quant, quantNoUnit, quant', quantNoUnit', quantAU)
import Language.Drasil.Expr.Lang (Expr)
import Language.Drasil.Expr.Class (ExprC(apply, sy, ($=)), syUID)
import Language.Drasil.Expr.Literal (Literal)
import Language.Drasil.ModelExpr.Class (ModelExprC(defines))
import qualified Language.Drasil.ModelExpr.Lang as M (ModelExpr, ModelExprF(C))
import Language.Drasil.NaturalLanguage.English.NounPhrase (NP)
import Language.Drasil.Nugget.Space (Space(..), HasSpace(..))
import Language.Drasil.Nugget.Stages (Stage)
import Language.Drasil.Nugget.Symbol (HasSymbol(symbol), Symbol)
import Language.Drasil.Sentence (Sentence(EmptyS))
import Language.Drasil.WellTyped (RequiresChecking(..))

-- | A 'QDefinition' is a representation of a formula relating a 'DefinedQuantityDict'
-- with an arbitrary expression 'e' given a (possibly empty) list of input variables.
--
-- Ex:
--
-- 1. @F = ma@ (with symbol F, space Real and unit Newtons)
-- 2. @f(t) = t^2@ (with symbol f [displayed as f(t)], space Real and unit seconds^2)
--
-- A 'QDefinition' can be thought of as a 'MultiDefn' with only a single formula.
data QDefinition e = QD { _uu :: UID
                        , _qua :: DefinedQuantityDict
                        , _inputs :: [UID]
                        , _expr :: e
                        }
makeLenses ''QDefinition

instance HasChunkRefs e => HasChunkRefs (QDefinition e) where
  chunkRefs q = Set.unions
    [ chunkRefs (q ^. qua)
    , Set.fromList (q ^. inputs)
    , chunkRefs (q ^. expr)
    ]
  {-# INLINABLE chunkRefs #-}

instance HasUID          (QDefinition e) where uid = uu
instance HasChunkRefs e => NamedIdea (QDefinition e) where term = qua . term
instance HasChunkRefs e => Idea      (QDefinition e) where getA = getA . (^. qua)
instance DefinesQuantity (QDefinition e) where defLhs = qua
instance HasSpace        (QDefinition e) where typ = qua . typ
instance HasSymbol       (QDefinition e) Stage where symbol = symbol . (^. qua)
instance Definition      (QDefinition e) where defn = qua . defn
instance Eq              (QDefinition e) where a == b = a ^. uid == b ^. uid
instance MayHaveUnit     (QDefinition e) where getUnit = getUnit . view qua
instance DefiningExpr     QDefinition    where defnExpr = expr
instance (Express e, HasChunkRefs e) => Express (QDefinition e) where
  express q = f $ express $ q ^. defnExpr
    where
      f = case q ^. inputs of
        [] -> defines (sy (q ^. qua))
        is -> defines $ apply (q ^. qua) (M.C <$> is)
        -- FIXME: The fact that we have to manually use `C` here is because our
        -- UID references don't carry enough information. This feels hacky at
        -- the moment, and should eventually be fixed.

instance RequiresChecking (QDefinition Expr) Expr Space where
  -- FIXME: Here, we are type-checking QDefinitions by building it as a relation
  -- and running the relation through the type-checker. We do this because the
  -- "normal" way does not work for Functions because it leaves function input
  -- parameters left unchecked. It's probably preferred to be doing type
  -- checking at time of chunk creation rather than here, really.
  requiredChecks q = pure (apply (q ^. qua) (syUID <$> (q ^. inputs)) $= (q ^. expr), Boolean)

-- | Create a 'QDefinition' with a 'UID' (as a 'String'), term ('NP'), definition ('Sentence'), 'Symbol',
-- 'Space', unit, and defining expression.
fromEqn :: String -> NP -> Sentence -> Symbol -> Space -> UnitDefn -> e -> QDefinition e
fromEqn nm desc def symb sp un =
  QD u (quant u desc def symb sp un) []
  where u = mkUid nm

-- | Same as 'fromEqn', but has no units.
fromEqn' :: String -> NP -> Sentence -> Symbol -> Space -> e -> QDefinition e
fromEqn' nm desc def symb sp =
  QD u (quantNoUnit u desc def symb sp) []
  where u = mkUid nm

-- | Same as 'fromEqn', but symbol depends on stage.
fromEqnSt :: UID -> NP -> Sentence -> (Stage -> Symbol) ->
  Space -> UnitDefn -> e -> QDefinition e
fromEqnSt nm desc def symb sp un =
  QD nm (quant' nm desc def symb sp un) []

-- | Same as 'fromEqn', but symbol depends on stage and has no units.
fromEqnSt' :: UID -> NP -> Sentence -> (Stage -> Symbol) -> Space -> e -> QDefinition e
fromEqnSt' nm desc def symb sp =
  QD nm (quantNoUnit' nm desc def symb sp) []

-- | Same as 'fromEqnSt'', but takes a 'String' instead of a 'UID'.
fromEqnSt'' :: String -> NP -> Sentence -> (Stage -> Symbol) -> Space -> e ->
  QDefinition e
fromEqnSt'' nm desc def symb sp =
  QD u (quantNoUnit' u desc def symb sp) []
  where u = mkUid nm

-- | Wrapper for fromEqnSt and fromEqnSt'
mkQDefSt :: UID -> NP -> Sentence -> (Stage -> Symbol) -> Space ->
  Maybe UnitDefn -> e -> QDefinition e
mkQDefSt u n s symb sp (Just ud) e = fromEqnSt u n s symb sp ud e
mkQDefSt u n s symb sp Nothing   e = fromEqnSt' u n s symb sp e

-- | Used to help make 'QDefinition's when 'UID', term, and 'Symbol' come from the same source.
mkQuantDef :: (Quantity c, MayHaveUnit c, Concept c) => c -> e -> QDefinition e
mkQuantDef c = mkQDefSt (c ^. uid) (c ^. term) (c ^. defn) (symbol c) (c ^. typ) (getUnit c)

-- FIXME: See #2788.
-- | Used to help make 'QDefinition's when 'UID' and 'Symbol' come from the same source, with the term separate.
mkQuantDef' :: (Quantity c, MayHaveUnit c) => c -> NP -> e -> QDefinition e
mkQuantDef' c t = mkQDefSt (c ^. uid) t EmptyS (symbol c) (c ^. typ) (getUnit c)

-- | Smart constructor for 'QDefinition's whose own 'UID' is derived from the
-- quantity's: the quantity's 'UID' in the @qd@ namespace. The left-hand side
-- is still the quantity itself, so it keeps resolving to that quantity's chunk.
-- The given 'Sentence' is the definition of the quantity.
mkQuantDefQd :: (Quantity c, MayHaveUnit c) => c -> Sentence -> e -> QDefinition e
mkQuantDefQd q dfn = QD
  (nsUid "qd" (q ^. uid))
  (quantAU (q ^. uid) (q ^. term) dfn Nothing (symbol q) (q ^. typ) (getUnit q))
  []

-- | Factored version of 'QDefinition' functions.
mkFuncDef0 :: (IsChunk f, HasSymbol f Stage, HasSpace f,
               IsChunk i, HasSymbol i Stage, HasSpace i) =>
  f -> NP -> Sentence -> Maybe UnitDefn -> [i] -> e -> QDefinition e
mkFuncDef0 f n s u is = QD
  (f ^. uid)
  (quantAU (f ^. uid) n s Nothing (symbol f) (f ^. typ) u)
  ((^. uid) <$> is)

-- | Create a 'QDefinition' function with a symbol, name, term, list of inputs,
-- resultant units, and a defining Expr
mkFuncDef :: (IsChunk f, HasSymbol f Stage, HasSpace f,
              IsChunk i, HasSymbol i Stage, HasSpace i) =>
  f -> NP -> Sentence -> UnitDefn -> [i] -> e -> QDefinition e
mkFuncDef f n s u = mkFuncDef0 f n s (Just u)

-- | Create a 'QDefinition' function with a symbol, name, term, list of inputs,
-- and a defining Expr
mkFuncDef' :: (IsChunk f, HasSymbol f Stage, HasSpace f,
               IsChunk i, HasSymbol i Stage, HasSpace i) =>
  f -> NP -> Sentence -> [i] -> e -> QDefinition e
mkFuncDef' f n s = mkFuncDef0 f n s Nothing

-- | Create a 'QDefinition' functions using a symbol, list of inputs, and a
-- defining Expr
mkFuncDefByQ :: (Quantity c, MayHaveUnit c, HasSpace c,
                 Quantity i, HasSpace i) =>
  c -> [i] -> e -> QDefinition e
mkFuncDefByQ f = case getUnit f of
  Just u  -> mkFuncDef  f (f ^. term) EmptyS u
  Nothing -> mkFuncDef' f (f ^. term) EmptyS

-- Useful Synonyms
-- | Commonly used type for QDefinitions containing Literals.
type ConstQDef  = QDefinition Literal
-- | Commonly used type for QDefinitions containing Exprs.
type SimpleQDef = QDefinition Expr
-- | Commonly used type for QDefinitions containing ModelExprs.
type ModelQDef  = QDefinition M.ModelExpr

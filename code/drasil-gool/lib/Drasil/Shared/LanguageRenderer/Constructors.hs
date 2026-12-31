-- | Generic constructors and smart constructors to be used in renderers
module Drasil.Shared.LanguageRenderer.Constructors (
  mkStateVal, mkVal, mkStateVar, mkVar, mkClassVar, VSOp, mkOp, unOpPrec,
  compEqualPrec, compPrec, addPrec, multPrec, powerPrec, andPrec, orPrec, inPrec,
  unExpr, unExpr', unExprNumDbl, typeUnExpr, binExpr, binExpr', binExprNumDbl',
  typeBinExpr
) where

import Drasil.Shared.InterfaceCommon (TypeSym(..), ValueSym(..), getCodeType,
  TypeElim)
import Drasil.Shared.RendererClassesCommon (RenderVariable(..), RenderValue(..),
  ValueElim(valuePrec))
import qualified Drasil.Shared.RendererClassesCommon as RC (value)
import Drasil.Shared.LanguageRenderer (unOpDocD, unOpDocD', binOpDocD, binOpDocD')
import Drasil.Shared.AST (AttachmentTag(..), OpData(..), od)
import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.Helpers (toState, on2StateValues)
import Drasil.Shared.State (VS)

import Text.PrettyPrint.HughesPJ (Doc, parens, text)
import Data.Composition ((.:))
import Control.Monad (join)

-- Values --

-- | Constructs a value in a stateful context
mkStateVal :: (RenderValue var val typ) => VS typ -> Doc -> VS val
mkStateVal = valFromData Nothing Nothing

-- | Constructs a value in a non-stateful context
mkVal :: (RenderValue var val typ) => typ -> Doc -> VS val
mkVal t = valFromData Nothing Nothing (toState t)

-- Variables --

-- | Constructs an instance-level variable in a stateful context
mkStateVar
  :: (RenderVariable var typ)
  => String -> VS typ -> Doc -> VS var
mkStateVar = varFromData InstanceLevel

-- | Constructs an instance-level variable in a non-stateful context
mkVar :: (RenderVariable var typ) => String -> typ -> Doc -> VS var
mkVar n t = varFromData InstanceLevel n (toState t)

-- | Constructs a classLevel variable in a stateful context
mkClassVar
  :: (RenderVariable var typ)
  => String -> VS typ -> Doc -> VS var
mkClassVar = varFromData ClassLevel

-- Operators --

type VSOp = VS OpData

-- | Construct an operator with given precedence and rendering
mkOp :: Int -> Doc -> VSOp
mkOp p d = toState $ od p d

-- | Construct an operator with typical unary-operator precedence
unOpPrec :: String -> VSOp
unOpPrec = mkOp 9 . text

-- | Construct an operator with equality-comparison-level precedence
compEqualPrec :: String -> VSOp
compEqualPrec = mkOp 4 . text

-- | Construct an operator with comparison-level precedence
compPrec :: String -> VSOp
compPrec = mkOp 5 . text

-- | Construct an operator with addition-level precedence
addPrec :: String -> VSOp
addPrec = mkOp 6 . text

-- | Construct an operator with multiplication-level precedence
multPrec :: String -> VSOp
multPrec = mkOp 7 . text

-- | Construct an operator with exponentiation-level precedence
powerPrec :: String -> VSOp
powerPrec = mkOp 8 . text

-- | Construct an operator with conjunction-level precedence
andPrec :: String -> VSOp
andPrec = mkOp 3 . text

-- | Construct an operator with disjunction-level precedence
orPrec :: String -> VSOp
orPrec = mkOp 2 . text

inPrec :: String -> VSOp
inPrec = mkOp 2 . text

-- Expressions --

-- | Constructs a unary expression like ln(v), for some operator ln and value v
unExpr
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => VSOp -> VS val -> VS val
unExpr = join .: on2StateValues (mkUnExpr unOpDocD)

-- | Constructs a unary expression like -v, for some operator - and value v
unExpr'
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => VSOp -> VS val -> VS val
unExpr' u' v'= do
  u <- u'
  v <- v'
  mkUnExpr
    (if any (< opPrec u) (valuePrec v)
       then unOpDocD
        else unOpDocD') u v

mkUnExpr
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => (Doc -> Doc -> Doc) -> OpData -> val -> VS val
mkUnExpr d u v = mkExpr (opPrec u) (valueType v) (d (opDoc u) (RC.value v))

-- | To be used in languages where the unary operator returns a double. If the
-- value passed to the operator is a float, this function preserves that type
-- by casting the result to a float.
unExprNumDbl
  ::
    ( RenderValue var val typ
    , TypeSym typ
    , TypeElim typ
    , ValueElim val
    , ValueSym val typ
    )
  => VSOp -> VS val -> VS val
unExprNumDbl u' v' = do
  u <- u'
  v <- v'
  w <- mkUnExpr unOpDocD u v
  unExprCastFloat (valueType v) w

-- Only used by unExprNumDbl
unExprCastFloat
  :: (TypeSym typ, RenderValue var val typ, TypeElim typ)
  => typ -> val -> VS val
unExprCastFloat t = castType (getCodeType t) . toState
  where castType Float = cast float
        castType _ = id

-- | To be used when the type of the value is different from the type of the
-- resulting expression. The type of the result is passed as a parameter.
typeUnExpr
  :: (RenderValue var val typ, ValueElim val)
  => VSOp -> VS typ -> VS val -> VS val
typeUnExpr u' t' s' = do
  u <- u'
  t <- t'
  s <- s'
  mkExpr (opPrec u) t (unOpDocD (opDoc u) (RC.value s))

-- | Constructs binary expressions like v + w, for some operator + and values v
-- and w, parenthesizing v and w if needed.
binExpr
  ::
    ( RenderValue var val typ
    , TypeElim typ
    , ValueElim val
    , ValueSym val typ
    )
  => VSOp -> VS val -> VS val -> VS val
binExpr b' v1' v2'= do
  b <- b'
  exprType <- numType v1' v2'
  exprRender <- exprRender' binExprRender b' v1' v2'
  mkExpr (opPrec b) exprType exprRender

-- | Constructs binary expressions like pow(v,w), for some operator pow and
-- values v and w
binExpr'
  ::
    ( RenderValue var val typ
    , TypeElim typ
    , ValueElim val
    , ValueSym val typ
    )
  => VSOp -> VS val -> VS val -> VS val
binExpr' b' v1' v2' = do
  exprType <- numType v1' v2'
  exprRender <- exprRender' binOpDocDRend b' v1' v2'
  mkExpr 9 exprType exprRender

-- | To be used in languages where the binary operator returns a double. If
-- either value passed to the operator is a float, this function preserves that
-- type by casting the result to a float.
binExprNumDbl'
  ::
    ( RenderValue var val typ
    , TypeSym typ
    , TypeElim typ
    , ValueElim val
    , ValueSym val typ
    )
  => VSOp -> VS val -> VS val -> VS val
binExprNumDbl' b' v1' v2' = do
  v1 <- v1'
  v2 <- v2'
  let t1 = valueType v1
      t2 = valueType v2
  e <- binExpr' b' v1' v2'
  binExprCastFloat t1 t2 e

-- Only used by binExprNumDbl'
binExprCastFloat
  :: (RenderValue var val typ, TypeSym typ, TypeElim typ)
  => typ -> typ -> val -> VS val
binExprCastFloat t1 t2 = castType (getCodeType t1) (getCodeType t2) . toState
  where castType Float _ = cast float
        castType _ Float = cast float
        castType _ _ = id

-- | To be used when the types of the values are different from the type of the
-- resulting expression. The type of the result is passed as a parameter.
typeBinExpr
  :: (RenderValue var val typ, ValueElim val)
  => VSOp -> VS typ -> VS val -> VS val -> VS val
typeBinExpr b' t' v1' v2' = do
  b <- b'
  t <- t'
  bnexr <- exprRender' binExprRender b' v1' v2'
  mkExpr (opPrec b) t bnexr

-- For numeric binary expressions, checks that both types are numeric and
-- returns result type. Selects the type with lowest precision.
numType
  :: (TypeElim typ, ValueSym val typ)
  => VS val-> VS val -> VS typ
numType v1' v2' = do
  v1 <- v1'
  v2 <- v2'
  let t1 = valueType v1
      t2 = valueType v2
      numericType Integer Integer = t1
      numericType Float _ = t1
      numericType _ Float = t2
      numericType Double _ = t1
      numericType _ Double = t2
      numericType _ _ = error "Numeric types required for numeric expression"
  toState $ numericType (getCodeType t1) (getCodeType t2)

exprRender'
  :: (OpData -> val -> val -> Doc)
  -> VSOp
  -> VS val
  -> VS val
  -> VS Doc
exprRender' f b' v1' v2' = do
  b <- b'
  v1 <- v1'
  v2 <- v2'
  toState $ f b v1 v2

mkExpr :: (RenderValue var val typ) => Int -> typ -> Doc -> VS val
mkExpr p t = valFromData (Just p) Nothing (toState t)

binOpDocDRend
  :: (ValueElim val)
  => OpData -> val -> val -> Doc
binOpDocDRend b v1 v2 = binOpDocD' (opDoc b) (RC.value v1) (RC.value v2)

-- Adds parentheses around an expression passed as the left argument to a
-- left-associative binary operator if the precedence of the expression is less
-- than the precedence of the operator
exprParensL :: (ValueElim val) => OpData -> val -> Doc
exprParensL o v = (if any (< opPrec o) (valuePrec v) then parens else
  id) $ RC.value v

-- Adds parentheses around an expression passed as the right argument to a
-- left-associative binary operator if the precedence of the expression is less
-- than or equal to the precedence of the operator
exprParensR :: (ValueElim val) => OpData -> val -> Doc
exprParensR o v = (if any (<= opPrec o) (valuePrec v) then parens else
  id) $ RC.value v

-- Renders binary expression, adding parentheses if needed
binExprRender
  :: (ValueElim val)
  =>  OpData -> val -> val -> Doc
binExprRender b v1 v2 =
  let leftExpr = exprParensL b v1
      rightExpr = exprParensR b v2
  in binOpDocD (opDoc b) leftExpr rightExpr

module Language.Drasil.WellTyped (
  RequiresChecking(..), Typed(..), TypingContext,
  TypeError, inferFromContext, temporaryIndent,
  typeCheckByInfer, assertAllEq, (~==)
) where

import Data.Either (fromRight, rights)
import qualified Data.Foldable as NE
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as M

import Drasil.Database (UID)

import Language.Drasil.Expr.Lang (ExprF(..), Expr, VVVBinOp(..), AssocArithOper(..),
  AssocConcatOper(..),
  UFunc(..), UFuncB(..), UFuncVV(..), UFuncVN(..), ArithBinOp(..),
  LABinOp(..), VVVBinOp(..), NVVBinOp(..), VVNBinOp(..), ESBBinOp(..))
import Language.Drasil.Expr.Literal (Literal(..))
import Language.Drasil.Nugget.Domains (DomainDesc(..))
import Language.Drasil.Nugget.Intervals (RealInterval(..))
import Language.Drasil.Nugget.Space (Space,
  assertVector, assertNumericVector, assertNumeric, assertFunction,
  assertNonNatNumVector, assertRealVector, assertEquivNumeric, assertNonNatNumeric,
  assertIndexLike, assertSet, assertReal, assertBoolean, isBasicNumSpace)
import qualified Language.Drasil.Nugget.Space as S (Space(..))

-- Helper class for pretty-printing errors (should move from here)
-- We don't want to (ab)use Show for this
class Pretty p where
  pretty :: p -> String

instance Pretty VVVBinOp where
  pretty Cross = "cross product"
  pretty VAdd  = "vector addition"
  pretty VSub  = "vector subtraction"

--
-- TODO: Rather than using a flat String, it would be better to a
--       ``breadcrumb''-style error data type that can provide a traceable path
--       to issues in an expression. The breadcrumbs could then be formatted
--       into a flat String, such as it is now, or into alternative AST views
--       that show exactly where typing went awry.
--
type TypeError = String

-- | We can only type check 'UID's within a type context relating 'UID's to
--   types since they don't carry any type information.
type TypingContext t = M.Map UID t

-- | Look for a known type of a specific 'UID'.
inferFromContext :: TypingContext t -> UID -> Either TypeError t
inferFromContext cxt u =
  case M.lookup u cxt of
    Just t  -> pure t
    Nothing -> Left $ "`" <> show u <> "` lacks type binding in context"

-- | Build a bidirectional type checker for your expression language, e, with
--   respect to a specific type universe, t.
class (Eq t, Show t) => Typed e t where

  -- | Given a typing context and an expression, infer a unique type or explain
  --   what went awry.
  infer :: TypingContext t -> e -> Either TypeError t

  -- | Given a typing context, an expression, and an expected type, check if the
  --   expression can satisfy the expectation.
  check :: TypingContext t -> e -> t -> Either TypeError t

-- | For all containers, c, which contain typed expressions, e, against a
--   specific type universe, t, expose all expressions and relations that need
--   to be type-checked.
class Typed e t => RequiresChecking c e t where
  -- | All things that need type checking.
  requiredChecks :: c -> [(e, t)]

assertEq :: (Show t, Eq t) => t -> t -> (String -> String -> TypeError) -> Either TypeError ()
assertEq lt rt te
  | lt == rt  = pure ()
  | otherwise = Left $ te (show lt) (show rt)

infix 4 ~==
(~==) :: (Show t, Eq t) => t -> t -> (String -> String -> TypeError) -> Either TypeError ()
(~==) = assertEq

-- | ``Check'' an expressions type based by an inference.
typeCheckByInfer :: Typed e t => TypingContext t -> e -> t -> Either TypeError t
typeCheckByInfer cxt e t = do
  et <- infer cxt e
  et ~== t
    $ \lt rt -> "Inferred type `" <> lt <> "` does not match expected type `" <> rt <> "`"
  pure et

{- FIXME: temporary hacks below (they're aware of the "printing" code!), pending
          replacement when TypeError is upgraded -}

assertAllEq :: Typed e t => TypingContext t -> [e] -> t -> TypeError -> Either TypeError ()
assertAllEq cxt es expect s
  | allTsAreSp = pure ()
  | otherwise  = Left $ temporaryIndent "  " (s <> "\nReceived:\n" <> dumpAllTs)
  where
    allTs = infer cxt <$> es
    allTsAreSp = all (\case
      Right  t -> t == expect
      Left _   -> False) allTs
    dumpAllTs = intercalate "\n" $ ("- " ++) . either ("ERROR: " ++) show <$> allTs

-- | A temporary, hacky, indentation function. It should be removed when we
-- switch to using something else for error messages, which can be later
-- formatted nicely.
temporaryIndent :: String -> String -> String
temporaryIndent r ('\n' : s) = '\n' : (r <> temporaryIndent r s)
temporaryIndent r (c    : s) = c : temporaryIndent r s
temporaryIndent _ []         = []

---------------
-- Instances

instance Typed Literal Space where
  infer :: TypingContext Space -> Literal -> Either TypeError Space
  infer _ (Int _)      = pure S.Integer
  infer _ (Str _)      = pure S.String
  infer _ (Dbl _)      = pure S.Real
  infer _ (ExactDbl _) = pure S.Real
  infer _ (Perc _ _)   = pure S.Real

  check :: TypingContext Space -> Literal -> Space -> Either TypeError Space
  check = typeCheckByInfer

-- helper function for typechecking to help reduce duplication
vvvInfer :: TypingContext Space -> VVVBinOp -> Expr -> Expr -> Either TypeError Space
vvvInfer ctx op l r = do
  lt <- infer ctx l
  rt <- infer ctx r

  let msg dir sp = "Vector operation " <> pretty op <> " expects numeric vectors, but found `" <> sp <> "` on the " <> dir <> "-hand side."

  lsp <- assertNumericVector lt $ msg "left"
  rsp <- assertNumericVector rt $ msg "right"

  if op == VSub then
    assertNonNatNumeric lsp $ \sp ->
      "Vector subtraction expects both operands to be vectors of non-natural numbers. Received `" <> sp <> "`."
  else Right ()

  lsp ~== rsp $ \lt' rt' -> "Vector " <> pretty op <> " expects both operands to be of the same numeric type. Received `" <> lt' <> "` and `" <> rt' <> "`."

  pure lt

instance Typed Expr Space where
  check :: TypingContext Space -> Expr -> Space -> Either TypeError Space
  check = typeCheckByInfer

  infer :: TypingContext Space -> Expr -> Either TypeError Space
  infer cxt (Lit lit) = infer cxt lit

  infer cxt (AssocA _ (e:exs)) = do
    et <- infer cxt e
    assertNumeric et $
      \sp -> "Associative arithmetic operation expects numeric operands, but found `" <> sp <> "`."
    assertAllEq cxt exs et
        "Associative arithmetic operation expects all operands to be of the same type."
    pure et
  infer _ (AssocA Add _) = Left "Associative addition requires at least one operand."
  infer _ (AssocA Mul _) = Left "Associative multiplication requires at least one operand."

  infer cxt (AssocB _ exs) = do
    assertAllEq cxt exs S.Boolean $ "Associative boolean operation expects all operands to be of the same type (" <> show S.Boolean <> ")."
    pure S.Boolean

  infer cxt (AssocC _ (e:exs)) =
    case infer cxt e of
      Right spaceValue | spaceValue /= S.Void -> do
          assertAllEq cxt exs spaceValue
              "Associative arithmetic operation expects all operands to be of the same type."
          pure spaceValue
      Right r ->
          -- Handle the case when sp is a Left value but spaceValue is invalid
          Left ("Expected all operands in addition/multiplication to be numeric, but found " <> show r)
      Left l ->
          -- If sp is a Right value containing a TypeError
          Left l

  infer _ (AssocC SUnion _) = Left "Associative addition requires at least one operand."

  infer cxt (C uid) = inferFromContext cxt uid

  infer cxt (Variable _ n) = infer cxt n

  infer cxt (FCall uid exs) = do
    ft <- inferFromContext cxt uid
    (params, out) <- assertFunction ft $ \t -> "Function application on non-function `" <> show uid <> "` (" <> t <> ")."
    let exst = infer cxt <$> exs
    if NE.toList params == rights exst
      then pure out
      else Left $ "Function `" <> show uid <> "` expects parameters of types: " <> show params <> ", but received: " <> show (rights exst) <> "."

  infer   _ (Case _ []) = Left "Case contains no expressions, no type to infer."
  infer cxt (Case _ ers) = do
    let inferPair (e, r) = (,) <$> infer cxt e <*> infer cxt r
    ers' <- traverse inferPair ers -- fail and return immediately on first Left
    let (ets, rts) = unzip ers'
        rt = nub rts
        et = nub ets

    if rt /= [S.Boolean] then
      Left $ "Case contains expressions of different types: " <> show rt
    else if length et /= 1 then
      Left $ "Case contains expressions of different types: " <> show et
    else
      pure $ head et

  infer cxt (Matrix exss)
    | null exss = Left "Matrix has no rows."
    | null $ head exss = Left "Matrix has no columns."
    | allRowsHaveSameColumnsAndSpace = Right $ S.Matrix rows columns t
    | otherwise = Left "Not all rows have the same number of columns or the same value types."
    where
        rows = length exss
        columns = if rows > 0 then length $ head exss else 0
        sss = fmap (infer cxt) <$> exss
        expT = head $ head sss
        allRowsHaveSameColumnsAndSpace
          = either
              (\_ -> all (\ r -> length r == columns && all (== expT) r) sss)
              (const False) expT
        t = fromRight (error "Infer on Matrix had a strong expectation of Right-valued data.") expT -- This error should never occur.

  infer cxt (Set s es) = do
    ets <- traverse (infer cxt) es
    if all (== s) ets
      then pure s
      else Left $ "Set contains expressions of unexpected type: `" <> show (filter (/= s) ets) <> "`. Expected type: `" <> show s <> "`."

  infer cxt (UnaryOp uf e) = do
    et <- infer cxt e
    case uf of
      Abs -> do
        assertNonNatNumeric et (\sp -> "'Absolute value' operator only applies to non-natural numeric types. Received `" <> sp <> "`.")
        pure et
      Neg -> do
        assertNonNatNumeric et (\sp -> "'Negation' operator only applies to non-natural numeric types. Received `" <> sp <> "`.")
        pure et
      Exp -> do
        if et == S.Real || et == S.Integer
          then pure S.Real
          else Left $ "'Exponentiation' operator only applies to reals and integers. Received `" <> show et <> "`."
      x -> do
        if et == S.Real
          then pure S.Real
          else Left $ show x <> " operator only applies to Reals. Received `" <> show et <> "`."

  infer cxt (UnaryOpB Not e) = do
    et <- infer cxt e
    assertBoolean et (\sp -> "¬ on non-boolean operand of type: " <> sp <> ".")
    pure S.Boolean

  infer cxt (UnaryOpVV NegV e) = do
    et <- infer cxt e
    vet <- assertNonNatNumVector (\sp -> "Vector negation only applies to non-natural numeric vectors. Received `" <> sp <> "`.") et
    pure $ S.Vect vet

  infer cxt (UnaryOpVN Norm e) = do
    et <- infer cxt e
    assertRealVector et (\sp -> "Vector norm only applies to vectors of real numbers. Received `" <> sp <> "`.")
    pure S.Real

  infer cxt (UnaryOpVN Dim e) = do
    et <- infer cxt e
    _ <- assertVector et (\sp -> "Vector dimension only applies to vectors. Received `" <> sp <> "`.")
    pure S.Integer

  infer cxt (ArithBinaryOp Frac n d) = do
    nt <- infer cxt n
    dt <- infer cxt d
    assertEquivNumeric nt dt
      (\lt rt -> "Fractions/divisions should only be applied to the same numeric typed operands. Received `" <> lt <> "` / `" <> rt <> "`.")
    pure nt

  infer cxt (ArithBinaryOp Pow l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    if isBasicNumSpace lt && (lt == rt || (lt == S.Real && rt == S.Integer))
      then Right lt
      else Left $
        "Powers should only be applied to the same numeric type in both operands, or real base with integer exponent. Received `" <> show lt <> "` ^ `" <> show rt <> "`."

  infer cxt (ArithBinaryOp Subt l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    assertEquivNumeric
      lt rt
      (\ls rs -> "Subtraction should only be applied to the same numeric typed operands. Received `" <> ls <> "` - `" <> rs <> "`.")
    pure lt

  infer cxt (EqBinaryOp _ l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    lt ~== rt $ \lsp rsp -> "Both operands of an (in)equality (=/≠) must be of the same type. Received `" <> lsp <> "` & `" <> rsp <> "`."
    pure S.Boolean

  infer cxt (LABinaryOp Index l n) = do
    lt <- infer cxt l
    vet <- assertVector lt (\sp -> "List accessor expects a vector, but received `" <> sp <> "`.")

    nt <- infer cxt n
    assertIndexLike nt
      (\sp -> "List accessor expects an index-like type (Integer or Natural), but received `" <> sp <> "`.")

    pure vet

  infer cxt (LABinaryOp IndexOf l e) = do
    lt <- infer cxt l
    vet <- assertVector lt (\sp -> "List index-of expects a vector, but received `" <> sp <> "`.")

    et <- infer cxt e
    vet ~== et
      $ \ls rs -> "List index-of expects an element of the same type as the vector, but received `" <> ls <> "` and `" <> rs <> "`."

    pure S.Integer -- TODO: This can also be `Natural`, but we don't express that in the type system yet.

  infer cxt (OrdBinaryOp _ l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    let msg ls rs = "Ordering expression contains non-numeric operand. Received `" <> ls <> "` & `" <> rs <> "`."
    assertEquivNumeric lt rt msg
    pure S.Boolean

  infer cxt (NVVBinaryOp Scale l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    vet <- assertNumericVector rt
      (\sp -> "Vector scaling expects a numeric vector on the right-hand side, but found `" <> sp <> "`.")
    assertEquivNumeric lt vet
      (\ls rs -> "Vector scaling expects scalar and vector of scalars of the same type, but found `" <> ls <> "` over vector of `" <> rs <> "`s.")
    pure rt

  infer cxt (VVVBinaryOp o l r) = vvvInfer cxt o l r

  infer cxt (VVNBinaryOp Dot l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    let msg hand sp = "Vector dot product expects a numeric vector on the " <> hand <> "-hand side, but found `" <> sp <> "`."
    lvet <- assertNumericVector lt (msg "left")
    rvet <- assertNumericVector rt (msg "right")
    assertEquivNumeric lvet rvet
      (\ls rs -> "Vector dot product expects vectors of the same numeric type, but found `" <> ls <> "` and `" <> rs <> "`.")
    pure lvet

  infer cxt (ESSBinaryOp _ l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    set <- assertSet rt
      (\sp -> "Set add/subtract expects a set on the right-hand side, but found `" <> sp <> "`.")
    assertEquivNumeric lt set
      (\ls rs -> "Set add/subtract expects numeric set operands. Received `" <> ls <> "` / `" <> rs <> "`.")
    pure rt

  infer cxt (ESBBinaryOp SContains l r) = do
    lt <- infer cxt l
    rt <- infer cxt r
    set <- assertSet rt
      (\sp -> "Set contains expects a set on the right-hand side, but found `" <> sp <> "`.")
    assertEquivNumeric lt set
      (\ls rs -> "Set contains should only be applied to Set of numeric type. Received `" <> ls <> "` / `" <> rs <> "`.")
    pure S.Boolean

  infer cxt (Operator _ (BoundedDD _ _ bot top) body) = do
    botTy <- infer cxt bot
    topTy <- infer cxt top
    bodyTy <- infer cxt body

    assertNumeric bodyTy
      (\sp -> "'Big' operator body is not numeric, found: " <> sp <> ".")

    let msg dir sp = "'Big' operator range " <> dir <> " is not an index-like type (Integer or Natural), found: " <> sp <> "."

    assertIndexLike botTy (msg "start")
    assertIndexLike topTy (msg "stop")

    assertEquivNumeric botTy topTy
      (\ls rs -> "'Big' operator range expects start and stop to be of the same numeric type, but found `" <> ls <> "` and `" <> rs <> "`.")

    -- FIXME: We have a `Symbol` in the `BoundedDD` but it's not used in type-checking.
    pure bodyTy

  infer cxt (RealI uid ri) = do
    uidT <- inferFromContext cxt uid
    riT <- riTy ri
    assertReal uidT $
      \sp -> "Real interval expects variable to be of type Real, but received `" <> show uid <> "` of type `" <> sp <> "`."
    assertReal riT $
      \sp -> "Real interval expects interval bounds to be of type Real, but received: " <> sp <> "."
    pure S.Boolean
    where
      riTy :: RealInterval Expr Expr -> Either TypeError Space
      riTy (Bounded (_, lx) (_, rx)) = do
        lt <- infer cxt lx
        rt <- infer cxt rx
        let msg dir sp = "Bounded real interval " <> dir <> " is not a real number, found: " <> sp <> "."
        assertReal lt (msg "lower bound")
        assertReal rt (msg "upper bound")
        pure S.Real
      riTy (UpTo (_, x)) = infer cxt x
      riTy (UpFrom (_, x)) = infer cxt x

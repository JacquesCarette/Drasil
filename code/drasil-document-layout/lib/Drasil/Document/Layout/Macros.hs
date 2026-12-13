-- | Defines functions that are purely in terms of layout primitives, but are
-- recurring patterns.

module Drasil.Document.Layout.Macros (
    parens, addExprFilter
  ) where

import Drasil.Document.Layout.Expr
import Drasil.Document.Layout.Typography

-- * Builders

-- | Surround an expression with parentheses.
parens :: Expr -> Expr
parens = Fenced Paren Paren

-- * Utilities

-- | Add the plus sign only when the next term is not a negation.
addExprFilter :: [Expr] -> [Expr]
addExprFilter [] = []
addExprFilter [x] = [x]
addExprFilter (x1:Row[MO Neg, x2]:xs) = x1 : addExprFilter (Row[MO Neg, x2] : xs)
addExprFilter (x:xs) = x : MO Add : addExprFilter xs


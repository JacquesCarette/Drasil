-- | Extract matrix rows from an expression.
module Language.Drasil.Expr.Extract (
  matrixRows
) where

import Language.Drasil.Expr.Lang (Expr, ExprF(Matrix))

-- | The rows of a 'Matrix' expression, if it is one.
matrixRows :: Expr -> Maybe [[Expr]]
matrixRows (Matrix rows) = Just rows
matrixRows _             = Nothing

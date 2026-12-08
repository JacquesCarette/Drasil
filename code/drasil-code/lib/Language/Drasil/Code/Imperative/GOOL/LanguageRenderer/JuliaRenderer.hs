-- | The logic to render Julia auxiliary files is contained in this module
module Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.JuliaRenderer (
  JuliaProject(..)
) where

import Prelude hiding (break,print,(<>),sin,cos,tan,floor)

import Language.Drasil.SoftwareDossier.SoftwareDossierSym (SoftwareDossierSym(..))
import qualified
  Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.LanguagePolymorphic as
  G (makefile, noRunIfLib)
import Language.Drasil.Code.Imperative.Build.AST (Runnable, interpMM)

-- | Holds a Julia project
newtype JuliaProject a = JLP {unJLP :: a}

instance Functor JuliaProject where
  fmap f (JLP x) = JLP (f x)

instance Applicative JuliaProject where
  pure = JLP
  (JLP f) <*> (JLP x) = JLP (f x)

instance Monad JuliaProject where
  JLP x >>= f = f x

instance SoftwareDossierSym JuliaProject where
  makefile _ it = G.makefile Nothing (G.noRunIfLib it jlRunnable)

-- | Default runnable information for Julia files
jlRunnable :: Maybe Runnable
jlRunnable = interpMM "julia"

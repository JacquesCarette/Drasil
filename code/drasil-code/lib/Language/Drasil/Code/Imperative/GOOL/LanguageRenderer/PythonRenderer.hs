-- | The logic to render Python auxiliary files is contained in this module
module Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.PythonRenderer (
  PythonProject(..)
) where

import Prelude hiding (break,print,sin,cos,tan,floor,(<>))

import Language.Drasil.SoftwareDossier.SoftwareDossierSym (SoftwareDossierSym(..))

import qualified
  Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.LanguagePolymorphic as
  G (makefile, noRunIfLib, doxDocConfig,
  docIfEnabled)
import Language.Drasil.Code.Imperative.Build.AST (Runnable, interpMM)

-- | Holds a Python project.
newtype PythonProject a = PP {unPP :: a}

instance Functor PythonProject where
  fmap f (PP x) = PP (f x)

instance Applicative PythonProject where
  pure = PP
  (PP f) <*> (PP x) = PP (f x)

instance Monad PythonProject where
  PP x >>= f = f x

instance SoftwareDossierSym PythonProject where
  makefile _ it cms = G.makefile Nothing (G.noRunIfLib it pyRunnable)
    (G.docIfEnabled cms G.doxDocConfig)

-- | Default runnable information for Python files.
pyRunnable :: Maybe Runnable
pyRunnable = interpMM "python3"

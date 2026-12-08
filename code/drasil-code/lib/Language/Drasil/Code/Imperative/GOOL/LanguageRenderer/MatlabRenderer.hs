-- | The logic to render MATLAB auxiliary files is contained in this module
module Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.MatlabRenderer (
  MatlabProject(..)
) where

import Prelude hiding (break,print,(<>),sin,cos,tan,floor)

import Language.Drasil.SoftwareDossier.SoftwareDossierSym (SoftwareDossierSym(..))
import qualified
  Language.Drasil.Code.Imperative.GOOL.LanguageRenderer.LanguagePolymorphic as
  G (makefile, noRunIfLib, docIfEnabled)
import Language.Drasil.Code.Imperative.Build.AST (Runnable, DocConfig(..), interpMM)

-- | Holds a MATLAB project
newtype MatlabProject a = MLP {unMLP :: a}

instance Functor MatlabProject where
  fmap f (MLP x) = MLP (f x)

instance Applicative MatlabProject where
  pure = MLP
  (MLP f) <*> (MLP x) = MLP (f x)

instance Monad MatlabProject where
  MLP x >>= f = f x

instance SoftwareDossierSym MatlabProject where
  makefile _ it cms = G.makefile Nothing (G.noRunIfLib it mlRunnable)
                            (G.docIfEnabled cms (DocConfig [] []))

-- | Default runnable information for MATLAB files
mlRunnable :: Maybe Runnable
mlRunnable = interpMM "octave"

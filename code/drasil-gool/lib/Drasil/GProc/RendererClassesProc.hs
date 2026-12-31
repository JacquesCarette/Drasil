{-# LANGUAGE FunctionalDependencies #-}

module Drasil.GProc.RendererClassesProc (
  ProcRenderSym, RenderFile(..), RenderMod(..), ModuleElim(..),
  ProcRenderMethod(..)
) where

import Drasil.Shared.InterfaceCommon (Label, ParameterSym, VisibilitySym,
  MethodSym)
import qualified Drasil.GProc.InterfaceProc as IP (FileSym(..), ModuleSym)
import Drasil.Shared.State (FS, MS)

import Text.PrettyPrint.HughesPJ (Doc)

import Drasil.Shared.RendererClassesCommon (CommonRenderSym, RenderMethod(..))

class (CommonRenderSym mthd vis param bod block stmt var scope val binder typ,
  ParameterSym param var, VisibilitySym vis,
  MethodSym mthd vis param bod var typ, IP.ModuleSym mod mthd,
  IP.FileSym file mod, RenderFile file mod stmt, RenderMod mod,
  ModuleElim mod, RenderMethod mthd stmt,
  ProcRenderMethod mthd vis param bod typ
  ) => ProcRenderSym file mod mthd vis param bod block stmt var scope val binder typ
-- Procedural-Only Typeclasses --

class RenderFile file mod stmt | file -> mod stmt where
  commentedMod :: FS file -> FS stmt -> FS file

  fileFromData :: FilePath -> FS mod -> FS file

class RenderMod mod where
  modFromData :: String -> FS Doc -> FS mod
  updateModuleDoc :: (Doc -> Doc) -> mod -> mod

class ModuleElim mod where
  module' :: mod -> Doc

class ProcRenderMethod mthd vis param bod typ | mthd -> vis param bod typ where
  -- | Main method?, name, public/private,
  --   return type, parameters, body
  intFunc     :: Bool -> Label -> vis -> MS typ ->
    [MS param] -> MS bod -> MS mthd

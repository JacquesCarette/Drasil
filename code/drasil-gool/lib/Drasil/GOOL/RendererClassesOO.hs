{-# LANGUAGE FunctionalDependencies #-}

module Drasil.GOOL.RendererClassesOO (
  OORenderSym, RenderFile(..), PermElim(..), InternalGetSet(..),
  StateVarElim(..), ParentSpec, RenderClass(..), ClassElim(..), RenderMod(..),
  ModuleElim(..), OORenderMethod(..), OOMethodTypeSym(..)
) where

import Drasil.Shared.InterfaceCommon (Label, TypeSym, ParameterSym, MethodSym,
  ValueSym, VariableSym, VisibilitySym)
import qualified Drasil.GOOL.InterfaceGOOL as IG (CSStateVar, OOTypeSym,
  OOVariableSym, SelfSym, OOValueExpression(..), InternalValueExp(..),
  FileSym(..), GetSet(..), ObserverPattern(..), StrategyPattern(..), ModuleSym,
  OOMethodSym, AttachmentSym, StateVarSym, ClassSym)
import Drasil.Shared.AST (AttachmentTag, FuncData)
import Drasil.Shared.State (FS, CS, VS, MS)

import Text.PrettyPrint.HughesPJ (Doc)

import Drasil.Shared.RendererClassesCommon (CommonRenderSym, MethodTypeSym(..),
  RenderMethod(..))

class (CommonRenderSym mthd vis param bod block stmt var scope val binder typ,
  ParameterSym param var, MethodSym mthd vis param bod var typ,
  IG.OOMethodSym mthd attch vis param bod var val typ, VisibilitySym vis,
  IG.AttachmentSym attch, IG.StateVarSym stvr attch vis var val,
  IG.ClassSym cls stvr mthd, IG.ModuleSym mod cls mthd, IG.FileSym file mod,
  ValueSym val typ, IG.InternalValueExp var val typ, IG.GetSet var val,
  IG.ObserverPattern stmt typ, IG.StrategyPattern bod block var val,
  VariableSym var typ, TypeSym typ, IG.OOTypeSym typ,
  IG.OOVariableSym var val typ, IG.SelfSym var,
  IG.OOValueExpression var val typ, RenderClass cls stvr mthd vis stmt,
  ClassElim cls, RenderFile file mod stmt, InternalGetSet var val typ,
  MethodTypeSym typ, OOMethodTypeSym typ, RenderMethod mthd stmt,
  OORenderMethod mthd attch vis param bod typ, RenderMod mod,
  ModuleElim mod, StateVarElim stvr, PermElim attch
  ) => OORenderSym file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
  | file -> mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
  , mthd -> file mod cls stvr attch vis param bod block stmt var scope val binder typ
  , val -> file mod cls stvr mthd attch vis param bod block stmt var scope binder typ
  , var -> file mod cls stvr mthd attch vis param bod block stmt scope binder typ

-- OO-Only Typeclasses --

class RenderFile file mod stmt | file -> mod stmt where
  commentedMod :: FS file -> FS stmt -> FS file

  fileFromData :: FilePath -> FS mod -> FS file

class PermElim attch where
  perm :: attch -> Doc
  binding :: attch -> AttachmentTag

class InternalGetSet var val typ | var -> val typ where
  getFunc :: VS var -> VS FuncData
  setFunc :: VS typ -> VS var -> VS val -> VS FuncData

class OOMethodTypeSym typ where
  construct :: Label -> MS typ

class OORenderMethod mthd attch vis param bod typ | mthd -> attch vis param bod typ where
  -- | Main method?, name, public/private, classLevel/instanceLevel,
  --   return type, parameters, body
  intMethod     :: Bool -> Label -> vis -> attch ->
    MS typ -> [MS param] -> MS bod -> MS mthd
  -- | True for main function, name, public/private, classLevel/instanceLevel,
  --   return type, parameters, body
  intFunc       :: Bool -> Label -> vis -> attch
    -> MS typ -> [MS param] -> MS bod -> MS mthd

  destructor :: [IG.CSStateVar stvr] -> MS mthd

class StateVarElim stvr where
  stateVar :: stvr -> Doc

type ParentSpec = Doc

class RenderClass cls stvr mthd vis stmt | cls -> stvr mthd vis stmt where
  -- class name, visibility, parent, state variables, constructor(s), methods
  intClass :: Label -> vis -> ParentSpec -> [IG.CSStateVar stvr]
    -> [MS mthd] -> [MS mthd] -> CS cls
  commentedClass :: CS stmt -> CS cls -> CS cls

class ClassElim cls where
  class' :: cls -> Doc

class RenderMod mod where
  modFromData :: String -> FS Doc -> FS mod
  updateModuleDoc :: (Doc -> Doc) -> mod -> mod

class ModuleElim mod where
  module' :: mod -> Doc

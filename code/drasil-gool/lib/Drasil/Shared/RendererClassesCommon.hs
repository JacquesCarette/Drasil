{-# LANGUAGE FunctionalDependencies #-}
module Drasil.Shared.RendererClassesCommon (
  CommonRenderSym, ImportSym(..), RenderBody(..), BodyElim(..), RenderBlock(..),
  BlockElim(..), RenderType(..), InternalTypeElim(..), RenderVariable(..),
  InternalVarElim(..), InternalBinderElim(..), RenderValue(..), ValueElim(..),
  InternalListFunc(..), RenderFunction(..), FunctionElim(..),
  InternalAssignStmt(..), InternalIOStmt(..), InternalControlStmt(..),
  RenderStatement(..), StatementElim(..), StatementTerm(..),
  RenderVisibility(..), VisibilityElim(..), MethodTypeSym(..), RenderParam(..),
  ParamElim(..), RenderMethod(..), MethodElim(..), BlockCommentSym(..),
  ScopeElim(..)
) where

import Drasil.Shared.InterfaceCommon (Label, Library, MixedCall, TypeSym(..),
  VariableElim(..), Argument(..), Literal(..), MathConstant(..), VariableSym,
  ValueSym, VariableValue(..), ValueExpression(..), CommandLineArgs(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  IndexTranslator(..), List(..), ListStatement, InternalList(..),
  AssignStatement(..), ScopeSym, DeclStatement(..), StringStatement(..),
  FuncAppStatement(..), CommentStatement(..), ControlStatement(..),
  ParameterSym(..), BinderElim(..), BodySym, BlockSym)
import Drasil.Shared.AST (AttachmentTag, Terminator, VisibilityTag, FuncData)
import Drasil.Shared.State (MS, VS)
import Drasil.Shared.CodeType (CodeType)

import Control.Monad.State (State)
import Text.PrettyPrint.HughesPJ (Doc)

class (BodySym bod block, BlockSym block stmt,
  AssignStatement stmt var val, ScopeSym scope,
  DeclStatement bod stmt var scope val, StringStatement stmt var val,
  FuncAppStatement stmt var val, CommentStatement stmt,
  ControlStatement bod stmt var val, Argument val, Literal val typ,
  MathConstant val, ValueSym val typ, VariableSym var typ,
  VariableValue var val, CommandLineArgs val, NumericExpression val,
  BooleanExpression val, Comparison val, IndexTranslator val, List val,
  ListStatement stmt val, InternalList block var val, VariableElim var typ,
  BinderElim binder typ, RenderBlock block, BlockElim block, RenderBody bod,
  BodyElim bod, InternalListFunc val typ, RenderFunction typ,
  FunctionElim typ, RenderParam param var, ParamElim param typ,
  RenderVisibility vis, VisibilityElim vis,
  InternalAssignStmt stmt var val, InternalIOStmt stmt val,
  InternalControlStmt stmt val, RenderStatement stmt, StatementElim stmt,
  RenderType typ, InternalTypeElim typ, RenderValue var val typ,
  ValueElim val, RenderVariable var typ, InternalVarElim var,
  InternalBinderElim binder, ImportSym stmt, BlockCommentSym stmt,
  ValueExpression var val binder typ, TypeSym typ, MethodTypeSym typ,
  RenderMethod mthd stmt, MethodElim mthd, ParameterSym param var,
  ScopeElim scope
  ) => CommonRenderSym mthd vis param bod block stmt var scope val binder typ
  | val -> mthd vis param bod block stmt var scope binder typ
  , var -> mthd vis param bod block stmt scope val binder typ
  , stmt -> mthd vis param bod block var scope val binder typ
  , scope -> mthd vis param bod block stmt var val binder typ

-- Common Typeclasses --

class ImportSym stmt where
  -- For importing an external library
  langImport :: Label -> stmt
  -- For importing a local (same project) module
  modImport :: Label -> stmt

class RenderBody bod where
  multiBody :: [MS bod] -> MS bod

class BodyElim bod where
  body :: bod -> Doc

class RenderBlock block where
  multiBlock :: [MS block] -> MS block

class BlockElim block where
  block :: block -> Doc

class RenderType typ where
  multiType :: [VS typ] -> VS typ
  typeFromData :: CodeType -> String -> Doc -> VS typ

class InternalTypeElim typ where
  type' :: typ -> Doc

class ScopeElim scope where
  scopeData :: scope -> scope

class RenderVariable var typ | var -> typ where
  varFromData :: AttachmentTag -> String -> VS typ -> Doc -> VS var

class InternalVarElim var where
  variableBind :: var -> AttachmentTag
  variable  :: var -> Doc

class InternalBinderElim binder where
  binderElim  :: binder -> Doc

class RenderValue var val typ | val -> var typ where
  inputFunc       :: VS val
  printFunc       :: VS val
  printLnFunc     :: VS val
  printFileFunc   :: VS val -> VS val
  printFileLnFunc :: VS val -> VS val

  cast :: VS typ -> VS val -> VS val

  -- | Very generic internal function for generating calls, to reduce repeated
  -- code throughout generators.
  -- Parameters are: maybe name of external module, maybe Doc for object
  -- variable (including separator between object and function) for method
  -- calls.
  call :: Maybe Library -> Maybe Doc -> MixedCall var val typ

  valFromData :: Maybe Int -> Maybe Integer -> VS typ -> Doc -> VS val

class ValueElim val where
  valuePrec :: val -> Maybe Int
  valueInt :: val -> Maybe Integer
  value :: val -> Doc

class InternalListFunc val typ | val -> typ, typ -> val where
  -- | List, Index
  listAccessFunc :: VS typ -> VS val -> VS FuncData

class RenderFunction typ where
  funcFromData :: Doc -> VS typ -> VS FuncData

class FunctionElim typ where
  functionType :: FuncData -> typ

class InternalAssignStmt stmt var val | stmt -> var val where
  multiAssign :: [VS var] -> [VS val] -> MS stmt

class InternalIOStmt stmt val | stmt -> val where
  -- newLn, maybe a file to print to, printFunc, value to print
  printSt :: Bool -> Maybe (VS val) -> VS val -> VS val -> MS stmt

class InternalControlStmt stmt val | stmt -> val where
  multiReturn :: [VS val] -> MS stmt

class RenderStatement stmt where
  loopStmt :: MS stmt -> MS stmt

class StatementElim stmt where
  -- | Render a stmt to Doc
  statement :: stmt -> Doc
  -- | Render a stmt with no additional syntax (e.g. `;`)
  preStatement :: stmt -> Doc

-- Only to be used by languages that use (Doc, Terminator) for stmt representation
class StatementTerm stmt where
  statementTerm :: stmt -> Terminator

class RenderVisibility vis where
  visibilityFromData :: VisibilityTag -> Doc -> vis

class VisibilityElim vis where
  visibility :: vis -> Doc

class RenderParam param var | param -> var where
  paramFromData :: VS var -> Doc -> MS param

class ParamElim param typ | param -> typ, typ -> param where
  parameterName :: param -> Label
  parameterType :: param -> typ
  parameter     :: param -> Doc

class BlockCommentSym stmt where
  blockComment :: [String] -> stmt
  -- | Converts a list of strings into a block comment
  docComment :: State a [String] -> State a stmt

class MethodTypeSym typ where
  mType :: VS typ -> MS typ

class RenderMethod mthd stmt | mthd -> stmt where
  -- | Takes a BlockComment and a method and generates a function.
  commentedFunc :: MS stmt -> MS mthd -> MS mthd
  mthdFromData :: VisibilityTag -> Doc -> MS mthd

class MethodElim mthd where
  method :: mthd -> Doc

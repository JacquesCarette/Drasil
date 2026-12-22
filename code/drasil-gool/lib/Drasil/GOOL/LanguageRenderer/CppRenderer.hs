-- | The logic to render C++ code is contained in this module
module Drasil.GOOL.LanguageRenderer.CppRenderer (
  -- * C++ Code Configuration -- defines syntax of all C++ code
  CppSrcCode(..), CppHdrCode(..), CppCode(..), unCPPC, cppProg, cppSProg,
  cppHProg, cppName, cppVersion
) where

import Drasil.FileHandling.Legacy (blank, indent, indentList)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, NamedArgs, BodySym(..), oneLiner,
  BlockSym(..), TypeSym(..), TypeElim(..), TypeString(..), VariableSym(..),
  VisibilitySym(..), VariableElim(..), ValueSym(..), Argument(..), Literal(..),
  MathConstant(..), VariableValue(..), CommandLineArgs(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), funcApp, extFuncApp, IndexTranslator(..), Reference(..),
  Array(..), List(..), ListStatement(..), Set(..), InternalList(..),
  EmptyStatement(..), MultiStatement(..), ValueStatement(..),
  AssignStatement(..), DeclStatement(..), PrintConsole(..), ReadConsole(..),
  FileHandling(..), PrintFile(..), ReadFile(..), StringStatement(..),
  FuncAppStatement(..), BinderSym(..), CommentStatement(..),
  ControlStatement(..), ScopeSym(..), ParameterSym(..), MethodSym(..), convScope,
  BinderElim(..), (&=))
import Drasil.GOOL.InterfaceGOOL (CSStateVar, OOProg, ProgramSym(..),
  FileSym(..), ModuleSym(..), ClassSym(..), OOTypeSym(..), OOVariableSym(..),
  SelfSym(..), AttachmentSym(..), StateVarSym(..), OOValueExpression(..),
  selfMethodCall, InternalValueExp(..), objMethodCall, OOFunctionSym(..), ($.),
  GetSet(..), OODeclStatement(..), OOFuncAppStatement(..), ObserverPattern(..),
  StrategyPattern(..), OOMethodSym(..), convTypeOO, attachmentTag)
import Drasil.GOOL.Renderers (renderConstDecDef)
import Drasil.Shared.RendererClassesCommon (CommonRenderSym, ImportSym(..),
  RenderBody(..), BodyElim, RenderBlock(..), BlockElim, RenderType(..),
  InternalTypeElim(..), RenderVariable(..), InternalVarElim(variableBind),
  InternalBinderElim(..), RenderValue(..), ValueElim(valuePrec, valueInt),
  InternalListFunc(..), RenderFunction(..), FunctionElim(functionType),
  InternalAssignStmt(..), InternalIOStmt(..), InternalControlStmt(..),
  RenderStatement(..), StatementElim(..), StatementTerm(..),
  RenderVisibility(..), VisibilityElim, MethodTypeSym(..), RenderParam(..),
  ParamElim(parameterName, parameterType), RenderMethod(..), MethodElim,
  BlockCommentSym(..), ScopeElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC (body, block,
  variable, value, visibility, parameter, method, InternalBinderElim(binderElim),
  RenderValue(call))
import Drasil.GOOL.RendererClassesOO (OORenderSym, RenderFile(..),
  PermElim(binding), InternalGetSet(..), OOMethodTypeSym(..),
  OORenderMethod(..), StateVarElim, ParentSpec, RenderClass(..), ClassElim,
  RenderMod(..), ModuleElim)
import qualified Drasil.GOOL.RendererClassesOO as RC (perm, stateVar, class',
  module')

import Drasil.Shared.LanguageRenderer (addExt, classDec, blockCmtStart,
  blockCmtEnd, docCmtStart, bodyStart, bodyEnd, endStatement, commentStart,
  returnLabel, elseIfLabel, tryLabel, catchLabel, throwLabel, array', constDec',
  listSep', argc, argv, constDec, mainFunc, containing, functionDox, valueList,
  parameterList, appendToBody, surroundBody, getterName, setterName)
import qualified Drasil.Shared.LanguageRenderer as R (this', this, sqrt, fabs,
  log10, log, exp, sin, cos, tan, asin, acos, atan, floor, ceil, pow, multiStmt,
  body, param, stateVar, constVar, cast, castObj, classLevel, instanceLevel,
  break, continue, private, public, blockCmt, docCmt, addComments, commentedMod,
  commentedItem, addAssign, increment, decrement, switch, assign, subAssign,
  return', comment)
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal,
  mkStateVar, mkVar, VSOp, unOpPrec, powerPrec, unExpr, unExpr', typeUnExpr,
  binExpr, binExpr', typeBinExpr)
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  multiBody, block, multiBlock, obj, negateOp, csc, sec, cot, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, var, classVar, instanceVarAccess, arrayElem,
  litChar, litDouble, litInt, litString, valueOf, arg, objAccess, objMethodCall,
  funcAppMixedArgs, newObjMixedArgs, lambda, func, get, set, listAccess, getFunc,
  setFunc, objDecNew, print, closeFile, ifCond, construct, param, method,
  getMethod, setMethod, function, buildClass, implementingClass, commentedClass,
  modFromData, fileDoc, fileFromData, defaultOptSpace, local, smartAdd,
  varDecInit)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (classVarAccessCheck)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (int,
  constructor, doxFunc, doxClass, doxMod, buildModule, litArray,
  call', listAccessFunc', containsInt, string, docInOutFunc, extraClass,
  intToIndex, indexToInt, global, setMethodCall, destructorError)
import qualified Drasil.GOOL.LanguageRenderer.CommonGOOL as CG (listAppend,
  innerType)
import qualified Drasil.Shared.LanguageRenderer.CLike as C (charRender, float,
  double, char, listType, void, notOp, andOp, orOp, litTrue, litFalse, litFloat,
  inlineIf, libFuncAppMixedArgs, libNewObjMixedArgs, listSize, statement,
  setType, extObjDecNew, for, while, multiAssignError, multiReturnError,
  multiTypeError)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (runStrategy,
  listSlice, stringListVals, stringListLists, forRange, notifyObservers)
import Drasil.Shared.AST (Terminator(..), VisibilityTag(..), AttachmentTag(..),
  onAttachment, AttachmentData(..), ad, FileType(..), FileData(..), fileD,
  FuncData(..), fd, ModData(..), md, updateMod, ParamData(..), pd, ProgData(..),
  progD, emptyProg, StateVarData(..), svd, TypeData(..), td, ValData(..), vd,
  VarData(..), vard, BinderD(..), bindFormD, ScopeData)
import Drasil.Shared.Classes (Pair(..))
import Drasil.Shared.Helpers (angles, doubleQuotedText, hicat, vibcat,
  emptyIfEmpty, toCode, toState, onCodeValue, onStateValue, on2CodeValues,
  on2StateValues, on3CodeValues, on3StateValues, onCodeList, onStateList,
  on2StateLists, on2StateWrapped)
import Drasil.Shared.State (CS, MS, VS, lensGStoFS, lensFStoCS, lensFStoMS,
  lensCStoMS, lensCStoVS, lensCStoFS, lensMStoVS, lensVStoMS, modifyReturn,
  revFiles, addLangImport, addLangImportVS, getLangImports, getLibImports,
  addModuleImportVS, getModuleImports, addHeaderLangImport, getHeaderLangImports,
  addHeaderModImport, getHeaderLibImports, getHeaderModImports, addDefine,
  getDefines, addHeaderDefine, getHeaderDefines, addUsing, getUsing,
  addHeaderUsing, getHeaderUsing, setFileType, getModuleName, setModuleName,
  setClassName, getClassName, setCurrMain, getCurrMain, getClassMap,
  setVisibility, getVisibility, setCurrMainFunc, getCurrMainFunc, useVarName,
  setVarScope, getVarScope)

import Prelude hiding (break,print,(<>),sin,cos,tan,floor,pi,log,exp,mod,max)
import qualified Prelude as P ((<>))
import GHC.Base (Coercible, coerce)
import Control.Lens.Zoom (zoom)
import Control.Monad (join)
import Control.Monad.State (State, modify)
import Data.Composition ((.:), (.:.), (.::))
import Data.List (sort)
import qualified Data.Map as Map (lookup)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), ($$), hcat, braces,
  parens, empty, equals, vcat, lbrace, rbrace, colon, isEmpty, quotes, semi, render)

import qualified Drasil.Shared.LanguageRenderer.Common as CS

cppHdrExt, cppSrcExt :: String
cppHdrExt = "hpp"
cppSrcExt = "cpp"

data CppCode x y a = CPPC {src :: x a, hdr :: y a}

instance (Functor x, Functor y) => Functor (CppCode x y) where
  fmap f (CPPC s h) = CPPC (f <$> s) (f <$> h)

instance (Applicative x, Applicative y) => Applicative (CppCode x y) where
  pure a = CPPC (pure a) (pure a)
  CPPC fs fh <*> CPPC s h = CPPC (fs <*> s) (fh <*> h)

instance (Monad x, Monad y) => Monad (CppCode x y) where
  CPPC s h >>= f = CPPC
    { src = s >>= \a -> src (f a)
    , hdr = h >>= \a -> hdr (f a)
    }

instance Pair CppCode where
  pfst (CPPC xa _) = xa
  psnd (CPPC _ yb) = yb
  pair = CPPC

unCPPC :: CppCode CppSrcCode CppHdrCode a -> a
unCPPC (CPPC (CPPSC a) _) = a

hdrToSrc :: CppHdrCode a -> CppSrcCode a
hdrToSrc (CPPHC a) = CPPSC a

newtype CppProg = CppProg {cppProg :: ProgData}
newtype CppFile = CppFile FileData
newtype CppMod = CppMod ModData
newtype CppClass = CppClass Doc
newtype CppStateVar = CppSV StateVarData
newtype CppMethod = CppMthd MethodData
newtype CppAttachment = CppAttch AttachmentData
newtype CppVisibility = CppVis (Doc, VisibilityTag)
newtype CppParam = CppParam ParamData
newtype CppBody = CppBody Doc
newtype CppBlock = CppBlock Doc
newtype CppStatement = CppStmt (Doc, Terminator)
newtype CppVar = CppVar VarData
newtype CppScope = CppScp ScopeData
newtype CppVal = CppVal ValData
newtype CppBinder = CppBind BinderD
newtype CppType = CppType TypeData

instance (Pair p) => OOProg (p CppSrcCode CppHdrCode) CppProg CppFile CppMod CppClass CppStateVar CppMethod CppAttachment CppVisibility CppParam CppBody CppBlock CppStatement CppVar CppScope CppVal CppBinder CppType

instance (Pair p) => ProgramSym (p CppSrcCode CppHdrCode) CppProg CppFile where
  prog n st mods = do
    m <-  mapM (zoom lensGStoFS) mods
    let fm = pfst <$> m
        sm = hdrToSrc . psnd <$> m
    p1 <- prog n st $ fmap (fmap coerce) $ fmap pure sm P.<> fmap pure fm
    modify revFiles
    pure $ pair0 p1 (pure $ CppProg emptyProg)

instance (Pair p) => FileSym (p CppSrcCode CppHdrCode) CppFile CppMod where
  fileDoc = pair1 fileDoc fileDoc
  docMod d wm a dt = pair1 (docMod d wm a dt) (docMod d wm a dt)

instance (Pair p) => AttachmentSym (p CppSrcCode CppHdrCode) CppAttachment where
  classLevel = pair0 classLevel classLevel
  instanceLevel = pair0 instanceLevel instanceLevel

instance (Pair p) => BodySym (p CppSrcCode CppHdrCode) CppBody CppBlock where
  body = pair1List body body

  addComments s = pair1 (addComments s) (addComments s)

instance (Pair p) => BlockSym (p CppSrcCode CppHdrCode) CppBlock CppStatement where
  block = pair1List block block

instance (Pair p) => TypeSym (p CppSrcCode CppHdrCode) CppType where
  bool = on2StateValues pair0 bool bool
  int = on2StateValues pair0 int int
  float = on2StateValues pair0 float float
  double = on2StateValues pair0 double double
  char = on2StateValues pair0 char char
  string = on2StateValues pair0 string string
  infile = on2StateValues pair0 infile infile
  outfile = on2StateValues pair0 outfile outfile
  referenceType = pair1 referenceType referenceType
  listType = pair1 listType listType
  setType = pair1 setType setType
  arrayType = pair1 arrayType arrayType
  innerType = pair1 innerType innerType
  funcType = pair1List1Val funcType funcType
  void = on2StateValues pair0 void void

instance (Pair p) => TypeElim (p CppSrcCode CppHdrCode) CppType where
  getCodeType tp = getCodeType (coerce <$> pfst tp)

instance (Pair p) => TypeString (p CppSrcCode CppHdrCode) CppType where
  getTypeString tp = getTypeString (coerce <$> pfst tp)

instance (Pair p) => OOTypeSym (p CppSrcCode CppHdrCode) CppType where
  obj t = on2StateValues pair0 (obj t) (obj t)

instance (Pair p) => ScopeSym (p CppSrcCode CppHdrCode) CppScope where
  global = pair0 global global
  mainFn = pair0 mainFn mainFn
  local = pair0 local local

instance (Pair p) => VariableSym (p CppSrcCode CppHdrCode) CppVar CppType where
  var n       = pair1 (var n) (var n)
  constant n  = pair1 (constant n) (constant n)
  extVar l n  = pair1 (extVar l n) (extVar l n)

instance (Pair p) => OOVariableSym (p CppSrcCode CppHdrCode) CppVar CppVal CppType where
  classVar n = pair1 (classVar n) (classVar n)
  classConst n = pair1 (classConst n) (classConst n)
  classVarAccess = pair2 classVarAccess classVarAccess
  extClassVarAccess = pair2 extClassVarAccess extClassVarAccess
  instanceVarAccess = pair2 instanceVarAccess instanceVarAccess

instance (Pair p) => SelfSym (p CppSrcCode CppHdrCode) CppVar where
  self = on2StateValues pair0 self self

instance (Pair p) => VariableElim (p CppSrcCode CppHdrCode) CppVar CppType where
  variableName v = variableName (coerce <$> pfst v)
  variableType v = pair0
    (variableType $ coerce $ pfst v)
    (variableType $ coerce $ psnd v)

instance (Pair p) => ValueSym (p CppSrcCode CppHdrCode) CppVal CppType where
  valueType v = pair0 (valueType $ coerce $ pfst v) (valueType $ coerce $ psnd v)

instance (Pair p) => Argument (p CppSrcCode CppHdrCode) CppVal where
  pointerArg = pair1 pointerArg pointerArg

instance (Pair p) => Literal (p CppSrcCode CppHdrCode) CppVal CppType where
  litTrue = on2StateValues pair0 litTrue litTrue
  litFalse = on2StateValues pair0 litFalse litFalse
  litChar c = on2StateValues pair0 (litChar c) (litChar c)
  litDouble v = on2StateValues pair0 (litDouble v) (litDouble v)
  litFloat v = on2StateValues pair0 (litFloat v) (litFloat v)
  litInt v =on2StateValues  pair0 (litInt v) (litInt v)
  litString s = on2StateValues pair0 (litString s) (litString s)
  litArray = pair1Val1List litArray litArray
  litSet = pair1Val1List litSet litSet
  litList = pair1Val1List litList litList

instance (Pair p) => MathConstant (p CppSrcCode CppHdrCode) CppVal where
  pi = on2StateValues pair0 pi pi

instance (Pair p) => VariableValue (p CppSrcCode CppHdrCode) CppVar CppVal where
  valueOf = pair1 valueOf valueOf

instance (Pair p) => CommandLineArgs (p CppSrcCode CppHdrCode) CppVal where
  arg n = on2StateValues pair0 (arg n) (arg n)
  argsList = on2StateValues pair0 argsList argsList
  argExists i = on2StateValues pair0 (argExists i) (argExists i)

instance (Pair p) => NumericExpression (p CppSrcCode CppHdrCode) CppVal where
  (#~) = pair1 (#~) (#~)
  (#/^) = pair1 (#/^) (#/^)
  (#|) = pair1 (#|) (#|)
  (#+) = pair2 (#+) (#+)
  (#-) = pair2 (#-) (#-)
  (#*) = pair2 (#*) (#*)
  (#/) = pair2 (#/) (#/)
  (#%) = pair2 (#%) (#%)
  (#^) = pair2 (#^) (#^)

  log = pair1 log log
  ln = pair1 ln ln
  exp = pair1 exp exp
  sin = pair1 sin sin
  cos = pair1 cos cos
  tan = pair1 tan tan
  csc = pair1 csc csc
  sec = pair1 sec sec
  cot = pair1 cot cot
  arcsin = pair1 arcsin arcsin
  arccos = pair1 arccos arccos
  arctan = pair1 arctan arctan
  floor = pair1 floor floor
  ceil = pair1 ceil ceil

instance (Pair p) => BooleanExpression (p CppSrcCode CppHdrCode) CppVal where
  (?!) = pair1 (?!) (?!)
  (?&&) = pair2 (?&&) (?&&)
  (?||) = pair2 (?||) (?||)

instance (Pair p) => Comparison (p CppSrcCode CppHdrCode) CppVal where
  (?<) = pair2 (?<) (?<)
  (?<=) = pair2 (?<=) (?<=)
  (?>) = pair2 (?>) (?>)
  (?>=) = pair2 (?>=) (?>=)
  (?==) = pair2 (?==) (?==)
  (?!=) = pair2 (?!=) (?!=)

instance (Pair p) => ValueExpression (p CppSrcCode CppHdrCode) CppVar CppVal CppBinder CppType where
  inlineIf = pair3 inlineIf inlineIf

  funcAppMixedArgs n = pair1Val3Lists (funcAppMixedArgs n) (funcAppMixedArgs n)
  extFuncAppMixedArgs l n = pair1Val3Lists
    (extFuncAppMixedArgs l n)
    (extFuncAppMixedArgs l n)
  libFuncAppMixedArgs l n = pair1Val3Lists
    (extFuncAppMixedArgs l n)
    (extFuncAppMixedArgs l n)

  lambda = pair1List1Val lambda lambda

  notNull = pair1 notNull notNull

instance (Pair p) => OOValueExpression (p CppSrcCode CppHdrCode) CppVar CppVal CppType where
  newObjMixedArgs = pair1Val3Lists newObjMixedArgs newObjMixedArgs
  extNewObjMixedArgs l = pair1Val3Lists
    (extNewObjMixedArgs l)
    (extNewObjMixedArgs l)
  libNewObjMixedArgs l = pair1Val3Lists
    (extNewObjMixedArgs l)
    (extNewObjMixedArgs l)

instance (Pair p) => InternalValueExp (p CppSrcCode CppHdrCode) CppVar CppVal CppType where
  objMethodCallMixedArgs' f = pair2Vals3Lists
    (objMethodCallMixedArgs' f)
    (objMethodCallMixedArgs' f)
  classMethodCallMixedArgs' f = pair2Vals3Lists
    (classMethodCallMixedArgs' f)
    (classMethodCallMixedArgs' f)

instance (Pair p) => OOFunctionSym (p CppSrcCode CppHdrCode) CppVal CppType where
  func l = pair1Val1List (func l) (func l)
  objAccess = pair2 objAccess objAccess

instance (Pair p) => GetSet (p CppSrcCode CppHdrCode) CppVar CppVal where
  get = pair2 get get
  set = pair3 set set

instance (Pair p) => IndexTranslator (p CppSrcCode CppHdrCode) CppVal where
  intToIndex = pair1 intToIndex intToIndex
  indexToInt = pair1 indexToInt indexToInt

instance (Pair p) => Reference (p CppSrcCode CppHdrCode) CppVal where
  makeRef = pair1 makeRef makeRef
  maybeDeref = pair1 maybeDeref maybeDeref

instance (Pair p) => Array (p CppSrcCode CppHdrCode) CppVar CppVal where
  arrayElem = pair2 arrayElem arrayElem
  arrayLength = pair1 arrayLength arrayLength
  arrayCopy = pair1 arrayCopy arrayCopy

instance (Pair p) => List (p CppSrcCode CppHdrCode) CppVal where
  listSize = pair1 listSize listSize
  listAccess = pair2 listAccess listAccess
  listAccessFromEnd = pair2 listAccessFromEnd listAccessFromEnd
  indexOf = pair2 indexOf indexOf

instance (Pair p) => ListStatement (p CppSrcCode CppHdrCode) CppStatement CppVal where
  listAdd l i v = pair3 listAdd listAdd (zoom lensMStoVS l) (zoom lensMStoVS i) (zoom lensMStoVS v)
  listAppend l v = pair2 listAppend listAppend (zoom lensMStoVS l) (zoom lensMStoVS v)
  listSet l i v = pair3 listSet listSet (zoom lensMStoVS l) (zoom lensMStoVS i) (zoom lensMStoVS v)

instance (Pair p) => Set (p CppSrcCode CppHdrCode) CppVal where
  contains = pair2 contains contains
  setAdd = pair2 setAdd setAdd
  setRemove = pair2 setRemove setRemove
  setUnion = pair2 setUnion setUnion

instance (Pair p) => InternalList (p CppSrcCode CppHdrCode) CppBlock CppVar CppVal where
  listSlice' b e s vr vl = pair2
    (listSlice'
      (fmap (fmap coerce) $ onStateValue pfst <$> b)
      (fmap (fmap coerce) $ onStateValue pfst <$> e)
      (fmap (fmap coerce) $ onStateValue pfst <$> s))
    (listSlice'
      (fmap (fmap coerce) $ onStateValue psnd <$> b)
      (fmap (fmap coerce) $ onStateValue psnd <$> e)
      (fmap (fmap coerce) $ onStateValue psnd <$> s))
    (zoom lensMStoVS vr) (zoom lensMStoVS vl)

instance Pair p => BinderSym (p CppSrcCode CppHdrCode) CppBinder CppType where
  binder nm = pair1 (binder nm) (binder nm)

instance (Pair p) => EmptyStatement (p CppSrcCode CppHdrCode) CppStatement where
  emptyStmt = on2StateValues pair0 emptyStmt emptyStmt

instance (Pair p) => MultiStatement (p CppSrcCode CppHdrCode) CppStatement where
  multi = pair1List multi multi

instance (Pair p) => ValueStatement (p CppSrcCode CppHdrCode) CppStatement CppVal where
  valStmt = pair1 valStmt valStmt . zoom lensMStoVS

instance (Pair p) => AssignStatement (p CppSrcCode CppHdrCode) CppStatement CppVar CppVal where
  assign vr vl = pair2 assign assign (zoom lensMStoVS vr) (zoom lensMStoVS vl)
  (&-=) vr vl = pair2 (&-=) (&-=) (zoom lensMStoVS vr) (zoom lensMStoVS vl)
  (&+=) vr vl = pair2 (&+=) (&+=) (zoom lensMStoVS vr) (zoom lensMStoVS vl)
  (&++) vl = pair1 (&++) (&++) (zoom lensMStoVS vl)
  (&--) vl = pair1 (&--) (&--) (zoom lensMStoVS vl)

instance (Pair p) => DeclStatement (p CppSrcCode CppHdrCode) CppBody CppStatement CppVar CppScope CppVal where
  varDec vr scp = pair1
    (`varDec` (coerce $ pfst scp)) (`varDec` (coerce $ psnd scp))
    (zoom lensMStoVS vr)
  varDecDef vr scp vl = pair2
    (`varDecDef` (coerce $ pfst scp)) (`varDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS vl)
  setDec vr scp = pair1
    (`setDec` (coerce $ pfst scp)) (`setDec` (coerce $ psnd scp))
    (zoom lensMStoVS vr)
  setDecDef vr scp vl = pair2
    (`setDecDef` (coerce $ pfst scp)) (`setDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS vl)
  listDec n vr scp = pair1
    (\v -> listDec n v (coerce $ pfst scp))
    (\v -> listDec n v (coerce $ psnd scp))
    (zoom lensMStoVS vr)
  listDecDef vr scp vs = pair1Val1List
    (`listDecDef` (coerce $ pfst scp)) (`listDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS <$> vs)
  arrayDec n dflt vr scp = pair2
    (\v d -> arrayDec n d v (coerce $ pfst scp))
    (\v d -> arrayDec n d v (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS dflt)
  arrayDecDef vr scp vs = pair1Val1List
    (`arrayDecDef` (coerce $ pfst scp)) (`arrayDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS <$> vs)
  constDecDef vr scp vl = pair2
    (`constDecDef` (coerce $ pfst scp)) (`constDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS vl)
  funcDecDef v scp ps = pairValListVal
    (`funcDecDef` (coerce $ pfst scp)) (`funcDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS v) (zoom lensMStoVS <$> ps)

instance (Pair p) => OODeclStatement (p CppSrcCode CppHdrCode) CppStatement CppVar CppScope CppVal where
  objDecDef o scp v = pair2
    (`objDecDef` (coerce $ pfst scp)) (`objDecDef` (coerce $ psnd scp))
    (zoom lensMStoVS o) (zoom lensMStoVS v)
  objDecNew vr scp vs = pair1Val1List
    (`objDecNew` (coerce $ pfst scp)) (`objDecNew` (coerce $ psnd scp))
     (zoom lensMStoVS vr) (zoom lensMStoVS <$> vs)
  extObjDecNew lib vr scp vs = pair1Val1List
    (\vr' -> extObjDecNew lib vr' (coerce $ pfst scp))
    (\vr' -> extObjDecNew lib vr' (coerce $ psnd scp))
    (zoom lensMStoVS vr) (zoom lensMStoVS <$> vs)

instance (Pair p) => PrintConsole (p CppSrcCode CppHdrCode) CppStatement CppVal where
  print = pair1 print print . zoom lensMStoVS
  printLn = pair1 printLn printLn . zoom lensMStoVS
  printStr s = on2StateValues pair0 (printStr s) (printStr s)
  printStrLn s = on2StateValues pair0 (printStrLn s) (printStrLn s)

instance (Pair p) => ReadConsole (p CppSrcCode CppHdrCode) CppStatement CppVar where
  getInput = pair1 getInput getInput . zoom lensMStoVS
  discardInput = on2StateValues pair0 discardInput discardInput

instance (Pair p) => FileHandling (p CppSrcCode CppHdrCode) CppStatement CppVar CppVal where
  openFileR f v = pair2 openFileR openFileR (zoom lensMStoVS f)
    (zoom lensMStoVS v)
  openFileW f v = pair2 openFileW openFileW (zoom lensMStoVS f)
    (zoom lensMStoVS v)
  openFileA f v = pair2 openFileA openFileA (zoom lensMStoVS f)
    (zoom lensMStoVS v)
  closeFile = pair1 closeFile closeFile . zoom lensMStoVS

instance (Pair p) => PrintFile (p CppSrcCode CppHdrCode) CppStatement CppVal where
  printFile f v = pair2 printFile printFile (zoom lensMStoVS f)
    (zoom lensMStoVS v)
  printFileLn f v = pair2 printFileLn printFileLn (zoom lensMStoVS f)
    (zoom lensMStoVS v)
  printFileStr f s = pair1 (`printFileStr` s) (`printFileStr` s)
    (zoom lensMStoVS f)
  printFileStrLn f s = pair1 (`printFileStrLn` s) (`printFileStrLn` s)
    (zoom lensMStoVS f)

instance (Pair p) => ReadFile (p CppSrcCode CppHdrCode) CppStatement CppVar CppVal where
  getFileInput f v = pair2 getFileInput getFileInput (zoom lensMStoVS f)
    (zoom lensMStoVS v)
  discardFileInput = pair1 discardFileInput discardFileInput . zoom lensMStoVS
  getFileInputLine f v = pair2 getFileInputLine getFileInputLine
    (zoom lensMStoVS f) (zoom lensMStoVS v)
  discardFileLine = pair1 discardFileLine discardFileLine . zoom lensMStoVS
  getFileInputAll f v = pair2 getFileInputAll getFileInputAll
    (zoom lensMStoVS f) (zoom lensMStoVS v)

instance (Pair p) => StringStatement (p CppSrcCode CppHdrCode) CppStatement CppVar CppVal where
  stringSplit d vnew s = pair2 (stringSplit d) (stringSplit d)
    (zoom lensMStoVS vnew) (zoom lensMStoVS s)

  stringListVals vars sl = pair1List1Val stringListVals stringListVals
    (zoom lensMStoVS <$> vars) (zoom lensMStoVS sl)
  stringListLists lsts sl = pair1List1Val stringListLists stringListLists
    (zoom lensMStoVS <$> lsts) (zoom lensMStoVS sl)

instance (Pair p) => FuncAppStatement (p CppSrcCode CppHdrCode) CppStatement CppVar CppVal where
  inOutCall n is os bs = pair3Lists (inOutCall n) (inOutCall n)
    (zoom lensMStoVS <$> is) (zoom lensMStoVS <$> os)
    (zoom lensMStoVS <$> bs)
  extInOutCall m n is os bs = pair3Lists (extInOutCall m n) (extInOutCall m n)
    (zoom lensMStoVS <$> is) (zoom lensMStoVS <$> os)
    (zoom lensMStoVS <$> bs)

instance (Pair p) => OOFuncAppStatement (p CppSrcCode CppHdrCode) CppStatement CppVar CppVal where
  selfInOutCall n is os bs = pair3Lists (selfInOutCall n) (selfInOutCall n)
    (zoom lensMStoVS <$> is) (zoom lensMStoVS <$> os)
    (zoom lensMStoVS <$> bs)

instance (Pair p) => CommentStatement (p CppSrcCode CppHdrCode) CppStatement where
  comment cmt = on2StateValues pair0 (comment cmt) (comment cmt)

instance (Pair p) => ControlStatement (p CppSrcCode CppHdrCode) CppBody CppStatement CppVar CppVal where
  break = on2StateValues pair0 break break
  continue = on2StateValues pair0 continue continue

  returnStmt = pair1 returnStmt returnStmt . zoom lensMStoVS

  throw errMsg = on2StateValues pair0 (throw errMsg) (throw errMsg)

  ifCond bs = pair2Lists1Val
    (\cs bods -> ifCond (zip cs bods))
    (\cs bods -> ifCond (zip cs bods))
    (zoom lensMStoVS . fst <$> bs) (snd <$> bs)
  switch v cs = pairVal2ListsVal
    (\s cv cb -> switch s (zip cv cb))
    (\s cv cb -> switch s (zip cv cb))
    (zoom lensMStoVS v) (zoom lensMStoVS . fst <$> cs) (snd <$> cs)

  ifExists v = pair3 ifExists ifExists (zoom lensMStoVS v)

  for i initv = pair4 for for i (zoom lensMStoVS initv)
  forRange i initv finalv stepv = pair5 forRange forRange (zoom lensMStoVS i)
    (zoom lensMStoVS initv) (zoom lensMStoVS finalv) (zoom lensMStoVS stepv)
  forEach e' v b = do
    loop <- pair3 forEach forEach (zoom lensMStoVS e') (zoom lensMStoVS v) b
    toState loop
  while v = pair2 while while (zoom lensMStoVS v)

  tryCatch = pair2 tryCatch tryCatch

  assert cond errMsg = pair2 assert assert (zoom lensMStoVS cond) (zoom lensMStoVS errMsg)

instance (Pair p) => ObserverPattern (p CppSrcCode CppHdrCode) CppStatement CppType where
  notifyObservers f t = pair2 notifyObservers notifyObservers
    (zoom lensMStoVS f) (zoom lensMStoVS t)

instance (Pair p) => StrategyPattern (p CppSrcCode CppHdrCode) CppBody CppBlock CppVar CppVal where
  -- How I handle values with both State and Maybe might cause problems later on,
  -- because it will make the state transitions run twice for the value in the
  -- Maybe. For now, given what we store in the State for Values/Variables, this
  -- doesn't matter. If problems occur in the future, an alternative way to do
  -- this (which wouldn't duplicate state transitions) would be to unwrap the
  -- maybes, pass them to a function like pair2, and then have the anonymous
  -- functions rewrap the values in Maybes. This would be messy so I don't want to
  -- do it unless there's a need.
  runStrategy l strats rv av = pair1List
    (\s -> runStrategy l (zip (fst <$> strats) s) (fmap (coerce . pfst) <$> rv)
      (fmap (coerce . pfst) <$> av))
    (\s -> runStrategy l (zip (fst <$> strats) s) (fmap (coerce . psnd) <$> rv)
      (fmap (coerce . psnd) <$> av)) (snd <$> strats)

instance (Pair p) => VisibilitySym (p CppSrcCode CppHdrCode)
    CppVisibility where
  private = pair0 private private
  public = pair0 public public

instance (Pair p) => ParameterSym (p CppSrcCode CppHdrCode) CppParam CppVar where
  param = pair1 param param . zoom lensMStoVS
  pointerParam = pair1 pointerParam pointerParam . zoom lensMStoVS

instance (Pair p) => MethodSym (p CppSrcCode CppHdrCode) CppMethod CppVisibility CppParam CppBody CppVar CppType where
  docMain = pair1 docMain docMain
  function n s t = pairValListVal
    (function n (coerce $ pfst s)) (function n (coerce $ psnd s))
    (zoom lensMStoVS t)
  mainFunction = pair1 mainFunction mainFunction
  docFunc desc pComms rComm = pair1 (docFunc desc pComms rComm)
    (docFunc desc pComms rComm)

  inOutFunc n s is os bs = pair3Lists1Val
    (inOutFunc n (coerce $ pfst s)) (inOutFunc n (coerce $ psnd s))
    (zoom lensMStoVS <$> is) (zoom lensMStoVS <$> os)
    (zoom lensMStoVS <$> bs)
  docInOutFunc n s desc is os bs = pair3Lists1Val
    (\ins outs both -> docInOutFunc n (coerce $ pfst s) desc (zip (fst
      <$> is) ins) (zip (fst <$> os) outs) (zip (fst <$> bs) both))
    (\ins outs both -> docInOutFunc n (coerce $ psnd s) desc (zip (fst
      <$> is) ins) (zip (fst <$> os) outs) (zip (fst <$> bs) both))
    (zoom lensMStoVS . snd <$> is) (zoom lensMStoVS . snd <$> os)
    (zoom lensMStoVS . snd <$> bs)

instance (Pair p) => OOMethodSym (p CppSrcCode CppHdrCode) CppMethod CppAttachment CppVisibility CppParam CppBody CppVar CppVal CppType where
  method n s p t = pairValListVal
    (method n (coerce $ pfst s) (coerce $ pfst p))
    (method n (coerce $ psnd s) (coerce $ psnd p))
    (zoom lensMStoVS t)
  getMethod = pair1 getMethod getMethod . zoom lensMStoVS
  setMethod = pair1 setMethod setMethod . zoom lensMStoVS
  constructor ps is = pair3Lists1Val
    (\pms ivars ivals -> constructor pms (zip ivars ivals))
    (\pms ivars ivals -> constructor pms (zip ivars ivals))
    ps (zoom lensMStoVS . fst <$> is) (zoom lensMStoVS . snd <$> is)

  inOutMethod n s p is os bs = pair3Lists1Val
    (inOutMethod n (coerce $ pfst s) (coerce $ pfst p))
    (inOutMethod n (coerce $ psnd s) (coerce $ psnd p))
    (zoom lensMStoVS <$> is) (zoom lensMStoVS <$> os)
    (zoom lensMStoVS <$> bs)
  docInOutMethod n s p desc is os bs = pair3Lists1Val
    (\ins outs both ->
       docInOutMethod n (coerce $ pfst s) (coerce $ pfst p) desc
       (zip (fst <$> is) ins) (zip (fst <$> os) outs) (zip (fst <$> bs) both))
    (\ins outs both -> docInOutMethod n (coerce $ psnd s) (coerce $ psnd p) desc
      (zip (fst <$> is) ins) (zip (fst <$> os) outs) (zip (fst <$> bs) both))
    (zoom lensMStoVS . snd <$> is) (zoom lensMStoVS . snd <$> os)
    (zoom lensMStoVS . snd <$> bs)

instance (Pair p) => StateVarSym (p CppSrcCode CppHdrCode) CppStateVar CppAttachment CppVisibility CppVar CppVal where
  stateVar s p = pair1
    (stateVar (coerce $ pfst s) (coerce $ pfst p))
    (stateVar (coerce $ psnd s) (coerce $ psnd p)) . zoom lensCStoVS
  stateVarDef s p vr vl = pair2
    (stateVarDef (coerce $ pfst s) (coerce $ pfst p))
    (stateVarDef (coerce $ psnd s) (coerce $ psnd p))
    (zoom lensCStoVS vr) (zoom lensCStoVS vl)
  constVar s vr vl = pair2
    (constVar (coerce $ pfst s))
    (constVar (coerce $ psnd s))
    (zoom lensCStoVS vr) (zoom lensCStoVS vl)

instance (Pair p) => ClassSym (p CppSrcCode CppHdrCode) CppClass CppStateVar CppMethod where
  buildClass p vs cs fs = do
    n <- zoom lensCStoFS getModuleName
    modify (setClassName n)
    pair3Lists (buildClass p) (buildClass p) vs (zoom lensCStoMS <$> cs)
      (zoom lensCStoMS <$> fs)
  extraClass n p vs cs fs = modify (setClassName n) >> pair3Lists
    (extraClass n p) (extraClass n p)
    vs (zoom lensCStoMS <$> cs) (zoom lensCStoMS <$> fs)
  implementingClass n is vs cs fs = modify (setClassName n) >> pair3Lists
    (implementingClass n is) (implementingClass n is)
    vs (zoom lensCStoMS <$> cs) (zoom lensCStoMS <$> fs)

  docClass d = pair1 (docClass d) (docClass d)

instance (Pair p) => ModuleSym (p CppSrcCode CppHdrCode) CppMod CppClass CppMethod where
  buildModule n is ms cs = do
    modify (setModuleName n)
    pair2Lists (buildModule n is) (buildModule n is)
      (zoom lensFStoMS <$> ms) (zoom lensFStoCS <$> cs)

-- Helpers for pair instance

type SrcState s a = State s (CppSrcCode a)
type HdrState s a = State s (CppHdrCode a)
type PairState s p a = State s (p CppSrcCode CppHdrCode a)

pair0
  :: (Pair p, Coercible a a', Coercible a a'')
  => CppSrcCode a'
  -> CppHdrCode a''
  -> p CppSrcCode CppHdrCode a
pair0 src hdr = pair (coerce src) (coerce hdr)

pair1
  :: (Pair p, Coercible a a', Coercible a a'', Coercible b b', Coercible b b'')
  => (SrcState r a' -> SrcState s b')
  -> (HdrState r a'' -> HdrState s b'')
  -> PairState s p a
  -> PairState s p b
pair1 srcf hdrf stv = do
  v <- stv
  let fp = pure $ fmap coerce pfst v
      sp = pure $ fmap coerce psnd v
  p1 <- srcf fp
  p2 <- hdrf sp
  pure $ pair (fmap coerce p1) (fmap coerce p2)

pair2
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c'')
  => (SrcState r a' -> SrcState s b' -> SrcState t c')
  -> (HdrState r a'' -> HdrState s b'' -> HdrState t c'')
  -> PairState t p a
  -> PairState t p b
  -> PairState t p c
pair2 srcf hdrf stv1 stv2 = do
  v1 <- stv1
  let fv1 = pure $ fmap coerce pfst v1
      sv1 = pure $ fmap coerce psnd v1
  pair1 (srcf fv1) (hdrf sv1) stv2

pair3
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    )
  => (SrcState r a'  -> SrcState s b'  -> SrcState t c'  -> SrcState u d')
  -> (HdrState r a'' -> HdrState s b'' -> HdrState t c'' -> HdrState u d'')
  -> PairState u p a
  -> PairState u p b
  -> PairState u p c
  -> PairState u p d
pair3 srcf hdrf stv1 stv2 stv3 = do
  v1 <- stv1
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
  pair2 (srcf fv1) (hdrf sv1) stv2 stv3

pair4
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    , Coercible e e', Coercible e e''
    )
  => (SrcState r a'  -> SrcState s b'  -> SrcState t c'  -> SrcState u d'  -> SrcState v e')
  -> (HdrState r a'' -> HdrState s b'' -> HdrState t c'' -> HdrState u d'' -> HdrState v e'')
  -> PairState v p a
  -> PairState v p b
  -> PairState v p c
  -> PairState v p d
  -> PairState v p e
pair4 srcf hdrf stv1 stv2 stv3 stv4 = do
  v1 <- stv1
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
  pair3 (srcf fv1) (hdrf sv1) stv2 stv3 stv4

pair5
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    , Coercible e e', Coercible e e''
    , Coercible f f', Coercible f f''
    )
  => (SrcState r a'  -> SrcState s b'  -> SrcState t c'  -> SrcState u d'  -> SrcState v e'  -> SrcState w f' )
  -> (HdrState r a'' -> HdrState s b'' -> HdrState t c'' -> HdrState u d'' -> HdrState v e'' -> HdrState w f'')
  -> PairState w p a
  -> PairState w p b
  -> PairState w p c
  -> PairState w p d
  -> PairState w p e
  -> PairState w p f
pair5 srcf hdrf stv1 stv2 stv3 stv4 stv5 = do
  v1 <- stv1
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
  pair4 (srcf fv1) (hdrf sv1) stv2 stv3 stv4 stv5

pair1List
  :: (Pair p, Coercible a a', Coercible a a'', Coercible b b', Coercible b b'')
  => ([SrcState r a']  -> SrcState s b')
  -> ([HdrState r a''] -> HdrState s b'')
  -> [PairState s p a]
  -> PairState s p b
pair1List srcf hdrf stv = do
  v <- sequence stv
  let fl = fmap (fmap coerce) $ pure . pfst <$> v
      sl = fmap (fmap coerce) $ pure . psnd <$> v
  p1 <- srcf fl
  p2 <- hdrf sl
  pure $ pair (fmap coerce p1) (fmap coerce p2)

pair2Lists
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    )
  => ([SrcState r a']  -> [SrcState s b']  -> SrcState t c')
  -> ([HdrState r a''] -> [HdrState s b''] -> HdrState t c'')
  -> [PairState t p a]
  -> [PairState t p b]
  -> PairState t p c
pair2Lists srcf hdrf stv1 stv2 = do
  v1 <- sequence stv1
  let fl1 = pure . coerce . pfst <$> v1
      sl1 = pure . coerce . psnd <$> v1
  pair1List (srcf fl1) (hdrf sl1) stv2

pair3Lists
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    )
  => ([SrcState r a']  -> [SrcState s b']  -> [SrcState t c']  -> SrcState u d')
  -> ([HdrState r a''] -> [HdrState s b''] -> [HdrState t c''] -> HdrState u d'')
  -> [PairState u p a]
  -> [PairState u p b]
  -> [PairState u p c]
  -> PairState u p d
pair3Lists srcf hdrf stv1 stv2 stv3 = do
  v1 <- sequence stv1
  let fl1 = pure . coerce . pfst <$> v1
      sl1 = pure . coerce . psnd <$> v1
  pair2Lists (srcf fl1) (hdrf sl1) stv2 stv3

pair1List1Val
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    )
  => ([SrcState r a']  -> SrcState s b'  -> SrcState t c')
  -> ([HdrState r a''] -> HdrState s b'' -> HdrState t c'')
  -> [PairState t p a]
  -> PairState t p b
  -> PairState t p c
pair1List1Val srcf hdrf stv1 stv2 = do
  v1 <- sequence stv1
  let fl1 = pure . coerce . pfst <$> v1
      sl1 = pure . coerce . psnd <$> v1
  pair1 (srcf fl1) (hdrf sl1) stv2

pair1Val1List
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    )
  => (SrcState r a'  -> [SrcState s b']  -> SrcState t c')
  -> (HdrState r a'' -> [HdrState s b''] -> HdrState t c'')
  -> PairState t p a
  -> [PairState t p b]
  -> PairState t p c
pair1Val1List srcf hdrf stv1 stv2 = do
  v1 <- stv1
  let fv1 = pure (coerce <$> pfst v1)
      sv1 = pure (coerce <$> psnd v1)
  pair1List (srcf fv1) (hdrf sv1) stv2

pair2Lists1Val
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    )
  => ([SrcState r a']  -> [SrcState s b'] -> SrcState t c'  -> SrcState u d')
  -> ([HdrState r a''] -> [HdrState s b''] -> HdrState t c'' -> HdrState u d'')
  -> [PairState u p a]
  -> [PairState u p b]
  -> PairState u p c
  -> PairState u p d
pair2Lists1Val srcf hdrf stv1 stv2 stv3 = do
  v1 <- sequence stv1
  let fl1 = pure . coerce . pfst <$> v1
      sl1 = pure . coerce . psnd <$> v1
  pair1List1Val (srcf fl1) (hdrf sl1) stv2 stv3

pairValListVal
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    )
  => (SrcState r a'  -> [SrcState s b']  -> SrcState t c'  -> SrcState u d')
  -> (HdrState r a'' -> [HdrState s b''] -> HdrState t c'' -> HdrState u d'')
  -> PairState u p a
  -> [PairState u p b]
  -> PairState u p c
  -> PairState u p d
pairValListVal srcf hdrf stv1 stv2 stv3 = do
  v1 <- stv1
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
  pair1List1Val (srcf fv1) (hdrf sv1) stv2 stv3

pair3Lists1Val
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    , Coercible e e', Coercible e e''
    )
  => ([SrcState r a']  -> [SrcState s b']  -> [SrcState t c']  -> SrcState u d'  -> SrcState v e')
  -> ([HdrState r a''] -> [HdrState s b''] -> [HdrState t c''] -> HdrState u d'' -> HdrState v e'')
  -> [PairState v p a]
  -> [PairState v p b]
  -> [PairState v p c]
  -> PairState v p d
  -> PairState v p e
pair3Lists1Val srcf hdrf stv1 stv2 stv3 stv4 = do
  v1 <- sequence stv1
  let fl1 = pure . coerce . pfst <$> v1
      sl1 = pure . coerce . psnd <$> v1
  pair2Lists1Val (srcf fl1) (hdrf sl1) stv2 stv3 stv4

pair1Val3Lists
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    , Coercible e e', Coercible e e''
    )
  => (SrcState r a'  -> [SrcState s b' ] -> [(SrcState t c' , SrcState u d' )] -> SrcState v e')
  -> (HdrState r a'' -> [HdrState s b''] -> [(HdrState t c'', HdrState u d'')] -> HdrState v e'')
  -> PairState v p a
  -> [PairState v p b]
  -> [(PairState v p c, PairState v p d)]
  -> PairState v p e
pair1Val3Lists srcf hdrf stv1 stv2 stv34 = do
  v1 <- stv1
  v2 <- sequence stv2
  v3 <- mapM fst stv34
  v4 <- mapM snd stv34
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
      fv2 = pure . coerce . pfst <$> v2
      sv2 = pure . coerce . psnd <$> v2
      fv3 = pure . coerce . pfst <$> v3
      sv3 = pure . coerce . psnd <$> v3
      fv4 = pure . coerce . pfst <$> v4
      sv4 = pure . coerce . psnd <$> v4
  p1 <- coerce <$> srcf fv1 fv2 (zip fv3 fv4)
  p2 <- coerce <$> hdrf sv1 sv2 (zip sv3 sv4)
  pure $ pair p1 p2

pair2Vals3Lists
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    , Coercible e e', Coercible e e''
    , Coercible f f', Coercible f f''
    )
  => (SrcState r a'  -> SrcState s b'  -> [SrcState t c']  -> [(SrcState u d' , SrcState v e')] -> SrcState w f')
  -> (HdrState r a'' -> HdrState s b'' -> [HdrState t c''] -> [(HdrState u d'', HdrState v e'')] -> HdrState w f'')
  -> PairState w p a
  -> PairState w p b
  -> [PairState w p c]
  -> [(PairState w p d, PairState w p e)]
  -> PairState w p f
pair2Vals3Lists srcf hdrf stv1 stv2 stv3 stv45 = do
  v1 <- stv1
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
  pair1Val3Lists (srcf fv1) (hdrf sv1) stv2 stv3 stv45

pairVal2ListsVal
  ::
    ( Pair p
    , Coercible a a', Coercible a a''
    , Coercible b b', Coercible b b''
    , Coercible c c', Coercible c c''
    , Coercible d d', Coercible d d''
    , Coercible e e', Coercible e e''
    )
  => (SrcState r a'  -> [SrcState s b']  -> [SrcState t c']  -> SrcState u d' -> SrcState v e')
  -> (HdrState r a'' -> [HdrState s b''] -> [HdrState t c''] -> HdrState u d'' -> HdrState v e'')
  -> PairState v p a
  -> [PairState v p b]
  -> [PairState v p c]
  -> PairState v p d
  -> PairState v p e
pairVal2ListsVal srcf hdrf stv1 stv2 stv3 stv4 = do
  v1 <- stv1
  let fv1 = pure $ coerce $ pfst v1
      sv1 = pure $ coerce $ psnd v1
  pair2Lists1Val (srcf fv1) (hdrf sv1) stv2 stv3 stv4

-----------------
-- Source File --
-----------------

newtype CppSrcCode a = CPPSC {unCPPSC :: a} deriving Eq

instance Functor CppSrcCode where
  fmap f (CPPSC x) = CPPSC (f x)

instance Applicative CppSrcCode where
  pure = CPPSC
  (CPPSC f) <*> (CPPSC x) = CPPSC (f x)

instance Monad CppSrcCode where
  CPPSC x >>= f = f x

newtype CppSProg = CppSProg {cppSProg :: ProgData}
newtype CppSFile = CppSFile {cppSFile :: FileData}
newtype CppSMod = CppSMod {cppSMod  :: ModData}
newtype CppSClass = CppSClass {cppSClass :: Doc}
newtype CppSStateVar = CppSSV {cppSStateVar :: StateVarData}
newtype CppSMethod = CppSMthd {cppSMethod :: MethodData}
newtype CppSAttachment = CppSAttch {cppSAttachment :: AttachmentData}
newtype CppSVisibility = CppSVis {cppSVis :: (Doc, VisibilityTag)}
newtype CppSParam = CppSParam {cppSParam :: ParamData}
newtype CppSBody = CppSBody {cppSBody :: Doc}
newtype CppSBlock = CppSBlock {cppSBlock :: Doc}
newtype CppSStatement = CppSStmt {cppSStmt :: (Doc, Terminator)}
newtype CppSVar = CppSVar {cppSVar :: VarData}
newtype CppSScope = CppSScp {cppSScp :: ScopeData}
newtype CppSVal = CppSVal {cppSVal :: ValData}
newtype CppSBinder = CppSBind {cppSBind :: BinderD}
newtype CppSType = CppSType {cppSType :: TypeData}

instance OOProg CppSrcCode CppSProg CppSFile CppSMod CppSClass CppSStateVar CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSBlock CppSStatement CppSVar CppSScope CppSVal CppSBinder CppSType
instance CommonRenderSym CppSrcCode CppSMethod CppSVisibility CppSParam CppSBody CppSBlock CppSStatement CppSVar CppSScope CppSVal CppSBinder CppSType
instance OORenderSym CppSrcCode CppSFile CppSMod CppSClass CppSStateVar CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSBlock CppSStatement CppSVar CppSScope CppSVal CppSBinder CppSType

instance ProgramSym CppSrcCode CppSProg CppSFile where
  prog n st = onStateList
    (onCodeList (CppSProg . progD n st)) .
    fmap (zoom lensGStoFS . fmap (fmap cppSFile))

instance FileSym CppSrcCode CppSFile CppSMod where
  fileDoc m = do
    modify (setFileType Source)
    G.fileDoc cppSrcExt m

  docMod = CP.doxMod cppSrcExt

instance RenderFile CppSrcCode CppSFile CppSMod CppSStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    cmt <- cmt'
    let m = unCPPSC fl
    mn <- getCurrMain
    pure $ pure $ if mn
      then CppSFile $ R.commentedMod (cppSFile m) cmt
      else m

  fileFromData = G.fileFromData (fmap . (\f -> CppSFile . fileD f . cppSMod))

instance ImportSym CppSrcCode CppSStatement where
  langImport n = pure $ CppSStmt (inc <+> angles (text n), Empty)
  modImport n = pure $ CppSStmt
    (inc <+> doubleQuotedText (addExt cppHdrExt n), Empty)

instance AttachmentSym CppSrcCode CppSAttachment where
  classLevel = pure $ CppSAttch $ ad ClassLevel R.classLevel
  instanceLevel = pure $ CppSAttch $ ad InstanceLevel R.instanceLevel

instance PermElim CppSrcCode CppSAttachment where
  perm = attachmentDoc . cppSAttachment . unCPPSC
  binding = attachment . cppSAttachment . unCPPSC

instance BodySym CppSrcCode CppSBody CppSBlock where
  body = onStateList (onCodeList (CppSBody . R.body . fmap cppSBlock))

  addComments s = onStateValue (onCodeValue (CppSBody . R.addComments s commentStart . cppSBody))

instance RenderBody CppSrcCode CppSBody where
  multiBody = fmap (fmap CppSBody) . G.multiBody

instance BodyElim CppSrcCode CppSBody where
  body = cppSBody . unCPPSC

instance BlockSym CppSrcCode CppSBlock CppSStatement where
  block = fmap (fmap CppSBlock) . G.block

instance RenderBlock CppSrcCode CppSBlock where
  multiBlock = fmap (fmap CppSBlock) . G.multiBlock

instance BlockElim CppSrcCode CppSBlock where
  block = cppSBlock . unCPPSC

instance TypeSym CppSrcCode CppSType where
  bool = cppBoolType
  int = CP.int
  float = C.float
  double = C.double
  char = C.char
  string = do
    modify (addUsing cppString . addLangImportVS cppString)
    CP.string
  infile = do
    modify (addUsing cppInfile)
    cppInfileType
  outfile = do
    modify (addUsing cppOutfile)
    cppOutfileType
  referenceType = cppReferenceType
  listType t = do
    modify (addUsing vector . addLangImportVS vector)
    C.listType vector t
  setType t = do
    modify (addUsing cppSet . addLangImportVS cppSet)
    C.setType cppSet t
  arrayType = listType
  innerType = CG.innerType
  funcType = cppFuncType
  void = C.void

instance OOTypeSym CppSrcCode CppSType where
  obj n = do
    cn <- zoom lensVStoMS getClassName
    if cn == n then G.obj n else
      getClassMap >>= (\cm -> maybe id ((>>) . modify . addModuleImportVS)
        (Map.lookup n cm) (G.obj n))

instance RenderType CppSrcCode CppSType where
  multiType _ = error $ C.multiTypeError cppName
  typeFromData t s d = pure $ pure $ CppSType $ td t s d

instance TypeElim CppSrcCode CppSType where
  getCodeType = cType . cppSType . unCPPSC

instance TypeString CppSrcCode CppSType where
  getTypeString = typeString . cppSType . unCPPSC

instance InternalTypeElim CppSrcCode CppSType where
  type' = typeDoc . cppSType . unCPPSC

instance ScopeSym CppSrcCode CppSScope where
  global = fmap CppSScp CP.global
  mainFn = local
  local = fmap CppSScp G.local

instance ScopeElim CppSrcCode CppSScope where
  scopeData = unCPPSC

instance VariableSym CppSrcCode CppSVar CppSType where
  var          = G.var
  constant     = var
  extVar l n t = modify (addModuleImportVS l) >> var n t

instance OOVariableSym CppSrcCode CppSVar CppSVal CppSType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess c' v'= do
    c <- c'
    v <- v'
    vfd <- varFromData
      (variableBind v) (getTypeString c `nmSpcAccess` variableName v)
      (toState $ variableType v) (cppClassVarAccess (type' c) (RC.variable v))
    toState $ classVarAccessCheck vfd
  extClassVarAccess c v = do
    t <- c
    cm <- getClassMap
    maybe id ((>>) . modify . addModuleImportVS)
      (Map.lookup (getTypeString t) cm) $ classVarAccess (pure t) v
  instanceVarAccess ob vr = do
    ob' <- ob
    vr' <- vr
    let objTp = getCodeType $ valueType ob'
    case objTp of
      (Reference _) -> let
          instanceVarAccess' ClassLevel = error
            "Cannot access class-level variables through an object, use classVarAccess instead"
          instanceVarAccess' InstanceLevel = mkVar
            (render (RC.value ob') P.<> ptrAccess P.<> variableName vr')
            (variableType vr') (RC.value ob' <> ptrAccess' <> RC.variable vr')
        in instanceVarAccess' (variableBind vr')
      _ -> G.instanceVarAccess ob vr

instance SelfSym CppSrcCode CppSVar where
  self = do
    l <- zoom lensVStoMS getClassName
    mkStateVar R.this (referenceType $ obj l) R.this'

instance VariableElim CppSrcCode CppSVar CppSType where
  variableName = varName . cppSVar . unCPPSC
  variableType = onCodeValue (CppSType . varType . cppSVar)

instance InternalVarElim CppSrcCode CppSVar where
  variableBind = varBind . cppSVar . unCPPSC
  variable = varDoc . cppSVar . unCPPSC

instance RenderVariable CppSrcCode CppSVar CppSType where
  varFromData b n t' d = do
    t <- t'
    toState $ on2CodeValues (CppSVar .: vard b n) (fmap cppSType t) (toCode d)

instance ValueSym CppSrcCode CppSVal CppSType where
  valueType = fmap (CppSType . valType . cppSVal)

instance Argument CppSrcCode CppSVal where
  pointerArg = id

instance Literal CppSrcCode CppSVal CppSType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = C.litFloat
  litInt = G.litInt
  litString = G.litString
  litArray = CP.litArray braces
  litSet = cppLitSet setType
  litList = CP.litArray braces

instance MathConstant CppSrcCode CppSVal where
  pi = do
    modify (addDefine mathDefines)
    addMathHImport (mkStateVal double cppPi)

instance VariableValue CppSrcCode CppSVar CppSVal where
  valueOf = G.valueOf

instance CommandLineArgs CppSrcCode CppSVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = mkStateVal argvType (text argv)
  argExists i = listSize argsList ?> litInt (fromIntegral $ i+1)

instance NumericExpression CppSrcCode CppSVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExpr cppSqrtOp
  (#|) = unExpr cppAbsOp
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) = binExpr G.divideOp
  (#%) = binExpr G.moduloOp
  (#^) = binExpr' $ addMathHImport cppPowerOp

  log = unExpr cppLogOp
  ln = unExpr cppLnOp
  exp = unExpr cppExpOp
  sin = unExpr cppSinOp
  cos = unExpr cppCosOp
  tan = unExpr cppTanOp
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExpr cppAsinOp
  arccos = unExpr cppAcosOp
  arctan = unExpr cppAtanOp
  floor = unExpr cppFloorOp
  ceil = unExpr cppCeilOp

instance BooleanExpression CppSrcCode CppSVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison CppSrcCode CppSVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression CppSrcCode CppSVar CppSVal CppSBinder CppSType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs l n t vs ns = do
    modify (addModuleImportVS l)
    funcAppMixedArgs n t vs ns
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda cppLambda

  notNull v = v

instance OOValueExpression CppSrcCode CppSVar CppSVal CppSType where
  newObjMixedArgs = G.newObjMixedArgs ""
  extNewObjMixedArgs l t vs ns = do
    modify (addModuleImportVS l)
    newObjMixedArgs t vs ns
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue CppSrcCode CppSVar CppSVal CppSType where
  inputFunc = addIOStreamImport $ mkStateVal string (text cin)
  printFunc = addIOStreamImport $ mkStateVal void (text cout)
  printLnFunc = addIOStreamImport $ mkStateVal void (text cout)
  printFileFunc = on2StateWrapped (\vt w -> mkVal vt (RC.value w)) void
  printFileLnFunc = on2StateWrapped (\vt w -> mkVal vt (RC.value w)) void

  cast = cppCast

  call = CP.call' cppName

  valFromData p i t' d = do
    t <- t'
    toState $ on2CodeValues (CppSVal .: vd p i) (fmap cppSType t) (toCode d)

instance ValueElim CppSrcCode CppSVal where
  valuePrec = valPrec . cppSVal . unCPPSC
  valueInt = valInt . cppSVal . unCPPSC
  value = val . cppSVal . unCPPSC

instance InternalValueExp CppSrcCode CppSVar CppSVal CppSType where
  objMethodCallMixedArgs' fn tp ob posArgs nmArgs = do
    ob' <- ob
    let objTp = getCodeType $ valueType ob'
    case objTp of
      (Reference _) -> RC.call Nothing (Just $ RC.value ob' <> ptrAccess') fn tp posArgs nmArgs
      _ -> G.objMethodCall fn tp ob posArgs nmArgs
  classMethodCallMixedArgs' f t cls vs ns = do
    c <- cls
    RC.call Nothing (Just $ type' c <> text nmSpc) f t vs ns

instance OOFunctionSym CppSrcCode CppSVal CppSType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure $ unCPPSC f)

instance GetSet CppSrcCode CppSVar CppSVal where
  get = G.get
  set = G.set

instance IndexTranslator CppSrcCode CppSVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference CppSrcCode CppSVal where
  makeRef vl = do
    vl' <- vl
    let vlTyp = getCodeType $ valueType vl'
        vlDoc = RC.value vl'
    mkStateVal (convTypeOO $ Reference vlTyp) (cppPtr <> vlDoc)
  maybeDeref vl = do
    vl' <- vl
    let vlTyp = getCodeType $ valueType vl'
        vlDoc = RC.value vl'
    case vlTyp of
      (Reference tp) -> mkStateVal (convTypeOO tp) (cppDeref <> vlDoc)
      _ -> vl

instance Array CppSrcCode CppSVar CppSVal where
  arrayElem = G.arrayElem
  arrayLength = listSize
  arrayCopy = id -- C++ automatically copies std::vectors on assignment

instance List CppSrcCode CppSVal where
  -- TODO [Brandon Bosman, 06/10/2026]: Check if the cast is really necessary
  listSize v = cast int (C.listSize "size" v)
  listAccess = G.listAccess unCPPSC
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf l v = addAlgorithmImportVS $ cppsIndexFunc l v #- iterBegin l

instance ListStatement CppSrcCode CppSStatement CppSVal where
  listAdd list idx vl = valStmt $
    objMethodCall void list cppListAdd [iterBegin list #+ idx, vl]
  listAppend = CG.listAppend cppListAppend
  listSet list idx vl = do
    listAccessVal <- zoom lensMStoVS (listAccess list idx)
    let listAccessVar =
          mkVar (render $ RC.value listAccessVal) (valueType listAccessVal) (RC.value listAccessVal)
    listAccessVar &= vl

instance Set CppSrcCode CppSVal where
  contains = CP.containsInt cppIndex cppIterEnd
  setAdd = CP.setMethodCall cppListAdd
  setRemove = CP.setMethodCall cppListRemove
  setUnion = error "not done yet"

instance InternalList CppSrcCode CppSBlock CppSVar CppSVal where
  listSlice' = M.listSlice

instance InternalGetSet CppSrcCode CppSVar CppSVal CppSType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc CppSrcCode CppSVal CppSType where
  listAccessFunc = CP.listAccessFunc' cppListAccess

instance BinderSym CppSrcCode CppSBinder CppSType where
  binder nm tp = onCodeValue (CppSBind . bindFormD nm) <$> fmap (fmap cppSType) tp

instance BinderElim CppSrcCode CppSBinder CppSType where
  binderName = bindName . cppSBind . unCPPSC
  binderType = onCodeValue (CppSType . bindType . cppSBind)

instance InternalBinderElim CppSrcCode CppSBinder where
  binderElim = text . bindName . cppSBind . unCPPSC

instance RenderFunction CppSrcCode CppSType where
  funcFromData d = onStateValue (onCodeValue ((`fd` d) . cppSType))

instance FunctionElim CppSrcCode CppSType where
  functionType = onCodeValue (CppSType . fType)

instance InternalAssignStmt CppSrcCode CppSStatement CppSVar CppSVal where
  multiAssign _ _ = error $ C.multiAssignError cppName

instance InternalIOStmt CppSrcCode CppSStatement CppSVal where
  printSt nl _ = cppPrint nl

instance InternalControlStmt CppSrcCode CppSStatement CppSVal where
  multiReturn _ = error $ C.multiReturnError cppName

instance RenderStatement CppSrcCode CppSStatement where
  loopStmt s' = do
    s <- s'
    pure $ pure $ CppSStmt (preStatement s, Empty)

instance StatementElim CppSrcCode CppSStatement where
  statement = C.statement
  preStatement = fst . cppSStmt . unCPPSC

instance StatementTerm CppSrcCode CppSStatement where
  statementTerm = snd . cppSStmt . unCPPSC

instance EmptyStatement CppSrcCode CppSStatement where
  emptyStmt = pure $ pure $ CppSStmt (empty, Empty)
instance MultiStatement CppSrcCode CppSStatement where
  multi = onStateList (onCodeList (CppSStmt . R.multiStmt . fmap cppSStmt))
instance ValueStatement CppSrcCode CppSStatement CppSVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    pure $ pure $ CppSStmt (RC.value v, Semi)

instance AssignStatement CppSrcCode CppSStatement CppSVar CppSVal where
  assign vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    pure $ pure $ CppSStmt (R.assign vr v, Semi)
  (&-=) vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    pure $ pure $ CppSStmt (R.subAssign vr v, Semi)
  (&+=) vr' v'= do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    pure $ pure $ CppSStmt (R.addAssign vr v, Semi)
  (&++) vr' = do
    vr <- zoom lensMStoVS vr'
    pure $ pure $ CppSStmt (R.increment vr, Semi)
  (&--) vr' = do
    vr <- zoom lensMStoVS vr'
    pure $ pure $ CppSStmt (R.decrement vr, Semi)

instance DeclStatement CppSrcCode CppSBody CppSStatement CppSVar CppSScope CppSVal where
  -- TODO [Brandon Bosman, 05/29/2026]: consider re-enabling `varDec` for arrays
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    let tp = (cType . cppSType . unCPPSC . variableType) v
    case tp of
      (Array _) -> error "Can't use `varDec` for C++ arrays; use `arrayDec`"
      _         -> do
        G.varDecInit unCPPSC v (fmap cppSScp scp)
        pure $ pure $ CppSStmt
          ( attachmentDoc (unCPPSC (cppSAttachment <$> attachmentTag (variableBind v))) <+>
            type' (variableType v) <+>
            RC.variable v
          , Semi)
  varDecDef vr scp vl' = do
    vDec <- varDec vr scp
    vl <- zoom lensMStoVS vl'
    pure $ pure $ CppSStmt (preStatement vDec <+> equals <+> RC.value vl, Semi)
  setDec = varDec
  setDecDef = varDecDef
  listDec n vr scp = do
    let szDoc = parens (text $ show n)
    vDec <- varDec vr scp
    pure $ pure $ CppSStmt (preStatement vDec <> szDoc, Semi)
  listDecDef = cppsListDecDef cppListDecDefDoc
  arrayDec n _ vr scp = do
    decBase <- arrayDecBase vr scp
    let sz' = litInt n :: VS (CppSrcCode CppSVal)
    sz <- zoom lensMStoVS sz'
    pure $ pure $ CppSStmt (decBase <> parens (RC.value sz), Semi)
  arrayDecDef vr scp vals = do
    decBase <- arrayDecBase vr scp
    vs <- mapM (zoom lensMStoVS) vals
    pure $ pure $ CppSStmt (decBase <+> braces (valueList vs), Semi)
  constDecDef vr' scp vl' = do
    vr <- zoom lensMStoVS vr'
    vl <- zoom lensMStoVS vl'
    G.varDecInit unCPPSC vr (fmap cppSScp scp)
    pure $ pure $ CppSStmt (renderConstDecDef vr vl, Semi)
  funcDecDef = cppFuncDecDef

instance OODeclStatement CppSrcCode CppSStatement CppSVar CppSScope CppSVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole CppSrcCode CppSStatement CppSVal where
  print      = G.print False Nothing printFunc
  printLn    = G.print True  Nothing printLnFunc
  printStr   = G.print False Nothing printFunc   . litString
  printStrLn = G.print True  Nothing printLnFunc . litString

instance ReadConsole CppSrcCode CppSStatement CppSVar where
  getInput v = cppInput v inputFunc
  discardInput = addAlgorithmImport $ addLimitsImport $ cppDiscardInput '\n'
    inputFunc

instance FileHandling CppSrcCode CppSStatement CppSVar CppSVal where
  openFileR = cppOpenFile cppR
  openFileW = cppOpenFile cppW
  openFileA = cppOpenFile cppA
  closeFile = G.closeFile cppClose

instance PrintFile CppSrcCode CppSStatement CppSVal where
  printFile f      = G.print False (Just f) (printFileFunc f)
  printFileLn f    = G.print True  (Just f) (printFileLnFunc f)
  printFileStr f   = G.print False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = G.print True  (Just f) (printFileLnFunc f) . litString

instance ReadFile CppSrcCode CppSStatement CppSVar CppSVal where
  getFileInput f v = cppInput v f
  discardFileInput f = addAlgorithmImport $ addLimitsImport $
    cppDiscardInput ' ' f
  getFileInputLine f v = valStmt $ getLineFunc f (valueOf v)
  discardFileLine f = addLimitsImport $ cppDiscardInput '\n' f
  getFileInputAll f v = do
    v' <- zoom lensMStoVS v
    scpData <- getVarScope $ variableName v'
    let scp = convScope scpData
        l_line = "nextLine"
        var_line = var l_line string
        v_line = valueOf var_line
    multi [varDec var_line scp,
      while (getLineFunc f v_line)
        (oneLiner $ listAppend (valueOf v) v_line)]

instance StringStatement CppSrcCode CppSStatement CppSVar CppSVal where
  stringSplit d vnew s = do
    vn <- zoom lensMStoVS vnew
    scpData <- getVarScope $ variableName vn
    let scp = convScope scpData
        l_ss = "ss"
        var_ss = var l_ss (obj stringstream)
        v_ss = valueOf var_ss
        l_word = "word"
        var_word = var l_word string
        v_word = valueOf var_word
    modify (addLangImport sstream) >> multi [
        valStmt $ valueOf vnew $. clearFunc,
        varDec var_ss scp,
        valStmt $ cppsStrFunc v_ss s,
        varDec var_word scp,
        while (getLine3ArgFunc v_ss v_word d)
          (oneLiner $ listAppend (valueOf vnew) v_word)
      ]

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement CppSrcCode CppSStatement CppSVar CppSVal where
  inOutCall = cppInOutCall funcApp
  extInOutCall m = cppInOutCall (extFuncApp m)

instance OOFuncAppStatement CppSrcCode CppSStatement CppSVar CppSVal where
  selfInOutCall = cppInOutCall selfMethodCall

instance CommentStatement CppSrcCode CppSStatement where
  comment c = pure $ pure $ CppSStmt (R.comment c commentStart, Empty)

instance ControlStatement CppSrcCode CppSBody CppSStatement CppSVar CppSVal where
  break = pure $ pure $ CppSStmt (R.break, Semi)
  continue = pure $ pure $ CppSStmt (R.continue, Semi)

  returnStmt v' = do
    v <- zoom lensMStoVS v'
    pure $ pure $ CppSStmt (R.return' [v], Semi)

  throw msg' = do
    msg <- zoom lensMStoVS (litString msg')
    pure $ pure $ CppSStmt (cppThrowDoc msg, Semi)

  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    pure $ pure $ CppSStmt
      (G.ifCond parens bodyStart G.defaultOptSpace elseIfLabel bodyEnd empty condPair' elseSec,
      Empty)
  switch val' cases' dflt' = do
    brk <- break
    val <- zoom lensMStoVS val'
    vals <- mapM (zoom lensMStoVS . fst) cases'
    bods <- mapM snd cases'
    dflt <- dflt'
    pure $ pure $ CppSStmt (R.switch parens brk val dflt (zip vals bods), Semi)

  ifExists _ ifBody _ = do
    ifb <- ifBody
    pure $ pure $ CppSStmt (RC.body ifb, Empty) -- All variables are initialized in C++

  for initial' vGuard' update' bod' = do
    initial <- loopStmt initial'
    vGuard <- zoom lensMStoVS vGuard'
    update <- loopStmt update'
    bod <- bod'
    pure $ pure $ CppSStmt
      (C.for
       (preStatement initial)
       (RC.value vGuard)
       (preStatement update)
       (RC.body bod)
      , Empty)
  forRange = M.forRange
  forEach = cppForEach bodyStart bodyEnd (text cppFor) (text cppIn)
  while val' bod' = do
    val <- zoom lensMStoVS val'
    bod <- bod'
    pure $ pure $ CppSStmt
      (C.while parens bodyStart bodyEnd (RC.value val) (RC.body bod),
      Empty)

  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    pure $ pure $ CppSStmt (cppTryCatch try catch, Empty)

  assert condition errorMessage = do
    addCAssertImport $ do
      cond <- zoom lensMStoVS condition
      errMsg <- zoom lensMStoVS errorMessage
      pure $ pure $ CppSStmt (cppAssert cond errMsg, Empty)

instance ObserverPattern CppSrcCode CppSStatement CppSType where
  notifyObservers = M.notifyObservers

instance StrategyPattern CppSrcCode CppSBody CppSBlock CppSVar CppSVal where
  runStrategy = fmap (fmap CppSBlock) .:: M.runStrategy

instance VisibilitySym CppSrcCode CppSVisibility where
  private = pure $ CppSVis (R.private, Priv)
  public = pure $ CppSVis (R.public, Pub)

instance RenderVisibility CppSrcCode CppSVisibility where
  visibilityFromData s d = pure $ CppSVis (d, s)

instance VisibilityElim CppSrcCode CppSVisibility where
  visibility = fst . cppSVis . unCPPSC

instance MethodTypeSym CppSrcCode CppSType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym CppSrcCode CppSType where
  construct = G.construct

instance ParameterSym CppSrcCode CppSParam CppSVar where
  param = G.param R.param
  pointerParam = G.param cppPointerParamDoc

instance RenderParam CppSrcCode CppSParam CppSVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (CppSParam .: pd) (fmap cppSVar v) (toCode d)

instance ParamElim CppSrcCode CppSParam CppSType where
  parameterName = variableName . onCodeValue (CppSVar . paramVar . cppSParam)
  parameterType = variableType . onCodeValue (CppSVar . paramVar . cppSParam)
  parameter = paramDoc . cppSParam . unCPPSC

instance MethodSym CppSrcCode CppSMethod CppSVisibility CppSParam CppSBody CppSVar CppSType where
  docMain b = commentedFunc (docComment $ toState $ functionDox mainDesc
    [(argc, argcDesc), (argv, argvDesc)] [mainReturnDesc]) (mainFunction b)
  function = G.function
  mainFunction b = intFunc
    True mainFunc public classLevel (mType int) [param argcVar, param argvVar]
    (on2StateValues
      (on2CodeValues (CppSBody .: appendToBody . cppSBody))
      b
      (fmap (fmap cppSStmt) $ returnStmt $ litInt 0)
    )
    where argcVar = var argc int
          argvVar = do
            t <- typeFromData (List String)
              (constDec P.<> " " P.<> C.charRender) (constDec' <+> text
              C.charRender)
            mkVar argv t (cppDeref <> text argv <> array')
  docFunc = CP.doxFunc

  inOutFunc n s = cppsInOut (function n s)
  docInOutFunc n s = CP.docInOutFunc (inOutFunc n s)

instance OOMethodSym CppSrcCode CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSVar CppSVal CppSType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor = cppConstructor

  inOutMethod n s p = cppsInOut (method n s p)
  docInOutMethod n s p = CP.docInOutFunc (inOutMethod n s p)

instance RenderMethod CppSrcCode CppSMethod CppSStatement where
  commentedFunc s m = fmap CppSMthd <$>
    cppCommentedFunc Source s (fmap (fmap cppSMethod) m)

  mthdFromData s d = pure $ pure $ CppSMthd $ mthd s d

instance OORenderMethod CppSrcCode CppSMethod CppSAttachment CppSVisibility CppSParam CppSBody CppSType where
  intMethod m n s _ t ps b = do
    modify (if m then setCurrMain else id)
    c <- getClassName
    cppsIntFunc (cppsMethod [] n c) s t ps b
  intFunc m n s _ t ps b = do
    modify (if m then setCurrMainFunc m . setCurrMain else id)
    cppsIntFunc (cppsFunction n) s t ps b
  destructor = error $ CP.destructorError cppName

instance MethodElim CppSrcCode CppSMethod where
  method = mthdDoc . cppSMethod . unCPPSC

instance StateVarSym CppSrcCode CppSStateVar CppSAttachment CppSVisibility CppSVar CppSVal where
  stateVar s _ _ = pure $ pure $ CppSSV $ svd (snd (cppSVis $ unCPPSC s)) empty
  stateVarDef = cppsStateVarDef empty
  constVar s = cppsStateVarDef constDec' s classLevel

instance StateVarElim CppSrcCode CppSStateVar where
  stateVar = stVar . cppSStateVar . unCPPSC

instance ClassSym CppSrcCode CppSClass CppSStateVar CppSMethod where
  buildClass = G.buildClass cppInheritFunc
  extraClass = CP.extraClass cppInheritFunc
  implementingClass = G.implementingClass cppImplementsFunc

  docClass = CP.doxClass

instance RenderClass CppSrcCode CppSClass CppSStateVar CppSMethod CppSVisibility CppSStatement where
  intClass n _ _ vs cs fs = do
    modify (setClassName n)
    on2StateLists cppsClass vs (zoom lensCStoMS <$> cs P.<> fs)
  commentedClass _ cs = cs

instance ClassElim CppSrcCode CppSClass where
  class' = cppSClass . unCPPSC

instance ModuleSym CppSrcCode CppSMod CppSClass CppSMethod where
  buildModule n is ms cs = CP.buildModule n (do
    ds <- getDefines
    lis <- getLangImports
    libis <- getLibImports
    mis <- getModuleImports
    us <- getUsing
    mn <- getCurrMain
    pure $ vibcat [
      if mn && length ms + length cs == 1 then empty else statement $ mi n,
      vcat ((define <+>) . text <$> ds),
      vcat (statement . li <$> lis),
      vcat (statement . mi <$> (sort (is P.<> libis) P.<> mis)),
      vcat (usingNameSpace std . Just <$> us)])
    (pure empty) (pure empty) ms cs
    where mi, li :: Label -> CppSrcCode CppSStatement
          mi = modImport
          li = langImport

instance RenderMod CppSrcCode CppSMod where
  modFromData n = G.modFromData n (toCode . CppSMod . md n)
  updateModuleDoc f = onCodeValue (CppSMod . updateMod f . cppSMod)

instance ModuleElim CppSrcCode CppSMod where
  module' = modDoc . cppSMod . unCPPSC

instance BlockCommentSym CppSrcCode CppSStatement where
  blockComment lns = pure $ CppSStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = fmap (\lns -> pure $
    CppSStmt (R.docCmt lns docCmtStart blockCmtEnd, Empty))

-----------------
-- Header File --
-----------------

newtype CppHdrCode a = CPPHC {unCPPHC :: a} deriving Eq

instance Functor CppHdrCode where
  fmap f (CPPHC x) = CPPHC (f x)

instance Applicative CppHdrCode where
  pure = CPPHC
  (CPPHC f) <*> (CPPHC x) = CPPHC (f x)

instance Monad CppHdrCode where
  CPPHC x >>= f = f x

newtype CppHProg = CppHProg {cppHProg :: ProgData}
newtype CppHFile = CppHFile {cppHFile :: FileData}
newtype CppHMod = CppHMod {cppHMod  :: ModData}
newtype CppHClass = CppHClass {cppHClass :: Doc}
newtype CppHStateVar = CppHSV {cppHStateVar :: StateVarData}
newtype CppHMethod = CppHMthd {cppHMethod :: MethodData}
newtype CppHAttachment = CppHAttch {cppHAttachment :: AttachmentData}
newtype CppHVisibility = CppHVis {cppHVis :: (Doc, VisibilityTag)}
newtype CppHParam = CppHParam {cppHParam :: ParamData}
newtype CppHBody = CppHBody {cppHBody :: Doc}
newtype CppHBlock = CppHBlock {cppHBlock :: Doc}
newtype CppHStatement = CppHStmt {cppHStmt :: (Doc, Terminator)}
newtype CppHVar = CppHVar {cppHVar :: VarData}
newtype CppHScope = CppHScp {cppHScp :: ScopeData}
newtype CppHVal = CppHVal {cppHVal :: ValData}
newtype CppHBinder = CppHBind {cppHBind :: BinderD}
newtype CppHType = CppHType {cppHType :: TypeData}

instance OOProg CppHdrCode CppHProg CppHFile CppHMod CppHClass CppHStateVar CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHBlock CppHStatement CppHVar CppHScope CppHVal CppHBinder CppHType
instance CommonRenderSym CppHdrCode CppHMethod CppHVisibility CppHParam CppHBody CppHBlock CppHStatement CppHVar CppHScope CppHVal CppHBinder CppHType
instance OORenderSym CppHdrCode CppHFile CppHMod CppHClass CppHStateVar CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHBlock CppHStatement CppHVar CppHScope CppHVal CppHBinder CppHType

instance ProgramSym CppHdrCode CppHProg CppHFile where
  prog n st = onStateList
    (onCodeList (CppHProg . progD n st)) .
    fmap (zoom lensGStoFS . fmap (fmap cppHFile))

instance FileSym CppHdrCode CppHFile CppHMod where
  fileDoc mdl = do
    modify (setFileType Header)
    m <- mdl
    nm <- getModuleName
    let fp = addExt cppHdrExt nm
        updm = updateModuleDoc
                 (\d -> emptyIfEmpty d
                   (vibcat
                     [ RC.block $ fmap (CppHBlock . cpphtop) m
                     , d
                     , endif
                     ]
                   )
                 )
                 m
    fileFromData fp (toState updm)

  docMod = CP.doxMod cppHdrExt

instance RenderFile CppHdrCode CppHFile CppHMod CppHStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    cmt <- cmt'
    let m = unCPPHC fl
    pure $ pure $ if isEmpty (RC.module' (pure $ CppHMod $ fileMod (cppHFile m) :: CppHdrCode CppHMod))
      then m
      else CppHFile $ R.commentedMod (cppHFile m) cmt

  fileFromData = G.fileFromData (fmap . (\f -> CppHFile . fileD f . cppHMod))

instance ImportSym CppHdrCode CppHStatement where
  langImport n = pure $ CppHStmt (inc <+> angles (text n), Empty)
  modImport n = pure $ CppHStmt (inc <+> doubleQuotedText (addExt cppHdrExt n), Empty)

instance AttachmentSym CppHdrCode CppHAttachment where
  classLevel = pure $ CppHAttch $ ad ClassLevel R.classLevel
  instanceLevel = pure $ CppHAttch $ ad InstanceLevel R.instanceLevel

instance PermElim CppHdrCode CppHAttachment where
  perm = attachmentDoc . cppHAttachment . unCPPHC
  binding = attachment . cppHAttachment . unCPPHC

instance BodySym CppHdrCode CppHBody CppHBlock where
  body _ = pure $ pure $ CppHBody empty

  addComments _ _ = pure $ pure $ CppHBody empty

instance RenderBody CppHdrCode CppHBody where
  multiBody = fmap (fmap CppHBody) . G.multiBody

instance BodyElim CppHdrCode CppHBody where
  body = cppHBody . unCPPHC

instance BlockSym CppHdrCode CppHBlock CppHStatement where
  block _ = pure $ pure $ CppHBlock empty

instance RenderBlock CppHdrCode CppHBlock where
  multiBlock = fmap (fmap CppHBlock) . G.multiBlock

instance BlockElim CppHdrCode CppHBlock where
  block = cppHBlock . unCPPHC

instance TypeSym CppHdrCode CppHType where
  bool = cppBoolType
  int = CP.int
  float = C.float
  double = C.double
  char = C.char
  string = do
    modify (addHeaderUsing cppString . addHeaderLangImport cppString)
    CP.string
  infile = do
    modify (addHeaderUsing cppInfile)
    cppInfileType
  outfile = do
    modify (addHeaderUsing cppOutfile)
    cppOutfileType
  referenceType = cppReferenceType
  listType t = do
    modify (addHeaderUsing vector . addHeaderLangImport vector)
    C.listType vector t
  setType t = do
    modify (addHeaderUsing cppSet . addHeaderLangImport cppSet)
    C.setType cppSet t
  arrayType = listType
  innerType = CG.innerType
  funcType = CS.funcType
  void = C.void

instance OOTypeSym CppHdrCode CppHType where
  obj n = getClassMap >>= (\cm -> maybe id ((>>) . modify . addHeaderModImport)
    (Map.lookup n cm) $ G.obj n)

instance TypeElim CppHdrCode CppHType where
  getCodeType = cType . cppHType . unCPPHC

instance TypeString CppHdrCode CppHType where
  getTypeString = typeString . cppHType . unCPPHC

instance RenderType CppHdrCode CppHType where
  multiType _ = error $ C.multiTypeError cppName
  typeFromData t s d = pure $ pure $ CppHType $ td t s d

instance InternalTypeElim CppHdrCode CppHType where
  type' = typeDoc . cppHType . unCPPHC

instance ScopeSym CppHdrCode CppHScope where
  global = fmap CppHScp CP.global
  mainFn = local
  local = fmap CppHScp G.local

instance ScopeElim CppHdrCode CppHScope where
  scopeData = unCPPHC

instance VariableSym CppHdrCode CppHVar CppHType where
  var           = G.var
  constant  _ _ = mkStateVar "" void empty
  extVar  _ _ _ = mkStateVar "" void empty

instance OOVariableSym CppHdrCode CppHVar CppHVal CppHType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess _ _ = mkStateVar "" void empty
  extClassVarAccess _ _ = mkStateVar "" void empty
  instanceVarAccess = G.instanceVarAccess

instance SelfSym CppHdrCode CppHVar where
  self = mkStateVar "" void empty

instance VariableElim CppHdrCode CppHVar CppHType where
  variableName = varName . cppHVar . unCPPHC
  variableType = onCodeValue (CppHType . varType . cppHVar)

instance InternalVarElim CppHdrCode CppHVar where
  variableBind = varBind . cppHVar . unCPPHC
  variable = varDoc . cppHVar . unCPPHC

instance RenderVariable CppHdrCode CppHVar CppHType where
  varFromData b n t' d = do
    t <- t'
    toState $ on2CodeValues (CppHVar .: vard b n) (fmap cppHType t) (toCode d)

instance ValueSym CppHdrCode CppHVal CppHType where
  valueType = onCodeValue (CppHType . valType . cppHVal)

instance Argument CppHdrCode CppHVal where
  pointerArg = id

instance Literal CppHdrCode CppHVal CppHType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = C.litFloat
  litInt = G.litInt
  litString = G.litString
  litArray = litList
  litSet = cppLitSet setType
  litList = CP.litArray braces

instance MathConstant CppHdrCode CppHVal where
  pi = do
    modify (addHeaderDefine mathDefines . addHeaderLangImport mathh)
    mkStateVal double cppPi

instance VariableValue CppHdrCode CppHVar CppHVal where
  valueOf = G.valueOf

instance CommandLineArgs CppHdrCode CppHVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = mkStateVal argvType (text argv)
  argExists _ = mkStateVal void empty

instance NumericExpression CppHdrCode CppHVal where
  (#~) _ = mkStateVal void empty
  (#/^) _ = mkStateVal void empty
  (#|) _ = mkStateVal void empty
  (#+) _ _ = mkStateVal void empty
  (#-) _ _ = mkStateVal void empty
  (#*) _ _ = mkStateVal void empty
  (#/) _ _ = mkStateVal void empty
  (#%) _ _ = mkStateVal void empty
  (#^) _ _ = mkStateVal void empty

  log _ = mkStateVal void empty
  ln _ = mkStateVal void empty
  exp _ = mkStateVal void empty
  sin _ = mkStateVal void empty
  cos _ = mkStateVal void empty
  tan _ = mkStateVal void empty
  csc _ = mkStateVal void empty
  sec _ = mkStateVal void empty
  cot _ = mkStateVal void empty
  arcsin _ = mkStateVal void empty
  arccos _ = mkStateVal void empty
  arctan _ = mkStateVal void empty
  floor _ = mkStateVal void empty
  ceil _ = mkStateVal void empty

instance BooleanExpression CppHdrCode CppHVal where
  (?!) _ = mkStateVal void empty
  (?&&) _ _ = mkStateVal void empty
  (?||) _ _ = mkStateVal void empty

instance Comparison CppHdrCode CppHVal where
  (?<) _ _ = mkStateVal void empty
  (?<=) _ _ = mkStateVal void empty
  (?>) _ _ = mkStateVal void empty
  (?>=) _ _ = mkStateVal void empty
  (?==) _ _ = mkStateVal void empty
  (?!=) _ _ = mkStateVal void empty

instance ValueExpression CppHdrCode CppHVar CppHVal CppHBinder CppHType where
  inlineIf _ _ _ = mkStateVal void empty

  funcAppMixedArgs _ _ _ _ = mkStateVal void empty
  extFuncAppMixedArgs _ _ _ _ _ = mkStateVal void empty
  libFuncAppMixedArgs _ _ _ _ _ = mkStateVal void empty

  lambda _ _ = mkStateVal void empty

  notNull _ = mkStateVal void empty

instance OOValueExpression CppHdrCode CppHVar CppHVal CppHType where
  newObjMixedArgs _ _ _ = mkStateVal void empty
  extNewObjMixedArgs _ _ _ _ = mkStateVal void empty
  libNewObjMixedArgs _ _ _ _ = mkStateVal void empty

instance RenderValue CppHdrCode CppHVar CppHVal CppHType where
  inputFunc = mkStateVal void empty
  printFunc = mkStateVal void empty
  printLnFunc = mkStateVal void empty
  printFileFunc _ = mkStateVal void empty
  printFileLnFunc _ = mkStateVal void empty

  cast _ _ = mkStateVal void empty

  call _ _ _ _ _ _ = mkStateVal void empty

  valFromData p i t' d = do
    t <- t'
    toState $ on2CodeValues (CppHVal .: vd p i) (fmap cppHType t) (toCode d)

instance ValueElim CppHdrCode CppHVal where
  valuePrec = valPrec . cppHVal . unCPPHC
  valueInt = valInt . cppHVal . unCPPHC
  value = val . cppHVal . unCPPHC

instance InternalValueExp CppHdrCode CppHVar CppHVal CppHType where
  objMethodCallMixedArgs' _ _ _ _ _ = mkStateVal void empty
  classMethodCallMixedArgs' _ _ _ _ _ = mkStateVal void empty

instance OOFunctionSym CppHdrCode CppHVal CppHType where
  func _ _ _ = funcFromData empty void
  objAccess _ _ = mkStateVal void empty

instance GetSet CppHdrCode CppHVar CppHVal where
  get _ _ = mkStateVal void empty
  set _ _ _ = mkStateVal void empty

instance IndexTranslator CppHdrCode CppHVal where
  intToIndex _ = mkStateVal void empty
  indexToInt _ = mkStateVal void empty

instance Reference CppHdrCode CppHVal where
  makeRef = id
  maybeDeref = id

instance Array CppHdrCode CppHVar CppHVal where
  arrayElem _ _ = mkStateVar "" void empty
  arrayLength = listSize
  arrayCopy = id -- C++ automatically copies std::vectors on assignment

instance List CppHdrCode CppHVal where
  listSize _ = mkStateVal void empty
  listAccess _ _ = mkStateVal void empty
  listAccessFromEnd _ _ = mkStateVal void empty
  indexOf _ _ = mkStateVal void empty

instance ListStatement CppHdrCode CppHStatement CppHVal where
  listAdd _ _ _ = pure $ pure $ CppHStmt (empty, Semi)
  listAppend _ _ = pure $ pure $ CppHStmt (empty, Semi)
  listSet _ _ _ = pure $ pure $ CppHStmt (empty, Empty)

instance Set CppHdrCode CppHVal where
  contains _ _ = mkStateVal void empty
  setAdd _ _ = mkStateVal void empty
  setRemove _ _ = mkStateVal void empty
  setUnion _ _ = mkStateVal void empty

instance InternalList CppHdrCode CppHBlock CppHVar CppHVal where
  listSlice' _ _ _ _ _ = pure $ pure $ CppHBlock empty

instance InternalGetSet CppHdrCode CppHVar CppHVal CppHType where
  getFunc _ = funcFromData empty void
  setFunc _ _ _ = funcFromData empty void

instance InternalListFunc CppHdrCode CppHVal CppHType where
  listAccessFunc _ _ = funcFromData empty void

instance BinderSym CppHdrCode CppHBinder CppHType where
  binder nm tp = onCodeValue (CppHBind . bindFormD nm) <$> fmap (fmap cppHType) tp

instance BinderElim CppHdrCode CppHBinder CppHType where
  binderName = bindName . cppHBind . unCPPHC
  binderType = onCodeValue (CppHType . bindType . cppHBind)

instance InternalBinderElim CppHdrCode CppHBinder where
  binderElim = text . bindName . cppHBind . unCPPHC

instance RenderFunction CppHdrCode CppHType where
  funcFromData d = fmap (fmap ((`fd` d) . cppHType))

instance FunctionElim CppHdrCode CppHType where
  functionType = onCodeValue (CppHType . fType)

instance InternalAssignStmt CppHdrCode CppHStatement CppHVar CppHVal where
  multiAssign _ _ = emptyStmt

instance InternalIOStmt CppHdrCode CppHStatement CppHVal where
  printSt _ _ _ _ = emptyStmt

instance InternalControlStmt CppHdrCode CppHStatement CppHVal where
  multiReturn _ = emptyStmt

instance RenderStatement CppHdrCode CppHStatement where
  loopStmt _ = emptyStmt

instance StatementElim CppHdrCode CppHStatement where
  statement = C.statement
  preStatement = fst . cppHStmt . unCPPHC

instance StatementTerm CppHdrCode CppHStatement where
  statementTerm = snd . cppHStmt . unCPPHC

instance EmptyStatement CppHdrCode CppHStatement where
  emptyStmt = pure $ pure $ CppHStmt (empty, Empty)

instance MultiStatement CppHdrCode CppHStatement where
  multi _ = emptyStmt

instance ValueStatement CppHdrCode CppHStatement CppHVal where
  valStmt _ = emptyStmt

instance AssignStatement CppHdrCode CppHStatement CppHVar CppHVal where
  assign _ _ = emptyStmt
  (&-=) _ _ = emptyStmt
  (&+=) _ _ = emptyStmt
  (&++) _ = emptyStmt
  (&--) _ = emptyStmt

instance DeclStatement CppHdrCode CppHBody CppHStatement CppHVar CppHScope CppHVal where
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    let tp = (cType . unCPPHC . fmap cppHType . variableType) v
    case tp of
      (Array _) -> error "Can't use `varDec` for C++ arrays; use `arrayDec`"
      _         -> do
        G.varDecInit unCPPHC v (fmap cppHScp scp)
        pure $ pure $ CppHStmt
          ( attachmentDoc
              (unCPPHC (cppHAttachment <$> attachmentTag (variableBind v))) <+>
            type' (variableType v) <+>
            RC.variable v
          , Semi)
  varDecDef vr scp vl' = do
    vDec <- varDec vr scp
    vl <- zoom lensMStoVS vl'
    pure $ pure $ CppHStmt (preStatement vDec <+> equals <+> RC.value vl, Semi)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ _ _ = emptyStmt
  listDecDef _ _ _ = emptyStmt
  arrayDec _ _ _ _ = emptyStmt
  arrayDecDef _ _ _ = emptyStmt
  constDecDef vr' scp vl' = do
    vr <- zoom lensMStoVS vr'
    vl <- zoom lensMStoVS vl'
    G.varDecInit unCPPHC vr (fmap cppHScp scp)
    pure $ pure $ CppHStmt (renderConstDecDef vr vl, Semi)
  funcDecDef _ _ _ _ = emptyStmt

instance OODeclStatement CppHdrCode CppHStatement CppHVar CppHScope CppHVal where
  objDecDef _ _ _ = emptyStmt
  objDecNew _ _ _ = emptyStmt
  extObjDecNew _ _ _ _ = emptyStmt

instance PrintConsole CppHdrCode CppHStatement CppHVal where
  print _ = emptyStmt
  printLn _ = emptyStmt
  printStr _ = emptyStmt
  printStrLn _ = emptyStmt

instance ReadConsole CppHdrCode CppHStatement CppHVar where
  getInput _ = emptyStmt
  discardInput = emptyStmt

instance FileHandling CppHdrCode CppHStatement CppHVar CppHVal where
  openFileR _ _ = emptyStmt
  openFileW _ _ = emptyStmt
  openFileA _ _ = emptyStmt
  closeFile _ = emptyStmt

instance PrintFile CppHdrCode CppHStatement CppHVal where
  printFile _ _ = emptyStmt
  printFileLn _ _ = emptyStmt
  printFileStr _ _ = emptyStmt
  printFileStrLn _ _ = emptyStmt

instance ReadFile CppHdrCode CppHStatement CppHVar CppHVal where
  getFileInput _ _ = emptyStmt
  discardFileInput _ = emptyStmt
  getFileInputLine _ _ = emptyStmt
  discardFileLine _ = emptyStmt
  getFileInputAll _ _ = emptyStmt

instance StringStatement CppHdrCode CppHStatement CppHVar CppHVal where
  stringSplit _ _ _ = emptyStmt

  stringListVals _ _ = emptyStmt
  stringListLists _ _ = emptyStmt

instance FuncAppStatement CppHdrCode CppHStatement CppHVar CppHVal where
  inOutCall _ _ _ _ = emptyStmt
  extInOutCall _ _ _ _ _ = emptyStmt

instance OOFuncAppStatement CppHdrCode CppHStatement CppHVar CppHVal where
  selfInOutCall _ _ _ _ = emptyStmt

instance CommentStatement CppHdrCode CppHStatement where
  comment _ = emptyStmt

instance ControlStatement CppHdrCode CppHBody CppHStatement CppHVar CppHVal where
  break = emptyStmt
  continue = emptyStmt

  returnStmt _ = emptyStmt

  throw _ = emptyStmt

  ifCond _ _ = emptyStmt
  switch _ _ _ = emptyStmt

  ifExists _ _ _ = emptyStmt

  for _ _ _ _ = emptyStmt
  forRange _ _ _ _ _ = emptyStmt
  forEach _ _ _ = emptyStmt
  while _ _ = emptyStmt

  tryCatch _ _ = emptyStmt

  assert _ _ = emptyStmt

instance ObserverPattern CppHdrCode CppHStatement CppHType where
  notifyObservers _ _ = emptyStmt

instance StrategyPattern CppHdrCode CppHBody CppHBlock CppHVar CppHVal where
  runStrategy _ _ _ _ = pure $ pure $ CppHBlock empty

instance VisibilitySym CppHdrCode CppHVisibility where
  private = pure $ CppHVis (R.private, Priv)
  public = pure $ CppHVis (R.public, Pub)

instance RenderVisibility CppHdrCode CppHVisibility where
  visibilityFromData s d = pure $ CppHVis (d, s)

instance VisibilityElim CppHdrCode CppHVisibility where
  visibility = fst . cppHVis . unCPPHC

instance MethodTypeSym CppHdrCode CppHType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym CppHdrCode CppHType where
  construct = G.construct

instance ParameterSym CppHdrCode CppHParam CppHVar where
  param v' = do
    v <- zoom lensMStoVS v'
    paramFromData v' (R.param v)
  pointerParam v' = do
    v <- zoom lensMStoVS v'
    paramFromData v' (cppPointerParamDoc v)

instance RenderParam CppHdrCode CppHParam CppHVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (CppHParam .: pd) (fmap cppHVar v) (toCode d)

instance ParamElim CppHdrCode CppHParam CppHType where
  parameterName = variableName . onCodeValue (CppHVar . paramVar . cppHParam)
  parameterType = variableType . onCodeValue (CppHVar . paramVar . cppHParam)
  parameter = paramDoc . cppHParam . unCPPHC

instance MethodSym CppHdrCode CppHMethod CppHVisibility CppHParam CppHBody CppHVar CppHType where
  docMain = mainFunction
  function = G.function
  mainFunction _ = modifyReturn (setVisibility Pub) $ pure $ CppHMthd $ mthd Pub empty
  docFunc = CP.doxFunc

  inOutFunc n s = cpphInOut (function n s)
  docInOutFunc n s = CP.docInOutFunc (inOutFunc n s)

instance OOMethodSym CppHdrCode CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHVar CppHVal CppHType where
  method = G.method
  getMethod v = zoom lensMStoVS v >>=
    (\v' -> method
      (getterName $ variableName v')
      public instanceLevel (toState $ variableType v')
      [] (pure $ pure $ CppHBody empty)
    )
  setMethod v = zoom lensMStoVS v >>=
    (\v' -> method
      (setterName $ variableName v')
      public instanceLevel void
      [param v] (pure $ pure $ CppHBody empty)
    )
  constructor ps is b = getClassName >>= (\n -> CP.constructor n ps is b)

  inOutMethod n s p = cpphInOut (method n s p)
  docInOutMethod n s p = CP.docInOutFunc (inOutMethod n s p)

instance RenderMethod CppHdrCode CppHMethod CppHStatement where
  commentedFunc cmt =
    fmap (fmap CppHMthd) .
    cppCommentedFunc Header cmt .
    fmap (fmap cppHMethod)

  mthdFromData s d = pure $ pure $ CppHMthd $ mthd s d

instance OORenderMethod CppHdrCode CppHMethod CppHAttachment CppHVisibility CppHParam CppHBody CppHType where
  intMethod _ n s a t ps _ = do
    modify (setVisibility (snd $ unCPPHC (fmap cppHVis s)))
    tp <- t
    pms <- sequence ps
    pure $ toCode $ CppHMthd $ mthd (snd $ unCPPHC (fmap cppHVis s)) $ cpphMethod n tp a pms
  intFunc _ = cpphIntFunc
  destructor = error $ CP.destructorError cppName

instance MethodElim CppHdrCode CppHMethod where
  method = mthdDoc . cppHMethod . unCPPHC

instance StateVarSym CppHdrCode CppHStateVar CppHAttachment CppHVisibility CppHVar CppHVal where
  stateVar s p v = do
    dec <- zoom lensCStoMS $ varDec v local
    pure $ on2CodeValues (CppHSV .: svd) (onCodeValue snd (fmap cppHVis s))
      (toCode $ R.stateVar empty (RC.perm p) (statement dec))
  stateVarDef s p vr vl = do
    d <- cpphStateVarDef empty p vr vl
    pure $ pure $ CppHSV $ svd (snd $ unCPPHC (fmap cppHVis s)) d
  constVar s vr _ = do
    vr' <- zoom lensCStoVS vr
    let attch = R.constVar empty endStatement
          (attachmentDoc (unCPPHC (fmap cppHAttachment classLevel)))
          (unCPPHC (fmap cppHVar vr'))
    pure $ pure $ CppHSV $ svd (snd $ unCPPHC (fmap cppHVis s)) attch
  -- constVar s vr _ = on2StateValues (on3CodeValues svd (onCodeValue snd s) .
  --   on2CodeValues (R.constVar empty endStatement) (attachmentDoc <$> classLevel))
  --   (zoom lensCStoVS vr) (zoom lensCStoMS emptyStmt)

instance StateVarElim CppHdrCode CppHStateVar where
  stateVar = stVar . cppHStateVar . unCPPHC

instance ClassSym CppHdrCode CppHClass CppHStateVar CppHMethod where
  buildClass = G.buildClass cppInheritFunc
  extraClass = CP.extraClass cppInheritFunc
  implementingClass = G.implementingClass cppImplementsFunc

  docClass = CP.doxClass

instance RenderClass CppHdrCode CppHClass CppHStateVar CppHMethod CppHVisibility CppHStatement where
  intClass n _ i vs cstrs mths = do
    modify (setClassName n)
    vars <- sequence vs
    funcs <- sequence fs
    pure $ cpphClass n i vars funcs public private
    where fs = zoom lensCStoMS <$> cstrs P.<> mths
  commentedClass = fmap (fmap CppHClass) .: G.commentedClass

instance ClassElim CppHdrCode CppHClass where
  class' = cppHClass . unCPPHC

instance ModuleSym CppHdrCode CppHMod CppHClass CppHMethod where
  buildModule n is = CP.buildModule n (do
    ds <- getHeaderDefines
    lis <- getHeaderLangImports
    libis <- getHeaderLibImports
    mis <- getHeaderModImports
    us <- getHeaderUsing
    pure $ vibcat [
      vcat ((define <+>) . text <$> ds),
      vcat (statement . li <$> lis),
      vcat (statement . mi <$> (sort (is P.<> libis) P.<> mis)),
      vcat (usingNameSpace std . Just <$> us)])
    (pure empty) (pure empty)
    where mi, li :: Label -> CppHdrCode CppHStatement
          mi = modImport
          li = langImport

instance RenderMod CppHdrCode CppHMod where
  modFromData n = G.modFromData n (toCode . CppHMod . md n)
  updateModuleDoc f = onCodeValue (CppHMod . updateMod f . cppHMod)

instance ModuleElim CppHdrCode CppHMod where
  module' = modDoc . cppHMod . unCPPHC

instance BlockCommentSym CppHdrCode CppHStatement where
  blockComment lns = pure $ CppHStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = fmap (\lns -> pure $
    CppHStmt (R.docCmt lns docCmtStart blockCmtEnd, Empty))

-- helpers

isDtor :: Label -> Bool
isDtor ('~':_) = True
isDtor _ = False

getParam
  :: (ParameterSym r param var, TypeElim r typ, VariableElim r var typ)
  => VS (r var) -> MS (r param)
getParam v = zoom lensMStoVS v >>= (\v' -> getParamFunc ((getCodeType .
  variableType) v') v)
  where getParamFunc (List _) = pointerParam
        getParamFunc (Object _) = pointerParam
        getParamFunc _ = param

data MethodData = MthD {getMthdScp :: VisibilityTag, mthdDoc :: Doc}

mthd :: VisibilityTag -> Doc -> MethodData
mthd = MthD

addAlgorithmImport :: MS a -> MS a
addAlgorithmImport v = do
  modify (addLangImport algorithm)
  v

addAlgorithmImportVS :: VS a -> VS a
addAlgorithmImportVS v = do
  modify (addLangImportVS algorithm)
  v

addFStreamImport :: a -> VS a
addFStreamImport = modifyReturn (addLangImportVS fstream)

addIOStreamImport :: VS a -> VS a
addIOStreamImport v = do
  modify (addLangImportVS iostream)
  v

addMathHImport :: VS a -> VS a
addMathHImport v = do
  modify (addLangImportVS mathh)
  v

addLimitsImport :: MS a -> MS a
addLimitsImport v = do
  modify (addLangImport limits)
  v

addCAssertImport :: MS a -> MS a
addCAssertImport v = do
  modify (addLangImport cassert)
  v

iterator :: VS (CppSrcCode CppSType) -> VS (CppSrcCode CppSType)
iterator t = do
    modify (addLangImportVS cppIterator)
    cppIterType $ listType t

iterBegin :: VS (CppSrcCode CppSVal) -> VS (CppSrcCode CppSVal)
iterBegin v = v $. cppIterBeginFunc (innerType $ onStateValue valueType v)

iterEnd :: VS (CppSrcCode CppSVal) -> VS (CppSrcCode CppSVal)
iterEnd v = v $. cppIterEndFunc (innerType $ onStateValue valueType v)

arrayDecBase :: VS (CppSrcCode CppSVar) -> CppSrcCode CppSScope -> MS Doc
arrayDecBase vr scp = do
  vr' <- zoom lensMStoVS vr
  modify $ useVarName $ variableName vr'
  modify $ setVarScope (variableName vr') (cppSScp $ scopeData scp)
  pure $ type' (variableType vr') <+> RC.variable vr'

cppReferenceType
  ::
    ( TypeElim r typ
    , TypeString r typ
    , RenderType r typ
    , InternalTypeElim r typ
    )
  => VS (r typ) -> VS (r typ)
cppReferenceType t = do
    t' <- t
    typeFromData
      (Reference (getCodeType t'))
      (getTypeString t' P.<> cppDeref')
      (type' t' <> cppDeref)

-- convenience
cppName, cppVersion :: String
cppName = "C++"
cppVersion = "gcc 10.1"

guard, inc, ifndef, define, defineSuffix, endif, using, namespace, cppPtr,
  cppDeref, streamL, streamR, cppLambdaDec, catchAll, cppPi,
  ptrAccess' :: Doc
guard = text "#"
inc = guard <> text "include"
ifndef = guard <> text "ifndef"
define = guard <> text "define"
defineSuffix = text "_h"
endif = guard <> text "endif"
using = text "using"
namespace = text "namespace"
cppPtr = text "&"
cppDeref = text cppDeref'
streamL = text "<<"
streamR = text ">>"
cppLambdaDec = text "[]"
catchAll = text "..."
cppPi = text "M_PI"
ptrAccess' = text ptrAccess

nmSpc, ptrAccess, cppFor, std, algorithm, cppString, vector, sstream, stringstream,
  fstream, iostream, limits, mathh, cassert, cppBool, cppInfile, cppOutfile,
  cppIterator, cppOpen, stod, stof, cppIgnore, numLimits, streamsize, max,
  endl, cin, cout, cppIndex, cppListAccess, cppListAdd, cppListRemove, cppListAppend,
  cppIterBegin, cppIterEnd, cppR, cppW, cppA, cppGetLine, cppClose, cppClear,
  cppStr, mathDefines, cppSet, cppIn, cppConst, cppDeref' :: String
nmSpc = "::"
ptrAccess = "->"
cppFor = "for"
std = "std"
algorithm = "algorithm"
cppString = "string"
vector = "vector"
fstream = "fstream"
iostream = "iostream"
sstream = "sstream"
stringstream = stdAccess "stringstream"
limits = "limits"
mathh = "math.h"
cassert = "cassert"
cppBool = "bool"
cppInfile = "ifstream"
cppOutfile = "ofstream"
cppIterator = "iterator"
cppOpen = "open"
stod = stdAccess "stod"
stof = stdAccess "stof"
cppIgnore = "ignore"
numLimits = stdAccess "numeric_limits"
streamsize = stdAccess "streamsize"
max = "max"
endl = stdAccess "endl"
cin = stdAccess "cin"
cout = stdAccess "cout"
cppIndex= "find"
cppListAccess = "at"
cppListAdd = "insert"
cppListRemove = "erase"
cppListAppend = "push_back"
cppIterBegin = "begin"
cppIterEnd = "end"
cppR = stdAccess (fstream `nmSpcAccess` "in")
cppW = stdAccess (fstream `nmSpcAccess` "out")
cppA = stdAccess (fstream `nmSpcAccess` "app")
cppGetLine = stdAccess "getline"
cppClose = "close"
cppClear = "clear"
cppStr = "str"
mathDefines = "_USE_MATH_DEFINES"
cppSet = "set"
cppIn = ":"
cppConst = "const"
cppDeref' = "*"

nmSpcAccess :: String -> String -> String
nmSpcAccess ns e = ns P.<> nmSpc P.<> e

nmSpcAccess' :: Doc -> Doc -> Doc
nmSpcAccess' ns e = ns <> text nmSpc <> e

stdAccess :: String -> String
stdAccess = nmSpcAccess std

stdAccess' :: Doc -> Doc
stdAccess' = nmSpcAccess' (text std)

mainDesc, argcDesc, argvDesc, mainReturnDesc :: String
mainDesc = "Controls the flow of the program"
argcDesc = "Number of command-line arguments"
argvDesc = "List of command-line arguments"
mainReturnDesc = "exit code"

cppSqrtOp :: VSOp
cppSqrtOp = cppUnaryMath R.sqrt

cppAbsOp :: VSOp
cppAbsOp = cppUnaryMath R.fabs

cppLogOp :: VSOp
cppLogOp = cppUnaryMath R.log10

cppLnOp :: VSOp
cppLnOp = cppUnaryMath R.log

cppExpOp :: VSOp
cppExpOp = cppUnaryMath R.exp

cppSinOp :: VSOp
cppSinOp = cppUnaryMath R.sin

cppCosOp :: VSOp
cppCosOp = cppUnaryMath R.cos

cppTanOp :: VSOp
cppTanOp = cppUnaryMath R.tan

cppAsinOp :: VSOp
cppAsinOp = cppUnaryMath R.asin

cppAcosOp :: VSOp
cppAcosOp = cppUnaryMath R.acos

cppAtanOp :: VSOp
cppAtanOp = cppUnaryMath R.atan

cppFloorOp :: VSOp
cppFloorOp = cppUnaryMath R.floor

cppCeilOp :: VSOp
cppCeilOp = cppUnaryMath R.ceil

cppUnaryMath :: String -> VSOp
cppUnaryMath = addMathHImport . unOpPrec

cppPowerOp :: VSOp
cppPowerOp = powerPrec R.pow

getLineFunc
  :: VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
getLineFunc f v = funcApp cppGetLine string [f, v]

getLine3ArgFunc
  :: VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
  -> Char
  -> VS (CppSrcCode CppSVal)
getLine3ArgFunc s v d = funcApp cppGetLine string [s, v, litChar d]

clearFunc :: VS (CppSrcCode FuncData)
clearFunc = func cppClear void []

cppsStrFunc
  :: VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
cppsStrFunc v s = objMethodCall string v cppStr [s]

cppsIndexFunc
  :: VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
cppsIndexFunc l v = funcApp cppIndex int [iterBegin l, iterEnd l, v]

cppIterBeginFunc :: VS (CppSrcCode CppSType) -> VS (CppSrcCode FuncData)
cppIterBeginFunc t = func cppIterBegin (iterator t) []

cppIterEndFunc :: VS (CppSrcCode CppSType) -> VS (CppSrcCode FuncData)
cppIterEndFunc t = func cppIterEnd (iterator t) []

cppsListDecDef
  ::
    ( Monad r
    , DeclStatement r bod CppSStatement var scope val
    , StatementElim r CppSStatement
    )
  => ([r CppSVal] -> Doc)
  -> VS (r var)
  -> r scope
  -> [VS (r CppSVal)]
  -> MS (r CppSStatement)
cppsListDecDef f v scp vls = do
  vdc <- varDec v scp
  vs <- zoom lensMStoVS $ sequence vls
  pure $ pure $ CppSStmt (preStatement vdc <> f vs, Semi)

cpphtop :: CppHMod -> Doc
cpphtop m = vcat [
  ifndef <+> text n <> defineSuffix,
  define <+> text n <> defineSuffix]
  where n = name $ cppHMod m

usingNameSpace :: Label -> Maybe Label -> Doc
usingNameSpace n (Just m) = using <+> text n <> colon <> colon <>
  text m <> endStatement
usingNameSpace n Nothing = using <+> namespace <+> text n <> endStatement

cppInherit :: Maybe Label -> Doc -> Doc
cppInherit n pub = maybe empty ((colon <+> pub <+>) . text) n

cppBoolType :: (RenderType r typ) => VS (r typ)
cppBoolType = typeFromData Boolean cppBool (text cppBool)

cppInfileType :: (RenderType r typ) => VS (r typ)
cppInfileType = do
  t <- typeFromData InFile cppInfile (text cppInfile)
  addFStreamImport t

argvType :: (RenderType r typ) => VS (r typ)
argvType = typeFromData (Array String) "const char**" (text "const char**")

cppOutfileType :: (RenderType r typ) => VS (r typ)
cppOutfileType = do
  t <- typeFromData OutFile cppOutfile (text cppOutfile)
  addFStreamImport t

cppIterType :: VS (CppSrcCode CppSType) -> VS (CppSrcCode CppSType)
cppIterType t' = do
  t <- t'
  typeFromData (getCodeType t)
    (getTypeString t `nmSpcAccess` cppIterator) (stdAccess' (type' t)
    `nmSpcAccess'` text cppIterator)

cppClassVarAccess :: Doc -> Doc -> Doc
cppClassVarAccess c v = c `nmSpcAccess'` v

cppFuncType
  :: (RenderType r typ, TypeElim r typ)
  => [VS (r typ)] -> VS (r typ) -> VS (r typ)
cppFuncType ps' r' =  do
  ps <- sequence ps'
  r <- r'
  typeFromData (Func (getCodeType <$> ps) (getCodeType r)) "auto" (text "auto")

cppLambda :: [CppSrcCode CppSBinder] -> CppSrcCode CppSVal -> Doc
cppLambda ps ex = cppLambdaDec <+> parens (hicat listSep' $ zipWith (<+>)
  (type' . binderType <$> ps) (RC.binderElim <$> ps)) <+>
  bodyStart <> returnLabel <+> RC.value ex <> endStatement <> bodyEnd

stodFunc :: VS (CppSrcCode CppSVal) -> VS (CppSrcCode CppSVal)
stodFunc v = funcApp stod double [v]

stofFunc :: VS (CppSrcCode CppSVal) -> VS (CppSrcCode CppSVal)
stofFunc v = funcApp stof float [v]

ignoreFunc :: Char -> VS (CppSrcCode CppSVal) -> VS (CppSrcCode CppSVal)
ignoreFunc sep inFn = objMethodCall void inFn cppIgnore [maxFunc, litChar sep]

maxFunc :: VS (CppSrcCode CppSVal)
maxFunc = funcApp ((numLimits `containing` streamsize) `nmSpcAccess` max) int []

cppCast
  :: VS (CppSrcCode CppSType)
  -> VS (CppSrcCode CppSVal)
  -> VS (CppSrcCode CppSVal)
cppCast = join .: on2StateValues (\t v -> cppCast' (getCodeType t) (getCodeType $
  valueType v) t v)
  where cppCast' Double String _ v = stodFunc (toState v)
        cppCast' Float String _ v = stofFunc (toState v)
        cppCast' _ _ t v = mkStateVal (toState t) (R.castObj
          (R.cast (type' t)) (RC.value v))

cppListDecDefDoc :: (ValueElim r val) => [r val] -> Doc
cppListDecDefDoc vs = braces (valueList vs)

cppFuncDecDef
  :: VS (CppSrcCode CppSVar)
  -> CppSrcCode CppSScope
  -> [VS (CppSrcCode CppSVar)]
  -> MS (CppSrcCode CppSBody)
  -> MS (CppSrcCode CppSStatement)
cppFuncDecDef v scp ps bod = do
  vr <- zoom lensMStoVS v
  modify $ useVarName $ variableName vr
  modify $ setVarScope (variableName vr) (cppSScp $ scopeData scp)
  pms <- mapM (zoom lensMStoVS) ps
  b <- bod
  pure $ pure $
    CppSStmt ( type' (variableType vr) <+> RC.variable vr <+> equals <+> cppLambdaDec <+>
      parens (hicat listSep' $
        zipWith (<+>) (type' . variableType <$> pms) (RC.variable <$> pms)) <+>
      bodyStart $$ indent (RC.body b) $$ bodyEnd
    , Semi)

cppPrint
  :: (Monad r, ValueElim r val)
  => Bool -> VS (r val) -> VS (r val) -> MS (r CppSStatement)
cppPrint newLn pf vl = do
  e <- zoom lensMStoVS end
  printFn <- zoom lensMStoVS pf
  v <- zoom lensMStoVS vl
  pure $ pure $
    CppSStmt (RC.value printFn <+> streamL <+> pars v (RC.value v) <+> e, Semi)
  where pars v = if any (< 9) (valuePrec v) then parens else id
        end = if newLn then addIOStreamImport (pure $ streamL <+> text endl)
          else pure empty

cppThrowDoc :: CppSrcCode CppSVal -> Doc
cppThrowDoc errMsg = throwLabel <> parens (RC.value errMsg)

cppTryCatch :: (BodyElim r bod) => r bod -> r bod -> Doc
cppTryCatch tb cb = vcat [
  tryLabel <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+> parens catchAll <+> lbrace,
  indent $ RC.body cb,
  rbrace]

cppAssert :: (ValueElim r val) => r val -> r val -> Doc
cppAssert condition errorMessage = vcat [
  text "assert(" <> RC.value condition <+> text "&&" <+> RC.value errorMessage <> text ")" <> semi
  ]

cppDiscardInput
  :: Char -> VS (CppSrcCode CppSVal) -> MS (CppSrcCode CppSStatement)
cppDiscardInput sep inFn = valStmt $ ignoreFunc sep inFn

cppInput
  :: VS (CppSrcCode CppSVar)
  -> VS (CppSrcCode CppSVal)
  -> MS (CppSrcCode CppSStatement)
cppInput vr i = addAlgorithmImport $ addLimitsImport $ do
  v <- zoom lensMStoVS vr
  inFn <- zoom lensMStoVS i
  multi
    [ pure $ pure $ CppSStmt (RC.value inFn <+> streamR <+> RC.variable v, Semi)
    , valStmt $ ignoreFunc '\n' i
    ]

cppOpenFile
  ::  Label
  -> VS (CppSrcCode CppSVar)
  -> VS (CppSrcCode CppSVal)
  -> MS (CppSrcCode CppSStatement)
cppOpenFile mode f n = valStmt $ objMethodCall void (valueOf f) cppOpen [n,
  mkStateVal void $ text mode]

cppPointerParamDoc
  :: (InternalVarElim r var, InternalTypeElim r typ, VariableElim r var typ)
  => r var -> Doc
cppPointerParamDoc v = type' (variableType v) <+> cppPtr <> RC.variable v

cppsMethod
  :: [Doc]
  -> Label
  -> Label
  -> CppSrcCode CppSType
  -> [CppSrcCode CppSParam]
  -> CppSrcCode CppSBody
  -> Doc
cppsMethod is n c t ps b = emptyIfEmpty (RC.body b <> initList) $
  vcat [ttype <+> text (c `nmSpcAccess` n) <> parens (parameterList
    ps) <+> emptyIfEmpty initList (colon <+> initList) <+> bodyStart,
  indent (RC.body b),
  bodyEnd]
  where ttype | isDtor n = empty
              | otherwise = type' t
        initList = hicat listSep' is

cppConstructor
  :: [MS (CppSrcCode CppSParam)]
  -> NamedArgs CppSrcCode CppSVar CppSVal
  -> MS (CppSrcCode CppSBody)
  -> MS (CppSrcCode CppSMethod)
cppConstructor ps is b = getClassName >>=
  (\n -> join $ (\tp pms ivars ivals
  bod -> if null is then CP.constructor n ps is b else modify (setVisibility Pub) >>
  pure (pure $ CppSMthd $ mthd Pub (cppsMethod (zipWith (\ivar ival -> RC.variable
  ivar <> parens (RC.value ival)) ivars ivals) n n tp pms bod))) <$> construct
  n <*> sequence ps <*> mapM (zoom lensMStoVS . fst) is <*> mapM (zoom
  lensMStoVS . snd) is <*> b)

cppsFunction
  :: Label
  -> CppSrcCode CppSType
  -> [CppSrcCode CppSParam]
  -> CppSrcCode CppSBody
  -> Doc
cppsFunction n t ps b = vcat [
  type' t <+> text n <> parens (parameterList ps) <+> bodyStart,
  indent (RC.body b),
  bodyEnd]

cppsIntFunc
  :: (CppSrcCode CppSType -> [CppSrcCode CppSParam] -> CppSrcCode CppSBody -> Doc)
  -> CppSrcCode CppSVisibility
  -> MS (CppSrcCode CppSType)
  -> [MS (CppSrcCode CppSParam)]
  -> MS (CppSrcCode CppSBody)
  -> MS (CppSrcCode CppSMethod)
cppsIntFunc f s t ps b = do
  modify (setVisibility (snd $ cppSVis $ unCPPSC s))
  tp <- t
  pms <- sequence ps
  toCode . CppSMthd . mthd (snd $ cppSVis $ unCPPSC s) . f tp pms <$> b

cpphIntFunc
  :: Label
  -> CppHdrCode CppHVisibility
  -> CppHdrCode attch
  -> MS (CppHdrCode CppHType)
  -> [MS (CppHdrCode CppHParam)]
  -> MS (CppHdrCode CppHBody)
  -> MS (CppHdrCode CppHMethod)
cpphIntFunc n s _ t ps _ = do
    modify (setVisibility (snd $ cppHVis $ unCPPHC s))
    tp <- t
    pms <- sequence ps
    pure $ pure $ CppHMthd $ mthd (snd $ cppHVis $ unCPPHC s) $ cpphFunc n tp pms

cpphFunc
  :: (ParamElim r param typ)
  => Label -> CppHdrCode CppHType -> [r param] -> Doc
cpphFunc n t ps = (if isDtor n then empty else type' t) <+>
  text n <> parens (parameterList ps) <> endStatement

cpphMethod
  :: Label
  -> CppHdrCode CppHType
  -> CppHdrCode CppHAttachment
  -> [CppHdrCode CppHParam]
  -> Doc
cpphMethod n t a ps = let attchDoc = RC.perm a
  in attchDoc <+> (if isDtor n then empty else type' t) <+> text n
    <> parens (parameterList ps) <> endStatement

cppCommentedFunc
  :: (StatementElim r stmt, Monad r)
  => FileType -> MS (r stmt) -> MS (r MethodData) -> MS (r MethodData)
cppCommentedFunc ft cmt fn = do
  f <- fn
  mn <- getCurrMainFunc
  scp <- getVisibility
  cmnt <- cmt
  let cf = pure (onCodeValue (mthd scp . R.commentedItem
        (statement cmnt) . mthdDoc) f)
      ret Source = if mn then cf else pure f
      ret Header = if mn then pure f else cf
      ret Combined = error "Combined passed to cppCommentedFunc"
  ret ft

cppsStateVarDef
  :: Doc
  -> CppSrcCode CppSVisibility
  -> CppSrcCode CppSAttachment
  -> VS (CppSrcCode CppSVar)
  -> VS (CppSrcCode CppSVal)
  -> CSStateVar CppSrcCode CppSStateVar
cppsStateVarDef cns s p vr' vl' = do
  vr <- zoom lensCStoVS vr'
  vl <- zoom lensCStoVS vl'
  n <- zoom lensCStoMS getClassName
  pure $ on2CodeValues (CppSSV .: svd) (onCodeValue snd (fmap cppSVis s))
    (toCode $ onAttachment (binding p) (cns <+> type' (variableType vr) <+>
      text n `nmSpcAccess'` RC.variable vr <+> equals <+> RC.value vl <>
      endStatement) empty)

cppForEach
  :: Doc
  -> Doc
  -> Doc
  -> Doc
  -> VS (CppSrcCode CppSVar)
  -> VS (CppSrcCode CppSVal)
  -> MS (CppSrcCode CppSBody)
  -> MS (CppSrcCode CppSStatement)
cppForEach bStart bEnd forEachLabel inLbl e' v' b' = do
  e <- zoom lensMStoVS e'
  v <- zoom lensMStoVS v'
  b <- b'
  pure $ pure $ CppSStmt
    (vcat
      [ forEachLabel <+>
          parens (
            (text cppConst <+> type' (variableType e) <+> text "&") <>
            RC.variable e <+> inLbl <+> RC.value v
          ) <+>
          bStart
      , indent $ RC.body b
      , bEnd
      ], Empty)

cppLitSet
  :: (RenderValue r var val typ, ValueElim r val)
  => (VS (r typ) -> VS (r typ)) -> VS (r typ) -> [VS (r val)] -> VS (r val)
cppLitSet f t' es' = do
  es <- sequence es'
  lt <- f t'
  mkVal lt ( braces (valueList es))

cpphStateVarDef
  :: Doc
  -> CppHdrCode CppHAttachment
  -> VS (CppHdrCode CppHVar)
  -> VS (CppHdrCode CppHVal)
  -> CS Doc
cpphStateVarDef s p vr vl = onStateValue (R.stateVar s (RC.perm p) .
  statement) (zoom lensCStoMS $ onAttachment (binding p)
  (varDec vr local) (varDecDef vr local vl))

cpphVarsFuncsList
  :: VisibilityTag
  -> [CppHdrCode CppHStateVar]
  -> [CppHdrCode CppHMethod]
  -> Doc
cpphVarsFuncsList st vs fs =
  let visVs = [RC.stateVar v | v <- vs, getStVarScp (cppHStateVar $ unCPPHC v) == st]
      visFs = [RC.method f | f <- fs, getMthdScp (cppHMethod $ unCPPHC f) == st]
  in vcat $ visVs P.<> ((if null visVs then empty else blank) : visFs)

cppsClass
  :: [CppSrcCode CppSStateVar]
  -> [CppSrcCode CppSMethod]
  -> CppSrcCode CppSClass
cppsClass vs fs = toCode $ CppSClass $ vibcat $ vcat vars : funcs
  where vars = RC.stateVar <$> vs
        funcs = RC.method <$> fs

cpphClass
  :: Label
  -> CppHdrCode ParentSpec
  -> [CppHdrCode CppHStateVar]
  -> [CppHdrCode CppHMethod]
  -> CppHdrCode CppHVisibility
  -> CppHdrCode CppHVisibility
  -> CppHdrCode CppHClass
cpphClass n ps vars funcs pub priv = let
  pubs  = cpphVarsFuncsList Pub vars funcs
  privs = cpphVarsFuncsList Priv vars funcs
  ifEmptyPubs  = emptyIfEmpty pubs
  ifEmptyPrivs = emptyIfEmpty privs
  indLi = [ifEmptyPubs (RC.visibility pub <> colon), ifEmptyPubs (indent pubs),
          ifEmptyPubs (ifEmptyPrivs blank),
          ifEmptyPrivs (RC.visibility priv <> colon), ifEmptyPrivs (indent privs)]
  in onCodeValue (\p -> CppHClass $ vcat [
    classDec <+> text n <+> p <+> bodyStart,
    indentList indLi,
    bodyEnd <> endStatement]) ps

cppInheritFunc
  :: forall r vis. (VisibilitySym r vis, VisibilityElim r vis, Monad r)
  => Maybe Label -> r ParentSpec
cppInheritFunc n = pure $ cppInherit n (RC.visibility (public :: r vis))

cppImplementsFunc
  :: forall r vis. (VisibilitySym r vis, VisibilityElim r vis, Monad r)
  => [Label] -> r ParentSpec
cppImplementsFunc is = pure $
  (\p -> colon <+> hcat ((p <+>) . text <$> is)) (RC.visibility (public :: r vis))

cppInOutCall
  :: (Label -> VS (CppSrcCode CppSType) -> [VS (CppSrcCode CppSVal)] -> VS (CppSrcCode CppSVal))
  -> Label
  -> [VS (CppSrcCode CppSVal)]
  -> [VS (CppSrcCode CppSVar)]
  -> [VS (CppSrcCode CppSVar)]
  -> MS (CppSrcCode CppSStatement)
cppInOutCall f n ins [out] [] = assign out $ f n (onStateValue variableType out)
  ins
cppInOutCall f n ins [] [out] = assign out $ f n (onStateValue variableType out)
  (valueOf out : ins)
cppInOutCall f n ins outs both = valStmt $ f n void (fmap valueOf both P.<> ins
  P.<> fmap valueOf outs)

cppsInOut
  :: (VS (CppSrcCode CppSType) -> [MS (CppSrcCode CppSParam)] -> MS (CppSrcCode CppSBody) -> MS (CppSrcCode mthd))
  -> [VS (CppSrcCode CppSVar)]
  -> [VS (CppSrcCode CppSVar)]
  -> [VS (CppSrcCode CppSVar)]
  -> MS (CppSrcCode CppSBody)
  -> MS (CppSrcCode mthd)
cppsInOut f ins [v] [] b = f
  (onStateValue variableType v)
  (cppInOutParams ins [v] [])
  (on3StateValues (on3CodeValues (CppSBody .:. surroundBody))
    (fmap cppSStmt <$> varDec v local)
    (fmap (fmap cppSBody) b)
    (fmap (fmap cppSStmt) $ returnStmt $ valueOf v)
  )
cppsInOut f ins [] [v] b = f
  (onStateValue variableType v)
  (cppInOutParams ins [] [v])
  (on2StateValues (on2CodeValues (CppSBody .: appendToBody))
    (fmap (fmap cppSBody) b)
    (fmap (fmap cppSStmt) $ returnStmt $ valueOf v)
  )
cppsInOut f ins outs both b = f void (cppInOutParams ins outs both) b

cpphInOut
  :: (VS (CppHdrCode CppHType) -> [MS (CppHdrCode CppHParam)] -> MS (CppHdrCode CppHBody) -> MS (CppHdrCode mthd))
  -> [VS (CppHdrCode CppHVar)]
  -> [VS (CppHdrCode CppHVar)]
  -> [VS (CppHdrCode CppHVar)]
  -> MS (CppHdrCode CppHBody)
  -> MS (CppHdrCode mthd)
cpphInOut f ins [v] [] b = f (onStateValue variableType v)
  (cppInOutParams ins [v] []) b
cpphInOut f ins [] [v] b = f (onStateValue variableType v)
  (cppInOutParams ins [] [v]) b
cpphInOut f ins outs both b = f void (cppInOutParams ins outs both) b

cppInOutParams
  :: (ParameterSym r param var, TypeElim r typ, VariableElim r var typ)
  => [VS (r var)]
  -> [VS (r var)]
  -> [VS (r var)]
  -> [MS (r param)]
cppInOutParams ins [_] [] = getParam <$> ins
cppInOutParams ins [] [v] = getParam <$> v : ins
cppInOutParams ins outs both = fmap pointerParam both P.<> fmap getParam ins P.<>
  fmap pointerParam outs

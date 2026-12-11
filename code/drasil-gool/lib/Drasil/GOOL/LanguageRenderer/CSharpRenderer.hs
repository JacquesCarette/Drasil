-- | The logic to render C# code is contained in this module
module Drasil.GOOL.LanguageRenderer.CSharpRenderer (
  -- * C# Code Configuration -- defines syntax of all C# code
  CSharpCode(..), csProg, csName, csVersion
) where

import Drasil.FileHandling.Legacy (indent)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, BodySym(..), oneLiner, BlockSym(..),
  TypeSym(..), TypeElim(..), TypeString(..), VariableSym(..), VisibilitySym(..),
  VariableElim(..), ValueSym(..), Argument(..), Literal(..), MathConstant(..),
  VariableValue(..), CommandLineArgs(..), NumericExpression(..),
  BooleanExpression(..), Comparison(..), ValueExpression(..), funcApp,
  extFuncApp, IndexTranslator(..), Reference(..), Array(..), List(..),
  ListStatement(..), Set(..), InternalList(..), EmptyStatement(..),
  MultiStatement(..), ValueStatement(..), AssignStatement(..), (&=),
  DeclStatement(..), PrintConsole(..), ReadConsole(..), FileHandling(..),
  PrintFile(..), ReadFile(..), StringStatement(..), FuncAppStatement(..),
  CommentStatement(..), BinderSym(..), BinderElim(..), ControlStatement(..),
  ScopeSym(..), ParameterSym(..), MethodSym(..))
import Drasil.GOOL.InterfaceGOOL (OOProg, ProgramSym(..), FileSym(..),
  ModuleSym(..), ClassSym(..), OOTypeSym(..), OOVariableSym(..), SelfSym(..),
  StateVarSym(..), AttachmentSym(..), OOValueExpression(..), selfMethodCall,
  newObj, InternalValueExp(..), objMethodCall, objMethodCallNoParams,
  OOFunctionSym(..), ($.), GetSet(..), OODeclStatement(..),
  OOFuncAppStatement(..), ObserverPattern(..), StrategyPattern(..),
  OOMethodSym(..), attachmentTag)
import Drasil.Shared.RendererClassesCommon (CommonRenderSym, ImportSym(..),
  RenderBody(..), BodyElim, RenderBlock(..), BlockElim, RenderType(..),
  InternalTypeElim(..), RenderVariable(..), InternalVarElim(variableBind),
  RenderValue(..), ValueElim(valuePrec, valueInt), InternalListFunc(..),
  RenderFunction(..), FunctionElim(functionType), InternalAssignStmt(..),
  InternalIOStmt(..), InternalControlStmt(..), RenderStatement(..),
  StatementElim(..), StatementTerm(..), RenderVisibility(..), VisibilityElim,
  MethodTypeSym(..), RenderParam(..), ParamElim(parameterName, parameterType),
  RenderMethod(..), MethodElim, BlockCommentSym(..), ScopeElim(..),
  InternalBinderElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC (body, block,
  variable, value, visibility, parameter, method)
import Drasil.GOOL.RendererClassesOO (OORenderSym, RenderFile(..),
  PermElim(binding), InternalGetSet(..), OOMethodTypeSym(..), OORenderMethod(..),
  StateVarElim, RenderClass(..), ClassElim, RenderMod(..), ModuleElim)
import qualified Drasil.GOOL.RendererClassesOO as RC (perm, stateVar, class',
  module')
import Drasil.GOOL.Renderers (renderMethod, renderListDec, renderConstDecDef)
import Drasil.Shared.LanguageRenderer (new, dot, blockCmtStart, blockCmtEnd,
  docCmtStart, bodyStart, bodyEnd, commentStart, elseIfLabel, inLabel, tryLabel,
  catchLabel, throwLabel, exceptionObj', new', listSep', args, nullLabel,
  listSep, access, containing, mathFunc, valueList, variableList, binderList,
  appendToBody, surroundBody)
import qualified Drasil.Shared.LanguageRenderer as R (class', multiStmt, body,
  printFile, param, classVarAccess, cast, castObj, classLevel,
  instanceLevel, break, continue, private, public, blockCmt, docCmt, addComments,
  commentedMod, commentedItem, print, forEach, addAssign, increment, decrement,
  switch, assign, subAssign, return', comment)
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal, VSOp,
  unOpPrec, powerPrec, unExpr, unExpr', unExprNumDbl, typeUnExpr, binExpr,
  binExprNumDbl', typeBinExpr)
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  multiBody, block, multiBlock, obj, csc, sec, cot, negateOp, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, var, classVar, instanceVarAccess, arrayElem,
  litChar, litDouble, litInt, litString, valueOf, arg, argsList, objAccess,
  objMethodCall, call, funcAppMixedArgs, newObjMixedArgs, lambda, func, get, set,
  listAccess, getFunc, setFunc, objDecNew, print, closeFile, ifCond, construct,
  param, method, getMethod, setMethod, function, buildClass, implementingClass,
  commentedClass, modFromData, fileDoc, fileFromData, defaultOptSpace, local,
  smartAdd, varDecInit)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (
  arrayType, bindingError, buildModule', classVarAccess, constVar, constructor,
  contains, destructorError, discardFileLine, docInOutFunc, docMain,
  doubleRender, doxClass, doxFunc, doxMod, extraClass, global, implements,
  indexOf, indexToInt, inherit, int, intClass, intToIndex, listDecDef, listSet,
  mainFunction, notNull, openFileA, openFileR, openFileW, pi, setMethodCall,
  stateVar, stateVarDef, string)
import qualified Drasil.GOOL.LanguageRenderer.CommonGOOL as CG (classMethodCall,
  listAppend, listAdd, innerType)

import qualified Drasil.Shared.LanguageRenderer.CLike as C (setType, float,
  double, char, listType, void, notOp, andOp, orOp, self, litTrue, litFalse,
  litFloat, inlineIf, libFuncAppMixedArgs, libNewObjMixedArgs, listSize',
  statement, extObjDecNew, for, while, multiAssignError, multiReturnError,
  multiTypeError)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (ifExists,
  runStrategy, listSlice, stringListVals, stringListLists, forRange,
  notifyObservers)
import Drasil.Shared.AST (Terminator(..), FileType(..), fileD, FuncData(..), fd,
  ModData(..), md, updateMod, MethodData(..), mthd, updateMthd, ParamData(..),
  pd, updateParam, ProgData(..), progD, TypeData(..), td, ValData(..), vd,
  updateValDoc, AttachmentTag(..), VarData(..), vard, ScopeData, BinderD(..),
  bindFormD, FileData)
import Drasil.Shared.Helpers (angles, hicat, toCode, toState, onCodeValue,
  onStateValue, on2CodeValues, on2StateValues, on3CodeValues, on3StateValues,
  on2StateWrapped, onCodeList, onStateList, emptyIfEmpty)
import Drasil.Shared.State (MS, VS, lensGStoFS, lensMStoVS, modifyReturn,
  revFiles, addLangImport, addLangImportVS, setFileType, getClassName,
  setCurrMain, useVarName, setVarScope)

import Prelude hiding (break,print,(<>),sin,cos,tan,floor)
import qualified Prelude as P ((<>))
import Control.Lens.Zoom (zoom)
import Control.Monad (join)
import Control.Monad.State (modify)
import Data.Composition ((.:), (.:.), (.::), (.:::))
import Data.List (intercalate)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), ($$), parens, empty,
  equals, vcat, lbrace, rbrace, braces, colon, space, quotes, semi, brackets)
import qualified Drasil.Shared.LanguageRenderer.Common as CS (
  extFuncAppMixedArgs, extVar, listAccessFunc)

csExt :: String
csExt = "cs"

newtype CSharpCode a = CSC {unCSC :: a} deriving Eq

instance Functor CSharpCode where
  fmap f (CSC x) = CSC (f x)

instance Applicative CSharpCode where
  pure = CSC
  (CSC f) <*> (CSC x) = CSC (f x)

instance Monad CSharpCode where
  CSC x >>= f = f x

newtype CSharpProg = CSP {csProg :: ProgData}
newtype CSharpFile = CSF {csFile :: FileData}
newtype CSharpMod = CSMod {csMod  :: ModData}
newtype CSharpClass = CSCl {csClass :: Doc}
newtype CSharpStateVar = CSSV {csStateVar :: Doc}
newtype CSharpMethod = CSMthd {csMethod :: MethodData}
newtype CSharpAttachment = CSAttch {csAttachment :: Doc}
newtype CSharpVisibility = CSVis {csVis :: Doc}
newtype CSharpParam = CSParam {csParam :: ParamData}
newtype CSharpBody = CSBody {csBody :: Doc}
newtype CSharpBlock = CSBlock {csBlock :: Doc}
newtype CSharpStatement = CSStmt {csStmt :: (Doc, Terminator)}
newtype CSharpVar = CSVar {csVar :: VarData}
newtype CSharpScope = CSScp {csScp :: ScopeData}
newtype CSharpVal = CSVal {csVal :: ValData}
newtype CSharpBinder = CSBind {csBind :: BinderD}
newtype CSharpType = CSType {csType :: TypeData}

instance OOProg CSharpCode CSharpProg CSharpFile CSharpMod CSharpClass CSharpStateVar CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpBlock CSharpStatement CSharpVar CSharpScope CSharpVal CSharpBinder CSharpType

instance ProgramSym CSharpCode CSharpProg CSharpFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ onCodeList (CSP . progD n st) (fmap (fmap csFile) fs)

instance CommonRenderSym CSharpCode CSharpMethod CSharpVisibility CSharpParam CSharpBody CSharpBlock CSharpStatement CSharpVar CSharpScope CSharpVal CSharpBinder CSharpType
instance OORenderSym CSharpCode CSharpFile CSharpMod CSharpClass CSharpStateVar CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpBlock CSharpStatement CSharpVar CSharpScope CSharpVal CSharpBinder CSharpType

instance FileSym CSharpCode CSharpFile CSharpMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc csExt m

  docMod = CP.doxMod csExt

instance RenderFile CSharpCode CSharpFile CSharpMod CSharpStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    pure . CSF . R.commentedMod (csFile $ unCSC fl) <$> cmt'

  fileFromData = G.fileFromData (fmap . (\f -> CSF . fileD f . csMod))

instance ImportSym CSharpCode CSharpStatement where
  langImport = toCode . csImport
  modImport = langImport

instance AttachmentSym CSharpCode CSharpAttachment where
  classLevel = pure $ CSAttch R.classLevel
  instanceLevel = pure $ CSAttch R.instanceLevel

instance PermElim CSharpCode CSharpAttachment where
  perm = csAttachment . unCSC
  binding = error $ CP.bindingError csName

instance BodySym CSharpCode CSharpBody CSharpBlock where
  body = onStateList (onCodeList (CSBody . R.body . fmap csBlock))

  addComments s = fmap (fmap (CSBody . R.addComments s commentStart . csBody))

instance RenderBody CSharpCode CSharpBody where
  multiBody = fmap (fmap CSBody) . G.multiBody

instance BodyElim CSharpCode CSharpBody where
  body = csBody . unCSC

instance BlockSym CSharpCode CSharpBlock CSharpStatement where
  block = fmap (fmap $ fmap CSBlock) G.block

instance RenderBlock CSharpCode CSharpBlock where
  multiBlock = fmap (fmap CSBlock) . G.multiBlock

instance BlockElim CSharpCode CSharpBlock where
  block = csBlock . unCSC

instance TypeSym CSharpCode CSharpType where
  bool = addSystemImport csBoolType
  int = CP.int
  float = C.float
  double = C.double
  char = C.char
  string = CP.string
  infile = csInfileType
  outfile = csOutfileType
  referenceType = id -- Ignore reference types in "high-level" langauges for now; later on think about using boxed/unboxed types
  listType t = do
    modify (addLangImportVS csGeneric)
    C.listType csList t
  arrayType = CP.arrayType
  setType t = do
    modify (addLangImportVS csGeneric)
    C.setType csSet t
  innerType = CG.innerType
  funcType = csFuncType
  void = C.void

instance OOTypeSym CSharpCode CSharpType where
  obj = G.obj

instance RenderType CSharpCode CSharpType where
  multiType _ = error $ C.multiTypeError csName
  typeFromData t s d = toState $ toCode $ CSType $ td t s d

instance TypeElim CSharpCode CSharpType where
  getCodeType = cType . csType . unCSC

instance TypeString CSharpCode CSharpType where
  getTypeString = typeString . csType . unCSC

instance InternalTypeElim CSharpCode CSharpType where
  type' = typeDoc . csType . unCSC

instance ScopeSym CSharpCode CSharpScope where
  global = fmap CSScp CP.global
  mainFn = local
  local = fmap CSScp G.local

instance ScopeElim CSharpCode CSharpScope where
  scopeData = unCSC

instance VariableSym CSharpCode CSharpVar CSharpType where
  var         = G.var
  constant    = var
  extVar      = CS.extVar

instance OOVariableSym CSharpCode CSharpVar CSharpVal CSharpType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess = classVarAccess
  instanceVarAccess = G.instanceVarAccess

instance SelfSym CSharpCode CSharpVar where
  self = C.self

instance VariableElim CSharpCode CSharpVar CSharpType where
  variableName = varName . csVar . unCSC
  variableType = onCodeValue (CSType . varType . csVar)

instance InternalVarElim CSharpCode CSharpVar where
  variableBind = varBind . csVar . unCSC
  variable = varDoc . csVar . unCSC

instance RenderVariable CSharpCode CSharpVar CSharpType where
  varFromData b n t' d = do
    t <- t'
    toState $ on2CodeValues (CSVar .: vard b n) (fmap csType t) (toCode d)

instance ValueSym CSharpCode CSharpVal CSharpType where
  valueType = onCodeValue (CSType . valType . csVal)

instance Argument CSharpCode CSharpVal where
  pointerArg = id

instance Literal CSharpCode CSharpVal CSharpType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = C.litFloat
  litInt = G.litInt
  litString = G.litString
  litArray = csLitList arrayType
  litSet = csLitList setType
  litList = csLitList listType

instance MathConstant CSharpCode CSharpVal where
  pi = CP.pi

instance VariableValue CSharpCode CSharpVar CSharpVal where
  valueOf = G.valueOf

instance CommandLineArgs CSharpCode CSharpVal where
  arg n = G.arg (litInt n) argsList
  argsList = G.argsList args
  argExists i = listSize argsList ?> litInt (fromIntegral i)

instance NumericExpression CSharpCode CSharpVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExprNumDbl $ csUnaryMath "Sqrt"
  (#|) = unExpr $ csUnaryMath "Abs"
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) = binExpr G.divideOp
  (#%) = binExpr G.moduloOp
  (#^) = binExprNumDbl' $ addSystemImport $ powerPrec $ mathFunc "Pow"

  log = unExprNumDbl $ csUnaryMath "Log10"
  ln = unExprNumDbl $ csUnaryMath "Log"
  exp = unExprNumDbl $ csUnaryMath "Exp"
  sin = unExprNumDbl $ csUnaryMath "Sin"
  cos = unExprNumDbl $ csUnaryMath "Cos"
  tan = unExprNumDbl $ csUnaryMath "Tan"
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExprNumDbl $ csUnaryMath "Asin"
  arccos = unExprNumDbl $ csUnaryMath "Acos"
  arctan = unExprNumDbl $ csUnaryMath "Atan"
  floor = unExpr $ csUnaryMath "Floor"
  ceil = unExpr $ csUnaryMath "Ceiling"

instance BooleanExpression CSharpCode CSharpVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison CSharpCode CSharpVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression CSharpCode CSharpVar CSharpVal CSharpBinder CSharpType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs = CS.extFuncAppMixedArgs
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda csLambda

  notNull = CP.notNull nullLabel

instance OOValueExpression CSharpCode CSharpVar CSharpVal CSharpType where
  newObjMixedArgs = G.newObjMixedArgs (new P.<> " ")
  extNewObjMixedArgs _ = newObjMixedArgs
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue CSharpCode CSharpVar CSharpVal CSharpType where
  inputFunc = addSystemImport csReadLineFunc
  printFunc = addSystemImport $ mkStateVal void (text $ csConsole `access`
    csWrite)
  printLnFunc = addSystemImport $ mkStateVal void (text $ csConsole `access`
    csWriteLine)
  printFileFunc w' = on2StateWrapped (\w vt ->
    mkVal vt . R.printFile csWrite . RC.value $ w) w' void
  printFileLnFunc w' = on2StateWrapped (\w vt ->
    mkVal vt . R.printFile csWriteLine . RC.value $ w) w' void

  cast = csCast

  call = G.call csNamedArgSep

  valFromData p i t' d = do
    t <- t'
    toState $ on2CodeValues (CSVal .: vd p i) (fmap csType t) (toCode d)

instance ValueElim CSharpCode CSharpVal where
  valuePrec = valPrec . csVal . unCSC
  valueInt = valInt . csVal . unCSC
  value = val . csVal . unCSC

instance InternalValueExp CSharpCode CSharpVar CSharpVal CSharpType where
  objMethodCallMixedArgs' = G.objMethodCall
  classMethodCallMixedArgs' = CG.classMethodCall

instance OOFunctionSym CSharpCode CSharpVal CSharpType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure $ unCSC f)

instance GetSet CSharpCode CSharpVar CSharpVal where
  get = G.get
  set = G.set

instance IndexTranslator CSharpCode CSharpVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference CSharpCode CSharpVal where
  makeRef = id
  maybeDeref = id

instance Array CSharpCode CSharpVar CSharpVal where
  arrayElem = G.arrayElem
  arrayLength arr = valueOf $ instanceVarAccess arr (var "Length" int)
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in cast arrTp (objMethodCall arrTp arr "Clone" [])

instance List CSharpCode CSharpVal where
  listSize = C.listSize' csListSize
  listAccess = G.listAccess unCSC
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf = CP.indexOf csIndex

instance ListStatement CSharpCode CSharpStatement CSharpVal where
  listAdd = CG.listAdd csListAdd
  listAppend = CG.listAppend csListAppend
  listSet = CP.listSet

instance Set CSharpCode CSharpVal where
  contains = CP.contains csContains
  setAdd = CP.setMethodCall csListAppend
  setRemove = CP.setMethodCall csListRemove
  setUnion = CP.setMethodCall csUnionWith

instance InternalList CSharpCode CSharpBlock CSharpVar CSharpVal where
  listSlice' = M.listSlice

instance InternalGetSet CSharpCode CSharpVar CSharpVal CSharpType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc CSharpCode CSharpVal CSharpType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym CSharpCode CSharpBinder CSharpType where
  binder nm tp = onCodeValue (CSBind . bindFormD nm) <$> (fmap $ fmap csType) tp

instance BinderElim CSharpCode CSharpBinder CSharpType where
  binderName = bindName . csBind . unCSC
  binderType = onCodeValue (CSType . bindType . csBind)

instance InternalBinderElim CSharpCode CSharpBinder where
  binderElim = text . bindName . csBind . unCSC

instance RenderFunction CSharpCode CSharpType where
  funcFromData d = onStateValue (onCodeValue ((`fd` d) . csType))

instance FunctionElim CSharpCode CSharpType where
  functionType = onCodeValue (CSType . fType)

instance InternalAssignStmt CSharpCode CSharpStatement CSharpVar CSharpVal where
  multiAssign _ _ = error $ C.multiAssignError csName

instance InternalIOStmt CSharpCode CSharpStatement CSharpVal where
  printSt _ _ va' vb' = do
    va <- zoom lensMStoVS va'
    vb <- zoom lensMStoVS vb'
    stmtFromData (R.print va vb) Semi

instance InternalControlStmt CSharpCode CSharpStatement CSharpVal where
  multiReturn _ = error $ C.multiReturnError csName

instance RenderStatement CSharpCode CSharpStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s) Empty

instance StatementElim CSharpCode CSharpStatement where
  statement = C.statement
  preStatement = fst . csStmt . unCSC

instance StatementTerm CSharpCode CSharpStatement where
  statementTerm = snd . csStmt . unCSC

instance EmptyStatement CSharpCode CSharpStatement where
  emptyStmt = stmtFromData empty Empty

instance MultiStatement CSharpCode CSharpStatement where
  multi = onStateList (onCodeList (CSStmt . R.multiStmt . fmap csStmt))

instance ValueStatement CSharpCode CSharpStatement CSharpVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v) Semi

instance AssignStatement CSharpCode CSharpStatement CSharpVar CSharpVal where
  assign vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.assign vr v) Semi
  (&-=) vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.subAssign vr v) Semi
  (&+=) vr' v'= do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.addAssign vr v) Semi
  (&++) vr' = do
    vr <- zoom lensMStoVS vr'
    stmtFromData (R.increment vr) Semi
  (&--) vr' = do
    vr <- zoom lensMStoVS vr'
    stmtFromData (R.decrement vr) Semi

instance DeclStatement CSharpCode CSharpBody CSharpStatement CSharpVar CSharpScope CSharpVal where
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    G.varDecInit (csScp . unCSC) v scp
    csVarDec (variableBind v) $
      stmtFromData
        ( unCSC (csAttachment <$> attachmentTag (variableBind v)) <+>
          type' (variableType v) <+>
          RC.variable v
        )
        Semi
  varDecDef vr scp vl' = do
    vDec <- varDec vr scp
    vl <- zoom lensMStoVS vl'
    stmtFromData (preStatement vDec <+> equals <+> RC.value vl) Semi
  setDec = varDec
  setDecDef = varDecDef
  listDec n vr' scp = do
    vDec <- varDec vr' scp
    vr <- zoom lensMStoVS vr'
    nVal <- zoom lensMStoVS (litInt n)
    let assignDoc = renderListDec vr nVal
    stmtFromData (preStatement vDec <> assignDoc) Semi
  listDecDef = CP.listDecDef
  arrayDec n _ vr' scp = do
    sz <- zoom lensMStoVS (litInt n :: VS (CSharpCode CSharpVal))
    vr <- zoom lensMStoVS vr'
    G.varDecInit (csScp . unCSC) vr scp
    let tp = variableType vr
    innerTp <- zoom lensMStoVS (innerType $ pure tp)
    stmtFromData
      ( type' tp <+> RC.variable vr <+> equals <+>
        new' <+> type' innerTp <> brackets (RC.value sz)
      )
      Semi
  arrayDecDef vr' scp vals' = do
    vals <- mapM (zoom lensMStoVS) vals'
    vDec <- varDec vr' scp
    stmtFromData
      (preStatement vDec <+> equals <+> braces (valueList vals)) Semi
  constDecDef vr' scp vl' = do
    vr <- zoom lensMStoVS vr'
    vl <- zoom lensMStoVS vl'
    G.varDecInit (csScp . unCSC) vr scp
    stmtFromData (renderConstDecDef vr vl) Semi
  funcDecDef = csFuncDecDef

instance OODeclStatement CSharpCode CSharpStatement CSharpVar CSharpScope CSharpVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole CSharpCode CSharpStatement CSharpVal where
  print      = csPrint False Nothing printFunc
  printLn    = csPrint True  Nothing printLnFunc
  printStr   = csPrint False Nothing printFunc   . litString
  printStrLn = csPrint True  Nothing printLnFunc . litString

instance ReadConsole CSharpCode CSharpStatement CSharpVar where
  getInput v = v &= csInput (onStateValue variableType v) inputFunc
  discardInput = csDiscardInput inputFunc

instance FileHandling CSharpCode CSharpStatement CSharpVar CSharpVal where
  openFileR = CP.openFileR csOpenFileR
  openFileW = CP.openFileW csOpenFileWorA
  openFileA = CP.openFileA csOpenFileWorA
  closeFile = G.closeFile csClose

instance PrintFile CSharpCode CSharpStatement CSharpVal where
  printFile f      = csPrint False (Just f) (printFileFunc f)
  printFileLn f    = csPrint True  (Just f) (printFileLnFunc f)
  printFileStr f   = csPrint False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = csPrint True  (Just f) (printFileLnFunc f) . litString

instance ReadFile CSharpCode CSharpStatement CSharpVar CSharpVal where
  getFileInput f v = v &= csInput (onStateValue variableType v) (csFileInput f)
  discardFileInput f = valStmt $ csFileInput f
  getFileInputLine = getFileInput
  discardFileLine = CP.discardFileLine csReadLine
  getFileInputAll f v = while ((f $. funcFromData (dot <> text csEOS) bool) ?!)
    (oneLiner $ listAppend (valueOf v) (csFileInput f))

instance StringStatement CSharpCode CSharpStatement CSharpVar CSharpVal where
  stringSplit d vnew s = assign vnew $ newObj (listType string)
    [s $. csSplitFunc d]

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement CSharpCode CSharpStatement CSharpVar CSharpVal where
  inOutCall = csInOutCall funcApp
  extInOutCall m = csInOutCall (extFuncApp m)

instance OOFuncAppStatement CSharpCode CSharpStatement CSharpVar CSharpVal where
  selfInOutCall = csInOutCall selfMethodCall

instance CommentStatement CSharpCode CSharpStatement where
  comment c = stmtFromData (R.comment c commentStart) Empty

instance ControlStatement CSharpCode CSharpBody CSharpStatement CSharpVar CSharpVal where
  break =  stmtFromData R.break Semi
  continue =  stmtFromData R.continue Semi

  returnStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (R.return' [v]) Semi

  throw msg' = do
    modify (addLangImport csSystem)
    msg <- zoom lensMStoVS (litString msg')
    stmtFromData (csThrowDoc msg) Semi

  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    stmtFromData
      (G.ifCond parens bodyStart G.defaultOptSpace elseIfLabel bodyEnd empty condPair' elseSec)
      Empty
  switch val' cases' dflt' = do
    brk <- break
    val <- zoom lensMStoVS val'
    vals <- mapM (zoom lensMStoVS . fst) cases'
    bods <- mapM snd cases'
    dflt <- dflt'
    stmtFromData (R.switch parens brk val dflt (zip vals bods)) Semi

  ifExists = M.ifExists

  for initial' guard' update' bod' = do
    initial <- loopStmt initial'
    guard <- zoom lensMStoVS guard'
    update <- loopStmt update'
    bod <- bod'
    stmtFromData
      (C.for
       (preStatement initial)
       (RC.value guard)
       (preStatement update)
       (RC.body bod)
      ) Empty
  forRange = M.forRange
  forEach vr' iterator' bod' = do
    vr <- zoom lensMStoVS vr'
    iterator <- zoom lensMStoVS iterator'
    bod <- bod'
    stmtFromData
      (R.forEach
        csForEach inLabel
        (type' (variableType vr))
        (RC.variable vr)
        (RC.value iterator)
        (RC.body bod)
      ) Empty
  while val' bod' = do
    val <- zoom lensMStoVS val'
    bod <- bod'
    stmtFromData
      (C.while parens bodyStart bodyEnd (RC.value val) (RC.body bod))
      Empty

  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    stmtFromData (csTryCatch try catch) Empty

  assert condition errorMessage = do
    modify (addLangImport csDiagnostics)
    cond <- zoom lensMStoVS condition
    errMsg <- zoom lensMStoVS errorMessage
    stmtFromData (csAssert cond errMsg) Empty

instance ObserverPattern CSharpCode CSharpStatement CSharpType where
  notifyObservers = M.notifyObservers

instance StrategyPattern CSharpCode CSharpBody CSharpBlock CSharpVar CSharpVal where
  runStrategy = fmap (fmap CSBlock) .:: M.runStrategy

instance VisibilitySym CSharpCode CSharpVisibility where
  private = pure $ CSVis R.private
  public = pure $ CSVis R.public

instance RenderVisibility CSharpCode CSharpVisibility where
  visibilityFromData _ = pure . CSVis

instance VisibilityElim CSharpCode CSharpVisibility where
  visibility = csVis . unCSC

instance MethodTypeSym CSharpCode CSharpType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym CSharpCode CSharpType where
  construct = G.construct

instance ParameterSym CSharpCode CSharpParam CSharpVar where
  param = G.param R.param
  pointerParam = param

instance RenderParam CSharpCode CSharpParam CSharpVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (CSParam .: pd) (fmap csVar v) (toCode d)

instance ParamElim CSharpCode CSharpParam CSharpType where
  parameterName = variableName . onCodeValue (CSVar . paramVar . csParam)
  parameterType = variableType . onCodeValue (CSVar . paramVar . csParam)
  parameter = paramDoc . csParam . unCSC

instance MethodSym CSharpCode CSharpMethod CSharpVisibility CSharpParam CSharpBody CSharpVar CSharpType where
  docMain = CP.docMain
  function = G.function
  mainFunction = CP.mainFunction string csMain
  docFunc = CP.doxFunc

  inOutFunc n s = csInOut (function n s)
  docInOutFunc n s = CP.docInOutFunc (inOutFunc n s)

instance OOMethodSym CSharpCode CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpVar CSharpVal CSharpType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor ps is b = getClassName >>= (\n -> CP.constructor n ps is b)

  inOutMethod n s p = csInOut (method n s p)
  docInOutMethod n s p = CP.docInOutFunc (inOutMethod n s p)

instance RenderMethod CSharpCode CSharpMethod CSharpStatement where
  commentedFunc cmt' m' = do
    m <- m'
    cmt <- cmt'
    pure $ pure $ CSMthd $
      updateMthd (csMethod $ unCSC m) (R.commentedItem (statement cmt))

  mthdFromData _ d = pure $ pure $ CSMthd $ mthd "" d

instance OORenderMethod CSharpCode CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpType where
  intMethod m n s p t ps b = do
    modify (if m then setCurrMain else id)
    tp <- t
    pms <- sequence ps
    pure . CSMthd . mthd n . renderMethod n s p tp pms <$> b
  intFunc = intMethod
  destructor _ = error $ CP.destructorError csName

instance MethodElim CSharpCode CSharpMethod where
  method = mthdDoc . csMethod . unCSC

instance StateVarSym CSharpCode CSharpStateVar CSharpAttachment CSharpVisibility CSharpVar CSharpVal where
  stateVar = fmap (fmap CSSV) .:. CP.stateVar
  stateVarDef = fmap (fmap CSSV) .:: CP.stateVarDef
  constVar = fmap (fmap CSSV) .:. CP.constVar empty

instance StateVarElim CSharpCode CSharpStateVar where
  stateVar = csStateVar . unCSC

instance ClassSym CSharpCode CSharpClass CSharpStateVar CSharpMethod where
  buildClass = G.buildClass CP.inherit
  extraClass = CP.extraClass CP.inherit
  implementingClass = G.implementingClass CP.implements

  docClass = CP.doxClass

instance RenderClass CSharpCode CSharpClass CSharpStateVar CSharpMethod CSharpVisibility CSharpStatement where
  intClass = fmap (fmap CSCl) .::: CP.intClass R.class'
  commentedClass = fmap (fmap CSCl) .: G.commentedClass

instance ClassElim CSharpCode CSharpClass where
  class' = csClass . unCSC

instance ModuleSym CSharpCode CSharpMod CSharpClass CSharpMethod where
  buildModule n = CP.buildModule' n langImport

instance RenderMod CSharpCode CSharpMod where
  modFromData n = G.modFromData n (toCode . CSMod . md n)
  updateModuleDoc f = onCodeValue (CSMod . updateMod f . csMod)

instance ModuleElim CSharpCode CSharpMod where
  module' = modDoc . csMod . unCSC

instance BlockCommentSym CSharpCode CSharpStatement where
  blockComment lns = toCode $ CSStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = onStateValue
    (\lns -> toCode $ CSStmt
      (R.docCmt lns docCmtStart blockCmtEnd, Empty)
    )

addSystemImport :: VS a -> VS a
addSystemImport = (>>) $ modify (addLangImportVS csSystem)

csName, csVersion :: String
csName = "C#"
csVersion = "6.0"

stmtFromData :: Doc -> Terminator -> MS (CSharpCode CSharpStatement)
stmtFromData d t = toState $ toCode $ CSStmt (d, t)

csImport :: Label -> CSharpStatement
csImport n = CSStmt (text ("using " P.<> n), Semi)

csBoolType :: (RenderType r typ) => VS (r typ)
csBoolType = typeFromData Boolean csBool (text csBool)

csFuncType :: [VS (CSharpCode CSharpType)] -> VS (CSharpCode CSharpType) -> VS (CSharpCode CSharpType)
csFuncType ps r = do
  pts <- sequence ps
  rt <- r
  typeFromData (Func (getCodeType <$> pts) (getCodeType rt))
    (csFunc `containing` intercalate listSep (getTypeString <$> pts P.<> [rt]))
    (text csFunc <> angles (hicat listSep' $ type' <$> pts P.<> [rt]))

csForEach, csNamedArgSep, csLambdaSep :: Doc
csForEach = text "foreach"
csNamedArgSep = colon <> space
csLambdaSep = text "=>"

csSystem, csConsole, csGeneric, csDiagnostics, csIO, csList, csSet, csInt, csFloat, csBool,
  csChar, csParse, csReader, csWriter, csReadLine, csWrite, csWriteLine,
  csIndex, csContains, csListAdd, csListSize, csListAppend, csListRemove,
  csClose, csEOS, csSplit, csMain, csFunc, csUnionWith :: String
csSystem = "System"
csConsole = "Console"
csGeneric = csSysAccess $ "Collections" `access` "Generic"
csDiagnostics = csSysAccess "Diagnostics"
csIO = csSysAccess "IO"
csList = "List"
csSet = "HashSet"
csInt = "Int32"
csFloat = "Single"
csBool = "Boolean"
csChar = "Char"
csParse = "Parse"
csReader = "StreamReader"
csWriter = "StreamWriter"
csReadLine = "ReadLine"
csWrite = "Write"
csWriteLine = "WriteLine"
csIndex = "IndexOf"
csContains = "Contains"
csListAdd = "Insert"
csListSize = "Count"
csListAppend = "Add"
csListRemove = "Remove"
csClose = "Close"
csEOS = "EndOfStream"
csSplit = "Split"
csMain = "Main"
csFunc = "Func"
csUnionWith = "UnionWith"

csSysAccess :: String -> String
csSysAccess = access csSystem

csUnaryMath :: String -> VSOp
csUnaryMath = addSystemImport . unOpPrec . mathFunc

csInfileType :: (RenderType r typ) => VS (r typ)
csInfileType = join $ modifyReturn (addLangImportVS csIO) $
  typeFromData InFile csReader (text csReader)

csOutfileType :: (RenderType r typ) => VS (r typ)
csOutfileType = join $ modifyReturn (addLangImportVS csIO) $
  typeFromData OutFile csWriter (text csWriter)

csLitList
  :: (VS (CSharpCode CSharpType) -> VS (CSharpCode CSharpType))
  -> VS (CSharpCode CSharpType)
  -> [VS (CSharpCode CSharpVal)]
  -> VS (CSharpCode CSharpVal)
csLitList f t' es' = do
  es <- sequence es'
  lt <- f t'
  mkVal lt (new' <+> type' lt
    <+> braces (valueList es))

csLambda :: [CSharpCode CSharpBinder] -> CSharpCode CSharpVal -> Doc
csLambda ps ex = parens (binderList ps) <+> csLambdaSep <+> RC.value ex

csReadLineFunc :: VS (CSharpCode CSharpVal)
csReadLineFunc = extFuncApp csConsole csReadLine string []

csIntParse :: VS (CSharpCode CSharpVal) -> VS (CSharpCode CSharpVal)
csIntParse v = extFuncApp csInt csParse int [v]

csFloatParse :: VS (CSharpCode CSharpVal) -> VS (CSharpCode CSharpVal)
csFloatParse v = extFuncApp csFloat csParse float [v]

csDblParse :: VS (CSharpCode CSharpVal) -> VS (CSharpCode CSharpVal)
csDblParse v = extFuncApp CP.doubleRender csParse double [v]

csBoolParse :: VS (CSharpCode CSharpVal) -> VS (CSharpCode CSharpVal)
csBoolParse v = extFuncApp csBool csParse bool [v]

csCharParse :: VS (CSharpCode CSharpVal) -> VS (CSharpCode CSharpVal)
csCharParse v = extFuncApp csChar csParse char [v]

csSplitFunc :: Char -> VS (CSharpCode FuncData)
csSplitFunc d = func csSplit (listType string) [litChar d]

csCast
  :: VS (CSharpCode CSharpType)
  -> VS (CSharpCode CSharpVal)
  -> VS (CSharpCode CSharpVal)
csCast = join .: on2StateValues (\t v -> csCast' (getCodeType t) (getCodeType $
  valueType v) t v)
  where csCast' Double String _ v = csDblParse (toState v)
        csCast' Float String _ v = csFloatParse (toState v)
        csCast' _ _ t v = mkStateVal (toState t) (R.castObj (R.cast
          (type' t)) (RC.value v))

-- This implementation generates a statement lambda to define the function.
-- C# 7 supports local functions, which would be a cleaner way to implement
-- this, but the mcs compiler used in our Travis builds does not yet support
-- all features of C# 7, so we cannot generate local functions.
-- If support for local functions is added to mcs in the future, this
-- should be re-written to generate a local function.
csFuncDecDef
  :: VS (CSharpCode CSharpVar)
  -> CSharpCode CSharpScope
  -> [VS (CSharpCode CSharpVar)]
  -> MS (CSharpCode CSharpBody)
  -> MS (CSharpCode CSharpStatement)
csFuncDecDef v scp ps bod = do
  vr <- zoom lensMStoVS v
  modify $ useVarName $ variableName vr
  modify $ setVarScope (variableName vr) (csScp $ scopeData scp)
  pms <- mapM (zoom lensMStoVS) ps
  t <- zoom lensMStoVS $ funcType (pure . variableType <$> pms)
    (pure $ variableType vr)
  b <- bod
  modify (addLangImport csSystem)
  stmtFromData (type' t <+> text (variableName vr) <+> equals <+>
    parens (variableList pms) <+> csLambdaSep <+> bodyStart $$
    indent (RC.body b) $$ bodyEnd) Semi

csThrowDoc :: CSharpCode CSharpVal -> Doc
csThrowDoc errMsg = throwLabel <+> new' <+> exceptionObj' <>
  parens (RC.value errMsg)

csTryCatch :: CSharpCode CSharpBody -> CSharpCode CSharpBody -> Doc
csTryCatch tb cb = vcat [
  tryLabel <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+>
    lbrace,
  indent $ RC.body cb,
  rbrace]

csAssert :: CSharpCode CSharpVal -> CSharpCode CSharpVal -> Doc
csAssert condition errorMessage = vcat [
  text "Debug.Assert(" <+> RC.value condition <+> text "," <+> RC.value errorMessage <> text ")" <> semi
  ]

csDiscardInput :: VS (CSharpCode CSharpVal) -> MS (CSharpCode CSharpStatement)
csDiscardInput = valStmt

csFileInput
  :: (TypeSym r typ, InternalValueExp r var CSharpVal typ)
  => VS (r CSharpVal) -> VS (r CSharpVal)
csFileInput f = objMethodCallNoParams string f csReadLine

csInput
  :: VS (CSharpCode CSharpType)
  -> VS (CSharpCode CSharpVal)
  -> VS (CSharpCode CSharpVal)
csInput tp inFn = do
  t <- tp
  csInputImport (getCodeType t) (csInput' (getCodeType t) inFn)
  where csInput' Integer = csIntParse
        csInput' Float = csFloatParse
        csInput' Double = csDblParse
        csInput' Boolean = csBoolParse
        csInput' String = id
        csInput' Char = csCharParse
        csInput' _ = error "Attempt to read value of unreadable type"
        csInputImport t = if t `elem` [Integer, Float, Double, Boolean, Char]
          then addSystemImport else id

csOpenFileR
  :: (OOValueExpression r var val typ) => VS (r val) -> VS (r typ) -> VS (r val)
csOpenFileR n r = newObj r [n]

csOpenFileWorA
  :: (OOValueExpression r var val typ)
  => VS (r val) -> VS (r typ) -> VS (r val) -> VS (r val)
csOpenFileWorA n w a = newObj w [n, a]

csRef :: Doc -> Doc
csRef p = text "ref" <+> p

csOut :: Doc -> Doc
csOut p = text "out" <+> p

csInOutCall
  :: (Label -> VS (CSharpCode CSharpType) -> [VS (CSharpCode CSharpVal)] -> VS (CSharpCode CSharpVal))
  -> Label
  -> [VS (CSharpCode CSharpVal)]
  -> [VS (CSharpCode CSharpVar)]
  -> [VS (CSharpCode CSharpVar)]
  -> MS (CSharpCode CSharpStatement)
csInOutCall f n ins [out] [] = assign out $ f n (onStateValue variableType out)
  ins
csInOutCall f n ins [] [out] = assign out $ f n (onStateValue variableType out)
  (valueOf out : ins)
csInOutCall f n ins outs both = valStmt $ f n void
  (fmap
    (fmap (fmap ((CSVal . updateValDoc csRef) . csVal)) . valueOf)
    both P.<> ins P.<> fmap
    (onStateValue (onCodeValue (CSVal . updateValDoc csOut)) . (fmap (fmap csVal) . valueOf))
    outs
  )

csVarDec :: AttachmentTag -> MS (CSharpCode stmt) -> MS (CSharpCode stmt)
csVarDec ClassLevel _ = error "ClassLevel variables can't be declared locally to a function in C#. Use stateVar to make a ClassLevel state variable instead."
csVarDec InstanceLevel d = d

csInOut
  :: (VS (CSharpCode CSharpType) -> [MS (CSharpCode CSharpParam)] -> MS (CSharpCode CSharpBody) -> MS (CSharpCode mthd))
  -> [VS (CSharpCode CSharpVar)]
  -> [VS (CSharpCode CSharpVar)]
  -> [VS (CSharpCode CSharpVar)]
  -> MS (CSharpCode CSharpBody)
  -> MS (CSharpCode mthd)
csInOut f ins [v] [] b = f (onStateValue variableType v) (param <$> ins)
  (on3StateValues
    (on3CodeValues (CSBody .:. surroundBody))
    (fmap csStmt <$> varDec v local)
    (fmap (fmap csBody) b)
    (fmap (fmap csStmt) $ returnStmt $ valueOf v)
  )
csInOut f ins [] [v] b = f
  (onStateValue variableType v)
  (param <$> v : ins)
  (on2StateValues
    (on2CodeValues (CSBody .: appendToBody))
    (fmap (fmap csBody) b)
    (fmap (fmap csStmt) $ returnStmt $ valueOf v)
  )
csInOut f ins outs both b = f
  void
  (fmap
    (onStateValue
     (onCodeValue (CSParam . updateParam csRef)) . (fmap (fmap csParam) . param)
    )
    both P.<> fmap param ins P.<> fmap
    (onStateValue
     (onCodeValue (CSParam . updateParam csOut)) . (fmap (fmap csParam) . param)
    )
    outs
  )
  b

csPrint
  ::
    ( BodySym r bod block
    , BlockSym r block stmt
    , ValueSym r val typ
    , Comparison r val
    , Literal r val typ
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , TypeSym r typ
    , VariableSym r var typ
    , VariableValue r var val
    , List r val
    , ScopeSym r scope
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    , PrintFile r stmt val
    , InternalIOStmt r stmt val
    , TypeElim r typ
    )
  => Bool -> Maybe (VS (r val)) -> VS (r val) -> VS (r val) -> MS (r stmt)
csPrint newLn f printFn v = zoom lensMStoVS v >>= csPrint' . getCodeType . valueType
  where csPrint' (Array _) = multi [printStr "[",
          print $ extFuncApp "string" "Join" string [litString ", ", v],
          printMaybeNewLn $ litString "]"]
        csPrint' _ = G.print newLn f printFn v
        printMaybeNewLn = if newLn then printLn else print

-- | The logic to render C# code is contained in this module
module Drasil.GOOL.LanguageRenderer.CSharpRenderer (
  -- * C# Code Configuration -- defines syntax of all C# code
  csProg, csName, csVersion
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
import Drasil.Shared.Helpers (angles, hicat, toState, onStateValue,
  on2StateValues, on3StateValues, on2StateWrapped, onStateList, emptyIfEmpty)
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

instance OOProg CSharpProg CSharpFile CSharpMod CSharpClass CSharpStateVar CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpBlock CSharpStatement CSharpVar CSharpScope CSharpVal CSharpBinder CSharpType

instance ProgramSym CSharpProg CSharpFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ (CSP . progD n st) (fmap csFile fs)

instance CommonRenderSym CSharpMethod CSharpVisibility CSharpParam CSharpBody CSharpBlock CSharpStatement CSharpVar CSharpScope CSharpVal CSharpBinder CSharpType
instance OORenderSym CSharpFile CSharpMod CSharpClass CSharpStateVar CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpBlock CSharpStatement CSharpVar CSharpScope CSharpVal CSharpBinder CSharpType

instance FileSym CSharpFile CSharpMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc csExt m

  docMod = CP.doxMod csExt

instance RenderFile CSharpFile CSharpMod CSharpStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    CSF . R.commentedMod (csFile fl) <$> cmt'

  fileFromData = G.fileFromData (\f -> CSF . fileD f . csMod)

instance ImportSym CSharpStatement where
  langImport = csImport
  modImport = langImport

instance AttachmentSym CSharpAttachment where
  classLevel = CSAttch R.classLevel
  instanceLevel = CSAttch R.instanceLevel

instance PermElim CSharpAttachment where
  perm = csAttachment
  binding = error $ CP.bindingError csName

instance BodySym CSharpBody CSharpBlock where
  body = onStateList (CSBody . R.body . fmap csBlock)

  addComments s = fmap (CSBody . R.addComments s commentStart . csBody)

instance RenderBody CSharpBody where
  multiBody = fmap CSBody . G.multiBody

instance BodyElim CSharpBody where
  body = csBody

instance BlockSym CSharpBlock CSharpStatement where
  block = fmap CSBlock . G.block

instance RenderBlock CSharpBlock where
  multiBlock = fmap CSBlock . G.multiBlock

instance BlockElim CSharpBlock where
  block = csBlock

instance TypeSym CSharpType where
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

instance OOTypeSym CSharpType where
  obj = G.obj

instance RenderType CSharpType where
  multiType _ = error $ C.multiTypeError csName
  typeFromData t s d = toState $ CSType $ td t s d

instance TypeElim CSharpType where
  getCodeType = cType . csType

instance TypeString CSharpType where
  getTypeString = typeString . csType

instance InternalTypeElim CSharpType where
  type' = typeDoc . csType

instance ScopeSym CSharpScope where
  global = CSScp CP.global
  mainFn = local
  local = CSScp G.local

instance ScopeElim CSharpScope where
  scopeData = id

instance VariableSym CSharpVar CSharpType where
  var         = G.var
  constant    = var
  extVar      = CS.extVar

instance OOVariableSym CSharpVar CSharpVal CSharpType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess = classVarAccess
  instanceVarAccess = G.instanceVarAccess

instance SelfSym CSharpVar where
  self = C.self

instance VariableElim CSharpVar CSharpType where
  variableName = varName . csVar
  variableType = CSType . varType . csVar

instance InternalVarElim CSharpVar where
  variableBind = varBind . csVar
  variable = varDoc . csVar

instance RenderVariable CSharpVar CSharpType where
  varFromData b n t' d = do
    t <- t'
    toState $ (CSVar .: vard b n) (csType t) d

instance ValueSym CSharpVal CSharpType where
  valueType = CSType . valType . csVal

instance Argument CSharpVal where
  pointerArg = id

instance Literal CSharpVal CSharpType where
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

instance MathConstant CSharpVal where
  pi = CP.pi

instance VariableValue CSharpVar CSharpVal where
  valueOf = G.valueOf

instance CommandLineArgs CSharpVal where
  arg n = G.arg (litInt n) argsList
  argsList = G.argsList args
  argExists i = listSize argsList ?> litInt (fromIntegral i)

instance NumericExpression CSharpVal where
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

instance BooleanExpression CSharpVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison CSharpVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression CSharpVar CSharpVal CSharpBinder CSharpType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs = CS.extFuncAppMixedArgs
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda csLambda

  notNull = CP.notNull nullLabel

instance OOValueExpression CSharpVar CSharpVal CSharpType where
  newObjMixedArgs = G.newObjMixedArgs (new P.<> " ")
  extNewObjMixedArgs _ = newObjMixedArgs
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue CSharpVar CSharpVal CSharpType where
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
    toState $ (CSVal .: vd p i) (csType t) d

instance ValueElim CSharpVal where
  valuePrec = valPrec . csVal
  valueInt = valInt . csVal
  value = val . csVal

instance InternalValueExp CSharpVar CSharpVal CSharpType where
  objMethodCallMixedArgs' = G.objMethodCall
  classMethodCallMixedArgs' = CG.classMethodCall

instance OOFunctionSym CSharpVal CSharpType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure f)

instance GetSet CSharpVar CSharpVal where
  get = G.get
  set = G.set

instance IndexTranslator CSharpVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference CSharpVal where
  makeRef = id
  maybeDeref = id

instance Array CSharpVar CSharpVal where
  arrayElem = G.arrayElem
  arrayLength arr = valueOf $ instanceVarAccess arr (var "Length" int)
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in cast arrTp (objMethodCall arrTp arr "Clone" [])

instance List CSharpVal where
  listSize = C.listSize' csListSize
  listAccess = G.listAccess
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf = CP.indexOf csIndex

instance ListStatement CSharpStatement CSharpVal where
  listAdd = CG.listAdd csListAdd
  listAppend = CG.listAppend csListAppend
  listSet = CP.listSet

instance Set CSharpVal where
  contains = CP.contains csContains
  setAdd = CP.setMethodCall csListAppend
  setRemove = CP.setMethodCall csListRemove
  setUnion = CP.setMethodCall csUnionWith

instance InternalList CSharpBlock CSharpVar CSharpVal where
  listSlice' = M.listSlice

instance InternalGetSet CSharpVar CSharpVal CSharpType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc CSharpVal CSharpType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym CSharpBinder CSharpType where
  binder nm tp = (CSBind . bindFormD nm) <$> fmap csType tp

instance BinderElim CSharpBinder CSharpType where
  binderName = bindName . csBind
  binderType = CSType . bindType . csBind

instance InternalBinderElim CSharpBinder where
  binderElim = text . bindName . csBind

instance RenderFunction CSharpType where
  funcFromData d = onStateValue ((`fd` d) . csType)

instance FunctionElim CSharpType where
  functionType = CSType . fType

instance InternalAssignStmt CSharpStatement CSharpVar CSharpVal where
  multiAssign _ _ = error $ C.multiAssignError csName

instance InternalIOStmt CSharpStatement CSharpVal where
  printSt _ _ va' vb' = do
    va <- zoom lensMStoVS va'
    vb <- zoom lensMStoVS vb'
    stmtFromData (R.print va vb) Semi

instance InternalControlStmt CSharpStatement CSharpVal where
  multiReturn _ = error $ C.multiReturnError csName

instance RenderStatement CSharpStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s) Empty

instance StatementElim CSharpStatement where
  statement = C.statement
  preStatement = fst . csStmt

instance StatementTerm CSharpStatement where
  statementTerm = snd . csStmt

instance EmptyStatement CSharpStatement where
  emptyStmt = stmtFromData empty Empty

instance MultiStatement CSharpStatement where
  multi = onStateList (CSStmt . R.multiStmt . fmap csStmt)

instance ValueStatement CSharpStatement CSharpVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v) Semi

instance AssignStatement CSharpStatement CSharpVar CSharpVal where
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

instance DeclStatement CSharpBody CSharpStatement CSharpVar CSharpScope CSharpVal where
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    G.varDecInit csScp v scp
    csVarDec (variableBind v) $
      stmtFromData
        ( (csAttachment $ attachmentTag (variableBind v)) <+>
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
    nVal <- zoom lensMStoVS ((litInt @(CSharpVal)) n)
    let assignDoc = renderListDec vr nVal
    stmtFromData (preStatement vDec <> assignDoc) Semi
  listDecDef = CP.listDecDef
  arrayDec n _ vr' scp = do
    sz <- zoom lensMStoVS (litInt n :: VS (CSharpVal))
    vr <- zoom lensMStoVS vr'
    G.varDecInit csScp vr scp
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
    G.varDecInit csScp vr scp
    stmtFromData (renderConstDecDef vr vl) Semi
  funcDecDef = csFuncDecDef

instance OODeclStatement CSharpStatement CSharpVar CSharpScope CSharpVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole CSharpStatement CSharpVal where
  print      = csPrint False Nothing printFunc
  printLn    = csPrint True  Nothing printLnFunc
  printStr   = csPrint False Nothing printFunc   . litString
  printStrLn = csPrint True  Nothing printLnFunc . litString

instance ReadConsole CSharpStatement CSharpVar where
  getInput v = v &= csInput (onStateValue variableType v) inputFunc
  discardInput = csDiscardInput inputFunc

instance FileHandling CSharpStatement CSharpVar CSharpVal where
  openFileR = CP.openFileR (csOpenFileR @CSharpVar)
  openFileW = CP.openFileW csOpenFileWorA
  openFileA = CP.openFileA csOpenFileWorA
  closeFile = G.closeFile csClose

instance PrintFile CSharpStatement CSharpVal where
  printFile f      = csPrint False (Just f) (printFileFunc f)
  printFileLn f    = csPrint True  (Just f) (printFileLnFunc f)
  printFileStr f   = csPrint False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = csPrint True  (Just f) (printFileLnFunc f) . litString

instance ReadFile CSharpStatement CSharpVar CSharpVal where
  getFileInput f v = v &= csInput (onStateValue variableType v) (csFileInput f)
  discardFileInput f = valStmt $ csFileInput f
  getFileInputLine = getFileInput
  discardFileLine = CP.discardFileLine csReadLine
  getFileInputAll f v = while ((f $. funcFromData (dot <> text csEOS) (bool @CSharpType)) ?!)
    (oneLiner $ listAppend (valueOf v) (csFileInput f))

instance StringStatement CSharpStatement CSharpVar CSharpVal where
  stringSplit d vnew s = assign vnew $ newObj (listType string)
    [s $. csSplitFunc d]

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement CSharpStatement CSharpVar CSharpVal where
  inOutCall = csInOutCall funcApp
  extInOutCall m = csInOutCall (extFuncApp m)

instance OOFuncAppStatement CSharpStatement CSharpVar CSharpVal where
  selfInOutCall = csInOutCall selfMethodCall

instance CommentStatement CSharpStatement where
  comment c = stmtFromData (R.comment c commentStart) Empty

instance ControlStatement CSharpBody CSharpStatement CSharpVar CSharpVal where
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
    brk <- break @CSharpBody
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

instance ObserverPattern CSharpStatement CSharpType where
  notifyObservers = M.notifyObservers

instance StrategyPattern CSharpBody CSharpBlock CSharpVar CSharpVal where
  runStrategy = fmap CSBlock .:: M.runStrategy

instance VisibilitySym CSharpVisibility where
  private = CSVis R.private
  public = CSVis R.public

instance RenderVisibility CSharpVisibility where
  visibilityFromData _ = CSVis

instance VisibilityElim CSharpVisibility where
  visibility = csVis

instance MethodTypeSym CSharpType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym CSharpType where
  construct = G.construct

instance ParameterSym CSharpParam CSharpVar where
  param = G.param R.param
  pointerParam = param

instance RenderParam CSharpParam CSharpVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ (CSParam .: pd) (csVar v) d

instance ParamElim CSharpParam CSharpType where
  parameterName = variableName . CSVar . paramVar . csParam
  parameterType = variableType . CSVar . paramVar . csParam
  parameter = paramDoc . csParam

instance MethodSym CSharpMethod CSharpVisibility CSharpParam CSharpBody CSharpVar CSharpType where
  docMain = CP.docMain
  function = G.function
  mainFunction = CP.mainFunction string csMain
  docFunc = CP.doxFunc

  inOutFunc n s = csInOut (function n s)
  docInOutFunc n s = CP.docInOutFunc (inOutFunc n s)

instance OOMethodSym CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpVar CSharpVal CSharpType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor ps is b = getClassName >>= (\n -> CP.constructor n ps is b)

  inOutMethod n s p = csInOut (method n s p)
  docInOutMethod n s p = CP.docInOutFunc (inOutMethod n s p)

instance RenderMethod CSharpMethod CSharpStatement where
  commentedFunc cmt' m' = do
    m <- m'
    cmt <- cmt'
    pure $ CSMthd $
      updateMthd (csMethod $ m) (R.commentedItem (statement cmt))

  mthdFromData _ d = pure $ CSMthd $ mthd "" d

instance OORenderMethod CSharpMethod CSharpAttachment CSharpVisibility CSharpParam CSharpBody CSharpType where
  intMethod m n s p t ps b = do
    modify (if m then setCurrMain else id)
    tp <- t
    pms <- sequence ps
    CSMthd . mthd n . renderMethod n s p tp pms <$> b
  intFunc = intMethod
  destructor _ = error $ CP.destructorError csName

instance MethodElim CSharpMethod where
  method = mthdDoc . csMethod

instance StateVarSym CSharpStateVar CSharpAttachment CSharpVisibility CSharpVar CSharpVal where
  stateVar = fmap CSSV .:. CP.stateVar
  stateVarDef = fmap CSSV .:: CP.stateVarDef
  constVar = fmap CSSV .:. CP.constVar empty

instance StateVarElim CSharpStateVar where
  stateVar = csStateVar

instance ClassSym CSharpClass CSharpStateVar CSharpMethod where
  buildClass = G.buildClass CP.inherit
  extraClass = CP.extraClass CP.inherit
  implementingClass = G.implementingClass CP.implements

  docClass = CP.doxClass

instance RenderClass CSharpClass CSharpStateVar CSharpMethod CSharpVisibility CSharpStatement where
  intClass = fmap CSCl .::: CP.intClass R.class'
  commentedClass = fmap CSCl .: G.commentedClass

instance ClassElim CSharpClass where
  class' = csClass

instance ModuleSym CSharpMod CSharpClass CSharpMethod where
  buildModule n = CP.buildModule' n langImport

instance RenderMod CSharpMod where
  modFromData n = G.modFromData n (CSMod . md n)
  updateModuleDoc f = (CSMod . updateMod f . csMod)

instance ModuleElim CSharpMod where
  module' = modDoc . csMod

instance BlockCommentSym CSharpStatement where
  blockComment lns = CSStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = onStateValue
    (\lns -> CSStmt (R.docCmt lns docCmtStart blockCmtEnd, Empty))

addSystemImport :: VS a -> VS a
addSystemImport = (>>) $ modify (addLangImportVS csSystem)

csName, csVersion :: String
csName = "C#"
csVersion = "6.0"

stmtFromData :: Doc -> Terminator -> MS (CSharpStatement)
stmtFromData d t = toState $ CSStmt (d, t)

csImport :: Label -> CSharpStatement
csImport n = CSStmt (text ("using " P.<> n), Semi)

csBoolType :: (RenderType typ) => VS typ
csBoolType = typeFromData Boolean csBool (text csBool)

csFuncType :: [VS (CSharpType)] -> VS (CSharpType) -> VS (CSharpType)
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

csInfileType :: (RenderType typ) => VS typ
csInfileType = join $ modifyReturn (addLangImportVS csIO) $
  typeFromData InFile csReader (text csReader)

csOutfileType :: (RenderType typ) => VS typ
csOutfileType = join $ modifyReturn (addLangImportVS csIO) $
  typeFromData OutFile csWriter (text csWriter)

csLitList
  :: (VS (CSharpType) -> VS (CSharpType))
  -> VS (CSharpType)
  -> [VS (CSharpVal)]
  -> VS (CSharpVal)
csLitList f t' es' = do
  es <- sequence es'
  lt <- f t'
  mkVal lt (new' <+> type' lt
    <+> braces (valueList es))

csLambda :: [CSharpBinder] -> CSharpVal -> Doc
csLambda ps ex = parens (binderList ps) <+> csLambdaSep <+> RC.value ex

csReadLineFunc :: VS (CSharpVal)
csReadLineFunc = extFuncApp csConsole csReadLine string []

csIntParse :: VS (CSharpVal) -> VS (CSharpVal)
csIntParse v = extFuncApp csInt csParse int [v]

csFloatParse :: VS (CSharpVal) -> VS (CSharpVal)
csFloatParse v = extFuncApp csFloat csParse float [v]

csDblParse :: VS (CSharpVal) -> VS (CSharpVal)
csDblParse v = extFuncApp CP.doubleRender csParse double [v]

csBoolParse :: VS (CSharpVal) -> VS (CSharpVal)
csBoolParse v = extFuncApp csBool csParse bool [v]

csCharParse :: VS (CSharpVal) -> VS (CSharpVal)
csCharParse v = extFuncApp csChar csParse char [v]

csSplitFunc :: Char -> VS (FuncData)
csSplitFunc d = func csSplit (listType (string @CSharpType)) [litChar d]

csCast
  :: VS (CSharpType)
  -> VS (CSharpVal)
  -> VS (CSharpVal)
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
  :: VS (CSharpVar)
  -> CSharpScope
  -> [VS (CSharpVar)]
  -> MS (CSharpBody)
  -> MS (CSharpStatement)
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

csThrowDoc :: CSharpVal -> Doc
csThrowDoc errMsg = throwLabel <+> new' <+> exceptionObj' <>
  parens (RC.value errMsg)

csTryCatch :: CSharpBody -> CSharpBody -> Doc
csTryCatch tb cb = vcat [
  tryLabel <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+>
    lbrace,
  indent $ RC.body cb,
  rbrace]

csAssert :: CSharpVal -> CSharpVal -> Doc
csAssert condition errorMessage = vcat [
  text "Debug.Assert(" <+> RC.value condition <+> text "," <+> RC.value errorMessage <> text ")" <> semi
  ]

csDiscardInput :: VS (CSharpVal) -> MS (CSharpStatement)
csDiscardInput = valStmt

csFileInput
  :: (TypeSym typ, InternalValueExp var CSharpVal typ)
  => VS CSharpVal -> VS CSharpVal
csFileInput f = objMethodCallNoParams string f csReadLine

csInput
  :: VS (CSharpType)
  -> VS (CSharpVal)
  -> VS (CSharpVal)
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
  :: (OOValueExpression var val typ) => VS val -> VS typ -> VS val
csOpenFileR n r = newObj r [n]

csOpenFileWorA
  :: (OOValueExpression var val typ)
  => VS val -> VS typ -> VS val -> VS val
csOpenFileWorA n w a = newObj w [n, a]

csRef :: Doc -> Doc
csRef p = text "ref" <+> p

csOut :: Doc -> Doc
csOut p = text "out" <+> p

csInOutCall
  :: (Label -> VS (CSharpType) -> [VS (CSharpVal)] -> VS (CSharpVal))
  -> Label
  -> [VS (CSharpVal)]
  -> [VS (CSharpVar)]
  -> [VS (CSharpVar)]
  -> MS (CSharpStatement)
csInOutCall f n ins [out] [] = assign out $ f n (onStateValue variableType out)
  ins
csInOutCall f n ins [] [out] = assign out $ f n (onStateValue variableType out)
  (valueOf out : ins)
csInOutCall f n ins outs both = valStmt $ f n void
  (fmap
    (fmap ((CSVal . updateValDoc csRef) . csVal) . valueOf)
    both P.<> ins P.<> fmap
    (onStateValue (CSVal . updateValDoc csOut) . (fmap csVal . valueOf))
    outs
  )

csVarDec :: AttachmentTag -> MS (stmt) -> MS (stmt)
csVarDec ClassLevel _ = error "ClassLevel variables can't be declared locally to a function in C#. Use stateVar to make a ClassLevel state variable instead."
csVarDec InstanceLevel d = d

csInOut
  :: (VS (CSharpType) -> [MS (CSharpParam)] -> MS (CSharpBody) -> MS (mthd))
  -> [VS (CSharpVar)]
  -> [VS (CSharpVar)]
  -> [VS (CSharpVar)]
  -> MS (CSharpBody)
  -> MS (mthd)
csInOut f ins [v] [] b = f (onStateValue variableType v) (param <$> ins)
  (on3StateValues
    (CSBody .:. surroundBody)
    (csStmt <$> varDec v local)
    (fmap csBody b)
    (fmap csStmt $ returnStmt $ valueOf v)
  )
csInOut f ins [] [v] b = f
  (onStateValue variableType v)
  (param <$> v : ins)
  (on2StateValues
    (CSBody .: appendToBody)
    (fmap csBody b)
    (fmap csStmt $ returnStmt $ valueOf v)
  )
csInOut f ins outs both b = f
  void
  (fmap
    (onStateValue
     (CSParam . updateParam csRef) . (fmap csParam . param)
    )
    both P.<> fmap param ins P.<> fmap
    (onStateValue
     (CSParam . updateParam csOut) . (fmap csParam . param)
    )
    outs
  )
  b

csPrint
  ::
    ( BodySym bod block
    , BlockSym block stmt
    , ValueSym val typ
    , Comparison val
    , Literal val typ
    , NumericExpression val
    , ValueExpression var val binder typ
    , TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    , List val
    , ScopeSym scope
    , MultiStatement stmt
    , DeclStatement bod stmt var scope val
    , AssignStatement stmt var val
    , ControlStatement bod stmt var val
    , PrintConsole stmt val
    , PrintFile stmt val
    , InternalIOStmt stmt val
    , TypeElim typ
    )
  => Bool -> Maybe (VS val) -> VS val -> VS val -> MS stmt
csPrint newLn f printFn v = zoom lensMStoVS v >>= csPrint' . getCodeType . valueType
  where csPrint' (Array _) = multi [printStr "[",
          print $ extFuncApp "string" "Join" string [litString ", ", v],
          printMaybeNewLn $ litString "]"]
        csPrint' _ = G.print newLn f printFn v
        printMaybeNewLn = if newLn then printLn else print

-- | The logic to render Swift code is contained in this module
module Drasil.GOOL.LanguageRenderer.SwiftRenderer (
  -- * Swift Code Configuration -- defines syntax of all Swift code
  swiftProg, swiftName, swiftVersion
) where

import Drasil.FileHandling.Legacy (indent)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, BodySym(..), oneLiner,
  bodyStatements, BlockSym(..), TypeSym(..), TypeElim(..), TypeString(..),
  VariableSym(..), VisibilitySym(..), VariableElim(..), ValueSym(..),
  Argument(..), Literal(..), MathConstant(..), VariableValue(..),
  CommandLineArgs(..), NumericExpression(..), BooleanExpression(..),
  Comparison(..), ValueExpression(..), funcApp, funcAppNamedArgs, extFuncApp,
  IndexTranslator(..), Reference(..), Array(..), List(..), ListStatement(..),
  Set(..), listSlice, InternalList(..), EmptyStatement(..), MultiStatement(..),
  ValueStatement(..), AssignStatement(..), (&=), DeclStatement(..),
  PrintConsole(..), ReadConsole(..), FileHandling(..), PrintFile(..),
  ReadFile(..), StringStatement(..), FuncAppStatement(..), CommentStatement(..),
  ControlStatement(..), ScopeSym(..), ParameterSym(..), BinderSym(..),
  BinderElim(..), MethodSym(..), convScope)
import Drasil.GOOL.InterfaceGOOL (OOProg, ProgramSym(..), FileSym(..),
  ModuleSym(..), ClassSym(..), OOTypeSym(..), OOVariableSym(..), SelfSym(..),
  StateVarSym(..), AttachmentSym(..), OOValueExpression(..), selfMethodCall,
  newObj, InternalValueExp(..), objMethodCall, objMethodCallMixedArgs,
  objMethodCallNamedArgs, objMethodCallNoParams, OOFunctionSym(..), ($.),
  GetSet(..), OODeclStatement(..), OOFuncAppStatement(..), ObserverPattern(..),
  StrategyPattern(..), OOMethodSym(..), Initializers, convTypeOO)
import Drasil.Shared.RendererClassesCommon (CommonRenderSym, ImportSym(..),
  RenderBody(..), BodyElim, RenderBlock(..), BlockElim, RenderType(..),
  InternalTypeElim(..), RenderVariable(..), InternalVarElim(variableBind),
  RenderValue(..), ValueElim(valuePrec, valueInt), InternalListFunc(..),
  RenderFunction(..), FunctionElim(functionType), InternalAssignStmt(..),
  InternalIOStmt(..), InternalControlStmt(..), RenderStatement(..),
  StatementElim(..), RenderVisibility(..), VisibilityElim, MethodTypeSym(..),
  RenderParam(..), ParamElim(parameterName, parameterType), RenderMethod(..),
  MethodElim, BlockCommentSym(..), ScopeElim(..), InternalBinderElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC (body, block,
  variable, binderElim, value, preStatement, visibility, parameter, method)
import Drasil.GOOL.RendererClassesOO (OORenderSym, RenderFile(..),
  PermElim(binding), InternalGetSet(..), OOMethodTypeSym(..),
  OORenderMethod(..), StateVarElim, RenderClass(..), ClassElim, RenderMod(..),
  ModuleElim)
import qualified Drasil.GOOL.RendererClassesOO as RC (perm, stateVar,
  class', module')
import Drasil.Shared.LanguageRenderer (blockCmtStart, blockCmtEnd, docCmtStart,
  bodyStart, bodyEnd, commentStart, elseIfLabel, forLabel, inLabel, tryLabel,
  catchLabel, throwLabel, throwsLabel, importLabel, listSep', printLabel,
  listSep, piLabel, access, tuple, ClassDocRenderer, parameterList)
import qualified Drasil.Shared.LanguageRenderer as R (sqrt, abs, log10, log, exp,
  sin, cos, tan, asin, acos, atan, floor, ceil, pow, class', body,
  classVarAccess, func, castObj, classLevel, instanceLevel, break, continue,
  private, blockCmt, docCmt, addComments, commentedMod, commentedItem, switch,
  assign, subAssign, return', comment, addAssign)
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal, VSOp,
  unOpPrec, powerPrec, unExpr, unExpr', typeUnExpr, binExpr, binExpr',
  typeBinExpr)
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  multiBody, block, multiBlock, obj, csc, sec, cot, negateOp, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, var, classVar, instanceVarAccess, arrayElem,
  litChar, litDouble, litInt, litString, valueOf, arg, argsList, objAccess,
  objMethodCall, call, funcAppMixedArgs, newObjMixedArgs, lambda, func, get, set,
  listAccess, getFunc, setFunc, objDecNew, print, ifCond, construct, param,
  method, getMethod, setMethod, initStmts, function, docFunc, buildClass,
  implementingClass, docClass, commentedClass, modFromData, docMod, fileDoc,
  fileFromData, defaultOptSpace, local, smartAdd, varDecInit)
import qualified Drasil.Shared.LanguageRenderer.Common as CS
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (
  classVarAccess, intClass, buildModule, modDoc', contains, bindingError,
  notNull, listDecDef, destructorError, stateVarDef, constVar, litArray,
  extraClass, doubleRender, double, openFileR, openFileW, self, multiAssign,
  multiReturn, listDec, listSet, inOutCall, forLoopError, mainBody, inOutFunc,
  docInOutFunc', float, stringRender', string', inherit, implements, functionDoc,
  intToIndex, indexToInt, global, setMethodCall)
import qualified Drasil.Shared.LanguageRenderer.CLike as C (notOp, andOp, orOp,
  litTrue, litFalse, inlineIf, libFuncAppMixedArgs, libNewObjMixedArgs,
  listSize', extObjDecNew, while)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (ifExists,
  decrement1, increment1, runStrategy, stringListVals, stringListLists,
  notifyObservers', makeSetterVal, arrayDecAsList)
import qualified Drasil.GOOL.LanguageRenderer.CommonGOOL as CG (classMethodCall,
  listAppend, innerType)
import Drasil.Shared.AST (VisibilityTag(..), qualName, FileType(..), fileD,
  FuncData(..), fd, ModData(..), md, updateMod, MethodData(..), mthd, updateMthd,
  ParamData(..), pd, ProgData(..), progD, TypeData(..), td, ValData(..), vd,
  AttachmentTag(..), VarData(..), vard, ScopeData, BinderD(..), bindFormD,
  FileData)
import Drasil.Shared.Helpers (hicat, emptyIfNull, toState, onStateValue,
  on2StateValues, onStateList, emptyIfEmpty)
import Drasil.Shared.State (MS, VS, lensGStoFS, lensFStoCS, lensFStoMS,
  lensCStoVS, lensMStoFS, lensMStoVS, lensVStoFS, revFiles, addLangImportVS,
  getLangImports, getLibImports, setFileType, getClassName, setModuleName,
  getModuleName, getCurrMain, getMethodExcMap, getMainDoc, setThrowUsed,
  getThrowUsed, setErrorDefined, getErrorDefined, incrementLine, incrementWord,
  getLineIndex, getWordIndex, resetIndices, useVarName, genVarNameIf,
  setVarScope, getVarScope, currParameters)

import Prelude hiding (break,print,(<>),sin,cos,tan,floor)
import qualified Prelude as P ((<>))
import Control.Lens ((^.))
import qualified Control.Lens as L
import Control.Lens.Zoom (zoom)
import Control.Monad.State (modify)
import qualified Control.Monad.State as M
import Data.Composition ((.:), (.:.), (.::), (.:::))
import Data.List (intercalate, sort)
import Data.Map (findWithDefault)
import Data.Maybe (fromMaybe, isNothing)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), parens, empty, equals,
  vcat, lbrace, rbrace, braces, brackets, colon, space, doubleQuotes)
import qualified Text.PrettyPrint.HughesPJ as D (float)

swiftExt :: String
swiftExt = "swift"

newtype SwiftProg = SP {swiftProg :: ProgData}
newtype SwiftFile = SF {swiftFile :: FileData}
newtype SwiftMod = SMod {swiftMod  :: ModData}
newtype SwiftClass = SCl {swiftCls :: Doc}
newtype SwiftStateVar = SSV {swiftStateVar :: Doc}
newtype SwiftMethod = SMthd {swiftMthd :: MethodData}
newtype SwiftAttachment = SAttch {swiftAttachment :: Doc}
newtype SwiftVisibility = SVis {swiftVis :: Doc}
newtype SwiftParam = SParam {swiftParam :: ParamData}
newtype SwiftBody = SBody {swiftBody :: Doc}
newtype SwiftBlock = SBlock {swiftBlock :: Doc}
newtype SwiftStatement = SStmt {swiftStmt :: Doc}
newtype SwiftVar = SVar {swiftVar :: VarData}
newtype SwiftScope = SScp {swiftScp :: ScopeData}
newtype SwiftVal = SVal {swiftVal :: ValData}
newtype SwiftBinder = SBind {swiftBind :: BinderD}
newtype SwiftType = SType {swiftType :: TypeData}

instance OOProg SwiftProg SwiftFile SwiftMod SwiftClass SwiftStateVar SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftBlock SwiftStatement SwiftVar SwiftScope SwiftVal SwiftBinder SwiftType

instance ProgramSym SwiftProg SwiftFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ (SP . progD n st) (fmap swiftFile fs)

instance CommonRenderSym SwiftMethod SwiftVisibility SwiftParam SwiftBody SwiftBlock SwiftStatement SwiftVar SwiftScope SwiftVal SwiftBinder SwiftType
instance OORenderSym SwiftFile SwiftMod SwiftClass SwiftStateVar SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftBlock SwiftStatement SwiftVar SwiftScope SwiftVal SwiftBinder SwiftType

instance FileSym SwiftFile SwiftMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc swiftExt m

  docMod = G.docMod CP.modDoc' swiftExt

instance RenderFile SwiftFile SwiftMod SwiftStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    SF . R.commentedMod (swiftFile fl) <$> cmt'

  fileFromData = G.fileFromData (\f -> SF . fileD f . swiftMod)

instance ImportSym SwiftStatement where
  langImport n = SStmt $ importLabel <+> text n
  modImport = langImport

instance AttachmentSym SwiftAttachment where
  classLevel = SAttch R.classLevel
  instanceLevel = SAttch R.instanceLevel

instance PermElim SwiftAttachment where
  perm = swiftAttachment
  binding = error $ CP.bindingError swiftName

instance BodySym SwiftBody SwiftBlock where
  body = onStateList (SBody . R.body . fmap swiftBlock)

  addComments s = fmap (SBody . R.addComments s commentStart . swiftBody)

instance RenderBody SwiftBody where
  multiBody = fmap SBody . G.multiBody

instance BodyElim SwiftBody where
  body = swiftBody

instance BlockSym SwiftBlock SwiftStatement where
  block = fmap SBlock . G.block

instance RenderBlock SwiftBlock where
  multiBlock = fmap SBlock . G.multiBlock

instance BlockElim SwiftBlock where
  block = swiftBlock

instance TypeSym SwiftType where
  bool = CS.bool
  int = swiftIntType
  float = CP.float
  double = CP.double
  char = swiftCharType
  string = CP.string'
  infile = swiftFileType
  outfile = swiftFileHdlType
  referenceType = id -- Ignore reference types in "high-level" langauges for now; later on think about using boxed/unboxed types
  listType = swiftListType
  arrayType = listType -- For now, treating arrays and lists the same, like we do for Python
  setType = listType
  innerType = CG.innerType
  funcType = swiftFuncType
  void = swiftVoidType

instance OOTypeSym SwiftType where
  obj = G.obj

instance RenderType SwiftType where
  multiType ts = do
    typs <- sequence ts
    let mt = tuple $ getTypeString <$> typs
    typeFromData Void mt (text mt)
  typeFromData t s d = toState $ SType $ td t s d

instance TypeElim SwiftType where
  getCodeType = cType . swiftType

instance TypeString SwiftType where
  getTypeString = typeString . swiftType

instance InternalTypeElim SwiftType where
  type' = typeDoc . swiftType

instance ScopeSym SwiftScope where
  global = SScp CP.global
  mainFn = global
  local = SScp G.local

instance ScopeElim SwiftScope where
  scopeData = id

instance VariableSym SwiftVar SwiftType where
  var         = G.var
  constant    = var
  extVar _    = var

instance OOVariableSym SwiftVar SwiftVal SwiftType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess = classVarAccess
  instanceVarAccess = G.instanceVarAccess

instance SelfSym SwiftVar where
  self = CP.self

instance VariableElim SwiftVar SwiftType where
  variableName = varName . swiftVar
  variableType = SType . varType . swiftVar

instance InternalVarElim SwiftVar where
  variableBind = varBind . swiftVar
  variable = varDoc . swiftVar

instance RenderVariable SwiftVar SwiftType where
  varFromData b n t' d = do
    t <- t'
    pure $ (SVar .: vard b n) (swiftType t) d

instance ValueSym SwiftVal SwiftType where
  valueType = SType . valType . swiftVal

instance Argument SwiftVal where
  pointerArg = swiftArgVal

instance Literal SwiftVal SwiftType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar doubleQuotes
  litDouble = G.litDouble
  litFloat = swiftLitFloat
  litInt = G.litInt
  litString = G.litString
  litArray = CP.litArray brackets
  litSet = litArray
  litList = litArray

instance MathConstant SwiftVal where
  pi = mkStateVal double swiftPi

instance VariableValue SwiftVar SwiftVal where
  valueOf = G.valueOf

instance CommandLineArgs SwiftVal where
  arg n = G.arg (litInt n) argsList
  argsList = G.argsList (swiftCommLine `access` swiftArgs)
  argExists i = listSize argsList ?> litInt (fromIntegral i)

instance NumericExpression SwiftVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExpr $ swiftUnaryMath R.sqrt
  (#|) = unExpr $ swiftUnaryMath R.abs
  (#+) = swiftNumBinExpr (binExpr G.plusOp)
  (#-) = swiftNumBinExpr (binExpr G.minusOp)
  (#*) = swiftNumBinExpr (binExpr G.multOp)
  (#/) = swiftNumBinExpr (binExpr G.divideOp)
  (#%) = binExpr G.moduloOp
  (#^) v1' v2' = do
    v1 <- v1'
    v2 <- v2'
    let powerOp = addMathImport $ powerPrec R.pow
        swiftPower Integer Integer b e = cast int $ binExpr' powerOp
          (cast double b) (cast double e)
        swiftPower _ _ b e = binExpr' powerOp b e
    swiftPower (getCodeType $ valueType v1) (getCodeType $ valueType v2) (pure v1)
      (pure v2)

  log = unExpr $ swiftUnaryMath R.log10
  ln = unExpr $ swiftUnaryMath R.log
  exp = unExpr $ swiftUnaryMath R.exp
  sin = unExpr $ swiftUnaryMath R.sin
  cos = unExpr $ swiftUnaryMath R.cos
  tan = unExpr $ swiftUnaryMath R.tan
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExpr $ swiftUnaryMath R.asin
  arccos = unExpr $ swiftUnaryMath R.acos
  arctan = unExpr $ swiftUnaryMath R.atan
  floor = unExpr $ swiftUnaryMath R.floor
  ceil = unExpr $ swiftUnaryMath R.ceil

instance BooleanExpression SwiftVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison SwiftVal where
  (?<) = swiftNumBinExpr (typeBinExpr G.lessOp bool)
  (?<=) = swiftNumBinExpr (typeBinExpr G.lessEqualOp bool)
  (?>) = swiftNumBinExpr (typeBinExpr G.greaterOp bool)
  (?>=) = swiftNumBinExpr (typeBinExpr G.greaterEqualOp bool)
  (?==) = swiftNumBinExpr (typeBinExpr G.equalOp bool)
  (?!=) = swiftNumBinExpr (typeBinExpr G.notEqualOp bool)

instance ValueExpression SwiftVar SwiftVal SwiftBinder SwiftType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs = CS.extFuncAppMixedArgs
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda swiftLambda

  notNull = CP.notNull swiftNil

instance OOValueExpression SwiftVar SwiftVal SwiftType where
  newObjMixedArgs = G.newObjMixedArgs ""
  extNewObjMixedArgs m tp vs ns = do
    t <- tp
    call (Just m) Nothing (getTypeString t) (pure t) vs ns
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue SwiftVar SwiftVal SwiftType where
  inputFunc = mkStateVal string empty
  printFunc = mkStateVal void empty
  printLnFunc = mkStateVal void empty
  printFileFunc _ = mkStateVal void empty
  printFileLnFunc _ = mkStateVal void empty

  cast = swiftCast

  call l o n t as ns = do
    mn <- zoom lensVStoFS getModuleName
    mem <- getMethodExcMap
        -- If function being called throws exceptions, need to wrap call in try
    let f = if null $ findWithDefault [] (maybe (qualName mn n) (`qualName` n)
          l) mem then id else swiftTryVal
    f $ G.call swiftNamedArgSep Nothing o n t as ns

  valFromData p i t' d = do
    t <- t'
    pure $ (SVal .: vd p i) (swiftType t) d

instance ValueElim SwiftVal where
  valuePrec = valPrec . swiftVal
  valueInt = valInt . swiftVal
  value = val . swiftVal

instance InternalValueExp SwiftVar SwiftVal SwiftType where
  objMethodCallMixedArgs' = G.objMethodCall
  classMethodCallMixedArgs' = CG.classMethodCall

instance OOFunctionSym SwiftVal SwiftType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure f)

instance GetSet SwiftVar SwiftVal where
  get = G.get
  set = G.set

instance IndexTranslator SwiftVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference SwiftVal where
  makeRef = id
  maybeDeref = id

instance Array SwiftVar SwiftVal where
  arrayElem = G.arrayElem
  arrayLength = listSize
  arrayCopy = id -- Swift uses value semantics for arrays

instance List SwiftVal where
  listSize = C.listSize' swiftListSize
  listAccess = G.listAccess
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf = swiftIndexOf

instance ListStatement SwiftStatement SwiftVal where
  listAdd list idx vl = let atArg = var swiftAt int
    in valStmt $ objMethodCallMixedArgs void list swiftListAdd [vl] [(atArg, idx)]
  listAppend = CG.listAppend swiftListAppend
  listSet = CP.listSet

instance Set SwiftVal where
  contains = CP.contains swiftContains
  setAdd = CP.setMethodCall swiftListAdd
  setRemove = CP.setMethodCall swiftListRemove
  setUnion = CP.setMethodCall swiftUnion

instance InternalList SwiftBlock SwiftVar SwiftVal where
  listSlice' b e s vn vo = swiftListSlice vn vo b e (fromMaybe (litInt 1) s)

instance InternalGetSet SwiftVar SwiftVal SwiftType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc SwiftVal SwiftType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym SwiftBinder SwiftType where
  binder nm tp = (SBind . bindFormD nm) <$> fmap swiftType tp

instance BinderElim SwiftBinder SwiftType where
  binderName = bindName . swiftBind
  binderType = SType . bindType . swiftBind

instance InternalBinderElim SwiftBinder where
  binderElim = text . bindName . swiftBind

instance RenderFunction SwiftType where
  funcFromData d = onStateValue ((`fd` d) . swiftType)

instance FunctionElim SwiftType where
  functionType = SType . fType

instance InternalAssignStmt SwiftStatement SwiftVar SwiftVal where
  multiAssign = CP.multiAssign parens

instance InternalIOStmt SwiftStatement SwiftVal where
  printSt = swiftPrint

instance InternalControlStmt SwiftStatement SwiftVal where
  multiReturn = CP.multiReturn parens

instance RenderStatement SwiftStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s)

instance StatementElim SwiftStatement where
  statement = preStatement
  preStatement = swiftStmt

instance EmptyStatement SwiftStatement where
  emptyStmt = stmtFromData empty

instance MultiStatement SwiftStatement where
  multi = onStateList (SStmt . vcat . fmap swiftStmt)

instance ValueStatement SwiftStatement SwiftVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v)

instance AssignStatement SwiftStatement SwiftVar SwiftVal where
  assign vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.assign vr v)
  (&-=) vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.subAssign vr v)
  (&+=) vr' v' = do
    vr <- zoom lensMStoVS vr'
    v <- zoom lensMStoVS v'
    stmtFromData (R.addAssign vr v)
  (&++) = M.increment1
  (&--) = M.decrement1

instance DeclStatement SwiftBody SwiftStatement SwiftVar SwiftScope SwiftVal where
  varDec = swiftVarDec swiftVar'
  varDecDef vr scp vl' = do
    vDec <- varDec vr scp
    vl <- zoom lensMStoVS vl'
    stmtFromData (preStatement vDec <+> equals <+> RC.value vl)
  setDecDef vr scp vl' = do
    vDec <- setDec vr scp
    vl <- zoom lensMStoVS vl'
    stmtFromData (preStatement vDec <+> equals <+> RC.value vl)
  setDec = swiftSetDec swiftConst
  listDec _ = CP.listDec
  listDecDef = CP.listDecDef
  arrayDec = M.arrayDecAsList
  arrayDecDef = listDecDef
  constDecDef vr scp vl' = do
    vdec <- swiftVarDec swiftConst vr scp
    vl <- zoom lensMStoVS vl'
    stmtFromData (RC.preStatement vdec <+> equals <+> RC.value vl)
  funcDecDef vr' scp ps b = do
    vr <- zoom lensMStoVS vr'
    G.varDecInit (swiftScp) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f)

instance OODeclStatement SwiftStatement SwiftVar SwiftScope SwiftVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole SwiftStatement SwiftVal where
  print      = swiftOut False Nothing printFunc
  printLn    = swiftOut True  Nothing printLnFunc
  printStr   = swiftOut False Nothing printFunc   . litString
  printStrLn = swiftOut True  Nothing printLnFunc . litString

instance ReadConsole SwiftStatement SwiftVar where
  getInput v = v &= swiftInput v swiftReadLineFunc
  discardInput = valStmt swiftReadLineFunc

instance FileHandling SwiftStatement SwiftVar SwiftVal where
  openFileR v pth = do
    v' <- zoom lensMStoVS v
    scpData <- getVarScope $ variableName v'
    let scp = convScope scpData
    multi [CP.openFileR swiftOpenFile v pth,
      varDec swiftContentsVar scp, swiftReadFile swiftContentsVar (valueOf v)]
  openFileW = swiftOpenFileWA False
  openFileA = swiftOpenFileWA True
  closeFile = swiftCloseFile

instance PrintFile SwiftStatement SwiftVal where
  printFile f      = swiftOut False (Just f) (printFileFunc f)
  printFileLn f    = swiftOut True  (Just f) (printFileLnFunc f)
  printFileStr f   = swiftOut False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = swiftOut True  (Just f) (printFileLnFunc f) . litString

instance ReadFile SwiftStatement SwiftVar SwiftVal where
  getFileInput _ v = do
    wi <- getWordIndex
    li <- getLineIndex
    modify incrementWord
    v &= swiftInput v
      (listAccess (listAccess swiftContentsVal (litInt li)) (litInt wi))
  discardFileInput _ = modify incrementWord >> emptyStmt
  getFileInputLine _ v = do
    v' <- zoom lensMStoVS v
    scpData <- getVarScope $ variableName v'
    let scp = convScope scpData
    wi <- getWordIndex
    li <- getLineIndex
    modify incrementLine
    slc <- listSlice swiftLineVar (listAccess swiftContentsVal (litInt li))
      (Just $ litInt wi) Nothing Nothing
    multi [varDec swiftLineVar scp, stmtFromData (RC.block slc),
      v &= swiftJoinedFunc ' ' swiftLineVal]
  discardFileLine _ = modify incrementLine >> emptyStmt
  getFileInputAll _ v = do
    li <- getLineIndex
    let l_binder = binder "l" (listType string)
        l_var = var "l" (listType string)
    slc <- listSlice swiftContentsVar swiftContentsVal
      (Just $ litInt (li+1)) Nothing Nothing
    multi [stmtFromData (RC.block slc),
      v &= swiftMapFunc swiftContentsVal
        (lambda [l_binder] (swiftJoinedFunc ' ' (valueOf l_var)))]

instance StringStatement SwiftStatement SwiftVar SwiftVal where
  stringSplit d vnew s = vnew &= swiftSplitFunc d s

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement SwiftStatement SwiftVar SwiftVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance OOFuncAppStatement SwiftStatement SwiftVar SwiftVal where
  selfInOutCall = CP.inOutCall selfMethodCall

instance CommentStatement SwiftStatement where
  comment c = stmtFromData (R.comment c commentStart)

instance ControlStatement SwiftBody SwiftStatement SwiftVar SwiftVal where
  break = stmtFromData R.break
  continue = stmtFromData R.continue

  returnStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (R.return' [v])

  throw msg' = do
    modify setThrowUsed
    msg <- zoom lensMStoVS (litString msg')
    stmtFromData (swiftThrowDoc msg)

  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    stmtFromData
      (G.ifCond id bodyStart G.defaultOptSpace elseIfLabel bodyEnd empty condPair' elseSec)
  switch v cs bod = do
    st <- emptyStmt @SwiftStatement
    vl <- zoom lensMStoVS v
    vals <- mapM (zoom lensMStoVS . fst) cs
    bods <- mapM snd cs
    dflt <- bod
    stmtFromData (R.switch (space <>) st vl dflt (zip vals bods))

  ifExists = M.ifExists

  for _ _ _ _ = error $ CP.forLoopError swiftName
  forRange i initv finalv stepv = forEach i (swiftStrideFunc initv finalv stepv)
  forEach i' v' b' = do
    i <- zoom lensMStoVS i'
    v <- zoom lensMStoVS v'
    b <- b'
    stmtFromData (swiftForEach i v b)
  while val' bod' = do
    val <- zoom lensMStoVS val'
    bod <- bod'
    stmtFromData
      (C.while id bodyStart bodyEnd (RC.value val) (RC.body bod))

  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    stmtFromData (swiftTryCatch try catch)

  assert condition errorMessage = do
    cond <- zoom lensMStoVS condition
    errMsg <- zoom lensMStoVS errorMessage
    stmtFromData (swiftAssert cond errMsg)

instance ObserverPattern SwiftStatement SwiftType where
  notifyObservers = M.notifyObservers'

instance StrategyPattern SwiftBody SwiftBlock SwiftVar SwiftVal where
  runStrategy = fmap SBlock .:: M.runStrategy

instance VisibilitySym SwiftVisibility where
  private = SVis R.private
  public = SVis empty

instance RenderVisibility SwiftVisibility where
  visibilityFromData _ = SVis

instance VisibilityElim SwiftVisibility where
  visibility = swiftVis

instance MethodTypeSym SwiftType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym SwiftType where
  construct = G.construct

instance ParameterSym SwiftParam SwiftVar where
  param = G.param (swiftParam' empty)
  pointerParam = G.param (swiftParam' swiftInOut)

instance RenderParam SwiftParam SwiftVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ (SParam .: pd) (swiftVar v) d

instance ParamElim SwiftParam SwiftType where
  parameterName = variableName . SVar . paramVar . swiftParam
  parameterType = variableType . SVar . paramVar . swiftParam
  parameter = paramDoc . swiftParam

instance MethodSym SwiftMethod SwiftVisibility SwiftParam SwiftBody SwiftVar SwiftType where
  docMain = mainFunction
  function = G.function
  mainFunction = CP.mainBody
  docFunc = G.docFunc CP.functionDoc

  inOutFunc n s = CP.inOutFunc (function n s)

  docInOutFunc n s = CP.docInOutFunc' CP.functionDoc (inOutFunc n s)

instance OOMethodSym SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftVar SwiftVal SwiftType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor = swiftConstructor

  inOutMethod n s p = CP.inOutFunc (method n s p)
  docInOutMethod n s p = CP.docInOutFunc' CP.functionDoc (inOutMethod n s p)

instance RenderMethod SwiftMethod SwiftStatement where
  commentedFunc cmt m = on2StateValues
    (SMthd .: updateMthd)
    (fmap swiftMthd m)
    (onStateValue R.commentedItem (fmap swiftStmt cmt))

  mthdFromData _ d = toState $ SMthd $ mthd "" d

instance OORenderMethod SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftType where
  intMethod _ = swiftMethod
  intFunc _ n s _ = swiftMethod n s instanceLevel
  destructor _ = error $ CP.destructorError swiftName

instance MethodElim SwiftMethod where
  method = mthdDoc . swiftMthd

instance StateVarSym SwiftStateVar SwiftAttachment SwiftVisibility SwiftVar SwiftVal where
  stateVar s p vr = do
    v <- zoom lensCStoVS vr
    stateVarDef s p vr (typeDfltVal $ getCodeType $ variableType v)
  stateVarDef = fmap SSV .:: CP.stateVarDef
  constVar = fmap SSV .:. CP.constVar (RC.perm (classLevel :: SwiftAttachment))

instance StateVarElim SwiftStateVar where
  stateVar = swiftStateVar

instance ClassSym SwiftClass SwiftStateVar SwiftMethod where
  buildClass = G.buildClass CP.inherit
  extraClass = CP.extraClass CP.inherit
  implementingClass = G.implementingClass CP.implements

  docClass = G.docClass swiftClassDoc

instance RenderClass SwiftClass SwiftStateVar SwiftMethod SwiftVisibility SwiftStatement where
  intClass = fmap SCl .::: CP.intClass R.class'
  commentedClass = fmap SCl .: G.commentedClass

instance ClassElim SwiftClass where
  class' = swiftCls

instance ModuleSym SwiftMod SwiftClass SwiftMethod where
  buildModule n is fs cs = do
    modify (setModuleName n) -- This needs to be set before the functions/
                             -- classes are evaluated. CP.buildModule will
                             -- reset it to the proper name.
    fns <- mapM (zoom lensFStoMS) fs
    cls <- mapM (zoom lensFStoCS) cs
    mn <- getCurrMain
    let modName = if mn then swiftMain else n
    CP.buildModule modName (do
      lis <- getLangImports
      libis <- getLibImports
      pure $ vcat $ statement .
          (langImport :: Label -> SwiftStatement)
          <$> sort (lis P.<> is P.<> libis))
      (zoom lensFStoMS swiftStringError) getMainDoc
        (pure <$> fns) (pure <$> cls)

instance RenderMod SwiftMod where
  modFromData n = G.modFromData n (SMod . md n)
  updateModuleDoc f = SMod . updateMod f . swiftMod

instance ModuleElim SwiftMod where
  module' = modDoc . swiftMod

instance BlockCommentSym SwiftStatement where
  blockComment lns = SStmt $ R.blockCmt lns blockCmtStart blockCmtEnd
  docComment = onStateValue (\lns -> SStmt $ R.docCmt lns docCmtStart
    blockCmtEnd)

stmtFromData :: Doc -> MS (SwiftStatement)
stmtFromData = toState . SStmt

addMathImport :: VS a -> VS a
addMathImport = (>>) $ modify (addLangImportVS swiftMath)

addFoundationImport :: VS a -> VS a
addFoundationImport = (>>) $ modify (addLangImportVS swiftFoundation)

swiftName, swiftVersion :: String
swiftName = "Swift"
swiftVersion = "5.2.4"

swiftUnwrapVal
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => VS val -> VS val
swiftUnwrapVal v' = do
  v <- v'
  mkVal (valueType v) (RC.value v <> swiftUnwrap')

swiftTryVal
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => VS val -> VS val
swiftTryVal v' = do
  v <- v'
  mkVal (valueType v) (tryLabel <+> RC.value v)

swiftArgVal
  :: (RenderValue var val typ, ValueElim val, ValueSym val typ)
  => VS val -> VS val
swiftArgVal v' = do
  v <- v'
  mkVal (valueType v) (swiftInOutArg <> RC.value v)

-- Putting "gool" in these names to avoid name conflicts
swiftContentsVar, swiftLineVar :: VS (SwiftVar)
swiftContentsVar = var "goolContents" (listType $ listType string)
swiftLineVar = var "goolLine" (listType string)

swiftContentsVal, swiftLineVal :: VS (SwiftVal)
swiftContentsVal = valueOf swiftContentsVar
swiftLineVal = valueOf swiftLineVar

swiftIntType :: (RenderType typ) => VS typ
swiftIntType = typeFromData Integer swiftInt (text swiftInt)

swiftCharType :: (RenderType typ) => VS typ
swiftCharType = typeFromData Char swiftChar (text swiftChar)

swiftFileType :: (RenderType typ) => VS typ
swiftFileType = addFoundationImport $ typeFromData InFile swiftURL
  (text swiftURL)

swiftFileHdlType :: (RenderType typ) => VS typ
swiftFileHdlType = addFoundationImport $ typeFromData OutFile swiftFileHdl
  (text swiftFileHdl)

swiftListType :: VS (SwiftType) -> VS (SwiftType)
swiftListType t' = do
  t <- t'
  typeFromData (List $ getCodeType t) ("[" P.<> getTypeString t P.<> "]")
    (brackets $ type' t)

swiftFuncType :: [VS (SwiftType)] -> VS (SwiftType) -> VS (SwiftType)
swiftFuncType ps r = do
  pts <- sequence ps
  rt <- r
  typeFromData
    (Func (getCodeType <$> pts) (getCodeType rt))
    ( "(" P.<> intercalate listSep (getTypeString <$> pts) P.<> ")" P.<> " " P.<>
      swiftRetType P.<> " " P.<> getTypeString rt)
    ( parens (hicat listSep' $ type' <$> pts) <+> swiftRetType' <+> type' rt)

swiftVoidType :: (RenderType typ) => VS typ
swiftVoidType = typeFromData Void swiftVoid (text swiftVoid)

swiftPi, swiftFirst, swiftDesc, swiftUTF8, swiftVar', swiftConst,
  swiftDo, swiftFunc, swiftCtorName, swiftExtension, swiftInOut, swiftError,
  swiftDocDir, swiftUTF8Enc, swiftUserMask, swiftInOutArg, swiftNamedArgSep,
  swiftTypeSpec, swiftConforms, swiftNoLabel, swiftRetType', swiftUnwrap',
  swiftRetroactive :: Doc
swiftPi = text $ CP.doubleRender `access` piLabel
swiftFirst = text "first"
swiftDesc = text "description"
swiftUTF8 = text "utf8"
swiftVar' = text "var"
swiftConst = text "let"
swiftDo = text "do"
swiftFunc = text "func"
swiftCtorName = text "init"
swiftExtension = text "extension"
swiftInOut = text "inout"
swiftError = text "Error"
swiftDocDir = text $ "" `access` "documentDirectory"
swiftUTF8Enc = text $ "" `access` "utf8"
swiftUserMask = text $ "" `access` "userDomainMask"
swiftNamedArgSep = colon <> space
swiftInOutArg = text "&"
swiftTypeSpec = colon
swiftConforms = colon
swiftNoLabel = text "_"
swiftRetType' = text swiftRetType
swiftUnwrap' = text swiftUnwrap
swiftRetroactive = text "@retroactive"

swiftMain, swiftFoundation, swiftMath, swiftNil, swiftInt, swiftChar,
  swiftURL, swiftFileHdl, swiftRetType, swiftVoid, swiftCommLine,
  swiftSearchDir, swiftPathMask, swiftArgs, swiftWrite, swiftIndex,
  swiftStride, swiftMap, swiftListAdd, swiftListSize, swiftListRemove,
  swiftListAppend, swiftReadLine, swiftSeekEnd, swiftClose, swiftJoined,
  swiftAppendPath, swiftUrls, swiftSplit, swiftData, swiftEncoding, swiftOf,
  swiftFrom, swiftTo, swiftBy, swiftAt, swiftTerm, swiftFor, swiftIn,
  swiftContentsOf, swiftWriteTo, swiftSep, swiftSepBy, swiftUnwrap,
  swiftContains, swiftSet, swiftUnion :: String
swiftMain = "main"
swiftFoundation = "Foundation"
swiftMath = swiftFoundation
swiftNil = "nil"
swiftInt = "Int"
swiftChar = "Character"
swiftURL = "URL"
swiftFileHdl = "FileHandle"
swiftRetType = "->"
swiftVoid = "Void"
swiftCommLine = "CommandLine"
swiftSearchDir = "SearchPathDirectory"
swiftPathMask = "SearchPathDomainMask"
swiftArgs = "arguments"
swiftWrite = "write"
swiftIndex = "firstIndex"
swiftStride = "stride"
swiftMap = "map"
swiftListAdd = "insert"
swiftListSize = "count"
swiftListRemove = "remove"
swiftListAppend = "append"
swiftReadLine = "readLine"
swiftSeekEnd = "seekToEnd"
swiftClose = "close"
swiftJoined = "joined"
swiftAppendPath = "appendingPathComponent"
swiftUrls = "FileManager" `access` "default" `access` "urls"
swiftSplit = "components"
swiftData = "Data"
swiftEncoding = "Encoding"
swiftOf = "of"
swiftFrom = "from"
swiftTo = "to"
swiftBy = "by"
swiftAt = "at"
swiftTerm = "terminator"
swiftFor = "for"
swiftIn = "in"
swiftContentsOf = "contentsOf"
swiftWriteTo = "forWritingTo"
swiftSep = "separator"
swiftSepBy = "separatedBy"
swiftUnwrap = "!"
swiftContains = "contains"
swiftSet = "Set"
swiftUnion = "union"

swiftUnaryMath :: String -> VSOp
swiftUnaryMath = addMathImport . unOpPrec

swiftNumBinExpr
  :: (VS (SwiftVal) -> VS (SwiftVal) -> VS (SwiftVal))
  -> VS (SwiftVal)
  -> VS (SwiftVal)
  -> VS (SwiftVal)
swiftNumBinExpr f v1' v2' = do
  v1 <- v1'
  v2 <- v2'
  let exprT t1 t2 = if t1 == t2 then f (pure v1) (pure v2) else exprT' t1 t2
      exprT' Double _ = f (pure v1) (cast double $ pure v2)
      exprT' _ Double = f (cast double $ pure v1) (pure v2)
      exprT' Float _  = f (pure v1) (cast float $ pure v2)
      exprT' _ Float  = f (cast float $ pure v1) (pure v2)
      exprT' _ _      = f (pure v1) (pure v2)
  exprT (getCodeType $ valueType v1) (getCodeType $ valueType v2)

swiftLitFloat
  :: (RenderValue var val typ, TypeSym typ)
  => Float -> VS val
swiftLitFloat = mkStateVal float . D.float

swiftLambda :: [SwiftBinder] -> SwiftVal -> Doc
swiftLambda ps ex = braces $ parens (hicat listSep'
  (zipWith (\n t -> n <> swiftTypeSpec <+> t)
    (RC.binderElim <$> ps)
    (type' . binderType <$> ps)))
  <+> swiftRetType' <+> type' (valueType ex) <+> inLabel <+> RC.value ex

swiftReadableTypes :: [CodeType]
swiftReadableTypes = [Integer, Double, Float, Boolean, Char]

swiftCast
  :: VS (SwiftType) -> VS (SwiftVal) -> VS (SwiftVal)
swiftCast t' v' = do
  t <- t'
  v <- v'
  let unwrap = if getCodeType t `elem` swiftReadableTypes &&
        getCodeType (valueType v) == String then swiftUnwrapVal else id
  unwrap $ mkStateVal (pure t) (R.castObj (type' t) (RC.value v))

swiftIndexFunc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , InternalValueExp var val typ
    , VariableSym var typ
    )
  => VS val -> VS val -> VS val
swiftIndexFunc l v' = do
  v <- v'
  let t = pure $ valueType v
      ofArg = var swiftOf t
  objMethodCallNamedArgs int l swiftIndex [(ofArg, pure v)]

swiftStrideFunc
  ::
    ( TypeSym typ
    , VariableSym var typ
    , RenderValue var val typ
    , ValueExpression var val binder typ
    )
  => VS val -> VS val -> VS val -> VS val
swiftStrideFunc beg end step = let t = listType int
                                   fromArg = var swiftFrom int
                                   toArg = var swiftTo int
                                   byArg = var swiftBy int
  in cast t (funcAppNamedArgs swiftStride t
    [(fromArg, beg), (toArg, end), (byArg, step)])

swiftMapFunc
  :: (ValueSym val typ, InternalValueExp var val typ)
  => VS val -> VS val -> VS val
swiftMapFunc lst f = objMethodCall (onStateValue valueType lst) lst swiftMap [f]

swiftWriteFunc
  :: VS (SwiftVal) -> VS (SwiftVal) -> VS (SwiftVal)
swiftWriteFunc v f = let contentsArg = var swiftContentsOf (obj swiftData)
  in swiftTryVal $ objMethodCallNamedArgs void f swiftWrite
    [(contentsArg, newObj (obj swiftData) [v $. (funcFromData @SwiftType) (R.func swiftUTF8)
    (obj swiftEncoding)])]

swiftReadLineFunc
  ::
    ( TypeSym typ
    , ValueSym val typ
    , RenderValue var val typ
    , ValueElim val
    , ValueExpression var val binder typ
    )
  => VS val
swiftReadLineFunc = swiftUnwrapVal $ funcApp swiftReadLine string []

swiftReadFileFunc
  ::
    ( TypeSym typ
    , VariableSym var typ
    , ValueSym val typ
    , RenderValue var val typ
    , ValueElim val
    , ValueExpression var val binder typ
    )
  => VS val -> VS val
swiftReadFileFunc v = swiftTryVal $
  funcAppNamedArgs CP.stringRender' string [contentsArg, encodingArg]
  where
    encVal = mkStateVal string swiftUTF8Enc
    contentsArg = (var swiftContentsOf infile, v)
    encodingArg = (var "encoding" string, encVal)

swiftSplitFunc
  ::
    ( InternalValueExp var val typ
    , TypeSym typ
    , Literal val typ
    , VariableSym var typ
    )
  => Char -> VS val -> VS val
swiftSplitFunc d s = let sepArg = var swiftSepBy char
  in objMethodCallNamedArgs (listType string) s swiftSplit [(sepArg, litChar d)]

swiftJoinedFunc
  ::
    ( InternalValueExp var val typ
    , TypeSym typ
    , Literal val typ
    , VariableSym var typ
    )
  => Char -> VS val -> VS val
swiftJoinedFunc d s = let sepArg = var swiftSep char
  in objMethodCallNamedArgs string s swiftJoined [(sepArg, litChar d)]

swiftIndexOf
  :: VS (SwiftVal) -> VS (SwiftVal) -> VS (SwiftVal)
swiftIndexOf = swiftUnwrapVal .: swiftIndexFunc

-- | Swift's syntactic sugar for list slicing.
swiftListSlice
  :: VS (SwiftVar)
  -> VS (SwiftVal)
  -> Maybe (VS (SwiftVal))
  -> Maybe (VS (SwiftVal))
  -> VS (SwiftVal)
  -> MS (SwiftBlock)
swiftListSlice vn vo beg end step = do

  vnew <- zoom lensMStoVS vn
  scpData <- getVarScope $ variableName vnew
  let scp = convScope scpData

  stepV <- zoom lensMStoVS step
  let mbStepV = valueInt stepV

  -- Generate fresh variable names if required
  begName <- genVarNameIf (isNothing beg && isNothing mbStepV) "begIdx"
  endName <- genVarNameIf (isNothing end && isNothing mbStepV) "endIdx"

  let (setBeg, begVal) = M.makeSetterVal begName step mbStepV beg (litInt 0)    (listSize vo #- litInt 1) scp
      (setEnd, endVal) = M.makeSetterVal endName step mbStepV end (listSize vo) (litInt (-1)) scp

      i_binder = binder "i" int
      i_var = var "i" int
      setToSlice = vn &= swiftMapFunc (swiftStrideFunc begVal endVal step) (lambda [i_binder] (listAccess vo (valueOf i_var)))
  block [
      setBeg,
      setEnd,
      setToSlice
    ]

swiftPrint
  :: Bool
  -> Maybe (VS (SwiftVal))
  -> VS (SwiftVal)
  -> VS (SwiftVal)
  -> MS (SwiftStatement)
swiftPrint newLn Nothing _ v = do
  let s = litString "" :: VS (SwiftVal)
      nl = [(var swiftTerm string, s) | not newLn]
  valStmt $ funcAppMixedArgs printLabel void [v] nl
swiftPrint newLn (Just f) _ v' = do
  v <- zoom lensMStoVS v'
  let valToPrint (List _) = pure v $. (funcFromData @SwiftType) (R.func swiftDesc) string
      valToPrint String = pure v
      valToPrint _ = cast string (pure v)
      prNewLn = if newLn then valStmt (swiftWriteFunc (litString "\\n") f)
        else emptyStmt
  tryCatch (bodyStatements
    [valStmt $ swiftWriteFunc (valToPrint $ getCodeType $ valueType v) f, prNewLn])
    (oneLiner $ throw "Error printing to file.")

-- swiftPrint can handle lists, so don't use G.print for lists.
swiftOut
  :: Bool
  -> Maybe (VS (SwiftVal))
  -> VS (SwiftVal)
  -> VS (SwiftVal)
  -> MS (SwiftStatement)
swiftOut newLn f printFn v = zoom lensMStoVS v >>= swOut . getCodeType . valueType
  where swOut (List _) = printSt newLn f printFn v
        swOut _ = G.print newLn f printFn v

swiftInput
  :: VS (SwiftVar)
  -> VS (SwiftVal)
  -> VS (SwiftVal)
swiftInput vr vl = do
  vr' <- vr
  let swiftInput' String = vl
      swiftInput' ct
        | ct `elem` swiftReadableTypes = cast (pure $ variableType vr') vl
        | otherwise = error "Attempt to read value of unreadable type"
  swiftInput' (getCodeType $ variableType vr')

swiftOpenFile
  :: VS (SwiftVal)
  -> VS (SwiftType)
  -> VS (SwiftVal)
swiftOpenFile n t = let forArg = var swiftFor (obj swiftSearchDir)
                        dirVal = mkStateVal (obj swiftSearchDir) swiftDocDir
                        inArg = var swiftIn (obj swiftPathMask)
                        maskVal = mkStateVal (obj swiftPathMask) swiftUserMask
  in objMethodCall t (swiftUnwrapVal $
    funcAppNamedArgs swiftUrls (listType t) [(forArg, dirVal), (inArg, maskVal)]
    $. funcFromData (R.func swiftFirst) t) swiftAppendPath [n]

swiftOpenFileHdl
  :: VS (SwiftVal)
  -> VS (SwiftType)
  -> VS (SwiftVal)
swiftOpenFileHdl n t = let forWritingArg = var swiftWriteTo swiftFileType
  in swiftTryVal $ funcAppNamedArgs swiftFileHdl outfile
    [(forWritingArg, swiftOpenFile n t)]

swiftOpenFileWA
  :: Bool
  -> VS (SwiftVar)
  -> VS (SwiftVal)
  -> MS (SwiftStatement)
swiftOpenFileWA app f' n' = tryCatch
    (bodyStatements [CP.openFileW (\f n _ -> swiftOpenFileHdl f n) f' n',
      if app
        then valStmt $ swiftTryVal $ objMethodCallNoParams void (valueOf f')
          swiftSeekEnd
        else emptyStmt])
    -- It's important for the catch case to throw, or else the swift compiler
    -- will have no guarantees that the file variable has been initialized.
    (oneLiner $ throw "Error opening file.")

swiftCloseFile :: VS (SwiftVal) -> MS (SwiftStatement)
swiftCloseFile f' = do
  f <- zoom lensMStoVS f'
  -- How I've currently implemented file-reading, files don't need to be
  -- "closed", so InFile case is (correctly) just an empty stmt
  let swClose InFile = modify resetIndices >> emptyStmt
      swClose OutFile = tryCatch (oneLiner $ valStmt $ swiftTryVal $
          objMethodCallNoParams void (pure f) swiftClose)
        (oneLiner $ throw "Error closing file.")
      swClose _ = error "closeFile called on non-file-typed value"
  swClose (getCodeType $ valueType f)

swiftReadFile
  :: VS (SwiftVar)
  -> VS (SwiftVal)
  -> MS (SwiftStatement)
swiftReadFile v f =
  let l_binder = binder "l" string
      l_var = var "l" string
  in tryCatch
  (oneLiner $ v &= swiftMapFunc (swiftSplitFunc '\n' $ swiftReadFileFunc f)
    (lambda [l_binder] (swiftSplitFunc ' ' (valueOf l_var))))
  (oneLiner $ throw "Error reading from file.")

swiftVarDec
  :: Doc
  -> VS (SwiftVar)
  -> SwiftScope
  -> MS (SwiftStatement)
swiftVarDec dec v' scp = do
  v <- zoom lensMStoVS v'
  modify $ useVarName (variableName v)
  modify $ setVarScope (variableName v) (swiftScp $ scopeData scp)
  let bind ClassLevel = classLevel :: SwiftAttachment
      bind InstanceLevel = instanceLevel :: SwiftAttachment
      p = bind $ variableBind v
  stmtFromData (RC.perm p <+> dec <+> RC.variable v <> swiftTypeSpec
    <+> type' (variableType v))

swiftSetDec
  :: Doc
  -> VS (SwiftVar)
  -> SwiftScope
  -> MS (SwiftStatement)
swiftSetDec dec v' scp = do
  v <- zoom lensMStoVS v'
  innerTp <- zoom lensMStoVS (innerType $ pure $ variableType v)
  modify $ useVarName (variableName v)
  modify $ setVarScope (variableName v) (swiftScp $ scopeData scp)
  let bind ClassLevel = classLevel :: SwiftAttachment
      bind InstanceLevel = instanceLevel :: SwiftAttachment
      p = bind $ variableBind v
  stmtFromData (RC.perm p <+> dec <+> RC.variable v <> swiftTypeSpec
    <+> text (swiftSet P.<> "<" P.<> getTypeString innerTp P.<> ">"))

swiftThrowDoc :: SwiftVal -> Doc
swiftThrowDoc errMsg = throwLabel <+> RC.value errMsg

swiftForEach
  :: (BodyElim bod, InternalVarElim var, ValueElim val)
  => var -> val -> bod -> Doc
swiftForEach i lstVar b = vcat [
  forLabel <+> RC.variable i <+> inLabel <+> RC.value lstVar <+> bodyStart,
  indent $ RC.body b,
  bodyEnd]

swiftTryCatch :: (BodyElim bod) => bod -> bod -> Doc
swiftTryCatch tb cb = vcat [
  swiftDo <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+> lbrace,
  indent $ RC.body cb,
  rbrace]

swiftAssert :: (ValueElim val) => val -> val -> Doc
swiftAssert condition errorMessage = vcat [
  text "assert(" <+> RC.value condition <+> text "," <+> RC.value errorMessage <> text ")"
  ]

swiftParam' :: Doc -> SwiftVar -> Doc
swiftParam' io v = swiftNoLabel <+> RC.variable v <> swiftTypeSpec <+> io
  <+> type' (variableType v)

swiftMethod
  :: Label
  -> SwiftVisibility
  -> SwiftAttachment
  -> MS (SwiftType)
  -> [MS (SwiftParam)]
  -> MS (SwiftBody)
  -> MS (SwiftMethod)
swiftMethod n s p t ps b = do
  tp <- t
  pms <- sequence ps
  bod <- b
  mem <- zoom lensMStoVS getMethodExcMap
  mn <- zoom lensMStoFS getModuleName
  let excs = findWithDefault [] (qualName mn n) mem
  mthdFromData Pub (vcat
    [ RC.visibility s <+> RC.perm p <+> swiftFunc <+> text n <>
      parens (parameterList pms) <+> emptyIfNull excs throwsLabel <+>
      swiftRetType' <+> type' tp <+>
      bodyStart
    , indent $ RC.body bod
    , bodyEnd])

swiftConstructor
  :: [MS (SwiftParam)]
  -> Initializers SwiftVar SwiftVal
  -> MS (SwiftBody)
  -> MS (SwiftMethod)
swiftConstructor ps is b = do
  pms <- sequence ps
  bod <- multiBody [G.initStmts is, b]
  mem <- zoom lensMStoVS getMethodExcMap
  mn <- zoom lensMStoFS getModuleName
  cn <- getClassName
  let excs = findWithDefault [] (qualName mn cn) mem
  mthdFromData Pub (vcat [
    swiftCtorName <> parens (parameterList pms) <+>
      emptyIfNull excs throwsLabel <+> bodyStart,
    indent $ RC.body bod,
    bodyEnd])

-- If the program uses throw, then generate code that extends Strings with the
-- Error protocol. This line only needs to be generated once for the entire
-- program
swiftStringError :: MS Doc
swiftStringError = do
  tu <- getThrowUsed
  errdef <- getErrorDefined
  str <- zoom lensMStoVS (string :: VS (SwiftType))
  if tu && not errdef then do
    modify setErrorDefined
    pure (swiftExtension <+> type' str <> swiftConforms <+> swiftRetroactive
      <+> swiftError <+> bodyStart <> bodyEnd)
  else pure empty

swiftClassDoc :: ClassDocRenderer
swiftClassDoc desc = [desc | not (null desc)]

typeDfltVal
  :: (Literal val typ, TypeSym typ, OOTypeSym typ)
  => CodeType -> VS val
typeDfltVal Boolean = litFalse
typeDfltVal Integer = litInt 0
typeDfltVal Float = litFloat 0.0
typeDfltVal Double = litDouble 0.0
typeDfltVal Char = litChar ' '
typeDfltVal String = litString ""
typeDfltVal (List t) = litList (convTypeOO t) []
typeDfltVal (Array t) = litArray (convTypeOO t) []
typeDfltVal (Set t) = litSet (convTypeOO t) []
typeDfltVal _ = error "Attempt to get default value for type with none."

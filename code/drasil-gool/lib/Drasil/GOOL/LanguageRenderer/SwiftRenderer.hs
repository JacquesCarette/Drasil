-- | The logic to render Swift code is contained in this module
module Drasil.GOOL.LanguageRenderer.SwiftRenderer (
  -- * Swift Code Configuration -- defines syntax of all Swift code
  SwiftCode(..), swiftProg, swiftName, swiftVersion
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
import Drasil.Shared.Helpers (hicat, emptyIfNull, toCode, toState, onCodeValue,
  onStateValue, on2CodeValues, on2StateValues, onCodeList, onStateList, emptyIfEmpty)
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

newtype SwiftCode a = SC {unSC :: a} deriving Eq

instance Functor SwiftCode where
  fmap f (SC x) = SC (f x)

instance Applicative SwiftCode where
  pure = SC
  (SC f) <*> (SC x) = SC (f x)

instance Monad SwiftCode where
  SC x >>= f = f x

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

instance OOProg SwiftCode SwiftProg SwiftFile SwiftMod SwiftClass SwiftStateVar SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftBlock SwiftStatement SwiftVar SwiftScope SwiftVal SwiftBinder SwiftType

instance ProgramSym SwiftCode SwiftProg SwiftFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ onCodeList (SP . progD n st) (fmap (fmap swiftFile) fs)

instance CommonRenderSym SwiftCode SwiftMethod SwiftVisibility SwiftParam SwiftBody SwiftBlock SwiftStatement SwiftVar SwiftScope SwiftVal SwiftBinder SwiftType
instance OORenderSym SwiftCode SwiftFile SwiftMod SwiftClass SwiftStateVar SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftBlock SwiftStatement SwiftVar SwiftScope SwiftVal SwiftBinder SwiftType

instance FileSym SwiftCode SwiftFile SwiftMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc swiftExt m

  docMod = G.docMod CP.modDoc' swiftExt

instance RenderFile SwiftCode SwiftFile SwiftMod SwiftStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    pure . SF . R.commentedMod (swiftFile $ unSC fl) <$> cmt'

  fileFromData = G.fileFromData (fmap . (\f -> SF . fileD f . swiftMod))

instance ImportSym SwiftCode SwiftStatement where
  langImport n = toCode $ SStmt $ importLabel <+> text n
  modImport = langImport

instance AttachmentSym SwiftCode SwiftAttachment where
  classLevel = toCode $ SAttch R.classLevel
  instanceLevel = toCode $ SAttch R.instanceLevel

instance PermElim SwiftCode SwiftAttachment where
  perm = swiftAttachment . unSC
  binding = error $ CP.bindingError swiftName

instance BodySym SwiftCode SwiftBody SwiftBlock where
  body = onStateList (onCodeList (SBody . R.body . fmap swiftBlock))

  addComments s = fmap (fmap (SBody . R.addComments s commentStart . swiftBody))

instance RenderBody SwiftCode SwiftBody where
  multiBody = fmap (fmap SBody) . G.multiBody

instance BodyElim SwiftCode SwiftBody where
  body = swiftBody . unSC

instance BlockSym SwiftCode SwiftBlock SwiftStatement where
  block = fmap (fmap SBlock) . G.block

instance RenderBlock SwiftCode SwiftBlock where
  multiBlock = fmap (fmap SBlock) . G.multiBlock

instance BlockElim SwiftCode SwiftBlock where
  block = swiftBlock . unSC

instance TypeSym SwiftCode SwiftType where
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

instance OOTypeSym SwiftCode SwiftType where
  obj = G.obj

instance RenderType SwiftCode SwiftType where
  multiType ts = do
    typs <- sequence ts
    let mt = tuple $ getTypeString <$> typs
    typeFromData Void mt (text mt)
  typeFromData t s d = toState $ toCode $ SType $ td t s d

instance TypeElim SwiftCode SwiftType where
  getCodeType = cType . swiftType . unSC

instance TypeString SwiftCode SwiftType where
  getTypeString = typeString . swiftType . unSC

instance InternalTypeElim SwiftCode SwiftType where
  type' = typeDoc . swiftType . unSC

instance ScopeSym SwiftCode SwiftScope where
  global = fmap SScp CP.global
  mainFn = global
  local = fmap SScp G.local

instance ScopeElim SwiftCode SwiftScope where
  scopeData = unSC

instance VariableSym SwiftCode SwiftVar SwiftType where
  var         = G.var
  constant    = var
  extVar _    = var

instance OOVariableSym SwiftCode SwiftVar SwiftVal SwiftType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess = classVarAccess
  instanceVarAccess = G.instanceVarAccess

instance SelfSym SwiftCode SwiftVar where
  self = CP.self

instance VariableElim SwiftCode SwiftVar SwiftType where
  variableName = varName . swiftVar . unSC
  variableType = onCodeValue (SType . varType . swiftVar)

instance InternalVarElim SwiftCode SwiftVar where
  variableBind = varBind . swiftVar . unSC
  variable = varDoc . swiftVar . unSC

instance RenderVariable SwiftCode SwiftVar SwiftType where
  varFromData b n t' d = do
    t <- t'
    pure $ on2CodeValues (SVar .: vard b n) (fmap swiftType t) (toCode d)

instance ValueSym SwiftCode SwiftVal SwiftType where
  valueType = onCodeValue (SType . valType . swiftVal)

instance Argument SwiftCode SwiftVal where
  pointerArg = swiftArgVal

instance Literal SwiftCode SwiftVal SwiftType where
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

instance MathConstant SwiftCode SwiftVal where
  pi = mkStateVal double swiftPi

instance VariableValue SwiftCode SwiftVar SwiftVal where
  valueOf = G.valueOf

instance CommandLineArgs SwiftCode SwiftVal where
  arg n = G.arg (litInt n) argsList
  argsList = G.argsList (swiftCommLine `access` swiftArgs)
  argExists i = listSize argsList ?> litInt (fromIntegral i)

instance NumericExpression SwiftCode SwiftVal where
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

instance BooleanExpression SwiftCode SwiftVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison SwiftCode SwiftVal where
  (?<) = swiftNumBinExpr (typeBinExpr G.lessOp bool)
  (?<=) = swiftNumBinExpr (typeBinExpr G.lessEqualOp bool)
  (?>) = swiftNumBinExpr (typeBinExpr G.greaterOp bool)
  (?>=) = swiftNumBinExpr (typeBinExpr G.greaterEqualOp bool)
  (?==) = swiftNumBinExpr (typeBinExpr G.equalOp bool)
  (?!=) = swiftNumBinExpr (typeBinExpr G.notEqualOp bool)

instance ValueExpression SwiftCode SwiftVar SwiftVal SwiftBinder SwiftType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs = CS.extFuncAppMixedArgs
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda swiftLambda

  notNull = CP.notNull swiftNil

instance OOValueExpression SwiftCode SwiftVar SwiftVal SwiftType where
  newObjMixedArgs = G.newObjMixedArgs ""
  extNewObjMixedArgs m tp vs ns = do
    t <- tp
    call (Just m) Nothing (getTypeString t) (pure t) vs ns
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue SwiftCode SwiftVar SwiftVal SwiftType where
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
    pure $ on2CodeValues (SVal .: vd p i) (fmap swiftType t) (toCode d)

instance ValueElim SwiftCode SwiftVal where
  valuePrec = valPrec . swiftVal . unSC
  valueInt = valInt . swiftVal . unSC
  value = val . swiftVal . unSC

instance InternalValueExp SwiftCode SwiftVar SwiftVal SwiftType where
  objMethodCallMixedArgs' = G.objMethodCall
  classMethodCallMixedArgs' = CG.classMethodCall

instance OOFunctionSym SwiftCode SwiftVal SwiftType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure $ unSC f)

instance GetSet SwiftCode SwiftVar SwiftVal where
  get = G.get
  set = G.set

instance IndexTranslator SwiftCode SwiftVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference SwiftCode SwiftVal where
  makeRef = id
  maybeDeref = id

instance Array SwiftCode SwiftVar SwiftVal where
  arrayElem = G.arrayElem
  arrayLength = listSize
  arrayCopy = id -- Swift uses value semantics for arrays

instance List SwiftCode SwiftVal where
  listSize = C.listSize' swiftListSize
  listAccess = G.listAccess unSC
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf = swiftIndexOf

instance ListStatement SwiftCode SwiftStatement SwiftVal where
  listAdd list idx vl = let atArg = var swiftAt int
    in valStmt $ objMethodCallMixedArgs void list swiftListAdd [vl] [(atArg, idx)]
  listAppend = CG.listAppend swiftListAppend
  listSet = CP.listSet

instance Set SwiftCode SwiftVal where
  contains = CP.contains swiftContains
  setAdd = CP.setMethodCall swiftListAdd
  setRemove = CP.setMethodCall swiftListRemove
  setUnion = CP.setMethodCall swiftUnion

instance InternalList SwiftCode SwiftBlock SwiftVar SwiftVal where
  listSlice' b e s vn vo = swiftListSlice vn vo b e (fromMaybe (litInt 1) s)

instance InternalGetSet SwiftCode SwiftVar SwiftVal SwiftType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc SwiftCode SwiftVal SwiftType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym SwiftCode SwiftBinder SwiftType where
  binder nm tp = onCodeValue (SBind . bindFormD nm) <$> fmap (fmap swiftType) tp

instance BinderElim SwiftCode SwiftBinder SwiftType where
  binderName = bindName . swiftBind . unSC
  binderType = onCodeValue (SType . bindType . swiftBind)

instance InternalBinderElim SwiftCode SwiftBinder where
  binderElim = text . bindName . swiftBind . unSC

instance RenderFunction SwiftCode SwiftType where
  funcFromData d = onStateValue (onCodeValue ((`fd` d) . swiftType))

instance FunctionElim SwiftCode SwiftType where
  functionType = onCodeValue (SType . fType)

instance InternalAssignStmt SwiftCode SwiftStatement SwiftVar SwiftVal where
  multiAssign = CP.multiAssign parens

instance InternalIOStmt SwiftCode SwiftStatement SwiftVal where
  printSt = swiftPrint

instance InternalControlStmt SwiftCode SwiftStatement SwiftVal where
  multiReturn = CP.multiReturn parens

instance RenderStatement SwiftCode SwiftStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s)

instance StatementElim SwiftCode SwiftStatement where
  statement = preStatement
  preStatement = swiftStmt . unSC

instance EmptyStatement SwiftCode SwiftStatement where
  emptyStmt = stmtFromData empty

instance MultiStatement SwiftCode SwiftStatement where
  multi = onStateList (onCodeList (SStmt . vcat . fmap swiftStmt))

instance ValueStatement SwiftCode SwiftStatement SwiftVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v)

instance AssignStatement SwiftCode SwiftStatement SwiftVar SwiftVal where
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

instance DeclStatement SwiftCode SwiftBody SwiftStatement SwiftVar SwiftScope SwiftVal where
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
    G.varDecInit (swiftScp . unSC) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f)

instance OODeclStatement SwiftCode SwiftStatement SwiftVar SwiftScope SwiftVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole SwiftCode SwiftStatement SwiftVal where
  print      = swiftOut False Nothing printFunc
  printLn    = swiftOut True  Nothing printLnFunc
  printStr   = swiftOut False Nothing printFunc   . litString
  printStrLn = swiftOut True  Nothing printLnFunc . litString

instance ReadConsole SwiftCode SwiftStatement SwiftVar where
  getInput v = v &= swiftInput v swiftReadLineFunc
  discardInput = valStmt swiftReadLineFunc

instance FileHandling SwiftCode SwiftStatement SwiftVar SwiftVal where
  openFileR v pth = do
    v' <- zoom lensMStoVS v
    scpData <- getVarScope $ variableName v'
    let scp = convScope scpData
    multi [CP.openFileR swiftOpenFile v pth,
      varDec swiftContentsVar scp, swiftReadFile swiftContentsVar (valueOf v)]
  openFileW = swiftOpenFileWA False
  openFileA = swiftOpenFileWA True
  closeFile = swiftCloseFile

instance PrintFile SwiftCode SwiftStatement SwiftVal where
  printFile f      = swiftOut False (Just f) (printFileFunc f)
  printFileLn f    = swiftOut True  (Just f) (printFileLnFunc f)
  printFileStr f   = swiftOut False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = swiftOut True  (Just f) (printFileLnFunc f) . litString

instance ReadFile SwiftCode SwiftStatement SwiftVar SwiftVal where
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

instance StringStatement SwiftCode SwiftStatement SwiftVar SwiftVal where
  stringSplit d vnew s = vnew &= swiftSplitFunc d s

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement SwiftCode SwiftStatement SwiftVar SwiftVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance OOFuncAppStatement SwiftCode SwiftStatement SwiftVar SwiftVal where
  selfInOutCall = CP.inOutCall selfMethodCall

instance CommentStatement SwiftCode SwiftStatement where
  comment c = stmtFromData (R.comment c commentStart)

instance ControlStatement SwiftCode SwiftBody SwiftStatement SwiftVar SwiftVal where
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
    st <- emptyStmt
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

instance ObserverPattern SwiftCode SwiftStatement SwiftType where
  notifyObservers = M.notifyObservers'

instance StrategyPattern SwiftCode SwiftBody SwiftBlock SwiftVar SwiftVal where
  runStrategy = fmap (fmap SBlock) .:: M.runStrategy

instance VisibilitySym SwiftCode SwiftVisibility where
  private = toCode $ SVis R.private
  public = toCode $ SVis empty

instance RenderVisibility SwiftCode SwiftVisibility where
  visibilityFromData _ = toCode . SVis

instance VisibilityElim SwiftCode SwiftVisibility where
  visibility = swiftVis . unSC

instance MethodTypeSym SwiftCode SwiftType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym SwiftCode SwiftType where
  construct = G.construct

instance ParameterSym SwiftCode SwiftParam SwiftVar where
  param = G.param (swiftParam' empty)
  pointerParam = G.param (swiftParam' swiftInOut)

instance RenderParam SwiftCode SwiftParam SwiftVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (SParam .: pd) (fmap swiftVar v) (toCode d)

instance ParamElim SwiftCode SwiftParam SwiftType where
  parameterName = variableName . onCodeValue (SVar . paramVar . swiftParam)
  parameterType = variableType . onCodeValue (SVar . paramVar . swiftParam)
  parameter = paramDoc . swiftParam . unSC

instance MethodSym SwiftCode SwiftMethod SwiftVisibility SwiftParam SwiftBody SwiftVar SwiftType where
  docMain = mainFunction
  function = G.function
  mainFunction = CP.mainBody
  docFunc = G.docFunc CP.functionDoc

  inOutFunc n s = CP.inOutFunc (function n s)

  docInOutFunc n s = CP.docInOutFunc' CP.functionDoc (inOutFunc n s)

instance OOMethodSym SwiftCode SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftVar SwiftVal SwiftType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor = swiftConstructor

  inOutMethod n s p = CP.inOutFunc (method n s p)
  docInOutMethod n s p = CP.docInOutFunc' CP.functionDoc (inOutMethod n s p)

instance RenderMethod SwiftCode SwiftMethod SwiftStatement where
  commentedFunc cmt m = on2StateValues
    (on2CodeValues (SMthd .: updateMthd))
    (fmap (fmap swiftMthd) m)
    (onStateValue (onCodeValue R.commentedItem) (fmap (fmap swiftStmt) cmt))

  mthdFromData _ d = toState $ toCode $ SMthd $ mthd "" d

instance OORenderMethod SwiftCode SwiftMethod SwiftAttachment SwiftVisibility SwiftParam SwiftBody SwiftType where
  intMethod _ = swiftMethod
  intFunc _ n s _ = swiftMethod n s instanceLevel
  destructor _ = error $ CP.destructorError swiftName

instance MethodElim SwiftCode SwiftMethod where
  method = mthdDoc . swiftMthd . unSC

instance StateVarSym SwiftCode SwiftStateVar SwiftAttachment SwiftVisibility SwiftVar SwiftVal where
  stateVar s p vr = do
    v <- zoom lensCStoVS vr
    stateVarDef s p vr (typeDfltVal $ getCodeType $ variableType v)
  stateVarDef = fmap (fmap SSV) .:: CP.stateVarDef
  constVar = fmap (fmap SSV) .:. CP.constVar (RC.perm (classLevel :: SwiftCode SwiftAttachment))

instance StateVarElim SwiftCode SwiftStateVar where
  stateVar = swiftStateVar . unSC

instance ClassSym SwiftCode SwiftClass SwiftStateVar SwiftMethod where
  buildClass = G.buildClass CP.inherit
  extraClass = CP.extraClass CP.inherit
  implementingClass = G.implementingClass CP.implements

  docClass = G.docClass swiftClassDoc

instance RenderClass SwiftCode SwiftClass SwiftStateVar SwiftMethod SwiftVisibility SwiftStatement where
  intClass = fmap (fmap SCl) .::: CP.intClass R.class'
  commentedClass = fmap (fmap SCl) .: G.commentedClass

instance ClassElim SwiftCode SwiftClass where
  class' = swiftCls . unSC

instance ModuleSym SwiftCode SwiftMod SwiftClass SwiftMethod where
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
          (langImport :: Label -> SwiftCode SwiftStatement)
          <$> sort (lis P.<> is P.<> libis))
      (zoom lensFStoMS swiftStringError) getMainDoc
        (pure <$> fns) (pure <$> cls)

instance RenderMod SwiftCode SwiftMod where
  modFromData n = G.modFromData n (toCode . SMod . md n)
  updateModuleDoc f = onCodeValue (SMod . updateMod f . swiftMod)

instance ModuleElim SwiftCode SwiftMod where
  module' = modDoc . swiftMod . unSC

instance BlockCommentSym SwiftCode SwiftStatement where
  blockComment lns = pure $ SStmt $ R.blockCmt lns blockCmtStart blockCmtEnd
  docComment = onStateValue (\lns -> pure $ SStmt $ R.docCmt lns docCmtStart
    blockCmtEnd)

stmtFromData :: Doc -> MS (SwiftCode SwiftStatement)
stmtFromData = toState . toCode . SStmt

addMathImport :: VS a -> VS a
addMathImport = (>>) $ modify (addLangImportVS swiftMath)

addFoundationImport :: VS a -> VS a
addFoundationImport = (>>) $ modify (addLangImportVS swiftFoundation)

swiftName, swiftVersion :: String
swiftName = "Swift"
swiftVersion = "5.2.4"

swiftUnwrapVal
  :: (RenderValue r var val typ, ValueElim r val, ValueSym r val typ)
  => VS (r val) -> VS (r val)
swiftUnwrapVal v' = do
  v <- v'
  mkVal (valueType v) (RC.value v <> swiftUnwrap')

swiftTryVal
  :: (RenderValue r var val typ, ValueElim r val, ValueSym r val typ)
  => VS (r val) -> VS (r val)
swiftTryVal v' = do
  v <- v'
  mkVal (valueType v) (tryLabel <+> RC.value v)

swiftArgVal
  :: (RenderValue r var val typ, ValueElim r val, ValueSym r val typ)
  => VS (r val) -> VS (r val)
swiftArgVal v' = do
  v <- v'
  mkVal (valueType v) (swiftInOutArg <> RC.value v)

-- Putting "gool" in these names to avoid name conflicts
swiftContentsVar, swiftLineVar :: VS (SwiftCode SwiftVar)
swiftContentsVar = var "goolContents" (listType $ listType string)
swiftLineVar = var "goolLine" (listType string)

swiftContentsVal, swiftLineVal :: VS (SwiftCode SwiftVal)
swiftContentsVal = valueOf swiftContentsVar
swiftLineVal = valueOf swiftLineVar

swiftIntType :: (RenderType r typ) => VS (r typ)
swiftIntType = typeFromData Integer swiftInt (text swiftInt)

swiftCharType :: (RenderType r typ) => VS (r typ)
swiftCharType = typeFromData Char swiftChar (text swiftChar)

swiftFileType :: (RenderType r typ) => VS (r typ)
swiftFileType = addFoundationImport $ typeFromData InFile swiftURL
  (text swiftURL)

swiftFileHdlType :: (RenderType r typ) => VS (r typ)
swiftFileHdlType = addFoundationImport $ typeFromData OutFile swiftFileHdl
  (text swiftFileHdl)

swiftListType :: VS (SwiftCode SwiftType) -> VS (SwiftCode SwiftType)
swiftListType t' = do
  t <- t'
  typeFromData (List $ getCodeType t) ("[" P.<> getTypeString t P.<> "]")
    (brackets $ type' t)

swiftFuncType :: [VS (SwiftCode SwiftType)] -> VS (SwiftCode SwiftType) -> VS (SwiftCode SwiftType)
swiftFuncType ps r = do
  pts <- sequence ps
  rt <- r
  typeFromData
    (Func (getCodeType <$> pts) (getCodeType rt))
    ( "(" P.<> intercalate listSep (getTypeString <$> pts) P.<> ")" P.<> " " P.<>
      swiftRetType P.<> " " P.<> getTypeString rt)
    ( parens (hicat listSep' $ type' <$> pts) <+> swiftRetType' <+> type' rt)

swiftVoidType :: (RenderType r typ) => VS (r typ)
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
  :: (VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal))
  -> VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftVal)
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
  :: (RenderValue r var val typ, TypeSym r typ)
  => Float -> VS (r val)
swiftLitFloat = mkStateVal float . D.float

swiftLambda :: [SwiftCode SwiftBinder] -> SwiftCode SwiftVal -> Doc
swiftLambda ps ex = braces $ parens (hicat listSep'
  (zipWith (\n t -> n <> swiftTypeSpec <+> t)
    (RC.binderElim <$> ps)
    (type' . binderType <$> ps)))
  <+> swiftRetType' <+> type' (valueType ex) <+> inLabel <+> RC.value ex

swiftReadableTypes :: [CodeType]
swiftReadableTypes = [Integer, Double, Float, Boolean, Char]

swiftCast
  :: VS (SwiftCode SwiftType) -> VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal)
swiftCast t' v' = do
  t <- t'
  v <- v'
  let unwrap = if getCodeType t `elem` swiftReadableTypes &&
        getCodeType (valueType v) == String then swiftUnwrapVal else id
  unwrap $ mkStateVal (pure t) (R.castObj (type' t) (RC.value v))

swiftIndexFunc
  ::
    ( TypeSym r typ
    , ValueSym r val typ
    , InternalValueExp r var val typ
    , VariableSym r var typ
    )
  => VS (r val) -> VS (r val) -> VS (r val)
swiftIndexFunc l v' = do
  v <- v'
  let t = pure $ valueType v
      ofArg = var swiftOf t
  objMethodCallNamedArgs int l swiftIndex [(ofArg, pure v)]

swiftStrideFunc
  ::
    ( TypeSym r typ
    , VariableSym r var typ
    , RenderValue r var val typ
    , ValueExpression r var val binder typ
    )
  => VS (r val) -> VS (r val) -> VS (r val) -> VS (r val)
swiftStrideFunc beg end step = let t = listType int
                                   fromArg = var swiftFrom int
                                   toArg = var swiftTo int
                                   byArg = var swiftBy int
  in cast t (funcAppNamedArgs swiftStride t
    [(fromArg, beg), (toArg, end), (byArg, step)])

swiftMapFunc
  :: (ValueSym r val typ, InternalValueExp r var val typ)
  => VS (r val) -> VS (r val) -> VS (r val)
swiftMapFunc lst f = objMethodCall (onStateValue valueType lst) lst swiftMap [f]

swiftWriteFunc
  :: VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal)
swiftWriteFunc v f = let contentsArg = var swiftContentsOf (obj swiftData)
  in swiftTryVal $ objMethodCallNamedArgs void f swiftWrite
    [(contentsArg, newObj (obj swiftData) [v $. funcFromData (R.func swiftUTF8)
    (obj swiftEncoding)])]

swiftReadLineFunc
  ::
    ( TypeSym r typ
    , ValueSym r val typ
    , RenderValue r var val typ
    , ValueElim r val
    , ValueExpression r var val binder typ
    )
  => VS (r val)
swiftReadLineFunc = swiftUnwrapVal $ funcApp swiftReadLine string []

swiftReadFileFunc
  ::
    ( TypeSym r typ
    , VariableSym r var typ
    , ValueSym r val typ
    , RenderValue r var val typ
    , ValueElim r val
    , ValueExpression r var val binder typ
    )
  => VS (r val) -> VS (r val)
swiftReadFileFunc v = swiftTryVal $
  funcAppNamedArgs CP.stringRender' string [contentsArg, encodingArg]
  where
    encVal = mkStateVal string swiftUTF8Enc
    contentsArg = (var swiftContentsOf infile, v)
    encodingArg = (var "encoding" string, encVal)

swiftSplitFunc
  ::
    ( InternalValueExp r var val typ
    , TypeSym r typ
    , Literal r val typ
    , VariableSym r var typ
    )
  => Char -> VS (r val) -> VS (r val)
swiftSplitFunc d s = let sepArg = var swiftSepBy char
  in objMethodCallNamedArgs (listType string) s swiftSplit [(sepArg, litChar d)]

swiftJoinedFunc
  ::
    ( InternalValueExp r var val typ
    , TypeSym r typ
    , Literal r val typ
    , VariableSym r var typ
    )
  => Char -> VS (r val) -> VS (r val)
swiftJoinedFunc d s = let sepArg = var swiftSep char
  in objMethodCallNamedArgs string s swiftJoined [(sepArg, litChar d)]

swiftIndexOf
  :: VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal) -> VS (SwiftCode SwiftVal)
swiftIndexOf = swiftUnwrapVal .: swiftIndexFunc

-- | Swift's syntactic sugar for list slicing.
swiftListSlice
  :: VS (SwiftCode SwiftVar)
  -> VS (SwiftCode SwiftVal)
  -> Maybe (VS (SwiftCode SwiftVal))
  -> Maybe (VS (SwiftCode SwiftVal))
  -> VS (SwiftCode SwiftVal)
  -> MS (SwiftCode SwiftBlock)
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
  -> Maybe (VS (SwiftCode SwiftVal))
  -> VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftVal)
  -> MS (SwiftCode SwiftStatement)
swiftPrint newLn Nothing _ v = do
  let s = litString "" :: VS (SwiftCode SwiftVal)
      nl = [(var swiftTerm string, s) | not newLn]
  valStmt $ funcAppMixedArgs printLabel void [v] nl
swiftPrint newLn (Just f) _ v' = do
  v <- zoom lensMStoVS v'
  let valToPrint (List _) = pure v $. funcFromData (R.func swiftDesc) string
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
  -> Maybe (VS (SwiftCode SwiftVal))
  -> VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftVal)
  -> MS (SwiftCode SwiftStatement)
swiftOut newLn f printFn v = zoom lensMStoVS v >>= swOut . getCodeType . valueType
  where swOut (List _) = printSt newLn f printFn v
        swOut _ = G.print newLn f printFn v

swiftInput
  :: VS (SwiftCode SwiftVar)
  -> VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftVal)
swiftInput vr vl = do
  vr' <- vr
  let swiftInput' String = vl
      swiftInput' ct
        | ct `elem` swiftReadableTypes = cast (pure $ variableType vr') vl
        | otherwise = error "Attempt to read value of unreadable type"
  swiftInput' (getCodeType $ variableType vr')

swiftOpenFile
  :: VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftType)
  -> VS (SwiftCode SwiftVal)
swiftOpenFile n t = let forArg = var swiftFor (obj swiftSearchDir)
                        dirVal = mkStateVal (obj swiftSearchDir) swiftDocDir
                        inArg = var swiftIn (obj swiftPathMask)
                        maskVal = mkStateVal (obj swiftPathMask) swiftUserMask
  in objMethodCall t (swiftUnwrapVal $
    funcAppNamedArgs swiftUrls (listType t) [(forArg, dirVal), (inArg, maskVal)]
    $. funcFromData (R.func swiftFirst) t) swiftAppendPath [n]

swiftOpenFileHdl
  :: VS (SwiftCode SwiftVal)
  -> VS (SwiftCode SwiftType)
  -> VS (SwiftCode SwiftVal)
swiftOpenFileHdl n t = let forWritingArg = var swiftWriteTo swiftFileType
  in swiftTryVal $ funcAppNamedArgs swiftFileHdl outfile
    [(forWritingArg, swiftOpenFile n t)]

swiftOpenFileWA
  :: Bool
  -> VS (SwiftCode SwiftVar)
  -> VS (SwiftCode SwiftVal)
  -> MS (SwiftCode SwiftStatement)
swiftOpenFileWA app f' n' = tryCatch
    (bodyStatements [CP.openFileW (\f n _ -> swiftOpenFileHdl f n) f' n',
      if app
        then valStmt $ swiftTryVal $ objMethodCallNoParams void (valueOf f')
          swiftSeekEnd
        else emptyStmt])
    -- It's important for the catch case to throw, or else the swift compiler
    -- will have no guarantees that the file variable has been initialized.
    (oneLiner $ throw "Error opening file.")

swiftCloseFile :: VS (SwiftCode SwiftVal) -> MS (SwiftCode SwiftStatement)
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
  :: VS (SwiftCode SwiftVar)
  -> VS (SwiftCode SwiftVal)
  -> MS (SwiftCode SwiftStatement)
swiftReadFile v f =
  let l_binder = binder "l" string
      l_var = var "l" string
  in tryCatch
  (oneLiner $ v &= swiftMapFunc (swiftSplitFunc '\n' $ swiftReadFileFunc f)
    (lambda [l_binder] (swiftSplitFunc ' ' (valueOf l_var))))
  (oneLiner $ throw "Error reading from file.")

swiftVarDec
  :: Doc
  -> VS (SwiftCode SwiftVar)
  -> SwiftCode SwiftScope
  -> MS (SwiftCode SwiftStatement)
swiftVarDec dec v' scp = do
  v <- zoom lensMStoVS v'
  modify $ useVarName (variableName v)
  modify $ setVarScope (variableName v) (swiftScp $ scopeData scp)
  let bind ClassLevel = classLevel :: SwiftCode SwiftAttachment
      bind InstanceLevel = instanceLevel :: SwiftCode SwiftAttachment
      p = bind $ variableBind v
  stmtFromData (RC.perm p <+> dec <+> RC.variable v <> swiftTypeSpec
    <+> type' (variableType v))

swiftSetDec
  :: Doc
  -> VS (SwiftCode SwiftVar)
  -> SwiftCode SwiftScope
  -> MS (SwiftCode SwiftStatement)
swiftSetDec dec v' scp = do
  v <- zoom lensMStoVS v'
  innerTp <- zoom lensMStoVS (innerType $ pure $ variableType v)
  modify $ useVarName (variableName v)
  modify $ setVarScope (variableName v) (swiftScp $ scopeData scp)
  let bind ClassLevel = classLevel :: SwiftCode SwiftAttachment
      bind InstanceLevel = instanceLevel :: SwiftCode SwiftAttachment
      p = bind $ variableBind v
  stmtFromData (RC.perm p <+> dec <+> RC.variable v <> swiftTypeSpec
    <+> text (swiftSet P.<> "<" P.<> getTypeString innerTp P.<> ">"))

swiftThrowDoc :: SwiftCode SwiftVal -> Doc
swiftThrowDoc errMsg = throwLabel <+> RC.value errMsg

swiftForEach
  :: (BodyElim r bod, InternalVarElim r var, ValueElim r val)
  => r var -> r val -> r bod -> Doc
swiftForEach i lstVar b = vcat [
  forLabel <+> RC.variable i <+> inLabel <+> RC.value lstVar <+> bodyStart,
  indent $ RC.body b,
  bodyEnd]

swiftTryCatch :: (BodyElim r bod) => r bod -> r bod -> Doc
swiftTryCatch tb cb = vcat [
  swiftDo <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+> lbrace,
  indent $ RC.body cb,
  rbrace]

swiftAssert :: (ValueElim r val) => r val -> r val -> Doc
swiftAssert condition errorMessage = vcat [
  text "assert(" <+> RC.value condition <+> text "," <+> RC.value errorMessage <> text ")"
  ]

swiftParam' :: Doc -> SwiftCode SwiftVar -> Doc
swiftParam' io v = swiftNoLabel <+> RC.variable v <> swiftTypeSpec <+> io
  <+> type' (variableType v)

swiftMethod
  :: Label
  -> SwiftCode SwiftVisibility
  -> SwiftCode SwiftAttachment
  -> MS (SwiftCode SwiftType)
  -> [MS (SwiftCode SwiftParam)]
  -> MS (SwiftCode SwiftBody)
  -> MS (SwiftCode SwiftMethod)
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
  :: [MS (SwiftCode SwiftParam)]
  -> Initializers SwiftCode SwiftVar SwiftVal
  -> MS (SwiftCode SwiftBody)
  -> MS (SwiftCode SwiftMethod)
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
  str <- zoom lensMStoVS (string :: VS (SwiftCode SwiftType))
  if tu && not errdef then do
    modify setErrorDefined
    pure (swiftExtension <+> type' str <> swiftConforms <+> swiftRetroactive
      <+> swiftError <+> bodyStart <> bodyEnd)
  else pure empty

swiftClassDoc :: ClassDocRenderer
swiftClassDoc desc = [desc | not (null desc)]

typeDfltVal
  :: (Literal r val typ, TypeSym r typ, OOTypeSym r typ)
  => CodeType -> VS (r val)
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

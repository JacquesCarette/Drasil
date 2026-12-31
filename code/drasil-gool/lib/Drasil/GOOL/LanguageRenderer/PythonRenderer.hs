-- | The logic to render Python code is contained in this module
module Drasil.GOOL.LanguageRenderer.PythonRenderer (
  -- * Python Code Configuration -- defines syntax of all Python code
  PythonCode(..), pyProg, pyName, pyVersion
) where

import Drasil.FileHandling.Legacy (blank, indent)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, Library, MixedCtorCall, BodySym(..),
  BlockSym(..), TypeSym(..), TypeElim(..), TypeString(..), VariableSym(..),
  VisibilitySym(..), VariableElim(..), ValueSym(..), Argument(..), Literal(..),
  MathConstant(..), VariableValue(..), CommandLineArgs(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), funcApp, extFuncApp, IndexTranslator(..), Reference(..),
  Array(..), List(..), ListStatement(..), Set(..), InternalList(..),
  EmptyStatement(..), MultiStatement(..), ValueStatement(..),
  AssignStatement(..), (&=), DeclStatement(..), PrintConsole(..),
  ReadConsole(..), FileHandling(..), PrintFile(..), ReadFile(..),
  StringStatement(..), FuncAppStatement(..), CommentStatement(..),
  ControlStatement(..), switchAsIf, ScopeSym(..), ParameterSym(..),
  BinderSym(..), BinderElim(..), MethodSym(..))
import Drasil.GOOL.InterfaceGOOL (OOProg, ProgramSym(..), FileSym(..),
  ModuleSym(..), ClassSym(..), OOTypeSym(..), OOVariableSym(..), SelfSym(..),
  StateVarSym(..), AttachmentSym(..), InternalValueExp(..), extNewObj,
  objMethodCall, OOFunctionSym(..), GetSet(..), OOValueExpression(..),
  selfMethodCall, OODeclStatement(..), OOFuncAppStatement(..),
  ObserverPattern(..), StrategyPattern(..), OOMethodSym(..))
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
  variable, value, visibility, parameter, method)
import Drasil.GOOL.RendererClassesOO (OORenderSym, RenderFile(..),
  PermElim(binding), InternalGetSet(..), OOMethodTypeSym(..),
  OORenderMethod(..), StateVarElim, RenderClass(..), ClassElim, RenderMod(..),
  ModuleElim, ParentSpec)
import qualified Drasil.GOOL.RendererClassesOO as RC (perm, stateVar, class',
  module')
import Drasil.Shared.LanguageRenderer (classDec, dot, ifLabel, elseLabel,
  forLabel, inLabel, whileLabel, tryLabel, importLabel, exceptionObj', listSep',
  argv, printLabel, listSep, piLabel, access, functionDox, binderList,
  parameterList)
import qualified Drasil.Shared.LanguageRenderer as R (sqrt, fabs, log10,
  log, exp, sin, cos, tan, asin, acos, atan, floor, ceil, body, classVarAccess,
  castObj, instanceLevel, break, continue, addComments, commentedMod,
  commentedItem, var, assign, subAssign, return', comment, addAssign)
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal,
  mkStateVar, VSOp, unOpPrec, powerPrec, multPrec, andPrec, orPrec, inPrec,
  unExpr, unExpr', typeUnExpr, binExpr, typeBinExpr, mkClassVar)
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  multiBody, block, multiBlock, obj, negateOp, csc, sec, cot, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, var, classVar, instanceVarAccess, arrayElem,
  litChar, litDouble, litInt, litString, valueOf, arg, argsList, objAccess,
  objMethodCall, call, funcAppMixedArgs, newObjMixedArgs, lambda, func, get, set,
  listAccess, getFunc, setFunc, objDecNew, print, closeFile, ifCond, construct,
  param, method, getMethod, setMethod, function, buildClass, implementingClass,
  commentedClass, modFromData, fileDoc, fileFromData, local, smartAdd,
  varDecInit)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP
import qualified Drasil.Shared.LanguageRenderer.Macros as M (ifExists,
  decrement1, increment1, runStrategy, stringListVals, stringListLists,
  notifyObservers', arrayDecAsList)
import qualified Drasil.GOOL.LanguageRenderer.CommonGOOL as CG (classMethodCall,
  listAppend, listAdd, innerType)
import Drasil.Shared.AST (FileType(..), fileD, FuncData(..), fd, ModData(..), md,
  updateMod, MethodData(..), mthd, updateMthd, ParamData(..), pd, ProgData(..),
  progD, TypeData(..), td, ValData(..), vd, VarData(..), vard, BinderD(..),
  bindFormD, AttachmentTag(..), AttachmentData(..), ad, FileData, ScopeData)
import Drasil.Shared.Helpers (vibcat, emptyIfEmpty, toCode, toState, onCodeValue,
  onStateValue, on2CodeValues, on2StateValues, onCodeList, onStateList,
  on2StateWrapped)
import Drasil.Shared.State (MS, VS, lensGStoFS, lensMStoVS, lensVStoMS, revFiles,
  addLangImportVS, getLangImports, addLibImportVS, getLibImports, addModuleImport,
  addModuleImportVS, getModuleImports, setFileType, getClassName, setCurrMain,
  getClassMap, getMainDoc, varNameAvailable, currParameters)

import Prelude hiding (break,print,sin,cos,tan,floor,(<>))
import qualified Prelude as P ((<>))
import Data.Maybe (fromMaybe)
import Control.Lens ((^.))
import qualified Control.Lens as L
import Control.Lens.Zoom (zoom)
import Control.Monad (join)
import Control.Monad.State (modify)
import qualified Control.Monad.State as M
import Data.Composition((.:), (.:.), (.::), (.:::))
import Data.List (intercalate, sort)
import Data.Char (toUpper, isUpper, isLower)
import qualified Data.Map as Map (lookup)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), parens, empty, equals,
  vcat, colon, brackets, isEmpty, quotes, comma, braces)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (OptionalSpace(..))

import qualified Drasil.Shared.LanguageRenderer.Common as CS

pyExt :: String
pyExt = "py"

newtype PythonCode a = PC {unPC :: a}

instance Functor PythonCode where
  fmap f (PC x) = PC (f x)

instance Applicative PythonCode where
  pure = PC
  (PC f) <*> (PC x) = PC (f x)

instance Monad PythonCode where
  PC x >>= f = f x

newtype PythonProg = PyP {pyProg :: ProgData}
newtype PythonFile = PF {pyFile :: FileData}
newtype PythonMod = PMod {pyMod  :: ModData}
newtype PythonClass = PCl {pyCls :: Doc}
newtype PythonStateVar = PSV {pyStateVar :: Doc}
newtype PythonMethod = PMthd {pyMthd :: MethodData}
newtype PythonAttachment = PAttch {pyAttachment :: AttachmentData}
newtype PythonVisibility = PVis {pyVis :: Doc}
newtype PythonParam = PParam {pyParam :: ParamData}
newtype PythonBody = PBody {pyBody :: Doc}
newtype PythonBlock = PBlock {pyBlock :: Doc}
newtype PythonStatement = PStmt {pyStmt :: Doc}
newtype PythonVar = PVar {pyVar :: VarData}
newtype PythonScope = PScp {pyScp :: ScopeData}
newtype PythonVal = PVal {pyVal :: ValData}
newtype PythonBinder = PBind {pyBind :: BinderD}
newtype PythonType = PType {pyType :: TypeData}

instance OOProg PythonCode PythonProg PythonFile PythonMod PythonClass PythonStateVar PythonMethod PythonAttachment PythonVisibility PythonParam PythonBody PythonBlock PythonStatement PythonVar PythonScope PythonVal PythonBinder PythonType

instance ProgramSym PythonCode PythonProg PythonFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ onCodeList (PyP . progD n st) (fmap (fmap pyFile) fs)

instance CommonRenderSym PythonCode PythonMethod PythonVisibility PythonParam PythonBody PythonBlock PythonStatement PythonVar PythonScope PythonVal PythonBinder PythonType
instance OORenderSym PythonCode PythonFile PythonMod PythonClass PythonStateVar PythonMethod PythonAttachment PythonVisibility PythonParam PythonBody PythonBlock PythonStatement PythonVar PythonScope PythonVal PythonBinder PythonType

instance FileSym PythonCode PythonFile PythonMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc pyExt m

  docMod = CP.doxMod pyExt

instance RenderFile PythonCode PythonFile PythonMod PythonStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    pure . PF . R.commentedMod (pyFile $ unPC fl) <$> cmt'

  fileFromData = G.fileFromData (fmap . (\f -> PF . fileD f . pyMod))

instance ImportSym PythonCode PythonStatement where
  langImport n = toCode $ PStmt $ importLabel <+> text n
  modImport = langImport

instance AttachmentSym PythonCode PythonAttachment where
  classLevel = pure $ PAttch $ ad ClassLevel empty
  instanceLevel = pure $ PAttch $ ad InstanceLevel R.instanceLevel

instance PermElim PythonCode PythonAttachment where
  perm = attachmentDoc . pyAttachment . unPC
  binding = attachment . pyAttachment . unPC

instance BodySym PythonCode PythonBody PythonBlock where
  body = onStateList (onCodeList (PBody . R.body . fmap pyBlock))

  addComments s = onStateValue
    (onCodeValue (PBody . R.addComments s pyCommentStart . pyBody))

instance RenderBody PythonCode PythonBody where
  multiBody = fmap (fmap PBody) . G.multiBody

instance BodyElim PythonCode PythonBody where
  body = pyBody . unPC

instance BlockSym PythonCode PythonBlock PythonStatement where
  block = fmap (fmap PBlock) . G.block

instance RenderBlock PythonCode PythonBlock where
  multiBlock = fmap (fmap PBlock) . G.multiBlock

instance BlockElim PythonCode PythonBlock where
  block = pyBlock . unPC

instance TypeSym PythonCode PythonType where
  bool = typeFromData Boolean "" empty
  int = CP.int
  float = error pyFloatError
  double = typeFromData Double pyDouble (text pyDouble)
  char = typeFromData Char "" empty
  string = pyStringType
  infile = typeFromData InFile "" empty
  outfile = typeFromData OutFile "" empty
  referenceType = id -- Ignore reference types in "high-level" langauges for now; later on think about using boxed/unboxed types
  listType t' = t' >>=(\t -> typeFromData (List (getCodeType t)) "" empty)
  setType t' = t' >>=(\t -> typeFromData (Set (getCodeType t)) "" empty)
  arrayType = listType
  innerType = CG.innerType
  funcType = CS.funcType
  void = typeFromData Void pyVoid (text pyVoid)

instance OOTypeSym PythonCode PythonType where
  obj = G.obj

instance TypeElim PythonCode PythonType where
  getCodeType = cType . pyType . unPC

instance RenderType PythonCode PythonType where
  multiType _ = typeFromData Void "" empty
  typeFromData t s d = toState $ toCode $ PType $ td t s d

instance TypeString PythonCode PythonType where
  getTypeString = typeString . pyType . unPC

instance InternalTypeElim PythonCode PythonType where
  type' = typeDoc . pyType . unPC

instance ScopeSym PythonCode PythonScope where
  global = fmap PScp CP.global
  mainFn = global
  local = fmap PScp G.local

instance ScopeElim PythonCode PythonScope where
  scopeData = unPC

instance VariableSym PythonCode PythonVar PythonType where
  var          = G.var
  constant n   = var $ toConstName n
  extVar l n t = modify (addModuleImportVS l) >> CS.extVar l n t

instance OOVariableSym PythonCode PythonVar PythonVal PythonType where
  classVar = G.classVar
  classConst n t = mkClassVar n t (R.var (toConstName n))
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess c v = join $ on2StateValues (\t cm -> maybe id ((>>) . modify .
    addModuleImportVS) (Map.lookup (getTypeString t) cm) $
    CP.classVarAccess pyClassVarAccess (toState t) v) c getClassMap
  instanceVarAccess = G.instanceVarAccess

instance SelfSym PythonCode PythonVar where
  self = zoom lensVStoMS getClassName >>= (\l -> mkStateVar pySelf (obj l) (text pySelf))

instance VariableElim PythonCode PythonVar PythonType where
  variableName = varName . pyVar . unPC
  variableType = onCodeValue (PType . varType . pyVar)

instance InternalVarElim PythonCode PythonVar where
  variableBind = varBind . pyVar . unPC
  variable = varDoc . pyVar . unPC

instance RenderVariable PythonCode PythonVar PythonType where
  varFromData b n t' d = do
    t <- t'
    toState $ on2CodeValues (PVar .: vard b n) (fmap pyType t) (toCode d)

instance ValueSym PythonCode PythonVal PythonType where
  valueType = onCodeValue (PType . valType . pyVal)

instance Argument PythonCode PythonVal where
  pointerArg = id

instance Literal PythonCode PythonVal PythonType where
  litTrue = mkStateVal bool pyTrue
  litFalse = mkStateVal bool pyFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = error pyFloatError
  litInt = G.litInt
  litString = G.litString
  litArray = CP.litArray brackets
  litSet = CP.litArray braces
  litList = litArray

instance MathConstant PythonCode PythonVal where
  pi = addmathImport $ mkStateVal double pyPi

instance VariableValue PythonCode PythonVar PythonVal where
  valueOf = G.valueOf

instance CommandLineArgs PythonCode PythonVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = do
    modify (addLangImportVS pySys)
    G.argsList $ pySys `access` argv
  argExists = CP.argExists

instance NumericExpression PythonCode PythonVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExpr pySqrtOp
  (#|) = unExpr pyAbsOp
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) v1' v2' = do
    v1 <- v1'
    v2 <- v2'
    let pyDivision Integer Integer = binExpr (multPrec pyIntDiv)
        pyDivision _ _ = binExpr G.divideOp
    pyDivision (getCodeType $ valueType v1) (getCodeType $ valueType v2) (pure v1)
      (pure v2)
  (#%) = binExpr G.moduloOp
  (#^) = binExpr $ powerPrec pyPower

  log = unExpr pyLogOp
  ln = unExpr pyLnOp
  exp = unExpr pyExpOp
  sin = unExpr pySinOp
  cos = unExpr pyCosOp
  tan = unExpr pyTanOp
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExpr pyAsinOp
  arccos = unExpr pyAcosOp
  arctan = unExpr pyAtanOp
  floor = unExpr pyFloorOp
  ceil = unExpr pyCeilOp

instance BooleanExpression PythonCode PythonVal where
  (?!) = typeUnExpr pyNotOp bool
  (?&&) = typeBinExpr (andPrec pyAnd) bool
  (?||) = typeBinExpr (orPrec pyOr) bool

instance Comparison PythonCode PythonVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression PythonCode PythonVar PythonVal PythonBinder PythonType where
  inlineIf = pyInlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs l n t ps ns = do
    modify (addModuleImportVS l)
    CS.extFuncAppMixedArgs l n t ps ns
  libFuncAppMixedArgs l n t ps ns = do
    modify (addLibImportVS l)
    CS.extFuncAppMixedArgs l n t ps ns

  lambda = G.lambda pyLambda

  notNull = CP.notNull pyNull

instance OOValueExpression PythonCode PythonVar PythonVal PythonType where
  newObjMixedArgs = G.newObjMixedArgs ""
  extNewObjMixedArgs l tp ps ns = do
    modify (addModuleImportVS l)
    pyExtNewObjMixedArgs l tp ps ns
  libNewObjMixedArgs l tp ps ns = do
    modify (addLibImportVS l)
    pyExtNewObjMixedArgs l tp ps ns

instance RenderValue PythonCode PythonVar PythonVal PythonType where
  inputFunc = mkStateVal string pyInputFunc
  printFunc = mkStateVal void pyPrintFunc
  printLnFunc = mkStateVal void empty
  printFileFunc _ = mkStateVal void empty
  printFileLnFunc _ = mkStateVal void empty

  cast = on2StateWrapped (\t v-> mkVal t . R.castObj (type' t)
    $ RC.value v)

  call = G.call pyNamedArgSep

  valFromData p i t' d = do
    t <- t'
    toState $ on2CodeValues (PVal .: vd p i) (fmap pyType t) (toCode d)

instance ValueElim PythonCode PythonVal where
  valuePrec = valPrec . pyVal . unPC
  valueInt = valInt . pyVal . unPC
  value = val . pyVal . unPC

instance InternalValueExp PythonCode PythonVar PythonVal PythonType where
  objMethodCallMixedArgs' = G.objMethodCall
  classMethodCallMixedArgs' = CG.classMethodCall

instance OOFunctionSym PythonCode PythonVal PythonType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure $ unPC f)

instance GetSet PythonCode PythonVar PythonVal where
  get = G.get
  set = G.set

instance IndexTranslator PythonCode PythonVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference PythonCode PythonVal where
  makeRef = id
  maybeDeref = id

instance Array PythonCode PythonVar PythonVal where
  arrayElem = G.arrayElem
  arrayLength = listSize
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in objMethodCall arrTp arr "copy" []

instance List PythonCode PythonVal where
  listSize = CS.listSize pyListSize
  listAccess = G.listAccess unPC
  listAccessFromEnd v n = listAccess v (G.smartAdd n (litInt 1) #~)
  indexOf = CP.indexOf pyIndex

instance ListStatement PythonCode PythonStatement PythonVal where
  listAdd = CG.listAdd pyInsert
  listAppend = CG.listAppend pyAppendFunc
  listSet = CP.listSet

instance Set PythonCode PythonVal where
  contains a b = typeBinExpr (inPrec pyIn) bool b a
  setAdd = CP.setMethodCall pyAdd
  setRemove = CP.setMethodCall pyRemove
  setUnion = CP.setMethodCall pyUnion

instance InternalList PythonCode PythonBlock PythonVar PythonVal where
  listSlice' b e s vn vo = pyListSlice vn vo (getVal b) (getVal e) (getVal s)
    where getVal = fromMaybe (mkStateVal void empty)

instance InternalGetSet PythonCode PythonVar PythonVal PythonType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc PythonCode PythonVal PythonType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym PythonCode PythonBinder PythonType where
  binder nm tp = onCodeValue (PBind . bindFormD nm) <$> fmap (fmap pyType) tp

instance BinderElim PythonCode PythonBinder PythonType where
  binderName = bindName . pyBind . unPC
  binderType = onCodeValue (PType . bindType . pyBind)

instance InternalBinderElim PythonCode PythonBinder where
  binderElim = text . bindName . pyBind . unPC

instance RenderFunction PythonCode PythonType where
  funcFromData d = onStateValue (onCodeValue ((`fd` d) . pyType))

instance FunctionElim PythonCode PythonType where
  functionType = onCodeValue (PType . fType)

instance InternalAssignStmt PythonCode PythonStatement PythonVar PythonVal where
  multiAssign = CP.multiAssign id

instance InternalIOStmt PythonCode PythonStatement PythonVal where
  printSt = pyPrint

instance InternalControlStmt PythonCode PythonStatement PythonVal where
  multiReturn = CP.multiReturn id

instance RenderStatement PythonCode PythonStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s)

instance StatementElim PythonCode PythonStatement where
  statement = preStatement
  preStatement = pyStmt . unPC

instance EmptyStatement PythonCode PythonStatement where
  emptyStmt = stmtFromData empty

instance MultiStatement PythonCode PythonStatement where
  multi = onStateList (onCodeList (PStmt . vcat . fmap pyStmt))

instance ValueStatement PythonCode PythonStatement PythonVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v)

instance AssignStatement PythonCode PythonStatement PythonVar PythonVal where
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

instance DeclStatement PythonCode PythonBody PythonStatement PythonVar PythonScope PythonVal where
  varDec v scp = CS.varDecDef (pyScp . unPC) v scp Nothing
  varDecDef v scp e = CS.varDecDef (pyScp . unPC) v scp (Just e)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ = CP.listDec
  listDecDef = CP.listDecDef
  arrayDec = M.arrayDecAsList
  arrayDecDef = listDecDef
  constDecDef v scp e = do
    v' <- zoom lensMStoVS v
    let n = toConstName $ variableName v'
        newConst = constant n (pure (variableType v'))
    available <- varNameAvailable n
    if available
      then varDecDef newConst scp e
      else error "Cannot safely capitalize constant."
  funcDecDef vr' scp ps b = do
    vr <- zoom lensMStoVS vr'
    G.varDecInit (pyScp . unPC) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f)

instance OODeclStatement PythonCode PythonStatement PythonVar PythonScope PythonVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew lib v scp vs = do
    modify (addModuleImport lib)
    varDecDef v scp (extNewObj lib (onStateValue variableType v) vs)

instance PrintConsole PythonCode PythonStatement PythonVal where
  print      = pyOut False Nothing printFunc
  printLn    = pyOut True  Nothing printFunc
  printStr   = print   . litString
  printStrLn = printLn . litString

instance ReadConsole PythonCode PythonStatement PythonVar where
  getInput = pyInput inputFunc
  discardInput = valStmt inputFunc

instance FileHandling PythonCode PythonStatement PythonVar PythonVal where
  openFileR f n = f &= CP.openFileR' n
  openFileW f n = f &= CP.openFileW' n
  openFileA f n = f &= CP.openFileA' n
  closeFile = G.closeFile pyClose

instance ReadFile PythonCode PythonStatement PythonVar PythonVal where
  getFileInput f = pyInput (readline f)
  discardFileInput f = valStmt (readline f)
  getFileInputLine = getFileInput
  discardFileLine = CP.discardFileLine pyReadline
  getFileInputAll f v = v &= readlines f

instance PrintFile PythonCode PythonStatement PythonVal where
  printFile f      = pyOut False (Just f) printFunc
  printFileLn f    = pyOut True  (Just f) printFunc
  printFileStr f   = printFile f   . litString
  printFileStrLn f = printFileLn f . litString

instance StringStatement PythonCode PythonStatement PythonVar PythonVal where
  stringSplit d vnew s = assign vnew (objAccess s (splitFunc d))

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement PythonCode PythonStatement PythonVar PythonVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance OOFuncAppStatement PythonCode PythonStatement PythonVar PythonVal where
  selfInOutCall = CP.inOutCall selfMethodCall

instance CommentStatement PythonCode PythonStatement where
  comment c = stmtFromData (R.comment c pyCommentStart)

instance ControlStatement PythonCode PythonBody PythonStatement PythonVar PythonVal where
  break = stmtFromData R.break
  continue = stmtFromData R.continue

  returnStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (R.return' [v])

  throw msg' = do
    msg <- zoom lensMStoVS (litString msg')
    stmtFromData (pyThrow msg)

  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    stmtFromData
      (G.ifCond id pyBodyStart pySpace pyElseIf pyBodyEnd empty condPair' elseSec)
  switch = switchAsIf

  ifExists = M.ifExists

  for _ _ _ _ = error $ CP.forLoopError pyName
  forRange i initv finalv stepv = forEach i (range initv finalv stepv)
  forEach i' v' b' = do
    i <- zoom lensMStoVS i'
    v <- zoom lensMStoVS v'
    b <- b'
    stmtFromData (pyForEach i v b)
  while v' b' = do
    v <- zoom lensMStoVS v'
    b <- b'
    stmtFromData (pyWhile v b)

  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    stmtFromData (pyTryCatch try catch)

  assert condition errorMessage = do
      cond <- zoom lensMStoVS condition
      errMsg <- zoom lensMStoVS errorMessage
      stmtFromData (pyAssert cond errMsg)

instance ObserverPattern PythonCode PythonStatement PythonType where
  notifyObservers = M.notifyObservers'

instance StrategyPattern PythonCode PythonBody PythonBlock PythonVar PythonVal where
  runStrategy = fmap (fmap PBlock) .:: M.runStrategy

instance VisibilitySym PythonCode PythonVisibility where
  private = toCode $ PVis empty
  public = toCode $ PVis empty

instance RenderVisibility PythonCode PythonVisibility where
  visibilityFromData _ = toCode . PVis

instance VisibilityElim PythonCode PythonVisibility where
  visibility = pyVis . unPC

instance MethodTypeSym PythonCode PythonType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym PythonCode PythonType where
  construct = G.construct

instance ParameterSym PythonCode PythonParam PythonVar where
  param = G.param RC.variable
  pointerParam = param

instance RenderParam PythonCode PythonParam PythonVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (PParam .: pd) (fmap pyVar v) (toCode d)

instance ParamElim PythonCode PythonParam PythonType where
  parameterName = variableName . onCodeValue (PVar . paramVar . pyParam)
  parameterType = variableType . onCodeValue (PVar . paramVar . pyParam)
  parameter = paramDoc . pyParam . unPC

instance MethodSym PythonCode PythonMethod PythonVisibility PythonParam PythonBody PythonVar PythonType where
  docMain = mainFunction
  function = G.function
  mainFunction = CP.mainBody
  docFunc = CP.doxFunc

  inOutFunc n s = CP.inOutFunc (function n s)
  docInOutFunc n s = CP.docInOutFunc' functionDox (inOutFunc n s)

instance OOMethodSym PythonCode PythonMethod PythonAttachment PythonVisibility PythonParam PythonBody PythonVar PythonVal PythonType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor = CP.constructor initName

  inOutMethod n s p = CP.inOutFunc (method n s p)
  docInOutMethod n s p = CP.docInOutFunc' functionDox (inOutMethod n s p)

instance RenderMethod PythonCode PythonMethod PythonStatement where
  commentedFunc cmt m = on2StateValues
    (on2CodeValues (PMthd .: updateMthd))
    (fmap (fmap pyMthd) m)
    (onStateValue (onCodeValue R.commentedItem) (fmap (fmap pyStmt) cmt))

  mthdFromData _ d = toState $ toCode $ PMthd $ mthd "" d

instance OORenderMethod PythonCode PythonMethod PythonAttachment PythonVisibility PythonParam PythonBody PythonType where
  intMethod m n _ a _ ps b = do
    modify (if m then setCurrMain else id)
    sl <- zoom lensMStoVS self
    pms <- sequence ps
    toCode . PMthd . mthd n . pyMethod n a sl pms <$> b
  intFunc m n _ _ _ ps b = do
    modify (if m then setCurrMain else id)
    bd <- b
    pms <- sequence ps
    pure $ toCode $ PMthd $ mthd n $ pyFunction n pms bd
  destructor _ = error $ CP.destructorError pyName

instance MethodElim PythonCode PythonMethod where
  method = mthdDoc . pyMthd . unPC

instance StateVarSym PythonCode PythonStateVar PythonAttachment PythonVisibility PythonVar PythonVal where
  stateVar _ _ _ = toState (toCode $ PSV empty)
  stateVarDef = fmap (fmap PSV) .:: CP.stateVarDef
  constVar = fmap (fmap PSV) .:. CP.constVar (RC.perm
    (classLevel :: PythonCode PythonAttachment))

instance StateVarElim PythonCode PythonStateVar where
  stateVar = pyStateVar . unPC

instance ClassSym PythonCode PythonClass PythonStateVar PythonMethod where
  buildClass par sVars cstrs = if length cstrs <= 1
                                  then G.buildClass pyInherit par sVars cstrs
                                  else error pyMultCstrsError
  extraClass n par sVars cstrs = if
                                  length cstrs <= 1
                                    then CP.extraClass pyInherit n par sVars cstrs
                                    else error pyMultCstrsError
  implementingClass n iNms sVars cstrs = if
                                  length cstrs <= 1
                                    then G.implementingClass pyImplements n iNms sVars cstrs
                                    else error pyMultCstrsError

  docClass = CP.doxClass

instance RenderClass PythonCode PythonClass PythonStateVar PythonMethod PythonVisibility PythonStatement where
  intClass = fmap (fmap PCl) .::: CP.intClass pyClass
  commentedClass = fmap (fmap PCl) .: G.commentedClass

instance ClassElim PythonCode PythonClass where
  class' = pyCls . unPC

instance ModuleSym PythonCode PythonMod PythonClass PythonMethod where
  buildModule n is = CP.buildModule n (do
    lis <- getLangImports
    libis <- getLibImports
    mis <- getModuleImports
    pure $ vibcat [
      vcat (statement .
        (langImport :: Label -> PythonCode PythonStatement) <$> lis),
      vcat (statement .
        (langImport :: Label -> PythonCode PythonStatement) <$> sort (is P.<>
        libis)),
      vcat (statement .
        (modImport :: Label -> PythonCode PythonStatement) <$> mis)])
    (pure empty) getMainDoc

instance RenderMod PythonCode PythonMod where
  modFromData n = G.modFromData n (toCode . PMod . md n)
  updateModuleDoc f = onCodeValue (PMod . updateMod f . pyMod)

instance ModuleElim PythonCode PythonMod where
  module' = modDoc . pyMod . unPC

instance BlockCommentSym PythonCode PythonStatement where
  blockComment lns = pure $ PStmt $ pyBlockComment lns pyCommentStart
  docComment = onStateValue (\lns -> pure $ PStmt $ pyDocComment lns pyDocCommentStart
    pyCommentStart)

-- convenience
initName :: Label
initName = "__init__"

pyName, pyVersion :: String
pyName = "Python"
pyVersion = "3.5.1"

stmtFromData :: Doc -> MS (PythonCode PythonStatement)
stmtFromData = toState . toCode . PStmt

pyInt, pyDouble, pyString, pyVoid :: String
pyInt = "int"
pyDouble = "float"
pyString = "str"
pyVoid = "NoneType"

pyFloatError :: String
pyFloatError = "Floats unavailable in Python, use Doubles instead"

pyPower, pyAnd, pyOr, pyIntDiv :: String
pyPower = "**"
pyAnd = "and"
pyOr = "or"
pyIntDiv = "//"

pySelf, pyNull :: String
pySelf = "self"
pyNull = "None"

pyNull' :: Doc
pyNull' = text pyNull

pyTrue, pyFalse :: Doc
pyTrue = text "True"
pyFalse = text "False"

pyPi :: Doc
pyPi = text $ pyMath `access` piLabel

pySys :: String
pySys = "sys"

pyInputFunc, pyPrintFunc :: Doc
pyInputFunc = text "input()" -- raw_input() for < Python 3.0
pyPrintFunc = text printLabel

pyListSize, pyIndex, pyInsert, pyAppendFunc, pyReadline, pyReadlines, pyClose,
  pySplit, pyRange, pyRstrip, pyMath, pyIn, pyAdd, pyRemove, pyUnion :: String
pyListSize = "len"
pyIndex = "index"
pyInsert = "insert"
pyAppendFunc = "append"
pyReadline = "readline"
pyReadlines = "readlines"
pyClose = "close"
pySplit = "split"
pyRange = "range"
pyRstrip = "rstrip"
pyMath = "math"
pyIn = "in"
pyAdd = "add"
pyRemove = "remove"
pyUnion = "union"

pyDef, pyLambdaDec, pyElseIf, pyRaise, pyExcept :: Doc
pyDef = text "def"
pyLambdaDec = text "lambda"
pyElseIf = text "elif"
pyRaise = text "raise"
pyExcept = text "except"

pyBodyStart, pyBodyEnd, pyCommentStart, pyDocCommentStart, pyNamedArgSep :: Doc
pyBodyStart = colon
pyBodyEnd = empty
pyCommentStart = text "#"
pyDocCommentStart = pyCommentStart <> pyCommentStart
pyNamedArgSep = equals

pySpace :: OptionalSpace
pySpace = OSpace {oSpace = empty}

pyNotOp :: VSOp
pyNotOp = unOpPrec "not"

pySqrtOp :: VSOp
pySqrtOp = mathFunc R.sqrt

pyAbsOp :: VSOp
pyAbsOp = mathFunc R.fabs

pyLogOp :: VSOp
pyLogOp = mathFunc R.log10

pyLnOp :: VSOp
pyLnOp = mathFunc R.log

pyExpOp :: VSOp
pyExpOp = mathFunc R.exp

pySinOp :: VSOp
pySinOp = mathFunc R.sin

pyCosOp :: VSOp
pyCosOp = mathFunc R.cos

pyTanOp :: VSOp
pyTanOp = mathFunc R.tan

pyAsinOp :: VSOp
pyAsinOp = mathFunc R.asin

pyAcosOp :: VSOp
pyAcosOp = mathFunc R.acos

pyAtanOp :: VSOp
pyAtanOp = mathFunc R.atan

pyFloorOp :: VSOp
pyFloorOp = mathFunc R.floor

pyCeilOp :: VSOp
pyCeilOp = mathFunc R.ceil

addmathImport :: VS a -> VS a
addmathImport = (>>) $ modify (addLangImportVS pyMath)

mathFunc :: String -> VSOp
mathFunc = addmathImport . unOpPrec . access pyMath

splitFunc
  :: (TypeSym r typ, Literal r val typ, OOFunctionSym r val typ)
  => Char -> VS (r FuncData)
splitFunc d = func pySplit (listType string) [litString [d]]

readline, readlines
  :: (TypeSym r typ, InternalValueExp r var val typ)
  => VS (r val) -> VS (r val)
readline f = objMethodCall string f pyReadline []
readlines f = objMethodCall (listType string) f pyReadlines []

readInt, readDouble
  :: (TypeSym r typ, ValueExpression r var val binder typ)
  => VS (r val) -> VS (r val)
readInt inSrc = funcApp pyInt int [inSrc]
readDouble inSrc = funcApp pyDouble double [inSrc]

readString
  :: (TypeSym r typ, InternalValueExp r var val typ)
  => VS (r val) -> VS (r val)
readString inSrc = objMethodCall string inSrc pyRstrip []

range
  :: (TypeSym r typ, ValueExpression r var val binder typ)
  => VS (r val) -> VS (r val) -> VS (r val) -> VS (r val)
range initv finalv stepv = funcApp pyRange (listType int) [initv, finalv, stepv]

pyClassVarAccess :: Doc -> Doc -> Doc
pyClassVarAccess c v = c <> dot <> c <> dot <> v

pyInlineIf
  :: (RenderValue r var val typ, ValueElim r val, ValueSym r val typ)
  => VS (r val) -> VS (r val) -> VS (r val) -> VS (r val)
pyInlineIf c' v1' v2' = do
  c <- c'
  v1 <- v1'
  v2 <- v2'
  valFromData (valuePrec c) (valueInt c) (toState $ valueType v1)
    (RC.value v1 <+> ifLabel <+> RC.value c <+> elseLabel <+> RC.value v2)

pyLambda
  :: (InternalBinderElim r binder, ValueElim r val)
  => [r binder] -> r val -> Doc
pyLambda ps ex = pyLambdaDec <+> binderList ps <> colon <+> RC.value ex

pyStringType :: (RenderType r typ) => VS (r typ)
pyStringType = typeFromData String pyString (text pyString)

pyExtNewObjMixedArgs
  :: (RenderValue r var val typ, TypeString r typ)
  => Library -> MixedCtorCall r var val typ
pyExtNewObjMixedArgs l tp vs ns = tp >>= (\t -> call (Just l) Nothing
  (getTypeString t) (pure t) vs ns)

pyPrint
  :: Bool
  -> Maybe (VS (PythonCode PythonVal))
  -> VS (PythonCode PythonVal)
  -> VS (PythonCode PythonVal)
  -> MS (PythonCode PythonStatement)
pyPrint newLn f' p' v' = do
    f <- zoom lensMStoVS $ fromMaybe (mkStateVal void empty) f'
    prf <- zoom lensMStoVS p'
    v <- zoom lensMStoVS v'
    s <- zoom lensMStoVS (litString "" :: VS (PythonCode PythonVal))
    let nl = if newLn then empty else listSep' <> text "end" <> equals <>
               RC.value s
        fl = emptyIfEmpty (RC.value f) $ listSep' <> text "file" <> equals
               <> RC.value f
    stmtFromData (RC.value prf <> parens (RC.value v <> nl <> fl))

pyOut
  ::
    ( BodySym r bod block
    , BlockSym r block stmt
    , TypeSym r typ
    , ValueSym r val typ
    , Literal r val typ
    , NumericExpression r val
    , Comparison r val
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
pyOut newLn f printFn v = zoom lensMStoVS v >>= pyOut' . getCodeType . valueType
  where pyOut' (List _) = printSt newLn f printFn v
        pyOut' _ = G.print newLn f printFn v

pyInput
  :: VS (PythonCode PythonVal)
  -> VS (PythonCode PythonVar)
  -> MS (PythonCode PythonStatement)
pyInput inSrc v = v &= (v >>= pyInput' . getCodeType . variableType)
  where pyInput' Integer = readInt inSrc
        pyInput' Float = readDouble inSrc
        pyInput' Double = readDouble inSrc
        pyInput' Boolean = inSrc ?!= litString "0"
        pyInput' String = readString inSrc
        pyInput' Char = inSrc
        pyInput' _ = error "Attempt to read a value of unreadable type"

pyThrow :: PythonCode PythonVal -> Doc
pyThrow errMsg = pyRaise <+> exceptionObj' <> parens (RC.value errMsg)

pyForEach
  :: (BodyElim r bod, InternalVarElim r var, ValueElim r val)
  => r var -> r val -> r bod -> Doc
pyForEach i lstVar b = vcat [
  forLabel <+> RC.variable i <+> inLabel <+> RC.value lstVar <> colon,
  indent $ RC.body b]

pyWhile :: (BodyElim r bod, ValueElim r val) => r val -> r bod -> Doc
pyWhile v b = vcat [
  whileLabel <+> RC.value v <> colon,
  indent $ RC.body b]

pyTryCatch :: (BodyElim r bod) => r bod -> r bod -> Doc
pyTryCatch tryB catchB = vcat [
  tryLabel <> colon,
  indent $ RC.body tryB,
  pyExcept <+> exceptionObj' <> colon,
  indent $ RC.body catchB]

pyAssert :: (ValueElim r val) => r val -> r val -> Doc
pyAssert condition message = text "assert" <+> RC.value condition <> comma <+> RC.value message

pyListSlice
  :: (InternalVarElim r var, Monad r, ValueElim r val)
  => VS (r var)
  -> VS (r val)
  -> VS (r val)
  -> VS (r val)
  -> VS (r val)
  -> MS (r PythonBlock)
pyListSlice vn vo beg end step = zoom lensMStoVS $ do
  vnew <- vn
  vold <- vo
  b <- beg
  e <- end
  s <- step
  pure $ toCode $ PBlock $ RC.variable vnew <+> equals <+> RC.value vold <>
    brackets (RC.value b <> colon <> RC.value e <> colon <> RC.value s)

pyMethod
  :: Label
  -> PythonCode PythonAttachment
  -> PythonCode PythonVar
  -> [PythonCode PythonParam]
  -> PythonCode PythonBody
  -> Doc
pyMethod n attch slf ps b = let
     decorator = case binding attch of
                   ClassLevel -> text "@staticmethod"
                   _          -> empty
     pms = parameterList ps
     (implicitParam, implicitComma) = case binding attch of
                       InstanceLevel -> (RC.variable slf, emptyIfEmpty pms listSep')
                       _             -> (empty, empty)
     bodyD | isEmpty (RC.body b) = pyNull'
           | otherwise = RC.body b
  in vcat [
       decorator,
       pyDef <+> text n <> parens (implicitParam <> implicitComma <> pms) <> colon,
       indent bodyD]

pyFunction
  :: (BodyElim r bod, ParamElim r param typ) => Label -> [r param] -> r bod -> Doc
pyFunction n ps b = vcat [
  pyDef <+> text n <> parens (parameterList ps) <> colon,
  indent bodyD]
  where bodyD | isEmpty (RC.body b) = pyNull'
              | otherwise = RC.body b

pyClass :: Label -> Doc -> Doc -> Doc -> Doc -> Doc
pyClass n pn s vs fs = vcat [
  s <+> classDec <+> text n <> pn <> colon,
  indent funcSec]
  where funcSec | isEmpty (vs <> fs) = pyNull'
                | isEmpty vs = fs
                | isEmpty fs = vs
                | otherwise = vcat [vs, blank, fs]

pyMultCstrsError :: String
pyMultCstrsError = "Python classes cannot have multiple constructors"

pyInherit :: (Monad r) => Maybe Label -> r ParentSpec
pyInherit n = toCode $ maybe empty (parens . text) n

pyImplements :: (Monad r) => [Label] -> r ParentSpec
pyImplements is = toCode $ parens (text $ intercalate listSep is)

pyBlockComment :: [String] -> Doc -> Doc
pyBlockComment lns cmt = vcat $ (<+>) cmt . text <$> lns

pyDocComment :: [String] -> Doc -> Doc -> Doc
pyDocComment [] _ _ = empty
pyDocComment (l:lns) start mid = vcat $ start <+> text l : fmap ((<+>) mid .
  text) lns

toConstName :: String -> String
toConstName (s:s':ss) = if isLower s && isUpper s'
                          then toUpper s : '_' : s' : toConstName ss
                          else toUpper s : toConstName (s' : ss)
toConstName (s:ss)    = toUpper s : toConstName ss
toConstName ""        = ""

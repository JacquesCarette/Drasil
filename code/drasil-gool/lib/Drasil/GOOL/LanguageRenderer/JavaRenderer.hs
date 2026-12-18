-- | The logic to render Java code is contained in this module
module Drasil.GOOL.LanguageRenderer.JavaRenderer (
  -- * Java Code Configuration -- defines syntax of all Java code
  javaProg, jName, jVersion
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
import Drasil.GOOL.InterfaceGOOL (CSStateVar, OOProg, ProgramSym(..),
  FileSym(..), ModuleSym(..), ClassSym(..), OOTypeSym(..), OOVariableSym(..),
  SelfSym(..), StateVarSym(..), AttachmentSym(..), OOValueExpression(..),
  objMethodCall, selfMethodCall, newObj, InternalValueExp(..), OOFunctionSym(..),
  ($.), GetSet(..), OODeclStatement(..), OOFuncAppStatement(..),
  ObserverPattern(..), StrategyPattern(..), OOMethodSym(..), attachmentTag)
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
  PermElim(binding), InternalGetSet(..), OOMethodTypeSym(..),
  OORenderMethod(..), StateVarElim, RenderClass(..), ClassElim, RenderMod(..),
  ModuleElim, ParentSpec)
import qualified Drasil.GOOL.RendererClassesOO as RC (perm, stateVar, class',
  module')
import Drasil.Shared.LanguageRenderer (new, elseIfLabel, forLabel, tryLabel,
  catchLabel, throwLabel, throwsLabel, importLabel, blockCmtStart, blockCmtEnd,
  docCmtStart, bodyStart, bodyEnd, endStatement, commentStart, exceptionObj',
  new', args, printLabel, exceptionObj, mainFunc, new, nullLabel, listSep,
  access, containing, mathFunc, functionDox, variableList,
  parameterList, appendToBody, surroundBody, valueList)
import qualified Drasil.Shared.LanguageRenderer as R (sqrt, abs, log10, log, exp,
  sin, cos, tan, asin, acos, atan, floor, ceil, pow, package, class', multiStmt,
  body, printFile, param, classVarAccess, cast, castObj, classLevel,
  instanceLevel, break, continue, private, public, blockCmt, docCmt, addComments,
  commentedMod, commentedItem, print, forEach, addAssign, increment, decrement,
  switch, assign, subAssign, return', comment)
import Drasil.GOOL.Renderers (renderListDec)
import Drasil.Shared.LanguageRenderer.Constructors (mkStateVal, mkVal, VSOp,
  unOpPrec, powerPrec, unExpr, unExpr', unExprNumDbl, typeUnExpr, binExpr,
  binExprNumDbl', typeBinExpr)
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  multiBody, block, multiBlock, obj, csc, sec, cot, negateOp, equalOp,
  notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp, minusOp,
  multOp, divideOp, moduloOp, var, classVar, instanceVarAccess, arrayElem,
  litChar, litDouble, litInt, litString, valueOf, arg, argsList, objAccess,
  objMethodCall, funcAppMixedArgs, newObjMixedArgs, lambda, func, get, set,
  listAccess, getFunc, setFunc, objDecNew, print, closeFile, ifCond, construct,
  param, method, getMethod, setMethod, function, buildClass, implementingClass,
  commentedClass, modFromData, fileDoc, fileFromData, defaultOptSpace, local,
  smartAdd, varDecInit)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (docFuncRepr)
import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP
import qualified Drasil.Shared.LanguageRenderer.CLike as C (float, double, char,
  listType, void, notOp, andOp, orOp, self, litTrue, litFalse, litFloat,
  inlineIf, libFuncAppMixedArgs, libNewObjMixedArgs, listSize, statement,
  extObjDecNew, for, while, multiAssignError, multiReturnError, multiTypeError,
  setType)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (ifExists,
  runStrategy, listSlice, stringListVals, stringListLists, forRange,
  notifyObservers)
import qualified Drasil.GOOL.LanguageRenderer.CommonGOOL as CG (classMethodCall,
  listAppend, listAdd, innerType)
import Drasil.Shared.AST (VarData, Terminator(..), VisibilityTag(..), qualName,
  FileType(..), fileD, FuncData(..), fd, ModData(..), md, updateMod,
  MethodData(..), mthd, updateMthd, ParamData(..), pd, ProgData(..), progD,
  TypeData(..), td, ValData(..), vd, VarData(..), vard, ScopeData, BinderD(..),
  bindFormD, FileData)
import Drasil.Shared.CodeAnalysis (Exception(..), ExceptionType(..), exception,
  stdExc)
import Drasil.Shared.Helpers (emptyIfNull, toState, onStateValue, on2StateValues,
  on3StateValues, onStateList, on2StateWrapped, emptyIfEmpty)
import Drasil.Shared.State (CS, MS, VS, lensGStoFS, lensMStoFS, lensMStoVS,
  lensVStoFS, lensVStoMS, modifyReturn, modifyReturnList, revFiles,
  addProgNameToPaths, addLangImport, addLangImportVS, addExceptionImports,
  getModuleName, setFileType, getClassName, setCurrMain, setOutputsDeclared,
  isOutputsDeclared, getExceptions, getMethodExcMap, addExceptions, useVarName,
  setVarScope)

import Prelude hiding (break,print,sin,cos,tan,floor,(<>))
import qualified Prelude as P ((<>))
import Control.Lens.Zoom (zoom)
import Control.Monad (join)
import Control.Monad.State (modify)
import Data.Composition ((.:), (.:.), (.::), (.:::))
import qualified Data.Map as Map (lookup)
import Data.List (nub, intercalate, sort)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), ($$), parens, empty,
  equals, vcat, lbrace, rbrace, braces, colon, quotes, brackets)

import qualified Drasil.Shared.LanguageRenderer.Common as CS

jExt :: String
jExt = "java"

newtype JavaProg = JP {javaProg :: ProgData}
newtype JavaFile = JF {javaFile :: FileData}
newtype JavaMod = JMod {javaMod  :: ModData}
newtype JavaClass = JCl {javaClass :: Doc}
newtype JavaStateVar = JSV {javaStateVar :: Doc}
newtype JavaMethod = JMthd {javaMethod :: MethodData}
newtype JavaAttachment = JAttch {javaAttachment :: Doc}
newtype JavaVisibility = JVis {javaVis :: Doc}
newtype JavaParam = JParam {javaParam :: ParamData}
newtype JavaBody = JBody {javaBody :: Doc}
newtype JavaBlock = JBlock {javaBlock :: Doc}
newtype JavaStatement = JStmt {javaStmt :: (Doc, Terminator)}
newtype JavaVar = JVar {javaVar :: VarData}
newtype JavaScope = JScp {javaScp :: ScopeData}
newtype JavaVal = JVal {javaVal :: ValData}
newtype JavaBinder = JBind {javaBind :: BinderD}
newtype JavaType = JType {javaType :: TypeData}

instance OOProg JavaProg JavaFile JavaMod JavaClass JavaStateVar JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaBlock JavaStatement JavaVar JavaScope JavaVal JavaBinder JavaType

instance ProgramSym JavaProg JavaFile where
  prog n st fs = modifyReturnList
    (zoom lensGStoFS <$> fs)
    (revFiles . addProgNameToPaths n)
    (JP . progD n st . fmap (R.package n endStatement . javaFile))

instance CommonRenderSym JavaMethod JavaVisibility JavaParam JavaBody JavaBlock JavaStatement JavaVar JavaScope JavaVal JavaBinder JavaType
instance OORenderSym JavaFile JavaMod JavaClass JavaStateVar JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaBlock JavaStatement JavaVar JavaScope JavaVal JavaBinder JavaType

instance FileSym JavaFile JavaMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc jExt m

  docMod = CP.doxMod jExt

instance RenderFile JavaFile JavaMod JavaStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    JF . R.commentedMod (javaFile fl) <$> cmt'

  fileFromData = G.fileFromData (\f -> JF . fileD f . javaMod)

instance ImportSym JavaStatement where
  langImport = jImport
  modImport = langImport

instance AttachmentSym JavaAttachment where
  classLevel = JAttch R.classLevel
  instanceLevel = JAttch R.instanceLevel

instance PermElim JavaAttachment where
  perm = javaAttachment
  binding = error $ CP.bindingError jName

instance BodySym JavaBody JavaBlock where
  body = onStateList (JBody . R.body . fmap javaBlock)

  addComments s = onStateValue (JBody . R.addComments s commentStart . javaBody)

instance RenderBody JavaBody where
  multiBody = fmap JBody . G.multiBody

instance BodyElim JavaBody where
  body = javaBody

instance BlockSym JavaBlock JavaStatement where
  block = fmap JBlock . G.block

instance RenderBlock JavaBlock where
  multiBlock = fmap JBlock . G.multiBlock

instance BlockElim JavaBlock where
  block = javaBlock

instance TypeSym JavaType where
  bool = jBoolType
  int = CP.int
  float = C.float
  double = C.double
  char = C.char
  string = CP.string'
  infile = jInfileType
  outfile = jOutfileType
  referenceType = id -- Ignore reference types in "high-level" langauges for now; later on think about using boxed/unboxed types
  listType = jListType
  setType = jSetType
  arrayType = CP.arrayType
  innerType = CG.innerType
  funcType = CS.funcType -- TODO [Brandon Bosman, 05/11/2026]: fix this to work with lambda types
  void = C.void

instance OOTypeSym JavaType where
  obj = G.obj

instance RenderType JavaType where
  multiType _ = error $ C.multiTypeError jName
  typeFromData t s d = toState $ JType $ td t s d

instance TypeElim JavaType where
  getCodeType = cType . javaType

instance TypeString JavaType where
  getTypeString = typeString . javaType

instance InternalTypeElim JavaType where
  type' = typeDoc . javaType

instance ScopeSym JavaScope where
  global = JScp CP.global
  mainFn = local
  local = JScp G.local

instance ScopeElim JavaScope where
  scopeData = id

instance VariableSym JavaVar JavaType where
  var         = G.var
  constant    = var
  extVar      = CS.extVar

instance OOVariableSym JavaVar JavaVal JavaType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess = classVarAccess
  instanceVarAccess = G.instanceVarAccess

instance SelfSym JavaVar where
  self = C.self

instance VariableElim JavaVar JavaType where
  variableName = varName . javaVar
  variableType = JType . varType . javaVar

instance InternalVarElim JavaVar where
  variableBind = varBind . javaVar
  variable = varDoc . javaVar

instance RenderVariable JavaVar JavaType where
  varFromData b n t' d =  do
    t <- t'
    toState $ (JVar .: vard b n) (javaType t) d

instance ValueSym JavaVal JavaType where
  valueType = JType . valType . javaVal

instance Argument JavaVal where
  pointerArg = id

instance Literal JavaVal JavaType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = C.litFloat
  litInt = G.litInt
  litString = G.litString
  litArray = jLitArray
  litSet = CP.litSet (text jSetOf <>) parens

  litList t es = do
    zoom lensVStoMS $ modify (if null es then id else addLangImport $ utilImport
      jArrays)
    newObj (listType t) [jAsListFunc t es | not (null es)]

instance MathConstant JavaVal where
  pi = CP.pi

instance VariableValue JavaVar JavaVal where
  valueOf = G.valueOf

instance CommandLineArgs JavaVal where
  arg n = G.arg (litInt n) argsList
  argsList = G.argsList args
  argExists i = listSize argsList ?> litInt (fromIntegral i)

instance NumericExpression JavaVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExprNumDbl $ jUnaryMath R.sqrt
  (#|) = unExpr $ jUnaryMath R.abs
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) = binExpr G.divideOp
  (#%) = binExpr G.moduloOp
  (#^) = binExprNumDbl' $ powerPrec $ mathFunc R.pow

  log = unExprNumDbl $ jUnaryMath R.log10
  ln = unExprNumDbl $ jUnaryMath R.log
  exp = unExprNumDbl $ jUnaryMath R.exp
  sin = unExprNumDbl $ jUnaryMath R.sin
  cos = unExprNumDbl $ jUnaryMath R.cos
  tan = unExprNumDbl $ jUnaryMath R.tan
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExprNumDbl $ jUnaryMath R.asin
  arccos = unExprNumDbl $ jUnaryMath R.acos
  arctan = unExprNumDbl $ jUnaryMath R.atan
  floor = unExpr $ jUnaryMath R.floor
  ceil = unExpr $ jUnaryMath R.ceil

instance BooleanExpression JavaVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison JavaVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = jEquality
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression JavaVar JavaVal JavaBinder JavaType where
  inlineIf = C.inlineIf

  -- Exceptions from function/method calls should already be in the exception
  -- map from the CodeInfo pass, but it's possible that one of the higher-level
  -- functions implicitly calls these functions in the Java renderer, so we
  -- also check here to add the exceptions from the called function to the map
  funcAppMixedArgs n t vs ns = do
    addCallExcsCurrMod n
    G.funcAppMixedArgs n t vs ns
  extFuncAppMixedArgs l n t vs ns = do
    mem <- getMethodExcMap
    modify (maybe id addExceptions (Map.lookup (qualName l n) mem))
    CS.extFuncAppMixedArgs l n t vs ns
  libFuncAppMixedArgs = C.libFuncAppMixedArgs

  lambda = G.lambda jLambda

  notNull = CP.notNull nullLabel

instance OOValueExpression JavaVar JavaVal JavaType where
  newObjMixedArgs ot vs ns = addConstructorCallExcsCurrMod ot (\t ->
    G.newObjMixedArgs (new P.<> " ") t vs ns)
  extNewObjMixedArgs l ot vs ns = do
    t <- ot
    mem <- getMethodExcMap
    let tp = getTypeString t
    modify (maybe id addExceptions (Map.lookup (qualName l tp) mem))
    newObjMixedArgs (toState t) vs ns
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue JavaVar JavaVal JavaType where
  inputFunc = modify (addLangImportVS $ utilImport jScanner) >> mkStateVal
    (obj jScanner) (parens $ new' <+> jScanner' <> parens (jSystem jStdIn))
  printFunc = mkStateVal void (jSystem (jStdOut `access` printLabel))
  printLnFunc = mkStateVal void (jSystem (jStdOut `access` jPrintLn))
  printFileFunc = on2StateWrapped (\v -> mkVal v . R.printFile printLabel .
    RC.value) void
  printFileLnFunc = on2StateWrapped (\v -> mkVal v . R.printFile jPrintLn .
    RC.value) void

  cast = jCast

  call = CP.call' jName

  valFromData p i t' d = do
    t <- t'
    toState $ (JVal .: vd p i) (javaType t) d

instance ValueElim JavaVal where
  valuePrec = valPrec . javaVal
  valueInt = valInt . javaVal
  value = val . javaVal

instance InternalValueExp JavaVar JavaVal JavaType where
  objMethodCallMixedArgs' f t o ps ns = do
    ob <- o
    mem <- getMethodExcMap
    let tp = getTypeString (valueType ob)
    modify (maybe id addExceptions (Map.lookup (qualName tp f) mem))
    G.objMethodCall f t o ps ns
  classMethodCallMixedArgs' f t c ps ns = do
    cls <- c
    mem <- getMethodExcMap
    let tp = getTypeString cls
    modify (maybe id addExceptions (Map.lookup (qualName tp f) mem))
    CG.classMethodCall f t c ps ns

instance OOFunctionSym JavaVal JavaType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure f)

instance GetSet JavaVar JavaVal where
  get = G.get
  set = G.set

instance IndexTranslator JavaVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference JavaVal where
  makeRef = id
  maybeDeref = id

instance Array JavaVar JavaVal where
  arrayElem = G.arrayElem
  arrayLength arr = valueOf $ instanceVarAccess arr (var "length" int)
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in objMethodCall arrTp arr "clone" []

instance List JavaVal where
  listSize = C.listSize "size"
  listAccess = G.listAccess
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf = CP.indexOf jIndex

instance ListStatement JavaStatement JavaVal where
  listAdd = CG.listAdd jListAdd
  listAppend = CG.listAppend jListAdd
  listSet list idx vl = valStmt $ objMethodCall void list jListSet [idx, vl]

instance Set JavaVal where
  contains = CP.contains jContains
  setAdd = CP.setMethodCall jListAdd
  setRemove = CP.setMethodCall jListRemove
  setUnion = CP.setMethodCall jListUnion

instance InternalList JavaBlock JavaVar JavaVal where
  listSlice' = M.listSlice

instance InternalGetSet JavaVar JavaVal JavaType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc JavaVal JavaType where
  listAccessFunc = CP.listAccessFunc' jListAccess

instance BinderSym JavaBinder JavaType where
  binder nm tp = (JBind . bindFormD nm) <$> fmap javaType tp

instance BinderElim JavaBinder JavaType where
  binderName = bindName . javaBind
  binderType = JType . bindType . javaBind

instance InternalBinderElim JavaBinder where
  binderElim = text . bindName . javaBind

instance RenderFunction JavaType where
  funcFromData d = onStateValue ((`fd` d) . javaType)

instance FunctionElim JavaType where
  functionType = JType . fType

instance InternalAssignStmt JavaStatement JavaVar JavaVal where
  multiAssign _ _ = error $ C.multiAssignError jName

instance InternalIOStmt JavaStatement JavaVal where
  printSt _ _ va' vb' = do
    va <- zoom lensMStoVS va'
    vb <- zoom lensMStoVS vb'
    stmtFromData (R.print va vb) Semi

instance InternalControlStmt JavaStatement JavaVal where
  multiReturn _ = error $ C.multiReturnError jName

instance RenderStatement JavaStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s) Empty

instance StatementElim JavaStatement where
  statement = C.statement
  preStatement = fst . javaStmt

instance StatementTerm JavaStatement where
  statementTerm = snd . javaStmt

instance EmptyStatement JavaStatement where
  emptyStmt = stmtFromData empty Empty

instance MultiStatement JavaStatement where
  multi = onStateList (JStmt . R.multiStmt . fmap javaStmt)

instance ValueStatement JavaStatement JavaVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v) Semi

instance AssignStatement JavaStatement JavaVar JavaVal where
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

instance DeclStatement JavaBody JavaStatement JavaVar JavaScope JavaVal where
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    G.varDecInit (javaScp) v scp
    stmtFromData
      ( (javaAttachment $ attachmentTag (variableBind v)) <+>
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
    nVal <- zoom lensMStoVS ((litInt @JavaVal) n)
    let assignDoc = renderListDec vr nVal
    stmtFromData (preStatement vDec <> assignDoc) Semi
  listDecDef = CP.listDecDef
  arrayDec n _ vr' scp = do
    sz <- zoom lensMStoVS (litInt n :: VS (JavaVal))
    vr <- zoom lensMStoVS vr'
    G.varDecInit (javaScp) vr scp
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
    stmtFromData (preStatement vDec <+> equals <+> braces (valueList vals)) Semi
  constDecDef = jConstDecDef
  funcDecDef = jFuncDecDef

instance OODeclStatement JavaStatement JavaVar JavaScope JavaVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole JavaStatement JavaVal where
  print      = jOut False Nothing printFunc
  printLn    = jOut True  Nothing printLnFunc
  printStr   = jOut False Nothing printFunc   . litString
  printStrLn = jOut True  Nothing printLnFunc . litString

instance ReadConsole JavaStatement JavaVar where
  getInput v = v &= jInput v inputFunc
  discardInput = jDiscardInput inputFunc

instance FileHandling JavaStatement JavaVar JavaVal where
  openFileR = CP.openFileR jOpenFileR
  openFileW = CP.openFileW jOpenFileWorA
  openFileA = CP.openFileA jOpenFileWorA
  closeFile = G.closeFile jClose

instance PrintFile JavaStatement JavaVal where
  printFile f      = jOut False (Just f) (printFileFunc f)
  printFileLn f    = jOut True  (Just f) (printFileLnFunc f)
  printFileStr f   = jOut False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = jOut True  (Just f) (printFileLnFunc f) . litString

instance ReadFile JavaStatement JavaVar JavaVal where
  getFileInput f v = v &= jInput v f
  discardFileInput = jDiscardInput
  getFileInputLine f v = v &= f $. jNextLineFunc
  discardFileLine = CP.discardFileLine jNextLine
  getFileInputAll f v = while (f $. jHasNextLineFunc)
    (oneLiner $ listAppend (valueOf v) (f $. jNextLineFunc))

instance StringStatement JavaStatement JavaVar JavaVal where
  stringSplit d vnew s = do
    modify (addLangImport $ utilImport jArrays)
    ss <- zoom lensMStoVS $
      jStringSplit vnew (jAsListFunc string [s $. jSplitFunc d])
    stmtFromData ss Semi

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement JavaStatement JavaVar JavaVal where
  inOutCall = jInOutCall funcApp
  extInOutCall m = jInOutCall (extFuncApp m)

instance OOFuncAppStatement JavaStatement JavaVar JavaVal where
  selfInOutCall = jInOutCall selfMethodCall

instance CommentStatement JavaStatement where
  comment c = stmtFromData (R.comment c commentStart) Empty

instance ControlStatement JavaBody JavaStatement JavaVar JavaVal where
  break = stmtFromData R.break Semi
  continue = stmtFromData R.continue Semi

  returnStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (R.return' [v]) Semi

  throw msg' = do
    msg <- zoom lensMStoVS (litString msg')
    stmtFromData (jThrowDoc msg) Semi

  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    stmtFromData
      (G.ifCond parens bodyStart G.defaultOptSpace elseIfLabel bodyEnd empty condPair' elseSec)
      Empty
  switch val' cases' dflt' = do
    brk <- break @JavaBody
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
        forLabel colon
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
    stmtFromData (jTryCatch try catch) Empty

  assert condition errorMessage = do
    cond <- zoom lensMStoVS condition
    errMsg <- zoom lensMStoVS errorMessage
    stmtFromData (jAssert cond errMsg) Semi

instance ObserverPattern JavaStatement JavaType where
  notifyObservers = M.notifyObservers

instance StrategyPattern JavaBody JavaBlock JavaVar JavaVal where
  runStrategy = fmap JBlock .:: M.runStrategy

instance VisibilitySym JavaVisibility where
  private = JVis R.private
  public = JVis R.public

instance RenderVisibility JavaVisibility where
  visibilityFromData _ = JVis

instance VisibilityElim JavaVisibility where
  visibility = javaVis

instance MethodTypeSym JavaType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym JavaType where
  construct = G.construct

instance ParameterSym JavaParam JavaVar where
  param = G.param R.param
  pointerParam = param

instance RenderParam JavaParam JavaVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ (JParam .: pd) (javaVar v) d

instance ParamElim JavaParam JavaType where
  parameterName = variableName . JVar . paramVar . javaParam
  parameterType = variableType . JVar . paramVar . javaParam
  parameter = paramDoc . javaParam

instance MethodSym JavaMethod JavaVisibility JavaParam JavaBody JavaVar JavaType where
  docMain = CP.docMain
  function = G.function
  mainFunction = CP.mainFunction string mainFunc
  docFunc = CP.doxFunc

  inOutFunc n s = jInOut (function n s)
  docInOutFunc n s = jDocInOut (inOutFunc n s)

instance OOMethodSym JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaVar JavaVal JavaType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor ps is b = getClassName >>= (\n -> CP.constructor n ps is b)

  inOutMethod n s p = jInOut (method n s p)
  docInOutMethod n s p = jDocInOut (inOutMethod n s p)

instance RenderMethod JavaMethod JavaStatement where
  commentedFunc cmt' m' = do
    m <- m'
    cmt <- cmt'
    pure $ JMthd $ updateMthd (javaMethod m) (R.commentedItem (statement cmt))

  mthdFromData _ d = pure $ JMthd $ mthd "" d

instance OORenderMethod JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaType where
  intMethod m n s p t ps b = do
    tp <- t
    pms <- sequence ps
    bd <- b
    mem <- zoom lensMStoVS getMethodExcMap
    es <- getExceptions
    mn <- zoom lensMStoFS getModuleName
    let excs = toConcreteExc <$> maybe es (nub . (++ es))
          (Map.lookup (qualName mn n) mem)
    modify ((if m then setCurrMain else id) . addExceptionImports excs)
    pure $ JMthd $ mthd n $ jMethod n (exc <$> excs) s p tp pms bd
  intFunc = intMethod
  destructor _ = error $ CP.destructorError jName

instance MethodElim JavaMethod where
  method = mthdDoc . javaMethod

instance StateVarSym JavaStateVar JavaAttachment JavaVisibility JavaVar JavaVal where
  stateVar = fmap JSV .:. CP.stateVar
  stateVarDef = fmap JSV .:: CP.stateVarDef
  constVar = fmap JSV .:. CP.constVar (RC.perm (classLevel :: JavaAttachment))

instance StateVarElim JavaStateVar where
  stateVar = javaStateVar

instance ClassSym JavaClass JavaStateVar JavaMethod where
  buildClass = G.buildClass jInheritFunc
  extraClass = jExtraClass
  implementingClass = G.implementingClass jImplementsFunc

  docClass = CP.doxClass

instance RenderClass JavaClass JavaStateVar JavaMethod JavaVisibility JavaStatement where
  intClass = fmap JCl .::: CP.intClass R.class'
  commentedClass = fmap JCl .: G.commentedClass

instance ClassElim JavaClass where
  class' = javaClass

instance ModuleSym JavaMod JavaClass JavaMethod where
  buildModule n = CP.buildModule' n langImport

instance RenderMod JavaMod where
  modFromData n = G.modFromData n (JMod . md n)
  updateModuleDoc f = (JMod . updateMod f . javaMod)

instance ModuleElim JavaMod where
  module' = modDoc . javaMod

instance BlockCommentSym JavaStatement where
  blockComment lns = JStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = onStateValue (\lns -> JStmt (R.docCmt lns docCmtStart
    blockCmtEnd, Empty))

toConcreteExc :: ExceptionType -> Exception
toConcreteExc Standard = stdExc exceptionObj
toConcreteExc FileNotFound = exception (javaImport io) jFNFExc
toConcreteExc IO = exception (javaImport io) jIOExc

jName, jVersion :: String
jName = "Java"
jVersion = "14"

stmtFromData :: Doc -> Terminator -> MS (JavaStatement)
stmtFromData d t = toState $ JStmt (d, t)

jImport :: Label -> JavaStatement
jImport n = JStmt (importLabel <+> text n, Semi)

jBoolType :: (RenderType typ) => VS typ
jBoolType = typeFromData Boolean jBool (text jBool)

jInfileType :: (RenderType typ) => VS typ
jInfileType = do
  tpf <- typeFromData InFile jScanner jScanner'
  modifyReturn (addLangImportVS $ utilImport jScanner) tpf

jOutfileType :: (RenderType typ) => VS typ
jOutfileType = do
  tpf <- typeFromData OutFile jPrintWriter (text jPrintWriter)
  modifyReturn (addLangImportVS $ ioImport jPrintWriter) tpf

jExtends, jImplements, jFinal, jScanner', jLambdaSep :: Doc
jExtends = text "extends"
jImplements = text "implements"
jFinal = text "final"
jScanner' = text jScanner
jLambdaSep = text "->"

arrayList, jBool, jBool', jInteger, jObject, jScanner, jContains, jPrintWriter,
  jFile, jFileWriter, jIOExc, jFNFExc, jArrays, jSet, jAsList, jSetOf, jStdIn,
  jStdOut, jPrintLn, jEquals, jParseInt, jParseDbl, jParseFloat, jIndex,
  jListAdd, jListRemove, jListUnion, jListAccess, jListSet, jClose, jNext,
  jNextLine, jNextBool, jHasNextLine, jCharAt, jSplit, io, util :: String
arrayList = "ArrayList"
jBool = "boolean"
jBool' = "Boolean"
jInteger = "Integer"
jObject = "Object"
jScanner = "Scanner"
jContains = "contains"
jPrintWriter = "PrintWriter"
jFile = "File"
jFileWriter = "FileWriter"
jIOExc = "IOException"
jFNFExc = "FileNotFoundException"
jArrays = "Arrays"
jSet = "Set"
jAsList = jArrays `access` "asList"
jSetOf = jSet `access` "of"
jStdIn = "in"
jStdOut = "out"
jPrintLn = "println"
jEquals = "equals"
jParseInt = jInteger `access` "parseInt"
jParseDbl = CP.doubleRender `access` "parseDouble"
jParseFloat = CP.floatRender `access` "parseFloat"
jIndex = "indexOf"
jListAdd = "add"
jListRemove = "remove"
jListUnion = "addAll"
jListAccess = "get"
jListSet = "set"
jClose = "close"
jNext = "next"
jNextLine = "nextLine"
jNextBool = "nextBoolean"
jHasNextLine = "hasNextLine"
jCharAt = "charAt"
jSplit = "split"
io = "io"
util = "util"

javaImport, ioImport, utilImport :: String -> String
javaImport = access "java"
ioImport = javaImport . access io
utilImport = javaImport . access util

jSystem :: String -> Doc
jSystem = text . access "System"

jUnaryMath :: String -> VSOp
jUnaryMath = unOpPrec . mathFunc

jListType
  ::
    ( TypeElim typ
    , TypeString typ
    , RenderType  typ
    , InternalTypeElim typ
    )
  => VS typ -> VS typ
jListType t = do
  modify (addLangImportVS $ utilImport arrayList)
  t >>= (jListType' . getCodeType)
  where jListType' Integer = typeFromData (List Integer)
          lstInt (text lstInt)
        jListType' Float = C.listType arrayList CP.float
        jListType' Double = C.listType arrayList CP.double
        jListType' Boolean = typeFromData (List Boolean) lstBool (text lstBool)
        jListType' _ = C.listType arrayList t
        lstInt = arrayList `containing` jInteger
        lstBool = arrayList `containing` jBool'

jSetType
  :: (TypeElim typ, TypeString typ, RenderType typ, InternalTypeElim typ)
  => VS typ -> VS typ
jSetType t = do
  modify (addLangImportVS $ utilImport "Set")
  t >>= (jSetType' . getCodeType)
  where jSetType' Integer = typeFromData (Set Integer)
          stInt (text stInt)
        jSetType' Float = C.setType "Set" CP.float
        jSetType' Double = C.setType "Set" CP.double
        jSetType' Boolean = typeFromData (Set Boolean) stBool (text stBool)
        jSetType' _ = C.setType "Set" t
        stInt = "Set" `containing` jInteger
        stBool = "Set" `containing` jBool'

jArrayType :: VS (JavaType)
jArrayType = arrayType (obj jObject)

jLitArray
  :: VS (JavaType) -> [VS (JavaVal)] -> VS (JavaVal)
jLitArray t' es' = do
  es <- sequence es'
  lt <- arrayType t'
  mkVal lt (new' <+> type' lt
    <+> braces (valueList es))

jFileType :: (OOTypeSym typ) => VS typ
jFileType = do
  tpf <- obj jFile
  modifyReturn (addLangImportVS $ ioImport jFile) tpf

jFileWriterType :: (OOTypeSym typ) => VS typ
jFileWriterType = do
  tpf <- obj jFileWriter
  modifyReturn (addLangImportVS $ ioImport jFileWriter) tpf

jAsListFunc
  :: VS (JavaType) -> [VS (JavaVal)] -> VS (JavaVal)
jAsListFunc t = funcApp jAsList (listType t)

jEqualsFunc :: VS (JavaVal) -> VS (FuncData)
jEqualsFunc v = func jEquals bool [v]

jParseIntFunc :: VS (JavaVal) -> VS (JavaVal)
jParseIntFunc v = funcApp jParseInt int [v]

jParseDblFunc :: VS (JavaVal) -> VS (JavaVal)
jParseDblFunc v = funcApp jParseDbl double [v]

jParseFloatFunc :: VS (JavaVal) -> VS (JavaVal)
jParseFloatFunc v = funcApp jParseFloat float [v]

jNextFunc :: VS (FuncData)
jNextFunc = func jNext (string @JavaType) []

jNextLineFunc :: VS (FuncData)
jNextLineFunc = func jNextLine (string @JavaType) []

jNextBoolFunc :: VS (FuncData)
jNextBoolFunc = func jNextBool (bool @JavaType) []

jHasNextLineFunc :: VS (FuncData)
jHasNextLineFunc = func jHasNextLine (bool @JavaType) []

jCharAtFunc :: VS (FuncData)
jCharAtFunc = func jCharAt (char @JavaType) [litInt 0]

jSplitFunc :: Char -> VS FuncData
jSplitFunc d = func jSplit (listType (string @JavaType)) [litString [d]]

jEquality :: VS (JavaVal) -> VS (JavaVal) -> VS (JavaVal)
jEquality v1 v2 = v2 >>= jEquality' . getCodeType . valueType
  where jEquality' String = objAccess v1 (jEqualsFunc v2)
        jEquality' _ = typeBinExpr G.equalOp bool v1 v2

jLambda :: [JavaBinder] -> JavaVal -> Doc
jLambda = error "Lambdas not supported in Java (yet). See #4956 for updates." -- \ps ex -> parens (binderList ps) <+> jLambdaSep <+> RC.value ex

jCast :: VS (JavaType) -> VS (JavaVal) -> VS (JavaVal)
jCast = join .: on2StateValues
  (\t v -> jCast' (getCodeType t) (getCodeType $ valueType v) t v)
  where jCast' Double String _ v = jParseDblFunc (toState v)
        jCast' Float String _ v = jParseFloatFunc (toState v)
        jCast' _ _ t v = mkStateVal (toState t) (R.castObj (R.cast (type' t))
          (RC.value v))

jConstDecDef
  :: VS (JavaVar)
  -> JavaScope
  -> VS (JavaVal)
  -> MS (JavaStatement)
jConstDecDef v' scp def' = do
  v <- zoom lensMStoVS v'
  def <- zoom lensMStoVS def'
  modify $ useVarName $ variableName v
  modify $ setVarScope (variableName v) (javaScp $ scopeData scp)
  stmtFromData
    ( jFinal <+> type' (variableType v) <+> RC.variable v <+> equals <+>
      RC.value def
    )
    Semi

jFuncDecDef
  :: VS (JavaVar)
  -> JavaScope
  -> [VS (JavaVar)]
  -> MS (JavaBody)
  -> MS (JavaStatement)
jFuncDecDef v scp ps bod = do
  vr <- zoom lensMStoVS v
  modify $ useVarName $ variableName vr
  modify $ setVarScope (variableName vr) (javaScp $ scopeData scp)
  pms <- mapM (zoom lensMStoVS) ps
  b <- bod
  stmtFromData
    ( type' (variableType vr) <+> RC.variable vr <+> equals <+>
      parens (variableList pms) <+> jLambdaSep <+>
      bodyStart $$
      indent (RC.body b) $$
      bodyEnd
    ) Semi

jThrowDoc :: JavaVal -> Doc
jThrowDoc errMsg = throwLabel <+> new' <+> exceptionObj' <>
  parens (RC.value errMsg)

jTryCatch :: (BodyElim bod) => bod -> bod -> Doc
jTryCatch tb cb = vcat [
  tryLabel <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+> parens (exceptionObj' <+> text "exc") <+>
    lbrace,
  indent $ RC.body cb,
  rbrace]

jAssert :: (ValueElim val) => val -> val -> Doc
jAssert condition errorMessage = vcat [
  text "assert" <+> RC.value condition <+> colon <+> RC.value errorMessage
  ]

jOut
  ::
    ( BodySym bod block
    , BlockSym block stmt
    , TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , Comparison val
    , NumericExpression val
    , ValueExpression var val binder typ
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
jOut newLn f printFn v = zoom lensMStoVS v >>= jOut' . getCodeType . valueType
  where jOut' (List (Object _)) = G.print newLn f printFn v
        jOut' (List _) = printSt newLn f printFn v
        jOut' (Array _) = do
          zoom lensMStoVS $ modify (addLangImportVS $ utilImport jArrays)
          printSt newLn f printFn (extFuncApp jArrays "toString" string [v])
        jOut' _ = G.print newLn f printFn v

jDiscardInput :: VS (JavaVal) -> MS (JavaStatement)
jDiscardInput inFn = valStmt $ inFn $. jNextFunc

jInput :: VS (JavaVar) -> VS (JavaVal) -> VS (JavaVal)
jInput vr inFn = do
  v <- vr
  let jInput' Integer = jParseIntFunc $ inFn $. jNextLineFunc
      jInput' Float = jParseFloatFunc $ inFn $. jNextLineFunc
      jInput' Double = jParseDblFunc $ inFn $. jNextLineFunc
      jInput' Boolean = inFn $. jNextBoolFunc
      jInput' String = inFn $. jNextLineFunc
      jInput' Char = (inFn $. jNextFunc) $. jCharAtFunc
      jInput' _ = error "Attempt to read value of unreadable type"
  jInput' (getCodeType $ variableType v)

jOpenFileR
  :: (OOTypeSym typ, OOValueExpression var val typ)
  => VS val -> VS typ -> VS val
jOpenFileR n t = newObj t [newObj jFileType [n]]

jOpenFileWorA
  :: (OOTypeSym typ, OOValueExpression var val typ)
  => VS val -> VS typ -> VS val -> VS val
jOpenFileWorA n t wa = newObj t
  [newObj jFileWriterType [newObj jFileType [n], wa]]

jStringSplit :: VS (JavaVar) -> VS (JavaVal) -> VS Doc
jStringSplit = on2StateValues (\vnew s -> RC.variable vnew <+> equals <+>
  new' <+> type' (variableType vnew) <> parens (RC.value s))

jMethod
  :: Label
  -> [String]
  -> JavaVisibility
  -> JavaAttachment
  -> JavaType
  -> [JavaParam]
  -> JavaBody
  -> Doc
jMethod n es s p t ps b = vcat
  [ RC.visibility s <+> RC.perm p <+> type' t <+> text n <>
    parens (parameterList ps) <+>
    emptyIfNull es
      (throwsLabel <+> text (intercalate listSep (sort es))) <+>
    lbrace
  , indent $ RC.body b
  , rbrace
  ]

outputs :: VS (JavaVar)
outputs = var "outputs" jArrayType

jAssignFromArray
  :: Integer -> [VS (JavaVar)] -> [MS (JavaStatement)]
jAssignFromArray _ [] = []
jAssignFromArray c (v:vs) = (v &= cast (onStateValue variableType v)
  (valueOf $ arrayElem (valueOf outputs) (litInt c))) : jAssignFromArray (c+1) vs

jInOutCall
  :: (Label -> VS (JavaType) -> [VS (JavaVal)] -> VS (JavaVal))
  -> Label
  -> [VS (JavaVal)]
  -> [VS (JavaVar)]
  -> [VS (JavaVar)]
  -> MS (JavaStatement)
jInOutCall f n ins [] [] = valStmt $ f n void ins
jInOutCall f n ins [out] [] = assign out $ f n (onStateValue variableType out)
  ins
jInOutCall f n ins [] [out] = assign out $ f n (onStateValue variableType out)
  (valueOf out : ins)
jInOutCall f n ins outs both = fCall rets
  where rets = both P.<> outs
        fCall [x] = assign x $ f n (onStateValue variableType x)
          (fmap valueOf both P.<> ins)
        fCall xs = isOutputsDeclared >>= (\odec -> modify setOutputsDeclared >>
          multi ((if odec then assign else (`varDecDef` local)) outputs
          (f n jArrayType (fmap valueOf both P.<> ins)) : jAssignFromArray 0 xs))

jInOut
  :: (VS (JavaType) -> [MS (JavaParam)] -> MS (JavaBody) -> MS (mthd))
  -> [VS (JavaVar)]
  -> [VS (JavaVar)]
  -> [VS (JavaVar)]
  -> MS (JavaBody)
  -> MS (mthd)
jInOut f ins [] [] b = f void (param <$> ins) b
jInOut f ins [v] [] b = f (onStateValue variableType v) (param <$> ins)
  (on3StateValues
    (JBody .:. surroundBody)
    (javaStmt <$> varDec v local)
    (fmap javaBody b)
    (fmap javaStmt $ returnStmt $ valueOf v)
  )
jInOut f ins [] [v] b = f
  (onStateValue variableType v)
  (param <$> v : ins)
  (on2StateValues
    (JBody .: appendToBody)
    (fmap javaBody b)
    (fmap javaStmt $ returnStmt $ valueOf v)
  )
jInOut f ins outs both b = f
  (returnTp rets)
  (param <$> both P.<> ins)
  (on3StateValues
    (JBody .:. surroundBody)
    decls
    ((fmap $ javaBody) b)
    (javaStmt <$> returnSt rets)
  )
  where returnTp [x] = onStateValue variableType x
        returnTp _ = jArrayType
        returnSt [x] = returnStmt $ valueOf x
        returnSt _ = multi (arrayDec (toInteger $ length rets) undefined outputs local
          : assignArray 0 (valueOf <$> rets)
          P.<> [returnStmt (valueOf outputs)])
        assignArray
          :: Integer
          -> [VS (JavaVal)]
          -> [MS (JavaStatement)]
        assignArray _ [] = []
        assignArray c (v:vs) =
          (arrayElem (valueOf outputs) (litInt c) &= v)
          : assignArray (c+1) vs
        decls = fmap javaStmt $ multi $ (`varDec` local) <$> outs
        rets = both P.<> outs

jDocInOut
  :: (BlockCommentSym stmt, RenderMethod mthd stmt)
  => ([VS JavaVar] -> [VS JavaVar] -> [VS JavaVar] -> MS JavaBody -> MS mthd)
  -> String
  -> [(String, VS JavaVar)]
  -> [(String, VS JavaVar)]
  -> [(String, VS JavaVar)]
  -> MS JavaBody
  -> MS mthd
jDocInOut f desc is [] [] b = docFuncRepr functionDox desc (fst <$> is) []
  (f (snd <$> is) [] [] b)
jDocInOut f desc is [o] [] b = docFuncRepr functionDox desc (fst <$> is)
  [fst o] (f (snd <$> is) [snd o] [] b)
jDocInOut f desc is [] [both] b = docFuncRepr functionDox desc (fst <$> (both :
  is)) [fst both] (f (snd <$> is) [] [snd both] b)
jDocInOut f desc is os bs b = docFuncRepr  functionDox desc (fst <$> bs P.<> is)
  rets (f (snd <$> is) (snd <$> os) (snd <$> bs) b)
  where rets = "array containing the following values:" : fmap fst bs P.<>
          fmap fst os

jExtraClass
  :: (RenderClass cls stvr mthd vis stmt, RenderVisibility vis)
  => Label
  -> Maybe Label
  -> [CSStateVar stvr]
  -> [MS mthd]
  -> [MS mthd]
  -> CS cls
jExtraClass n = intClass n (visibilityFromData Priv empty) . jInheritFunc

jInheritFunc :: Maybe Label -> ParentSpec
jInheritFunc n = maybe empty ((jExtends <+>) . text) n

jImplementsFunc :: [Label] -> ParentSpec
jImplementsFunc is = jImplements <+> text (intercalate listSep is)

addCallExcsCurrMod :: String -> VS ()
addCallExcsCurrMod n = do
  cm <- zoom lensVStoFS getModuleName
  mem <- getMethodExcMap
  modify (maybe id addExceptions (Map.lookup (qualName cm n) mem))

addConstructorCallExcsCurrMod
  :: (TypeString typ)
  => VS typ -> (VS typ -> VS JavaVal) -> VS JavaVal
addConstructorCallExcsCurrMod ot f = do
  t <- ot
  cm <- zoom lensVStoFS getModuleName
  mem <- getMethodExcMap
  let tp = getTypeString t
  modify (maybe id addExceptions (Map.lookup (qualName cm tp) mem))
  f (pure t)

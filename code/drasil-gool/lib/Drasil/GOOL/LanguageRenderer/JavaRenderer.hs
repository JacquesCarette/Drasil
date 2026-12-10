-- | The logic to render Java code is contained in this module
module Drasil.GOOL.LanguageRenderer.JavaRenderer (
  -- * Java Code Configuration -- defines syntax of all Java code
  JavaCode(..), javaProg, jName, jVersion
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
  stdExc, HasException(..))
import Drasil.Shared.Helpers (emptyIfNull, toCode, toState, onCodeValue,
  onStateValue, on2CodeValues, on2StateValues, on3CodeValues, on3StateValues,
  onCodeList, onStateList, on2StateWrapped, emptyIfEmpty)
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

newtype JavaCode a = JC {unJC :: a}

instance Functor JavaCode where
  fmap f (JC x) = JC (f x)

instance Applicative JavaCode where
  pure = JC
  (JC f) <*> (JC x) = JC (f x)

instance Monad JavaCode where
  JC x >>= f = f x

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

instance OOProg JavaCode JavaProg JavaFile JavaMod JavaClass JavaStateVar JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaBlock JavaStatement JavaVar JavaScope JavaVal JavaBinder JavaType

instance ProgramSym JavaCode JavaProg JavaFile where
  prog n st fs = modifyReturnList
    (zoom lensGStoFS <$> fs)
    (revFiles . addProgNameToPaths n)
    (onCodeList (JP . progD n st . fmap ((R.package n endStatement) . javaFile)))

instance CommonRenderSym JavaCode JavaMethod JavaVisibility JavaParam JavaBody JavaBlock JavaStatement JavaVar JavaScope JavaVal JavaBinder JavaType
instance OORenderSym JavaCode JavaFile JavaMod JavaClass JavaStateVar JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaBlock JavaStatement JavaVar JavaScope JavaVal JavaBinder JavaType

instance FileSym JavaCode JavaFile JavaMod where
  fileDoc m = do
    modify (setFileType Combined)
    G.fileDoc jExt m

  docMod = CP.doxMod jExt

instance RenderFile JavaCode JavaFile JavaMod JavaStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    pure . JF . R.commentedMod (javaFile $ unJC fl) <$> cmt'

  fileFromData = G.fileFromData (fmap . (\f -> JF . fileD f . javaMod))

instance ImportSym JavaCode JavaStatement where
  langImport = toCode . jImport
  modImport = langImport

instance AttachmentSym JavaCode JavaAttachment where
  classLevel = pure $ JAttch R.classLevel
  instanceLevel = pure $ JAttch R.instanceLevel

instance PermElim JavaCode JavaAttachment where
  perm = javaAttachment . unJC
  binding = error $ CP.bindingError jName

instance BodySym JavaCode JavaBody JavaBlock where
  body = onStateList (onCodeList (JBody . R.body . (fmap javaBlock)))

  addComments s = onStateValue (onCodeValue (JBody . R.addComments s commentStart . javaBody))

instance RenderBody JavaCode JavaBody where
  multiBody = (fmap $ fmap JBody) . G.multiBody

instance BodyElim JavaCode JavaBody where
  body = javaBody . unJC

instance BlockSym JavaCode JavaBlock JavaStatement where
  block = (fmap $ fmap $ fmap JBlock) G.block

instance RenderBlock JavaCode JavaBlock where
  multiBlock = (fmap $ fmap JBlock) . G.multiBlock

instance BlockElim JavaCode JavaBlock where
  block = javaBlock . unJC

instance TypeSym JavaCode JavaType where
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

instance OOTypeSym JavaCode JavaType where
  obj = G.obj

instance RenderType JavaCode JavaType where
  multiType _ = error $ C.multiTypeError jName
  typeFromData t s d = toState $ toCode $ JType $ td t s d

instance TypeElim JavaCode JavaType where
  getCodeType = cType . javaType . unJC

instance TypeString JavaCode JavaType where
  getTypeString = typeString . javaType . unJC

instance InternalTypeElim JavaCode JavaType where
  type' = typeDoc . javaType . unJC

instance ScopeSym JavaCode JavaScope where
  global = fmap JScp CP.global
  mainFn = local
  local = fmap JScp G.local

instance ScopeElim JavaCode JavaScope where
  scopeData = unJC

instance VariableSym JavaCode JavaVar JavaType where
  var         = G.var
  constant    = var
  extVar      = CS.extVar

instance OOVariableSym JavaCode JavaVar JavaVal JavaType where
  classVar = G.classVar
  classConst = classVar
  classVarAccess = CP.classVarAccess R.classVarAccess
  extClassVarAccess = classVarAccess
  instanceVarAccess = G.instanceVarAccess

instance SelfSym JavaCode JavaVar where
  self = C.self

instance VariableElim JavaCode JavaVar JavaType where
  variableName = varName . javaVar . unJC
  variableType = onCodeValue (JType . varType . javaVar)

instance InternalVarElim JavaCode JavaVar where
  variableBind = varBind . javaVar . unJC
  variable = varDoc . javaVar . unJC

instance RenderVariable JavaCode JavaVar JavaType where
  varFromData b n t' d =  do
    t <- t'
    toState $ on2CodeValues (JVar .: vard b n) (fmap javaType t) (toCode d)

instance ValueSym JavaCode JavaVal JavaType where
  valueType = onCodeValue (JType . valType . javaVal)

instance Argument JavaCode JavaVal where
  pointerArg = id

instance Literal JavaCode JavaVal JavaType where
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

instance MathConstant JavaCode JavaVal where
  pi = CP.pi

instance VariableValue JavaCode JavaVar JavaVal where
  valueOf = G.valueOf

instance CommandLineArgs JavaCode JavaVal where
  arg n = G.arg (litInt n) argsList
  argsList = G.argsList args
  argExists i = listSize argsList ?> litInt (fromIntegral i)

instance NumericExpression JavaCode JavaVal where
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

instance BooleanExpression JavaCode JavaVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison JavaCode JavaVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = jEquality
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression JavaCode JavaVar JavaVal JavaBinder JavaType where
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

instance OOValueExpression JavaCode JavaVar JavaVal JavaType where
  newObjMixedArgs ot vs ns = addConstructorCallExcsCurrMod ot (\t ->
    G.newObjMixedArgs (new P.<> " ") t vs ns)
  extNewObjMixedArgs l ot vs ns = do
    t <- ot
    mem <- getMethodExcMap
    let tp = getTypeString t
    modify (maybe id addExceptions (Map.lookup (qualName l tp) mem))
    newObjMixedArgs (toState t) vs ns
  libNewObjMixedArgs = C.libNewObjMixedArgs

instance RenderValue JavaCode JavaVar JavaVal JavaType where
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
    toState $ on2CodeValues (JVal .: vd p i) (fmap javaType t) (toCode d)

instance ValueElim JavaCode JavaVal where
  valuePrec = valPrec . javaVal . unJC
  valueInt = valInt . javaVal . unJC
  value = val . javaVal . unJC

instance InternalValueExp JavaCode JavaVar JavaVal JavaType where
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

instance OOFunctionSym JavaCode JavaVal JavaType where
  func = G.func
  objAccess vl f' = do
    f <- f'
    G.objAccess vl (pure $ unJC f)

instance GetSet JavaCode JavaVar JavaVal where
  get = G.get
  set = G.set

instance IndexTranslator JavaCode JavaVal where
  intToIndex = CP.intToIndex
  indexToInt = CP.indexToInt

instance Reference JavaCode JavaVal where
  makeRef = id
  maybeDeref = id

instance Array JavaCode JavaVar JavaVal where
  arrayElem = G.arrayElem
  arrayLength arr = valueOf $ instanceVarAccess arr (var "length" int)
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in objMethodCall arrTp arr "clone" []

instance List JavaCode JavaVal where
  listSize = C.listSize "size"
  listAccess = G.listAccess unJC
  listAccessFromEnd v n = listAccess v (listSize v #- G.smartAdd (litInt 1) n)
  indexOf = CP.indexOf jIndex

instance ListStatement JavaCode JavaStatement JavaVal where
  listAdd = CG.listAdd jListAdd
  listAppend = CG.listAppend jListAdd
  listSet list idx vl = valStmt $ objMethodCall void list jListSet [idx, vl]

instance Set JavaCode JavaVal where
  contains = CP.contains jContains
  setAdd = CP.setMethodCall jListAdd
  setRemove = CP.setMethodCall jListRemove
  setUnion = CP.setMethodCall jListUnion

instance InternalList JavaCode JavaBlock JavaVar JavaVal where
  listSlice' = M.listSlice

instance InternalGetSet JavaCode JavaVar JavaVal JavaType where
  getFunc = G.getFunc
  setFunc = G.setFunc

instance InternalListFunc JavaCode JavaVal JavaType where
  listAccessFunc = CP.listAccessFunc' jListAccess

instance BinderSym JavaCode JavaBinder JavaType where
  binder nm tp = onCodeValue (JBind . bindFormD nm) <$> ((fmap $ fmap javaType) tp)

instance BinderElim JavaCode JavaBinder JavaType where
  binderName = bindName . javaBind . unJC
  binderType = onCodeValue (JType . bindType . javaBind)

instance InternalBinderElim JavaCode JavaBinder where
  binderElim = text . bindName . javaBind . unJC

instance RenderFunction JavaCode JavaType where
  funcFromData d = onStateValue (onCodeValue ((`fd` d) . javaType))

instance FunctionElim JavaCode JavaType where
  functionType = onCodeValue (JType . fType)

instance InternalAssignStmt JavaCode JavaStatement JavaVar JavaVal where
  multiAssign _ _ = error $ C.multiAssignError jName

instance InternalIOStmt JavaCode JavaStatement JavaVal where
  printSt _ _ va' vb' = do
    va <- zoom lensMStoVS va'
    vb <- zoom lensMStoVS vb'
    stmtFromData (R.print va vb) Semi

instance InternalControlStmt JavaCode JavaStatement JavaVal where
  multiReturn _ = error $ C.multiReturnError jName

instance RenderStatement JavaCode JavaStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s) Empty

instance StatementElim JavaCode JavaStatement where
  statement = C.statement
  preStatement = fst . javaStmt . unJC

instance StatementTerm JavaCode JavaStatement where
  statementTerm = snd . javaStmt . unJC

instance EmptyStatement JavaCode JavaStatement where
  emptyStmt = stmtFromData empty Empty

instance MultiStatement JavaCode JavaStatement where
  multi = onStateList (onCodeList (JStmt . R.multiStmt . (fmap javaStmt)))

instance ValueStatement JavaCode JavaStatement JavaVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v) Semi

instance AssignStatement JavaCode JavaStatement JavaVar JavaVal where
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

instance DeclStatement JavaCode JavaBody JavaStatement JavaVar JavaScope JavaVal where
  varDec v' scp = do
    v <- zoom lensMStoVS v'
    G.varDecInit (javaScp . unJC) v scp
    stmtFromData
      ( unJC ((fmap javaAttachment) $ attachmentTag (variableBind v)) <+>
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
    sz <- zoom lensMStoVS (litInt n :: VS (JavaCode JavaVal))
    vr <- zoom lensMStoVS vr'
    G.varDecInit (javaScp . unJC) vr scp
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

instance OODeclStatement JavaCode JavaStatement JavaVar JavaScope JavaVal where
  objDecDef = varDecDef
  objDecNew = G.objDecNew
  extObjDecNew = C.extObjDecNew

instance PrintConsole JavaCode JavaStatement JavaVal where
  print      = jOut False Nothing printFunc
  printLn    = jOut True  Nothing printLnFunc
  printStr   = jOut False Nothing printFunc   . litString
  printStrLn = jOut True  Nothing printLnFunc . litString

instance ReadConsole JavaCode JavaStatement JavaVar where
  getInput v = v &= jInput v inputFunc
  discardInput = jDiscardInput inputFunc

instance FileHandling JavaCode JavaStatement JavaVar JavaVal where
  openFileR = CP.openFileR jOpenFileR
  openFileW = CP.openFileW jOpenFileWorA
  openFileA = CP.openFileA jOpenFileWorA
  closeFile = G.closeFile jClose

instance PrintFile JavaCode JavaStatement JavaVal where
  printFile f      = jOut False (Just f) (printFileFunc f)
  printFileLn f    = jOut True  (Just f) (printFileLnFunc f)
  printFileStr f   = jOut False (Just f) (printFileFunc f)   . litString
  printFileStrLn f = jOut True  (Just f) (printFileLnFunc f) . litString

instance ReadFile JavaCode JavaStatement JavaVar JavaVal where
  getFileInput f v = v &= jInput v f
  discardFileInput = jDiscardInput
  getFileInputLine f v = v &= f $. jNextLineFunc
  discardFileLine = CP.discardFileLine jNextLine
  getFileInputAll f v = while (f $. jHasNextLineFunc)
    (oneLiner $ listAppend (valueOf v) (f $. jNextLineFunc))

instance StringStatement JavaCode JavaStatement JavaVar JavaVal where
  stringSplit d vnew s = do
    modify (addLangImport $ utilImport jArrays)
    ss <- zoom lensMStoVS $
      jStringSplit vnew (jAsListFunc string [s $. jSplitFunc d])
    stmtFromData ss Semi

  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement JavaCode JavaStatement JavaVar JavaVal where
  inOutCall = jInOutCall funcApp
  extInOutCall m = jInOutCall (extFuncApp m)

instance OOFuncAppStatement JavaCode JavaStatement JavaVar JavaVal where
  selfInOutCall = jInOutCall selfMethodCall

instance CommentStatement JavaCode JavaStatement where
  comment c = stmtFromData (R.comment c commentStart) Empty

instance ControlStatement JavaCode JavaBody JavaStatement JavaVar JavaVal where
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

instance ObserverPattern JavaCode JavaStatement JavaType where
  notifyObservers = M.notifyObservers

instance StrategyPattern JavaCode JavaBody JavaBlock JavaVar JavaVal where
  runStrategy = (fmap $ fmap JBlock) .:: M.runStrategy

instance VisibilitySym JavaCode JavaVisibility where
  private = pure $ JVis R.private
  public = pure $ JVis R.public

instance RenderVisibility JavaCode JavaVisibility where
  visibilityFromData _ = pure . JVis

instance VisibilityElim JavaCode JavaVisibility where
  visibility = javaVis . unJC

instance MethodTypeSym JavaCode JavaType where
  mType = zoom lensMStoVS

instance OOMethodTypeSym JavaCode JavaType where
  construct = G.construct

instance ParameterSym JavaCode JavaParam JavaVar where
  param = G.param R.param
  pointerParam = param

instance RenderParam JavaCode JavaParam JavaVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (JParam .: pd) (fmap javaVar v) (toCode d)

instance ParamElim JavaCode JavaParam JavaType where
  parameterName = variableName . onCodeValue (JVar . paramVar . javaParam)
  parameterType = variableType . onCodeValue (JVar . paramVar . javaParam)
  parameter = paramDoc . javaParam . unJC

instance MethodSym JavaCode JavaMethod JavaVisibility JavaParam JavaBody JavaVar JavaType where
  docMain = CP.docMain
  function = G.function
  mainFunction = CP.mainFunction string mainFunc
  docFunc = CP.doxFunc

  inOutFunc n s = jInOut (function n s)
  docInOutFunc n s = jDocInOut (inOutFunc n s)

instance OOMethodSym JavaCode JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaVar JavaVal JavaType where
  method = G.method
  getMethod = G.getMethod
  setMethod = G.setMethod
  constructor ps is b = getClassName >>= (\n -> CP.constructor n ps is b)

  inOutMethod n s p = jInOut (method n s p)
  docInOutMethod n s p = jDocInOut (inOutMethod n s p)

instance RenderMethod JavaCode JavaMethod JavaStatement where
  commentedFunc cmt' m' = do
    m <- m'
    cmt <- cmt'
    pure $ pure $ JMthd $ updateMthd (javaMethod $ unJC m) (R.commentedItem (statement cmt))

  mthdFromData _ d = pure $ pure $ JMthd $ mthd "" d

instance OORenderMethod JavaCode JavaMethod JavaAttachment JavaVisibility JavaParam JavaBody JavaType where
  intMethod m n s p t ps b = do
    tp <- t
    pms <- sequence ps
    bd <- b
    mem <- zoom lensMStoVS getMethodExcMap
    es <- getExceptions
    mn <- zoom lensMStoFS getModuleName
    let excs = unJC . toConcreteExc <$> maybe es (nub . (++ es))
          (Map.lookup (qualName mn n) mem)
    modify ((if m then setCurrMain else id) . addExceptionImports excs)
    pure $ pure $ JMthd $ mthd n $ jMethod n (exc <$> excs) s p tp pms bd
  intFunc = intMethod
  destructor _ = error $ CP.destructorError jName

instance MethodElim JavaCode JavaMethod where
  method = mthdDoc . javaMethod . unJC

instance StateVarSym JavaCode JavaStateVar JavaAttachment JavaVisibility JavaVar JavaVal where
  stateVar = (fmap $ fmap JSV) .:. CP.stateVar
  stateVarDef = (fmap $ fmap JSV) .:: CP.stateVarDef
  constVar = (fmap $ fmap JSV) .:. CP.constVar (RC.perm (classLevel :: JavaCode JavaAttachment))

instance StateVarElim JavaCode JavaStateVar where
  stateVar = javaStateVar . unJC

instance ClassSym JavaCode JavaClass JavaStateVar JavaMethod where
  buildClass = G.buildClass jInheritFunc
  extraClass = jExtraClass
  implementingClass = G.implementingClass jImplementsFunc

  docClass = CP.doxClass

instance RenderClass JavaCode JavaClass JavaStateVar JavaMethod JavaVisibility JavaStatement where
  intClass = (fmap $ fmap JCl) .::: (CP.intClass R.class')
  commentedClass = (fmap $ fmap JCl) .: G.commentedClass

instance ClassElim JavaCode JavaClass where
  class' = javaClass . unJC

instance ModuleSym JavaCode JavaMod JavaClass JavaMethod where
  buildModule n = CP.buildModule' n langImport

instance RenderMod JavaCode JavaMod where
  modFromData n = G.modFromData n (toCode . JMod . md n)
  updateModuleDoc f = onCodeValue (JMod . updateMod f . javaMod)

instance ModuleElim JavaCode JavaMod where
  module' = modDoc . javaMod . unJC

instance BlockCommentSym JavaCode JavaStatement where
  blockComment lns = toCode $ JStmt (R.blockCmt lns blockCmtStart blockCmtEnd, Empty)
  docComment = onStateValue (\lns -> toCode $ JStmt (R.docCmt lns docCmtStart
    blockCmtEnd, Empty))

instance HasException JavaCode where
  toConcreteExc Standard = toCode $ stdExc exceptionObj
  toConcreteExc FileNotFound = toCode $ exception (javaImport io) jFNFExc
  toConcreteExc IO = toCode $ exception (javaImport io) jIOExc

jName, jVersion :: String
jName = "Java"
jVersion = "14"

stmtFromData :: Doc -> Terminator -> MS (JavaCode JavaStatement)
stmtFromData d t = toState $ toCode $ JStmt (d, t)

jImport :: Label -> JavaStatement
jImport n = JStmt (importLabel <+> text n, Semi)

jBoolType :: (RenderType r typ) => VS (r typ)
jBoolType = typeFromData Boolean jBool (text jBool)

jInfileType :: (RenderType r typ) => VS (r typ)
jInfileType = do
  tpf <- typeFromData InFile jScanner jScanner'
  modifyReturn (addLangImportVS $ utilImport jScanner) tpf

jOutfileType :: (RenderType r typ) => VS (r typ)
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
    ( TypeElim r typ
    , TypeString r typ
    , RenderType r  typ
    , InternalTypeElim r typ
    )
  => VS (r typ) -> VS (r typ)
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
  :: (TypeElim r typ, TypeString r typ, RenderType r typ, InternalTypeElim r typ)
  => VS (r typ) -> VS (r typ)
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

jArrayType :: VS (JavaCode JavaType)
jArrayType = arrayType (obj jObject)

jLitArray
  :: VS (JavaCode JavaType) -> [VS (JavaCode JavaVal)] -> VS (JavaCode JavaVal)
jLitArray t' es' = do
  es <- sequence es'
  lt <- arrayType t'
  mkVal lt (new' <+> type' lt
    <+> braces (valueList es))

jFileType :: (OOTypeSym r typ) => VS (r typ)
jFileType = do
  tpf <- obj jFile
  modifyReturn (addLangImportVS $ ioImport jFile) tpf

jFileWriterType :: (OOTypeSym r typ) => VS (r typ)
jFileWriterType = do
  tpf <- obj jFileWriter
  modifyReturn (addLangImportVS $ ioImport jFileWriter) tpf

jAsListFunc
  :: VS (JavaCode JavaType) -> [VS (JavaCode JavaVal)] -> VS (JavaCode JavaVal)
jAsListFunc t = funcApp jAsList (listType t)

jEqualsFunc :: VS (JavaCode JavaVal) -> VS (JavaCode FuncData)
jEqualsFunc v = func jEquals bool [v]

jParseIntFunc :: VS (JavaCode JavaVal) -> VS (JavaCode JavaVal)
jParseIntFunc v = funcApp jParseInt int [v]

jParseDblFunc :: VS (JavaCode JavaVal) -> VS (JavaCode JavaVal)
jParseDblFunc v = funcApp jParseDbl double [v]

jParseFloatFunc :: VS (JavaCode JavaVal) -> VS (JavaCode JavaVal)
jParseFloatFunc v = funcApp jParseFloat float [v]

jNextFunc :: VS (JavaCode FuncData)
jNextFunc = func jNext string []

jNextLineFunc :: VS (JavaCode FuncData)
jNextLineFunc = func jNextLine string []

jNextBoolFunc :: VS (JavaCode FuncData)
jNextBoolFunc = func jNextBool bool []

jHasNextLineFunc :: VS (JavaCode FuncData)
jHasNextLineFunc = func jHasNextLine bool []

jCharAtFunc :: VS (JavaCode FuncData)
jCharAtFunc = func jCharAt char [litInt 0]

jSplitFunc
  :: (TypeSym r typ, Literal r val typ, OOFunctionSym r val typ)
  => Char -> VS (r FuncData)
jSplitFunc d = func jSplit (listType string) [litString [d]]

jEquality :: VS (JavaCode JavaVal) -> VS (JavaCode JavaVal) -> VS (JavaCode JavaVal)
jEquality v1 v2 = v2 >>= jEquality' . getCodeType . valueType
  where jEquality' String = objAccess v1 (jEqualsFunc v2)
        jEquality' _ = typeBinExpr G.equalOp bool v1 v2

jLambda :: [r JavaBinder] -> r JavaVal -> Doc
jLambda = error "Lambdas not supported in Java (yet). See #4956 for updates." -- \ps ex -> parens (binderList ps) <+> jLambdaSep <+> RC.value ex

jCast :: VS (JavaCode JavaType) -> VS (JavaCode JavaVal) -> VS (JavaCode JavaVal)
jCast = join .: on2StateValues
  (\t v -> jCast' (getCodeType t) (getCodeType $ valueType v) t v)
  where jCast' Double String _ v = jParseDblFunc (toState v)
        jCast' Float String _ v = jParseFloatFunc (toState v)
        jCast' _ _ t v = mkStateVal (toState t) (R.castObj (R.cast (type' t))
          (RC.value v))

jConstDecDef
  :: VS (JavaCode JavaVar)
  -> JavaCode JavaScope
  -> VS (JavaCode JavaVal)
  -> MS (JavaCode JavaStatement)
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
  :: VS (JavaCode JavaVar)
  -> JavaCode JavaScope
  -> [VS (JavaCode JavaVar)]
  -> MS (JavaCode JavaBody)
  -> MS (JavaCode JavaStatement)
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

jThrowDoc :: JavaCode JavaVal -> Doc
jThrowDoc errMsg = throwLabel <+> new' <+> exceptionObj' <>
  parens (RC.value errMsg)

jTryCatch :: (BodyElim r bod) => r bod -> r bod -> Doc
jTryCatch tb cb = vcat [
  tryLabel <+> lbrace,
  indent $ RC.body tb,
  rbrace <+> catchLabel <+> parens (exceptionObj' <+> text "exc") <+>
    lbrace,
  indent $ RC.body cb,
  rbrace]

jAssert :: (ValueElim r val) => r val -> r val -> Doc
jAssert condition errorMessage = vcat [
  text "assert" <+> RC.value condition <+> colon <+> RC.value errorMessage
  ]

jOut
  ::
    ( BodySym r bod block
    , BlockSym r block stmt
    , TypeSym r typ
    , ValueSym r val typ
    , Literal r val typ
    , Comparison r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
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
jOut newLn f printFn v = zoom lensMStoVS v >>= jOut' . getCodeType . valueType
  where jOut' (List (Object _)) = G.print newLn f printFn v
        jOut' (List _) = printSt newLn f printFn v
        jOut' (Array _) = do
          zoom lensMStoVS $ modify (addLangImportVS $ utilImport jArrays)
          printSt newLn f printFn (extFuncApp jArrays "toString" string [v])
        jOut' _ = G.print newLn f printFn v

jDiscardInput :: VS (JavaCode JavaVal) -> MS (JavaCode JavaStatement)
jDiscardInput inFn = valStmt $ inFn $. jNextFunc

jInput :: VS (JavaCode JavaVar) -> VS (JavaCode JavaVal) -> VS (JavaCode JavaVal)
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
  :: (OOTypeSym r typ, OOValueExpression r var val typ)
  => VS (r val) -> VS (r typ) -> VS (r val)
jOpenFileR n t = newObj t [newObj jFileType [n]]

jOpenFileWorA
  :: (OOTypeSym r typ, OOValueExpression r var val typ)
  => VS (r val) -> VS (r typ) -> VS (r val) -> VS (r val)
jOpenFileWorA n t wa = newObj t
  [newObj jFileWriterType [newObj jFileType [n], wa]]

jStringSplit :: VS (JavaCode JavaVar) -> VS (JavaCode JavaVal) -> VS Doc
jStringSplit = on2StateValues (\vnew s -> RC.variable vnew <+> equals <+>
  new' <+> type' (variableType vnew) <> parens (RC.value s))

jMethod
  :: Label
  -> [String]
  -> JavaCode JavaVisibility
  -> JavaCode JavaAttachment
  -> JavaCode JavaType
  -> [JavaCode JavaParam]
  -> JavaCode JavaBody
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

outputs :: VS (JavaCode JavaVar)
outputs = var "outputs" jArrayType

jAssignFromArray
  :: Integer -> [VS (JavaCode JavaVar)] -> [MS (JavaCode JavaStatement)]
jAssignFromArray _ [] = []
jAssignFromArray c (v:vs) = (v &= cast (onStateValue variableType v)
  (valueOf $ arrayElem (valueOf outputs) (litInt c))) : jAssignFromArray (c+1) vs

jInOutCall
  :: (Label -> VS (JavaCode JavaType) -> [VS (JavaCode JavaVal)] -> VS (JavaCode JavaVal))
  -> Label
  -> [VS (JavaCode JavaVal)]
  -> [VS (JavaCode JavaVar)]
  -> [VS (JavaCode JavaVar)]
  -> MS (JavaCode JavaStatement)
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
  :: (VS (JavaCode JavaType) -> [MS (JavaCode JavaParam)] -> MS (JavaCode JavaBody) -> MS (JavaCode mthd))
  -> [VS (JavaCode JavaVar)]
  -> [VS (JavaCode JavaVar)]
  -> [VS (JavaCode JavaVar)]
  -> MS (JavaCode JavaBody)
  -> MS (JavaCode mthd)
jInOut f ins [] [] b = f void (param <$> ins) b
jInOut f ins [v] [] b = f (onStateValue variableType v) (param <$> ins)
  (on3StateValues
    (on3CodeValues (JBody .:. surroundBody))
    ((fmap $ fmap javaStmt) $ varDec v local)
    ((fmap $ fmap javaBody) b)
    ((fmap $ fmap javaStmt) $ returnStmt $ valueOf v)
  )
jInOut f ins [] [v] b = f
  (onStateValue variableType v)
  (param <$> v : ins)
  (on2StateValues
    (on2CodeValues (JBody .: appendToBody))
    ((fmap $ fmap javaBody) b)
    ((fmap $ fmap javaStmt) $ returnStmt $ valueOf v)
  )
jInOut f ins outs both b = f
  (returnTp rets)
  (param <$> both P.<> ins)
  (on3StateValues
    (on3CodeValues (JBody .:. surroundBody))
    decls
    ((fmap $ fmap javaBody) b)
    ((fmap $ fmap javaStmt) $ returnSt rets)
  )
  where returnTp [x] = onStateValue variableType x
        returnTp _ = jArrayType
        returnSt [x] = returnStmt $ valueOf x
        returnSt _ = multi (arrayDec (toInteger $ length rets) undefined outputs local
          : assignArray 0 (valueOf <$> rets)
          P.<> [returnStmt (valueOf outputs)])
        assignArray
          :: Integer
          -> [VS (JavaCode JavaVal)]
          -> [MS (JavaCode JavaStatement)]
        assignArray _ [] = []
        assignArray c (v:vs) =
          (arrayElem (valueOf outputs) (litInt c) &= v)
          : assignArray (c+1) vs
        decls = (fmap $ fmap javaStmt) $ multi $ (`varDec` local) <$> outs
        rets = both P.<> outs

jDocInOut
  :: (BlockCommentSym r stmt, RenderMethod r mthd stmt)
  => ([VS (r JavaVar)] -> [VS (r JavaVar)] -> [VS (r JavaVar)] -> MS (r JavaBody) -> MS (r mthd))
  -> String
  -> [(String, VS (r JavaVar))]
  -> [(String, VS (r JavaVar))]
  -> [(String, VS (r JavaVar))]
  -> MS (r JavaBody)
  -> MS (r mthd)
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
  :: (RenderClass r cls stvr mthd vis stmt, RenderVisibility r vis, Monad r)
  => Label
  -> Maybe Label
  -> [CSStateVar r stvr]
  -> [MS (r mthd)]
  -> [MS (r mthd)]
  -> CS (r cls)
jExtraClass n = intClass n (visibilityFromData Priv empty) . jInheritFunc

jInheritFunc :: (Monad r) => Maybe Label -> r ParentSpec
jInheritFunc n = toCode $ maybe empty ((jExtends <+>) . text) n

jImplementsFunc :: (Monad r) => [Label] -> r ParentSpec
jImplementsFunc is = toCode $ jImplements <+> text (intercalate listSep is)

addCallExcsCurrMod :: String -> VS ()
addCallExcsCurrMod n = do
  cm <- zoom lensVStoFS getModuleName
  mem <- getMethodExcMap
  modify (maybe id addExceptions (Map.lookup (qualName cm n) mem))

addConstructorCallExcsCurrMod
  :: (TypeString r typ)
  => VS (r typ) -> (VS (r typ) -> VS (r JavaVal)) -> VS (r JavaVal)
addConstructorCallExcsCurrMod ot f = do
  t <- ot
  cm <- zoom lensVStoFS getModuleName
  mem <- getMethodExcMap
  let tp = getTypeString t
  modify (maybe id addExceptions (Map.lookup (qualName cm tp) mem))
  f (pure t)

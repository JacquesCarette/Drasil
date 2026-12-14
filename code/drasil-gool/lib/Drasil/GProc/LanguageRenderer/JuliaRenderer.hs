-- | The logic to render Julia code is contained in this module
module Drasil.GProc.LanguageRenderer.JuliaRenderer (
  -- * Julia Code Configuration -- defines syntax of all Julia code
  JuliaCode(..), jlProg, jlName, jlVersion
) where

import Drasil.FileHandling.Legacy (indent)

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, BodySym(..), BlockSym(..),
  TypeSym(..), TypeElim(..), TypeString(..), VariableSym(..), VariableElim(..),
  ValueSym(..), Argument(..), Literal(..), MathConstant(..), VariableValue(..),
  CommandLineArgs(..), NumericExpression(..), BooleanExpression(..),
  Comparison(..), ValueExpression(..), funcApp, extFuncApp, libFuncApp,
  IndexTranslator(..), Reference(..), Array(..), List(..), ListStatement(..),
  Set(..), NativeVectorType(..), NativeVector(..), InternalList(..),
  EmptyStatement(..), MultiStatement(..), ValueStatement(..),
  AssignStatement(..), DeclStatement(..),
  PrintConsole(..), ReadConsole(..), FileHandling(..), PrintFile(..),
  ReadFile(..), StringStatement(..), FuncAppStatement(..), CommentStatement(..),
  ControlStatement(..), VisibilitySym(..), ScopeSym(..), ParameterSym(..),
  BinderSym(..), BinderElim(..), MethodSym(..), (&=), switchAsIf, convScope)
import Drasil.GProc.InterfaceProc (ProcProg, ProgramSym(..), FileSym(..),
  ModuleSym(..))

import Drasil.Shared.RendererClassesCommon (CommonRenderSym, ImportSym(..),
  RenderBody(..), BodyElim, RenderBlock(..), BlockElim, RenderType(..),
  InternalTypeElim(..), RenderVariable(..), InternalVarElim(variableBind),
  RenderValue(..), ValueElim(..), InternalListFunc(..), RenderFunction(..),
  FunctionElim(functionType), InternalAssignStmt(..), InternalIOStmt(..),
  InternalControlStmt(..), RenderStatement(..), StatementElim(..),
  RenderVisibility(..), VisibilityElim, MethodTypeSym(..), RenderParam(..),
  ParamElim(parameterName, parameterType), RenderMethod(..), MethodElim,
  BlockCommentSym(..), ScopeElim(..), InternalBinderElim(..))
import qualified Drasil.Shared.RendererClassesCommon as RC (body, block,
  variable, value, valueInt, visibility, parameter, method)
import Drasil.GProc.RendererClassesProc (ProcRenderSym, RenderFile(..),
  RenderMod(..), ModuleElim, ProcRenderMethod(..))
import qualified Drasil.GProc.RendererClassesProc as RC (module')
import Drasil.Shared.LanguageRenderer (printLabel, listSep, listSep',
  parameterList, forLabel, inLabel, tryLabel, catchLabel,
  valueList, binderList)
import qualified Drasil.Shared.LanguageRenderer as R (sqrt, abs, log10, log,
  exp, sin, cos, tan, asin, acos, atan, floor, ceil, body, addComments, blockCmt,
  docCmt, commentedMod, commentedItem, break, continue, constDec', assign,
  subAssign, addAssign, return', comment)
import Drasil.Shared.LanguageRenderer.Constructors (mkVal, mkStateVal, VSOp,
  unOpPrec, powerPrec, unExpr, unExpr', binExpr, multPrec, typeUnExpr,
  typeBinExpr)
import Drasil.Shared.LanguageRenderer.LanguagePolymorphic (OptionalSpace(..))
import qualified Drasil.Shared.LanguageRenderer.LanguagePolymorphic as G (
  block, multiBlock, litChar, litDouble, litInt, litString, valueOf, negateOp,
  equalOp, notEqualOp, greaterOp, greaterEqualOp, lessOp, lessEqualOp, plusOp,
  minusOp, multOp, divideOp, moduloOp, call, funcAppMixedArgs, lambda,
  listAccess, csc, multiBody, sec, cot, print, param, docFunc, arg, argsList,
  ifCond, smartAdd, local, var, smartSub, varDecInit)

import qualified Drasil.Shared.LanguageRenderer.Common as CS

import qualified Drasil.Shared.LanguageRenderer.CommonPseudoOO as CP (listDec,
  listDecDef, listSet, notNull, functionDoc, intToIndex', indexToInt', inOutFunc,
  docInOutFunc', forLoopError, openFileR', openFileW', openFileA', multiReturn,
  multiAssign, inOutCall, mainBody, argExists, litSet)

import qualified Drasil.Shared.LanguageRenderer.CLike as C (litTrue, litFalse,
  notOp, andOp, orOp, inlineIf, while)

import qualified Drasil.GProc.LanguageRenderer.AbstractProc as A (fileDoc,
  fileFromData, buildModule, docMod, modFromData, listAppend, listAdd,
  innerType, arrayElem, function)
import qualified Drasil.Shared.LanguageRenderer.Macros as M (increment1,
  decrement1, ifExists, stringListVals, stringListLists, arrayDecAsList)
import Drasil.Shared.AST (FileType(..), fileD, FuncData(..), ModData(..), md,
  updateMod, MethodData(..), mthd, ParamData(..), ProgData(..), TypeData(..), td,
  ValData(..), vd, VarData(..), vard, progD, fd, pd, updateMthd, ScopeTag(..),
  ScopeData(..), sd, BinderD(..), bindFormD, FileData)
import Drasil.Shared.Helpers (vibcat, toCode, toState, onCodeValue, onStateValue,
  on2CodeValues, on2StateValues, onCodeList, onStateList, emptyIfEmpty)
import Drasil.Shared.State (FS, MS, VS, lensGStoFS, revFiles, setFileType,
  lensMStoVS, getModuleImports, addModuleImportVS, getLangImports, getLibImports,
  addLibImportVS, useVarName, getMainDoc, genVarNameIf, setVarScope, getVarScope,
  currParameters)

import Prelude hiding (break,print,sin,cos,tan,floor,(<>))
import qualified Prelude as P ((<>))
import Data.Maybe (fromMaybe, isNothing)
import Data.Functor ((<&>))
import Control.Lens ((^.))
import qualified Control.Lens as L
import Control.Lens.Zoom (zoom)
import Control.Monad.State (modify)
import qualified Control.Monad.State as M
import Data.Composition ((.:))
import Data.List (intercalate, sort)
import Text.PrettyPrint.HughesPJ (Doc, text, (<>), (<+>), empty,
  brackets, vcat, quotes, doubleQuotes, parens, equals, colon)
import qualified Text.PrettyPrint.HughesPJ as D (float)

jlExt :: String
jlExt = "jl"

newtype JuliaCode a = JLC {unJLC :: a} deriving Functor

instance Applicative JuliaCode where
  pure = JLC
  (JLC f) <*> (JLC x) = JLC (f x)

instance Monad JuliaCode where
  JLC x >>= f = f x

newtype JuliaProg = JLProg {jlProg :: ProgData}
newtype JuliaFile = JLFile {jlFile :: FileData}
newtype JuliaMod = JLMod {jlMod  :: ModData}
newtype JuliaMethod = JLMthd {jlMthd :: MethodData}
newtype JuliaVisibility = JLVis {jlVis :: Doc}
newtype JuliaParam = JLParam {jlParam :: ParamData}
newtype JuliaBody = JLBody {jlBody :: Doc}
newtype JuliaBlock = JLBlock {jlBlock :: Doc}
newtype JuliaStatement = JLStmt {jlStmt :: Doc}
newtype JuliaVar = JLVar {jlVar :: VarData}
newtype JuliaScope = JLScp {jlScp :: ScopeData}
newtype JuliaVal = JLVal {jlVal :: ValData}
newtype JuliaBinder = JLBind {jlBind :: BinderD}
newtype JuliaType = JLType {jlType :: TypeData}

instance ProcProg JuliaCode JuliaProg JuliaFile JuliaMod JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaBlock JuliaStatement JuliaVar JuliaScope JuliaVal JuliaBinder JuliaType

instance ProgramSym JuliaCode JuliaProg JuliaFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ onCodeList (JLProg . progD n st) (fmap (fmap jlFile) fs)

instance CommonRenderSym JuliaCode JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaBlock JuliaStatement JuliaVar JuliaScope JuliaVal JuliaBinder JuliaType
instance ProcRenderSym JuliaCode JuliaFile JuliaMod JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaBlock JuliaStatement JuliaVar JuliaScope JuliaVal JuliaBinder JuliaType

instance FileSym JuliaCode JuliaFile JuliaMod where
  fileDoc m = do
    modify (setFileType Combined)
    A.fileDoc jlExt m
  docMod = A.docMod jlExt

instance RenderFile JuliaCode JuliaFile JuliaMod JuliaStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    pure . JLFile . R.commentedMod (jlFile $ unJLC fl) <$> cmt'

  fileFromData = A.fileFromData (fmap . (\f -> JLFile . fileD f . jlMod))

instance ImportSym JuliaCode JuliaStatement where
  langImport n = let modName = text n
    in pure $ JLStmt $ importLabel <+> modName
  modImport n = let modName = text n
                    fileName = text $ n P.<> ('.' : jlExt)
    in pure $ JLStmt $ vcat [includeLabel <> parens (doubleQuotes fileName),
                      importLabel <+> text "." <> modName]

instance BodySym JuliaCode JuliaBody JuliaBlock where
  body = onStateList (onCodeList (JLBody . R.body . fmap jlBlock))

  addComments s = fmap (fmap (JLBody . R.addComments s jlCmtStart . jlBody))

instance RenderBody JuliaCode JuliaBody where
  multiBody = fmap (fmap JLBody) . G.multiBody

instance BodyElim JuliaCode JuliaBody where
  body = jlBody . unJLC

instance BlockSym JuliaCode JuliaBlock JuliaStatement where
  block = fmap (fmap JLBlock) . G.block

instance RenderBlock JuliaCode JuliaBlock where
  multiBlock = fmap (fmap JLBlock) . G.multiBlock

instance BlockElim JuliaCode JuliaBlock where
  block = jlBlock . unJLC

instance TypeSym JuliaCode JuliaType where
  bool = CS.bool
  int = jlIntType
  float = jlFloatType
  double = jlDoubleType
  char = jlCharType
  string = jlStringType
  infile = jlInfileType
  outfile = jlOutfileType
  referenceType = id -- Ignore reference types in "high-level" langauges for now; later on think about using boxed/unboxed types
  listType = jlListType
  setType = jlSetType
  arrayType = listType -- Treat arrays and lists the same, as in Python
  innerType = A.innerType
  funcType = CS.funcType
  void = jlVoidType

instance TypeElim JuliaCode JuliaType where
  getCodeType = cType . jlType . unJLC

instance TypeString JuliaCode JuliaType where
  getTypeString = typeString . jlType . unJLC

instance InternalTypeElim JuliaCode JuliaType where
  type' = typeDoc . jlType . unJLC

instance RenderType JuliaCode JuliaType where
  multiType ts = do
    typs <- sequence ts
    let mt = jlTuple $ getTypeString <$> typs
    typeFromData Void mt (text mt)
  typeFromData t s d = pure $ pure $ JLType $ td t s d

instance ScopeSym JuliaCode JuliaScope where
  global = pure $ JLScp $ sd Global
  mainFn = global
  local = fmap JLScp G.local

instance ScopeElim JuliaCode JuliaScope where
  scopeData = unJLC

instance VariableSym JuliaCode JuliaVar JuliaType where
  var = G.var
  constant = var
  extVar l n t = modify (addModuleImportVS l) >> CS.extVar l n t

instance VariableElim JuliaCode JuliaVar JuliaType where
  variableName = varName . jlVar . unJLC
  variableType = onCodeValue (JLType . varType . jlVar)

instance InternalVarElim JuliaCode JuliaVar where
  variableBind = varBind . jlVar . unJLC
  variable = varDoc . jlVar . unJLC

instance RenderVariable JuliaCode JuliaVar JuliaType where
  varFromData b n t' d = do
    t <- t'
    toState $ on2CodeValues (JLVar .: vard b n) (fmap jlType t) (toCode d)

instance ValueSym JuliaCode JuliaVal JuliaType where
  valueType = fmap (JLType . valType . jlVal)

instance Argument JuliaCode JuliaVal where
  pointerArg = id

instance Literal JuliaCode JuliaVal JuliaType where
  litTrue = C.litTrue
  litFalse = C.litFalse
  litChar = G.litChar quotes
  litDouble = G.litDouble
  litFloat = jlLitFloat
  litInt = G.litInt
  litString = G.litString
  litArray = litList
  litList = jlLitList
  litSet = CP.litSet (text "Set" <>) (parens . brackets)

instance MathConstant JuliaCode JuliaVal where
  pi :: VS (JuliaCode JuliaVal)
  pi = mkStateVal double jlPi

instance VariableValue JuliaCode JuliaVar JuliaVal where
  valueOf = G.valueOf

instance CommandLineArgs JuliaCode JuliaVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = G.argsList jlArgs
  argExists = CP.argExists

instance NumericExpression JuliaCode JuliaVal where
  (#~) = unExpr' G.negateOp
  (#/^) = unExpr $ jlUnaryMath R.sqrt
  (#|) = unExpr $ jlUnaryMath R.abs
  (#+) = binExpr G.plusOp
  (#-) = binExpr G.minusOp
  (#*) = binExpr G.multOp
  (#/) v1' v2' = do -- Julia has integer division via `÷` or `div()`
    v1 <- v1'
    v2 <- v2'
    let jlDivision Integer Integer = binExpr (multPrec jlIntDiv)
        jlDivision _ _ = binExpr G.divideOp
    jlDivision (getCodeType $ valueType v1) (getCodeType $ valueType v2)
        (pure v1) (pure v2)
  (#%) = binExpr G.moduloOp
  (#^) = binExpr $ powerPrec jlPower

  log = unExpr $ jlUnaryMath R.log10
  ln = unExpr $ jlUnaryMath R.log
  exp = unExpr $ jlUnaryMath R.exp
  sin = unExpr $ jlUnaryMath R.sin
  cos = unExpr $ jlUnaryMath R.cos
  tan = unExpr $ jlUnaryMath R.tan
  csc = G.csc
  sec = G.sec
  cot = G.cot
  arcsin = unExpr $ jlUnaryMath R.asin
  arccos = unExpr $ jlUnaryMath R.acos
  arctan = unExpr $ jlUnaryMath R.atan
  floor = unExpr $ jlUnaryMath R.floor
  ceil = unExpr $ jlUnaryMath R.ceil

instance BooleanExpression JuliaCode JuliaVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison JuliaCode JuliaVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression JuliaCode JuliaVar JuliaVal JuliaBinder JuliaType where
  inlineIf = C.inlineIf

  funcAppMixedArgs = G.funcAppMixedArgs
  extFuncAppMixedArgs l n t ps ns = do
    modify (addModuleImportVS l)
    CS.extFuncAppMixedArgs l n t ps ns
  libFuncAppMixedArgs l n t ps ns = do
    modify (addLibImportVS l)
    CS.extFuncAppMixedArgs l n t ps ns

  lambda = G.lambda jlLambda

  notNull = CP.notNull jlNull

instance RenderValue JuliaCode JuliaVar JuliaVal JuliaType where
  inputFunc = mkStateVal string (jlReadLine <> parens empty)
  printFunc = mkStateVal void jlPrintFunc
  printLnFunc = mkStateVal void jlPrintLnFunc
  printFileFunc _ = mkStateVal void empty
  printFileLnFunc _ = mkStateVal void empty

  cast = jlCast

  call = G.call jlNamedArgSep

  valFromData p i t' d = do
    t <- t'
    toState $ on2CodeValues (JLVal .: vd p i) (fmap jlType t) (toCode d)

instance ValueElim JuliaCode JuliaVal where
  valuePrec = valPrec . jlVal . unJLC
  valueInt = valInt . jlVal . unJLC
  value = val . jlVal . unJLC

instance IndexTranslator JuliaCode JuliaVal where
  intToIndex = CP.intToIndex'
  indexToInt = CP.indexToInt'

instance Reference JuliaCode JuliaVal where
  makeRef = id
  maybeDeref = id

instance Array JuliaCode JuliaVar JuliaVal where
  arrayElem = A.arrayElem
  arrayLength = listSize
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in funcApp "copy" arrTp [arr]

instance List JuliaCode JuliaVal where
  listSize = CS.listSize jlListSize
  listAccess = G.listAccess unJLC
  listAccessFromEnd v n = do
    v' <- v
    n' <- n
    let t = innerType $ pure $ valueType v'
        idx = case RC.valueInt n' of
          Just 0  -> text "end"
          _       -> text "end" <+> text "-" <+> RC.value n'
    mkStateVal t (RC.value v' <> brackets idx)
  indexOf = jlIndexOf

instance ListStatement JuliaCode JuliaStatement JuliaVal where
  listAdd = A.listAdd jlListAdd
  listAppend = A.listAppend jlListAppend
  listSet = CP.listSet

instance Set JuliaCode JuliaVal where
  contains s e = funcApp "in" bool [e, s]
  setAdd s e = funcApp "push!" void [s, e]
  setRemove s e = funcApp "delete!" void [s, e]
  setUnion a b = funcApp "union!" void [a, b]

instance NativeVectorType JuliaCode JuliaType where
  vecType = listType

instance NativeVector JuliaCode JuliaVal JuliaType where
  litVec = litList
  vecScale = binExpr G.multOp
  vecAdd   = binExpr G.plusOp
  vecIndex = G.listAccess unJLC
  vecDot a b = libFuncApp "LinearAlgebra" "dot" double [a, b]
  vecMag a   = libFuncApp "LinearAlgebra" "norm" double [a]
  vecUnit a  = a #/ vecMag a

instance InternalList JuliaCode JuliaBlock JuliaVar JuliaVal where
  listSlice' b e s vn vo = jlListSlice vn vo b e (fromMaybe (litInt 1) s)

instance InternalListFunc JuliaCode JuliaVal JuliaType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym JuliaCode JuliaBinder JuliaType where
  binder nm tp = fmap (JLBind . bindFormD nm) <$> fmap (fmap jlType) tp

instance BinderElim JuliaCode JuliaBinder JuliaType where
  binderName = bindName . jlBind . unJLC
  binderType = onCodeValue (JLType . bindType . jlBind)

instance InternalBinderElim JuliaCode JuliaBinder where
  binderElim = text . bindName . jlBind . unJLC

instance RenderFunction JuliaCode JuliaType where
  funcFromData d = onStateValue $ onCodeValue ((`fd` d) . jlType)

instance FunctionElim JuliaCode JuliaType where
  functionType = onCodeValue (JLType . fType)

instance InternalAssignStmt JuliaCode JuliaStatement JuliaVar JuliaVal where
  multiAssign = CP.multiAssign id

instance InternalIOStmt JuliaCode JuliaStatement JuliaVal where
  printSt = jlPrint

instance InternalControlStmt JuliaCode JuliaStatement JuliaVal where
  multiReturn = CP.multiReturn id

instance RenderStatement JuliaCode JuliaStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s)

instance StatementElim JuliaCode JuliaStatement where
  statement = preStatement
  preStatement = jlStmt . unJLC

instance EmptyStatement JuliaCode JuliaStatement where
  emptyStmt = stmtFromData empty

instance MultiStatement JuliaCode JuliaStatement where
  multi = onStateList (onCodeList (JLStmt . vcat . fmap jlStmt))

instance ValueStatement JuliaCode JuliaStatement JuliaVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v)

instance AssignStatement JuliaCode JuliaStatement JuliaVar JuliaVal where
  assign = jlAssign
  (&-=) = jlSubAssign
  (&+=) = jlIncrement
  (&++) = M.increment1
  (&--) = M.decrement1

instance DeclStatement JuliaCode JuliaBody JuliaStatement JuliaVar JuliaScope JuliaVal where
  varDec v scp = CS.varDecDef (jlScp . unJLC) v scp Nothing
  varDecDef v scp e = CS.varDecDef (jlScp . unJLC) v scp (Just e)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ = CP.listDec
  listDecDef = CP.listDecDef
  arrayDec = M.arrayDecAsList
  arrayDecDef = listDecDef
  constDecDef = jlConstDecDef
  funcDecDef vr' scp ps b = do
    vr <- zoom lensMStoVS vr'
    G.varDecInit (jlScp . unJLC) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f)

instance PrintConsole JuliaCode JuliaStatement JuliaVal where
  print      = jlOut False Nothing printFunc
  printLn    = jlOut True  Nothing printLnFunc
  printStr   = jlOut False Nothing printFunc   . litString
  printStrLn = jlOut True  Nothing printLnFunc . litString

instance ReadConsole JuliaCode JuliaStatement JuliaVar where
  getInput = jlInput inputFunc
  discardInput = valStmt inputFunc

instance FileHandling JuliaCode JuliaStatement JuliaVar JuliaVal where
  openFileR f n = f &= CP.openFileR' n
  openFileW f n = f &= CP.openFileW' n
  openFileA f n = f &= CP.openFileA' n
  closeFile f = valStmt $ funcApp jlCloseFunc void [f]

instance PrintFile JuliaCode JuliaStatement JuliaVal where
  printFile f      = jlOut False (Just f) printFunc
  printFileLn f    = jlOut True (Just f) printLnFunc
  printFileStr f   = printFile   f . litString
  printFileStrLn f = printFileLn f . litString

instance ReadFile JuliaCode JuliaStatement JuliaVar JuliaVal where
  getFileInput f = jlInput (readLine f)
  discardFileInput f = valStmt (readLine f)
  getFileInputLine = getFileInput
  discardFileLine = discardFileInput
  getFileInputAll f v = v &= readLines f

instance StringStatement JuliaCode JuliaStatement JuliaVar JuliaVal where
  stringSplit d vnew s = vnew &= funcApp jlSplit (listType string) [s, litString [d]]
  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement JuliaCode JuliaStatement JuliaVar JuliaVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance CommentStatement JuliaCode JuliaStatement where
  comment c = stmtFromData (R.comment c jlCmtStart)

instance ControlStatement JuliaCode JuliaBody JuliaStatement JuliaVar JuliaVal where
  break = stmtFromData R.break
  continue = stmtFromData R.continue
  returnStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (R.return' [v])
  throw msg' = do
    msg <- zoom lensMStoVS (litString msg')
    stmtFromData (jlThrow msg)
  ifCond cs eBody = do
    let condPair (v, b) = on2StateValues
          (\val bd -> (RC.value val, RC.body bd)) (zoom lensMStoVS v) b
    condPair' <- traverse condPair cs
    elseSec <- onStateValue (\bd -> emptyIfEmpty (RC.body bd) (RC.body bd)) eBody
    stmtFromData
      (G.ifCond id empty jlSpace elseIfLabel empty jlEnd condPair' elseSec)
  switch = switchAsIf
  ifExists = M.ifExists
  for _ _ _ _ = error $ CP.forLoopError jlName
  forRange i initv finalv stepv = forEach i (jlRange initv finalv stepv)
  forEach i' v' b' = do
    i <- zoom lensMStoVS i'
    v <- zoom lensMStoVS v'
    b <- b'
    stmtFromData (jlForEach i v b)
  while val' bod' = do
    val <- zoom lensMStoVS val'
    bod <- bod'
    stmtFromData
      (C.while id empty jlEnd (RC.value val) (RC.body bod))
  tryCatch try' catch' = do
    try <- try'
    catch <- catch'
    stmtFromData (jlTryCatch try catch)
  assert condition errorMessage = do
    cond <- zoom lensMStoVS condition
    errMsg <- zoom lensMStoVS errorMessage
    stmtFromData (jlAssert cond errMsg)

instance VisibilitySym JuliaCode JuliaVisibility where

  private = toCode $ JLVis empty -- Julia doesn't have private/public members
  public = toCode $ JLVis empty

instance RenderVisibility JuliaCode JuliaVisibility where
  visibilityFromData _ = toCode . JLVis

instance VisibilityElim JuliaCode JuliaVisibility where
  visibility = jlVis . unJLC

instance MethodTypeSym JuliaCode JuliaType where
  mType = zoom lensMStoVS

instance ParameterSym JuliaCode JuliaParam JuliaVar where
  param = G.param jlParam'
  pointerParam = param

instance RenderParam JuliaCode JuliaParam JuliaVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ on2CodeValues (JLParam .: pd) (fmap jlVar v) (toCode d)

instance ParamElim JuliaCode JuliaParam JuliaType where
  parameterName = variableName . onCodeValue (JLVar . paramVar . jlParam)
  parameterType = variableType . onCodeValue (JLVar . paramVar . jlParam)
  parameter = paramDoc . jlParam . unJLC

instance MethodSym JuliaCode JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaVar JuliaType where
  docMain = mainFunction
  function = A.function
  mainFunction = CP.mainBody
  docFunc = G.docFunc CP.functionDoc

  inOutFunc n s = CP.inOutFunc (function n s)
  docInOutFunc n s = CP.docInOutFunc' CP.functionDoc (inOutFunc n s)

instance RenderMethod JuliaCode JuliaMethod JuliaStatement where
  commentedFunc cmt m = on2StateValues
    (on2CodeValues (JLMthd .: updateMthd))
    (fmap (fmap jlMthd) m)
    (onStateValue (onCodeValue R.commentedItem) (fmap (fmap jlStmt) cmt))
  mthdFromData _ d = pure $ pure $ JLMthd $ mthd "" d

instance ProcRenderMethod JuliaCode JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaType where
  intFunc _ n _ _ ps b = do
    pms <- sequence ps
    toCode . JLMthd . mthd n . jlIntFunc n pms <$> b

instance MethodElim JuliaCode JuliaMethod where
  method = mthdDoc . jlMthd . unJLC

instance ModuleSym JuliaCode JuliaMod JuliaMethod where
  buildModule n is fs = jlModContents n is fs <&>
    updateModuleDoc (\m -> emptyIfEmpty m (vibcat [jlModStart n, m, jlEnd]))

instance RenderMod JuliaCode JuliaMod where
  modFromData n = A.modFromData n (pure . JLMod . md n)
  updateModuleDoc f = onCodeValue (JLMod . updateMod f . jlMod)

instance ModuleElim JuliaCode JuliaMod where
  module' = modDoc . jlMod . unJLC

instance BlockCommentSym JuliaCode JuliaStatement where
  blockComment lns = pure $ JLStmt $ R.blockCmt lns jlBlockCmtStart jlBlockCmtEnd
  docComment = fmap
    (\lns -> pure $ JLStmt $ R.docCmt lns jlDocCmtStart jlDocCmtEnd)

-- convenience
jlName, jlVersion :: String
jlName = "Julia"
jlVersion = "1.10.3"

stmtFromData :: Doc -> MS (JuliaCode JuliaStatement)
stmtFromData = pure . pure . JLStmt

-- Concrete versions of each Julia datatype
jlIntConc, jlFloatConc, jlDoubleConc, jlCharConc, jlStringConc, jlListConc,
  jlSetConc, jlFile', jlVoid :: String
jlIntConc = "Int64"
jlFloatConc = "Float32"
jlDoubleConc = "Float64"
jlCharConc = "Char"
jlStringConc = "String"
jlListConc = "Array"
jlSetConc = "Set"
jlFile' = "IOStream"
jlVoid = "Nothing"

-- The only consistent way of creating floats is by casting
jlLitFloat :: (RenderValue r var val typ, TypeSym r typ) => Float -> VS (r val)
jlLitFloat f = mkStateVal float (text jlFloatConc <> parens (D.float f))

jlLitList
  :: VS (JuliaCode JuliaType)
  -> [VS (JuliaCode JuliaVal)]
  -> VS (JuliaCode JuliaVal)
jlLitList t' es = do
  t <- t'
  let lt' = listType t'
  elems <- sequence es
  let typeDec = if null es then type' t else empty
  mkStateVal lt' (typeDec <> brackets (valueList elems))

jlCast :: VS (JuliaCode JuliaType)
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
jlCast t' v' = do
  t <- t'
  v <- v'
  let vTp = getCodeType $ valueType v
      tTp = getCodeType t
      vDoc = RC.value v
      tDoc = type' t
      jlCast' :: CodeType -> CodeType -> Doc -> Doc -> Doc
      -- Converting string to char
      jlCast' String Char vDoc' _ = text "only" <> parens vDoc'
      -- Converting string to something else
      jlCast' String _    vDoc' tDoc' = text "parse" <> parens (tDoc' <> listSep' <+> vDoc')
      -- Converting non-string to char
      jlCast' _      Char vDoc' _ = text "only" <> parens (text "string" <> parens vDoc')
      -- Converting something to string
      jlCast' _      String vDoc' _ = text "string" <> parens vDoc'
      -- Converting non-string to non-string
      jlCast' _      _    vDoc' tDoc' = tDoc' <> parens vDoc'
  mkVal t (jlCast' vTp tTp vDoc tDoc)

jlAssign
  :: VS (JuliaCode JuliaVar)
  -> VS (JuliaCode JuliaVal)
  -> MS (JuliaCode JuliaStatement)
jlAssign vr' v' = do
  vr <- zoom lensMStoVS vr'
  v <- zoom lensMStoVS v'
  scpData <- getVarScope (variableName vr) -- Need to do global declarations
  stmtFromData (jlGlobalDec (JLScp scpData) <+> R.assign vr v)

jlSubAssign
  :: VS (JuliaCode JuliaVar)
  -> VS (JuliaCode JuliaVal)
  -> MS (JuliaCode JuliaStatement)
jlSubAssign vr' v' = do
  vr <- zoom lensMStoVS vr'
  v <- zoom lensMStoVS v'
  scpData <- getVarScope (variableName vr) -- Need to do global declarations
  stmtFromData (jlGlobalDec (JLScp scpData) <+> R.subAssign vr v)

jlIncrement
  :: VS (JuliaCode JuliaVar)
  -> VS (JuliaCode JuliaVal)
  -> MS (JuliaCode JuliaStatement)
jlIncrement vr' v'= do
  vr <- zoom lensMStoVS vr'
  v <- zoom lensMStoVS v'
  scpData <- getVarScope (variableName vr) -- Need to do global declarations
  stmtFromData (jlGlobalDec (JLScp scpData) <+> R.addAssign vr v)

jlGlobalDec :: JuliaScope -> Doc
jlGlobalDec scp = if scopeTag (jlScp scp) == Global then jlGlobal else empty

jlGlobal :: Doc
jlGlobal = text "global"

jlConstDecDef
  :: VS (JuliaCode JuliaVar)
  -> JuliaCode JuliaScope
  -> VS (JuliaCode JuliaVal)
  -> MS (JuliaCode JuliaStatement)
jlConstDecDef v' scp def' = do
  let scpData = scopeData scp
  v <- zoom lensMStoVS v'
  def <- zoom lensMStoVS def'
  modify $ useVarName $ variableName v
  modify $ setVarScope (variableName v) (jlScp scpData)
  let decDoc = if scopeTag (jlScp scpData) == Global then R.constDec' else empty
  stmtFromData (decDoc <+> RC.variable v <+> equals <+> RC.value def)

-- List API
jlListSize, jlListAdd, jlListAppend, jlListAbsdex :: Label
jlListSize   = "length"
jlListAdd    = "insert!"
jlListAppend = "append!"
jlListAbsdex = "findfirst"

jlIndexOf
  ::
    ( ValueSym r val typ
    , IndexTranslator r val
    , ValueExpression r var val binder typ
    , BinderSym r binder typ
    , VariableSym r var typ
    , VariableValue r var val
    , Comparison r val
    )
  => VS (r val)
  -> VS (r val)
  -> VS (r val)
jlIndexOf l v = do
  v' <- v
  let t = toCode $ valueType v'
  indexToInt $ funcApp
    jlListAbsdex t [lambda [binder "x" t] (valueOf (var "x" t) ?== v), l]

-- List slicing in Julia.  See HelloWorld.jl to see the full suite of
-- possible outputs of this function.
jlListSlice
  :: VS (JuliaCode JuliaVar)
  -> VS (JuliaCode JuliaVal)
  -> Maybe (VS (JuliaCode JuliaVal))
  -> Maybe (VS (JuliaCode JuliaVal))
  -> VS (JuliaCode JuliaVal)
  -> MS (JuliaCode JuliaBlock)
jlListSlice vn vo beg end step = do

  vnew <- zoom lensMStoVS vn
  scpData <- getVarScope $ variableName vnew
  let scp = convScope scpData

  stepV <- zoom lensMStoVS step

  let mbStepV = valueInt stepV
  bName <- genVarNameIf (isNothing beg && isNothing mbStepV) "begIdx"
  eName <- genVarNameIf (isNothing mbStepV) "endIdx"

  let begVar = var bName int
      endVar = var eName int

      (setBeg, begVal) = case (beg, mbStepV) of
        -- If we have a value for beg, just use it
        (Just b, _)        -> (emptyStmt, intToIndex b)
        -- If we don't have a value for `beg` but we do for `step`, use `begin` or `end`
        (Nothing, Just s)  -> (emptyStmt,
          if s > 0 then mkStateVal int jlBegin else mkStateVal int jlEnd)
        -- Otherwise, generate an if-statement to calculate `beg` at runtime
        (Nothing, Nothing) -> (varDecDef begVar scp $
          inlineIf (step ?> litInt 0) (litInt 1) (listSize vo),
          valueOf begVar)

      -- Similar to `begVal`, but if we're given a value, we have to either
      -- do nothing or add 2 based on the sign of `step`, because `end` needs
      -- to be inclusive
      (setEnd, endVal) = case (end, mbStepV) of
        (Just e, Just s)  -> (emptyStmt,
          if s > 0 then e else e `G.smartAdd` litInt 2)
        (Just e, Nothing) -> (varDecDef endVar scp $
          inlineIf (step ?> litInt 0) e (e `G.smartAdd` litInt 2),
          valueOf endVar)
        (Nothing, Just s) -> (emptyStmt,
          if s > 0 then mkStateVal int jlEnd else mkStateVal int jlBegin)
        (Nothing, Nothing) -> (varDecDef endVar scp $
          inlineIf (step ?> litInt 0) (listSize vo) (litInt 1), valueOf endVar)

      setToSlice = jlListSlice' vn vo begVal endVal step mbStepV

  block [
      setBeg,
      setEnd,
      setToSlice
    ]

jlListSlice'
  :: VS (JuliaCode JuliaVar)
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
  -> Maybe Integer
  -> MS (JuliaCode JuliaStatement)
jlListSlice' vn vo beg end step mStep = do
  vold  <- zoom lensMStoVS vo
  beg'  <- zoom lensMStoVS beg
  end'  <- zoom lensMStoVS end
  step' <- zoom lensMStoVS step
  let stepDoc = case mStep of
        (Just 1) -> empty
        _        -> colon <> RC.value step'
      theSlice = mkStateVal void (RC.value vold <> brackets (RC.value beg' <> stepDoc <> colon <> RC.value end'))
  vn &= theSlice

-- Other functionality
jlRange
  :: VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
jlRange initv finalv stepv = do
  t <- listType int
  iv <- initv
  sv <- stepv
  fv <- finalv `G.smartSub` litInt 1
  mkVal t (RC.value iv <> colon <> RC.value sv <> colon <> RC.value fv)

jlSplit :: String
jlSplit = "split"

jlPrintFunc, jlPrintLnFunc :: Doc
jlPrintFunc = text printLabel
jlPrintLnFunc = text "println"

jlParseFunc :: Label
jlParseFunc = "parse"

jlType', arrow, jlNamedArgSep :: Doc
jlType' = colon <> colon
arrow = text "->"
jlNamedArgSep = equals

jlTuple :: [String] -> String
jlTuple ts = "Tuple{" P.<> intercalate listSep ts P.<> "}"

-- Operators
jlUnaryMath :: String -> VSOp
jlUnaryMath = unOpPrec

jlPower, jlIntDiv :: String
jlPower = "^"
jlIntDiv = "÷"

-- Constants
jlPi :: Doc
jlPi = text "pi"

-- Comments
jlCmtStart, jlBlockCmtStart, jlBlockCmtEnd, jlDocCmtStart, jlDocCmtEnd :: Doc
jlCmtStart      = text "#"
jlBlockCmtStart = text "#="
jlBlockCmtEnd   = text "=#"
jlDocCmtStart   = text "\"\"\""
jlDocCmtEnd     = text "\"\"\""

-- Control structures

jlSpace :: OptionalSpace
jlSpace = OSpace {oSpace = empty}

-- | Creates a for-each loop in Julia
jlForEach
  :: (BodyElim r bod, InternalVarElim r var, ValueElim r val)
  => r var -> r val -> r bod -> Doc
jlForEach i lstVar b = vcat [
  forLabel <+> RC.variable i <+> inLabel <+> RC.value lstVar,
  indent $ RC.body b,
  jlEnd]

-- | Creates the contents of a module in Julia
jlModContents
  :: Label -> [Label] -> [MS (JuliaCode JuliaMethod)] -> FS (JuliaCode JuliaMod)
jlModContents n is = A.buildModule n (do
  lis <- getLangImports
  libis <- getLibImports
  mis <- getModuleImports
  pure $ vibcat [
    vcat (statement . li <$> lis),
    vcat (statement . li <$> sort (is P.<> libis)),
    vcat (statement . mi <$> mis)])
  (do getMainDoc)
  where mi, li :: Label -> JuliaCode JuliaStatement
        mi = modImport
        li = langImport

-- Functions
-- | Creates a function.  n is function name, pms is list of parameters, and
--   bod is body.
jlIntFunc
  :: (BodyElim r bod, ParamElim r param typ)
  => Label -> [r param] -> r bod -> Doc
jlIntFunc n pms bod = do
  vcat [jlFunc <+> text n <> parens (parameterList pms),
        indent $ RC.body bod,
        jlEnd]

jlLambda
  :: (InternalBinderElim r binder, ValueElim r val)
  => [r binder] -> r val -> Doc
jlLambda ps ex = binderList ps <+> arrow <+> RC.value ex

-- Exceptions
jlThrow :: JuliaCode JuliaVal -> Doc
jlThrow errMsg = jlThrowLabel <> parens (RC.value errMsg)

jlTryCatch :: (BodyElim r bod) => r bod -> r bod -> Doc
jlTryCatch tryB catchB = vcat [
  tryLabel,
  indent $ RC.body tryB,
  catchLabel <+> jlException,
  indent $ RC.body catchB,
  jlEnd]

jlException :: Doc
jlException = text "ErrorException"

includeLabel, importLabel :: Doc
includeLabel = text "include"
importLabel = text "import"

-- Assertions
jlAssert :: (ValueElim r val) => r val -> r val -> Doc
jlAssert condition errorMessage = vcat [
  text "@assert" <+> RC.value condition <+> RC.value errorMessage
  ]

jlMod', elseIfLabel, jlFunc, jlBegin, jlEnd, jlThrowLabel :: Doc
jlMod'        = text "module"
elseIfLabel  = text "elseif"
jlFunc       = text "function"
jlBegin      = text "begin"
jlEnd        = text "end"
jlThrowLabel = text "error" -- TODO: this hints at an underdeveloped exception system

jlParam' :: JuliaCode JuliaVar -> Doc
jlParam' v = RC.variable v <> jlType' <> type' (variableType v)

-- Type names specific to Julia (there's a lot of them)
jlIntType :: (RenderType r typ) => VS (r typ)
jlIntType = typeFromData Integer jlIntConc (text jlIntConc)

jlFloatType :: (RenderType r typ) => VS (r typ)
jlFloatType = typeFromData Float jlFloatConc (text jlFloatConc)

jlDoubleType :: (RenderType r typ) => VS (r typ)
jlDoubleType = typeFromData Double jlDoubleConc (text jlDoubleConc)

jlCharType :: (RenderType r typ) => VS (r typ)
jlCharType = typeFromData Char jlCharConc (text jlCharConc)

jlStringType :: (RenderType r typ) => VS (r typ)
jlStringType = typeFromData String jlStringConc (text jlStringConc)

jlInfileType :: (RenderType r typ) => VS (r typ)
jlInfileType = typeFromData InFile jlFile' (text jlFile')

jlOutfileType :: (RenderType r typ) => VS (r typ)
jlOutfileType = typeFromData OutFile jlFile' (text jlFile')

jlListType
  :: (TypeElim r typ, TypeString r typ, RenderType r typ)
  => VS (r typ) -> VS (r typ)
jlListType t' = do
  t <- t'
  let typeName = jlListConc P.<> "{" P.<> getTypeString t P.<> "}"
  typeFromData (List $ getCodeType t) typeName (text typeName)

jlSetType
  :: (TypeElim r typ, TypeString r typ, RenderType r typ)
  => VS (r typ) -> VS (r typ)
jlSetType t' = do
  t <- t'
  let typeName = jlSetConc P.<> "{" P.<> getTypeString t P.<> "}"
  typeFromData (Set $ getCodeType t) typeName (text typeName)

jlVoidType :: (RenderType r typ) => VS (r typ)
jlVoidType = typeFromData Void jlVoid (text jlVoid)

jlNull :: Label
jlNull = "nothing"

-- Modules
-- | Creates the text for the start of a module.
--   n is the name of the module.
jlModStart :: Label -> Doc
jlModStart n = jlMod' <+> text n

-- IO
jlPrint
  :: Bool
  -> Maybe (VS (JuliaCode JuliaVal))
  -> VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVal)
  -> MS (JuliaCode JuliaStatement)
-- Printing to console
jlPrint _ f' p' v' = do
  f <- zoom lensMStoVS $ fromMaybe (mkStateVal void empty) f' -- The file to print to
  prf <- zoom lensMStoVS p' -- The print function to use
  v <- zoom lensMStoVS v' -- The value to print
  let fl = emptyIfEmpty (RC.value f) $ RC.value f <> listSep'
  stmtFromData (RC.value prf <> parens (fl <> RC.value v))

-- jlPrint can handle lists, so don't use G.print for lists
jlOut
  ::
    ( BodySym r bod block
    , BlockSym r block stmt
    , TypeSym r typ
    , ValueSym r val typ
    , Literal r val typ
    , NumericExpression r val
    , Comparison r val
    , ScopeSym r scope
    , VariableSym r var typ
    , VariableValue r var val
    , List r val
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    , PrintFile r stmt val
    , TypeElim r typ
    , InternalIOStmt r stmt val
    )
  => Bool -> Maybe (VS (r val)) -> VS (r val) -> VS (r val) -> MS (r stmt)
jlOut newLn f printFn v = zoom lensMStoVS v >>= jlOut' . getCodeType . valueType
  where jlOut' (List _) = printSt newLn f printFn v
        jlOut' _ = G.print newLn f printFn v

jlInput
  :: VS (JuliaCode JuliaVal)
  -> VS (JuliaCode JuliaVar)
  -> MS (JuliaCode JuliaStatement)
jlInput inSrc v = v &= (v >>= jlInput' . getCodeType . variableType)
  where jlInput' Integer = jlParse jlIntConc int inSrc
        jlInput' Float = jlParse jlFloatConc float inSrc
        jlInput' Double = jlParse jlDoubleConc double inSrc
        jlInput' Boolean = jlParse CS.boolRender bool inSrc
        jlInput' String = inSrc
        jlInput' Char = jlParse jlCharConc char inSrc
        jlInput' _ = error "Attempt to read a value of unreadable type"

readLine, readLines
  :: (TypeSym r typ, ValueExpression r var val binder typ)
  => VS (r val) -> VS (r val)
readLine f = funcApp jlReadLineFunc string [f]
readLines f = funcApp jlReadLinesFunc (listType string) [f]

jlReadLine :: Doc
jlReadLine = text jlReadLineFunc

jlReadLineFunc, jlReadLinesFunc, jlCloseFunc :: Label
jlReadLineFunc = "readline"
jlReadLinesFunc = "readlines"
jlCloseFunc = "close"

jlArgs :: Label
jlArgs = "ARGS"

jlParse
  ::
    ( TypeSym r typ
    , RenderValue r var val typ
    , ValueExpression r var val binder typ
    )
  => Label -> VS (r typ) -> VS (r val) -> VS (r val)
jlParse tl tp v = let
  typeLabel = mkStateVal void (text tl)
  in funcApp jlParseFunc tp [typeLabel, v]

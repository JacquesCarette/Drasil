-- | The logic to render Julia code is contained in this module
module Drasil.GProc.LanguageRenderer.JuliaRenderer (
  -- * Julia Code Configuration -- defines syntax of all Julia code
  jlProg, jlName, jlVersion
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
import Drasil.Shared.Helpers (vibcat, toCode, toState, onStateValue,
  on2StateValues, onStateList, emptyIfEmpty)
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

instance ProcProg JuliaProg JuliaFile JuliaMod JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaBlock JuliaStatement JuliaVar JuliaScope JuliaVal JuliaBinder JuliaType

instance ProgramSym JuliaProg JuliaFile where
  prog n st files = do
    fs <- mapM (zoom lensGStoFS) files
    modify revFiles
    pure $ (JLProg . progD n st) (fmap jlFile fs)

instance CommonRenderSym JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaBlock JuliaStatement JuliaVar JuliaScope JuliaVal JuliaBinder JuliaType
instance ProcRenderSym JuliaFile JuliaMod JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaBlock JuliaStatement JuliaVar JuliaScope JuliaVal JuliaBinder JuliaType

instance FileSym JuliaFile JuliaMod where
  fileDoc m = do
    modify (setFileType Combined)
    A.fileDoc jlExt m
  docMod = A.docMod jlExt

instance RenderFile JuliaFile JuliaMod JuliaStatement where
  commentedMod fl' cmt' = do
    fl <- fl'
    JLFile . R.commentedMod (jlFile fl) <$> cmt'

  fileFromData = A.fileFromData (\f -> JLFile . fileD f . jlMod)

instance ImportSym JuliaStatement where
  langImport n = let modName = text n
    in JLStmt $ importLabel <+> modName
  modImport n = let modName = text n
                    fileName = text $ n P.<> ('.' : jlExt)
    in JLStmt $ vcat [includeLabel <> parens (doubleQuotes fileName),
                      importLabel <+> text "." <> modName]

instance BodySym JuliaBody JuliaBlock where
  body = onStateList (JLBody . R.body . fmap jlBlock)

  addComments s = fmap (JLBody . R.addComments s jlCmtStart . jlBody)

instance RenderBody JuliaBody where
  multiBody = fmap JLBody . G.multiBody

instance BodyElim JuliaBody where
  body = jlBody

instance BlockSym JuliaBlock JuliaStatement where
  block = fmap JLBlock . G.block

instance RenderBlock JuliaBlock where
  multiBlock = fmap JLBlock . G.multiBlock

instance BlockElim JuliaBlock where
  block = jlBlock

instance TypeSym JuliaType where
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

instance TypeElim JuliaType where
  getCodeType = cType . jlType

instance TypeString JuliaType where
  getTypeString = typeString . jlType

instance InternalTypeElim JuliaType where
  type' = typeDoc . jlType

instance RenderType JuliaType where
  multiType ts = do
    typs <- sequence ts
    let mt = jlTuple $ getTypeString <$> typs
    typeFromData Void mt (text mt)
  typeFromData t s d = pure $ JLType $ td t s d

instance ScopeSym JuliaScope where
  global = JLScp $ sd Global
  mainFn = global
  local = JLScp G.local

instance ScopeElim JuliaScope where
  scopeData = id

instance VariableSym JuliaVar JuliaType where
  var = G.var
  constant = var
  extVar l n t = modify (addModuleImportVS l) >> CS.extVar l n t

instance VariableElim JuliaVar JuliaType where
  variableName = varName . jlVar
  variableType = JLType . varType . jlVar

instance InternalVarElim JuliaVar where
  variableBind = varBind . jlVar
  variable = varDoc . jlVar

instance RenderVariable JuliaVar JuliaType where
  varFromData b n t' d = do
    t <- t'
    toState $ (JLVar .: vard b n) (jlType t) d

instance ValueSym JuliaVal JuliaType where
  valueType = JLType . valType . jlVal

instance Argument JuliaVal where
  pointerArg = id

instance Literal JuliaVal JuliaType where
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

instance MathConstant JuliaVal where
  pi :: VS (JuliaVal)
  pi = mkStateVal double jlPi

instance VariableValue JuliaVar JuliaVal where
  valueOf = G.valueOf

instance CommandLineArgs JuliaVal where
  arg n = G.arg (litInt $ n+1) argsList
  argsList = G.argsList jlArgs
  argExists = CP.argExists

instance NumericExpression JuliaVal where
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

instance BooleanExpression JuliaVal where
  (?!) = typeUnExpr C.notOp bool
  (?&&) = typeBinExpr C.andOp bool
  (?||) = typeBinExpr C.orOp bool

instance Comparison JuliaVal where
  (?<) = typeBinExpr G.lessOp bool
  (?<=) = typeBinExpr G.lessEqualOp bool
  (?>) = typeBinExpr G.greaterOp bool
  (?>=) = typeBinExpr G.greaterEqualOp bool
  (?==) = typeBinExpr G.equalOp bool
  (?!=) = typeBinExpr G.notEqualOp bool

instance ValueExpression JuliaVar JuliaVal JuliaBinder JuliaType where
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

instance RenderValue JuliaVar JuliaVal JuliaType where
  inputFunc = mkStateVal string (jlReadLine <> parens empty)
  printFunc = mkStateVal void jlPrintFunc
  printLnFunc = mkStateVal void jlPrintLnFunc
  printFileFunc _ = mkStateVal void empty
  printFileLnFunc _ = mkStateVal void empty

  cast = jlCast

  call = G.call jlNamedArgSep

  valFromData p i t' d = do
    t <- t'
    toState $ (JLVal .: vd p i) (jlType t) d

instance ValueElim JuliaVal where
  valuePrec = valPrec . jlVal
  valueInt = valInt . jlVal
  value = val . jlVal

instance IndexTranslator JuliaVal where
  intToIndex = CP.intToIndex'
  indexToInt = CP.indexToInt'

instance Reference JuliaVal where
  makeRef = id
  maybeDeref = id

instance Array JuliaVar JuliaVal where
  arrayElem = A.arrayElem
  arrayLength = listSize
  arrayCopy arr = let
    arrTp = onStateValue valueType arr
    in funcApp "copy" arrTp [arr]

instance List JuliaVal where
  listSize = CS.listSize jlListSize
  listAccess = G.listAccess
  listAccessFromEnd v n = do
    v' <- v
    n' <- n
    let t = innerType $ pure $ valueType v'
        idx = case RC.valueInt n' of
          Just 0  -> text "end"
          _       -> text "end" <+> text "-" <+> RC.value n'
    mkStateVal t (RC.value v' <> brackets idx)
  indexOf = jlIndexOf

instance ListStatement JuliaStatement JuliaVal where
  listAdd = A.listAdd jlListAdd
  listAppend = A.listAppend jlListAppend
  listSet = CP.listSet

instance Set JuliaVal where
  contains s e = funcApp "in" bool [e, s]
  setAdd s e = funcApp "push!" void [s, e]
  setRemove s e = funcApp "delete!" void [s, e]
  setUnion a b = funcApp "union!" void [a, b]

instance NativeVectorType JuliaType where
  vecType = listType

instance NativeVector JuliaVal JuliaType where
  litVec = litList
  vecScale = binExpr G.multOp
  vecAdd   = binExpr G.plusOp
  vecIndex = G.listAccess
  vecDot a b = libFuncApp "LinearAlgebra" "dot" double [a, b]
  vecMag a   = libFuncApp "LinearAlgebra" "norm" double [a]
  vecUnit a  = a #/ vecMag a

instance InternalList JuliaBlock JuliaVar JuliaVal where
  listSlice' b e s vn vo = jlListSlice vn vo b e (fromMaybe (litInt 1) s)

instance InternalListFunc JuliaVal JuliaType where
  listAccessFunc = CS.listAccessFunc

instance BinderSym JuliaBinder JuliaType where
  binder nm tp = (JLBind . bindFormD nm) <$> fmap jlType tp

instance BinderElim JuliaBinder JuliaType where
  binderName = bindName . jlBind
  binderType = JLType . bindType . jlBind

instance InternalBinderElim JuliaBinder where
  binderElim = text . bindName . jlBind

instance RenderFunction JuliaType where
  funcFromData d = onStateValue $ (`fd` d) . jlType

instance FunctionElim JuliaType where
  functionType = JLType . fType

instance InternalAssignStmt JuliaStatement JuliaVar JuliaVal where
  multiAssign = CP.multiAssign id

instance InternalIOStmt JuliaStatement JuliaVal where
  printSt = jlPrint

instance InternalControlStmt JuliaStatement JuliaVal where
  multiReturn = CP.multiReturn id

instance RenderStatement JuliaStatement where
  loopStmt s' = do
    s <- s'
    stmtFromData (preStatement s)

instance StatementElim JuliaStatement where
  statement = preStatement
  preStatement = jlStmt

instance EmptyStatement JuliaStatement where
  emptyStmt = stmtFromData empty

instance MultiStatement JuliaStatement where
  multi = onStateList (JLStmt . vcat . fmap jlStmt)

instance ValueStatement JuliaStatement JuliaVal where
  valStmt v' = do
    v <- zoom lensMStoVS v'
    stmtFromData (RC.value v)

instance AssignStatement JuliaStatement JuliaVar JuliaVal where
  assign = jlAssign
  (&-=) = jlSubAssign
  (&+=) = jlIncrement
  (&++) = M.increment1
  (&--) = M.decrement1

instance DeclStatement JuliaBody JuliaStatement JuliaVar JuliaScope JuliaVal where
  varDec v scp = CS.varDecDef (jlScp) v scp Nothing
  varDecDef v scp e = CS.varDecDef (jlScp) v scp (Just e)
  setDec = varDec
  setDecDef = varDecDef
  listDec _ = CP.listDec
  listDecDef = CP.listDecDef
  arrayDec = M.arrayDecAsList
  arrayDecDef = listDecDef
  constDecDef = jlConstDecDef
  funcDecDef vr' scp ps b = do
    vr <- zoom lensMStoVS vr'
    G.varDecInit (jlScp) vr scp
    s <- M.get
    f <- function (variableName vr) private (pure $ variableType vr) (param <$> ps) b
    modify (L.set currParameters (s ^. currParameters))
    stmtFromData (RC.method f)

instance PrintConsole JuliaStatement JuliaVal where
  print      = jlOut False Nothing printFunc
  printLn    = jlOut True  Nothing printLnFunc
  printStr   = jlOut False Nothing printFunc   . litString
  printStrLn = jlOut True  Nothing printLnFunc . litString

instance ReadConsole JuliaStatement JuliaVar where
  getInput = jlInput inputFunc
  discardInput = valStmt inputFunc

instance FileHandling JuliaStatement JuliaVar JuliaVal where
  openFileR f n = f &= CP.openFileR' n
  openFileW f n = f &= CP.openFileW' n
  openFileA f n = f &= CP.openFileA' n
  closeFile f = valStmt $ funcApp jlCloseFunc void [f]

instance PrintFile JuliaStatement JuliaVal where
  printFile f      = jlOut False (Just f) printFunc
  printFileLn f    = jlOut True (Just f) printLnFunc
  printFileStr f   = printFile   f . litString
  printFileStrLn f = printFileLn f . litString

instance ReadFile JuliaStatement JuliaVar JuliaVal where
  getFileInput f = jlInput (readLine f)
  discardFileInput f = valStmt (readLine f)
  getFileInputLine = getFileInput
  discardFileLine = discardFileInput
  getFileInputAll f v = v &= readLines f

instance StringStatement JuliaStatement JuliaVar JuliaVal where
  stringSplit d vnew s = vnew &= funcApp jlSplit (listType string) [s, litString [d]]
  stringListVals = M.stringListVals
  stringListLists = M.stringListLists

instance FuncAppStatement JuliaStatement JuliaVar JuliaVal where
  inOutCall = CP.inOutCall funcApp
  extInOutCall m = CP.inOutCall (extFuncApp m)

instance CommentStatement JuliaStatement where
  comment c = stmtFromData (R.comment c jlCmtStart)

instance ControlStatement JuliaBody JuliaStatement JuliaVar JuliaVal where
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

instance VisibilitySym JuliaVisibility where

  private = JLVis empty -- Julia doesn't have private/public members
  public = JLVis empty

instance RenderVisibility JuliaVisibility where
  visibilityFromData _ = JLVis

instance VisibilityElim JuliaVisibility where
  visibility = jlVis

instance MethodTypeSym JuliaType where
  mType = zoom lensMStoVS

instance ParameterSym JuliaParam JuliaVar where
  param = G.param jlParam'
  pointerParam = param

instance RenderParam JuliaParam JuliaVar where
  paramFromData v' d = do
    v <- zoom lensMStoVS v'
    toState $ (JLParam .: pd) (jlVar v) d

instance ParamElim JuliaParam JuliaType where
  parameterName = variableName . JLVar . paramVar . jlParam
  parameterType = variableType . JLVar . paramVar . jlParam
  parameter = paramDoc . jlParam

instance MethodSym JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaVar JuliaType where
  docMain = mainFunction
  function = A.function
  mainFunction = CP.mainBody
  docFunc = G.docFunc CP.functionDoc

  inOutFunc n s = CP.inOutFunc (function n s)
  docInOutFunc n s = CP.docInOutFunc' CP.functionDoc (inOutFunc n s)

instance RenderMethod JuliaMethod JuliaStatement where
  commentedFunc cmt m = on2StateValues
    (JLMthd .: updateMthd)
    (fmap jlMthd m)
    (onStateValue R.commentedItem (fmap jlStmt cmt))
  mthdFromData _ d = pure $ JLMthd $ mthd "" d

instance ProcRenderMethod JuliaMethod JuliaVisibility JuliaParam JuliaBody JuliaType where
  intFunc _ n _ _ ps b = do
    pms <- sequence ps
    JLMthd . mthd n . jlIntFunc n pms <$> b

instance MethodElim JuliaMethod where
  method = mthdDoc . jlMthd

instance ModuleSym JuliaMod JuliaMethod where
  buildModule n is fs = jlModContents n is fs <&>
    updateModuleDoc (\m -> emptyIfEmpty m (vibcat [jlModStart n, m, jlEnd]))

instance RenderMod JuliaMod where
  modFromData n = A.modFromData n (JLMod . md n)
  updateModuleDoc f = JLMod . updateMod f . jlMod

instance ModuleElim JuliaMod where
  module' = modDoc . jlMod

instance BlockCommentSym JuliaStatement where
  blockComment lns = JLStmt $ R.blockCmt lns jlBlockCmtStart jlBlockCmtEnd
  docComment = fmap
    (\lns -> JLStmt $ R.docCmt lns jlDocCmtStart jlDocCmtEnd)

-- convenience
jlName, jlVersion :: String
jlName = "Julia"
jlVersion = "1.10.3"

stmtFromData :: Doc -> MS (JuliaStatement)
stmtFromData = pure . JLStmt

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
jlLitFloat :: (RenderValue var val typ, TypeSym typ) => Float -> VS val
jlLitFloat f = mkStateVal float (text jlFloatConc <> parens (D.float f))

jlLitList
  :: VS (JuliaType)
  -> [VS (JuliaVal)]
  -> VS (JuliaVal)
jlLitList t' es = do
  t <- t'
  let lt' = listType t'
  elems <- sequence es
  let typeDec = if null es then type' t else empty
  mkStateVal lt' (typeDec <> brackets (valueList elems))

jlCast :: VS (JuliaType)
  -> VS (JuliaVal)
  -> VS (JuliaVal)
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
  :: VS (JuliaVar)
  -> VS (JuliaVal)
  -> MS (JuliaStatement)
jlAssign vr' v' = do
  vr <- zoom lensMStoVS vr'
  v <- zoom lensMStoVS v'
  scpData <- getVarScope (variableName vr) -- Need to do global declarations
  stmtFromData (jlGlobalDec (JLScp scpData) <+> R.assign vr v)

jlSubAssign
  :: VS (JuliaVar)
  -> VS (JuliaVal)
  -> MS (JuliaStatement)
jlSubAssign vr' v' = do
  vr <- zoom lensMStoVS vr'
  v <- zoom lensMStoVS v'
  scpData <- getVarScope (variableName vr) -- Need to do global declarations
  stmtFromData (jlGlobalDec (JLScp scpData) <+> R.subAssign vr v)

jlIncrement
  :: VS (JuliaVar)
  -> VS (JuliaVal)
  -> MS (JuliaStatement)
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
  :: VS (JuliaVar)
  -> JuliaScope
  -> VS (JuliaVal)
  -> MS (JuliaStatement)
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
    ( ValueSym val typ
    , IndexTranslator val
    , ValueExpression var val binder typ
    , BinderSym binder typ
    , VariableSym var typ
    , VariableValue var val
    , Comparison val
    )
  => VS val
  -> VS val
  -> VS val
jlIndexOf l v = do
  v' <- v
  let t = toCode $ valueType v'
  indexToInt $ funcApp
    jlListAbsdex t [lambda [binder "x" t] (valueOf (var "x" t) ?== v), l]

-- List slicing in Julia.  See HelloWorld.jl to see the full suite of
-- possible outputs of this function.
jlListSlice
  :: VS (JuliaVar)
  -> VS (JuliaVal)
  -> Maybe (VS (JuliaVal))
  -> Maybe (VS (JuliaVal))
  -> VS (JuliaVal)
  -> MS (JuliaBlock)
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
  :: VS (JuliaVar)
  -> VS (JuliaVal)
  -> VS (JuliaVal)
  -> VS (JuliaVal)
  -> VS (JuliaVal)
  -> Maybe Integer
  -> MS (JuliaStatement)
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
  :: VS (JuliaVal)
  -> VS (JuliaVal)
  -> VS (JuliaVal)
  -> VS (JuliaVal)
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
  :: (BodyElim bod, InternalVarElim var, ValueElim val)
  => var -> val -> bod -> Doc
jlForEach i lstVar b = vcat [
  forLabel <+> RC.variable i <+> inLabel <+> RC.value lstVar,
  indent $ RC.body b,
  jlEnd]

-- | Creates the contents of a module in Julia
jlModContents
  :: Label -> [Label] -> [MS (JuliaMethod)] -> FS (JuliaMod)
jlModContents n is = A.buildModule n (do
  lis <- getLangImports
  libis <- getLibImports
  mis <- getModuleImports
  pure $ vibcat [
    vcat (statement . li <$> lis),
    vcat (statement . li <$> sort (is P.<> libis)),
    vcat (statement . mi <$> mis)])
  (do getMainDoc)
  where mi, li :: Label -> JuliaStatement
        mi = modImport
        li = langImport

-- Functions
-- | Creates a function.  n is function name, pms is list of parameters, and
--   bod is body.
jlIntFunc
  :: (BodyElim bod, ParamElim param typ)
  => Label -> [param] -> bod -> Doc
jlIntFunc n pms bod = do
  vcat [jlFunc <+> text n <> parens (parameterList pms),
        indent $ RC.body bod,
        jlEnd]

jlLambda
  :: (InternalBinderElim binder, ValueElim val)
  => [binder] -> val -> Doc
jlLambda ps ex = binderList ps <+> arrow <+> RC.value ex

-- Exceptions
jlThrow :: JuliaVal -> Doc
jlThrow errMsg = jlThrowLabel <> parens (RC.value errMsg)

jlTryCatch :: (BodyElim bod) => bod -> bod -> Doc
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
jlAssert :: (ValueElim val) => val -> val -> Doc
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

jlParam' :: JuliaVar -> Doc
jlParam' v = RC.variable v <> jlType' <> type' (variableType v)

-- Type names specific to Julia (there's a lot of them)
jlIntType :: (RenderType typ) => VS typ
jlIntType = typeFromData Integer jlIntConc (text jlIntConc)

jlFloatType :: (RenderType typ) => VS typ
jlFloatType = typeFromData Float jlFloatConc (text jlFloatConc)

jlDoubleType :: (RenderType typ) => VS typ
jlDoubleType = typeFromData Double jlDoubleConc (text jlDoubleConc)

jlCharType :: (RenderType typ) => VS typ
jlCharType = typeFromData Char jlCharConc (text jlCharConc)

jlStringType :: (RenderType typ) => VS typ
jlStringType = typeFromData String jlStringConc (text jlStringConc)

jlInfileType :: (RenderType typ) => VS typ
jlInfileType = typeFromData InFile jlFile' (text jlFile')

jlOutfileType :: (RenderType typ) => VS typ
jlOutfileType = typeFromData OutFile jlFile' (text jlFile')

jlListType
  :: (TypeElim typ, TypeString typ, RenderType typ)
  => VS typ -> VS typ
jlListType t' = do
  t <- t'
  let typeName = jlListConc P.<> "{" P.<> getTypeString t P.<> "}"
  typeFromData (List $ getCodeType t) typeName (text typeName)

jlSetType
  :: (TypeElim typ, TypeString typ, RenderType typ)
  => VS typ -> VS typ
jlSetType t' = do
  t <- t'
  let typeName = jlSetConc P.<> "{" P.<> getTypeString t P.<> "}"
  typeFromData (Set $ getCodeType t) typeName (text typeName)

jlVoidType :: (RenderType typ) => VS typ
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
  -> Maybe (VS (JuliaVal))
  -> VS (JuliaVal)
  -> VS (JuliaVal)
  -> MS (JuliaStatement)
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
    ( BodySym bod block
    , BlockSym block stmt
    , TypeSym typ
    , ValueSym val typ
    , Literal val typ
    , NumericExpression val
    , Comparison val
    , ScopeSym scope
    , VariableSym var typ
    , VariableValue var val
    , List val
    , MultiStatement stmt
    , DeclStatement bod stmt var scope val
    , AssignStatement stmt var val
    , ControlStatement bod stmt var val
    , PrintConsole stmt val
    , PrintFile stmt val
    , TypeElim typ
    , InternalIOStmt stmt val
    )
  => Bool -> Maybe (VS val) -> VS val -> VS val -> MS stmt
jlOut newLn f printFn v = zoom lensMStoVS v >>= jlOut' . getCodeType . valueType
  where jlOut' (List _) = printSt newLn f printFn v
        jlOut' _ = G.print newLn f printFn v

jlInput
  :: VS (JuliaVal)
  -> VS (JuliaVar)
  -> MS (JuliaStatement)
jlInput inSrc v = v &= (v >>= jlInput' . getCodeType . variableType)
  where jlInput' Integer = jlParse jlIntConc int inSrc
        jlInput' Float = jlParse jlFloatConc float inSrc
        jlInput' Double = jlParse jlDoubleConc double inSrc
        jlInput' Boolean = jlParse CS.boolRender bool inSrc
        jlInput' String = inSrc
        jlInput' Char = jlParse jlCharConc char inSrc
        jlInput' _ = error "Attempt to read a value of unreadable type"

readLine, readLines
  :: (TypeSym typ, ValueExpression var val binder typ)
  => VS val -> VS val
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
    ( TypeSym typ
    , RenderValue var val typ
    , ValueExpression var val binder typ
    )
  => Label -> VS typ -> VS val -> VS val
jlParse tl tp v = let
  typeLabel = mkStateVal void (text tl)
  in funcApp jlParseFunc tp [typeLabel, v]

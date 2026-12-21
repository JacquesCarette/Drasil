{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE DerivingVia #-}
-- | MVP renderer for logging statements.
module Drasil.Shared.LanguageRenderer.LoggingFor (LoggingRepr(..)) where

import Drasil.Shared.InterfaceCommon
import qualified Drasil.GProc.InterfaceProc as P
import qualified Drasil.GOOL.InterfaceGOOL as G
import Drasil.Shared.State

import Prelude hiding (print, break, pi, log, floor, sin, cos, tan, exp)
import Control.Lens (zoom)
import Control.Monad.State
import Data.Bifunctor (bimap)
import Drasil.Shared.CodeType (CodeType)
import Drasil.Shared.AST (FuncData)

newtype LoggingRepr a = LR {unLR :: a}

class LiftLogging u l | l -> u where
  liftLogging :: u -> l
  lowerLogging :: l -> u

instance
  ( LiftLogging u1 l1
  , LiftLogging u2 l2
  ) => LiftLogging (u1 -> u2) (l1 -> l2) where
  liftLogging k = liftLogging . k . lowerLogging
  lowerLogging k = lowerLogging . k . liftLogging

instance LiftLogging a (LoggingRepr a) where
  lowerLogging = unLR
  liftLogging = LR

instance (LiftLogging u l) => LiftLogging (State s u) (State s l) where
  liftLogging = fmap liftLogging
  lowerLogging = fmap lowerLogging

instance (LiftLogging u l) => LiftLogging (Maybe u) (Maybe l) where
  liftLogging = fmap liftLogging
  lowerLogging = fmap lowerLogging

instance {-# OVERLAPPABLE #-} (LiftLogging u l) => LiftLogging [u] [l] where
  liftLogging = fmap liftLogging
  lowerLogging = fmap lowerLogging

instance LiftLogging String String where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Integer Integer where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Char Char where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Double Double where
  liftLogging = id
  lowerLogging = id

instance LiftLogging Float Float where
  liftLogging = id
  lowerLogging = id

instance LiftLogging CodeType CodeType where
  liftLogging = id
  lowerLogging = id

instance LiftLogging FuncData FuncData where
  liftLogging = id
  lowerLogging = id

instance
  ( LiftLogging u1 l1
  , LiftLogging u2 l2
  ) => LiftLogging (u1, u2) (l1, l2) where
  liftLogging = bimap liftLogging liftLogging
  lowerLogging = bimap lowerLogging lowerLogging

-- TODO [Brandon Bosman, 06/19/2026]: This should be passed down from drasil-code
varLogFile :: (TypeSym typ, VariableSym var typ) => VS var
varLogFile = var "outfile" outfile

valLogFile
  :: (TypeSym typ, VariableSym var typ, VariableValue var val)
  => VS val
valLogFile = valueOf varLogFile

-- TODO [Brandon Bosman, 06/19/2026]: This should be passed down from drasil-code
logName :: (Literal val typ) => VS (val)
logName = litString "log.txt"

logVarUpdate
  ::
    ( FileHandling stmt var val
    , PrintFile stmt val
    , TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    , VariableElim var typ
    , Literal val typ
    )
  => VS ((LoggingRepr var)) -> [MS stmt]
logVarUpdate x =
  [ openFileA varLogFile logName
  , do
      x' <- variableName . lowerLogging <$> zoom lensMStoVS x
      printFileStr valLogFile $ "var '" <> x' <> "' assigned "
  , printFile valLogFile $ valueOf (lowerLogging x)
  , do
      modName <- zoom lensMStoFS getModuleName
      printFileStrLn valLogFile $ " in module " <> modName
  , closeFile valLogFile
  ]

instance
  ( MultiStatement stmt
  , AssignStatement stmt var val
  , FileHandling stmt var val
  , PrintFile stmt val
  , TypeSym typ
  , VariableSym var typ
  , VariableValue var val
  , VariableElim var typ
  , Literal val typ
  ) => AssignStatement (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  (&-=) = liftLogging (&-=)
  (&+=) = liftLogging (&+=)
  (&++) = liftLogging (&++)
  (&--) = liftLogging (&--)
  assign x e = liftLogging $ multi $
    assign (lowerLogging x) (lowerLogging e)
    : logVarUpdate x

instance (List val) => List (LoggingRepr val) where
  listSize = liftLogging listSize
  listAccess = liftLogging listAccess
  listAccessFromEnd = liftLogging listAccessFromEnd
  indexOf = liftLogging indexOf

instance
  (ListStatement stmt val
  ) => ListStatement (LoggingRepr stmt) (LoggingRepr val) where
  listAdd = liftLogging listAdd
  listAppend = liftLogging listAppend
  listSet = liftLogging listSet -- TODO [Brandon Bosman, 06/23/2026]: Add logging
                                -- (Can't right now because RC.value isn't exposed)

instance
  ( MultiStatement stmt
  , DeclStatement bod stmt var scope val
  , FileHandling stmt var val
  , PrintFile stmt val
  , TypeSym typ
  , VariableSym var typ
  , VariableValue var val
  , VariableElim var typ
  , Literal val typ
  ) => DeclStatement (LoggingRepr bod) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) where
  varDec = liftLogging varDec
  varDecDef vr scp vl = liftLogging $ multi $
    varDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vl)
    : logVarUpdate vr
  listDec = liftLogging listDec
  listDecDef vr scp vls = liftLogging $
    listDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vls)
  setDec = liftLogging setDec
  setDecDef vr scp vl = liftLogging $
    setDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vl)
  arrayDec = liftLogging arrayDec
  arrayDecDef vr scp vls = liftLogging $
    arrayDecDef (lowerLogging vr) (lowerLogging scp) (lowerLogging vls)
  constDecDef cnst scp vl = liftLogging $ multi $
    constDecDef (lowerLogging cnst) (lowerLogging scp) (lowerLogging vl)
    : logVarUpdate cnst
  funcDecDef = liftLogging funcDecDef

instance
  (PrintConsole stmt val
  ) => PrintConsole (LoggingRepr stmt) (LoggingRepr val) where
  print = liftLogging print
  printLn = liftLogging printLn
  printStr = liftLogging printStr
  printStrLn = liftLogging printStrLn

instance
  ( MultiStatement stmt
  , FileHandling stmt var val
  , PrintFile stmt val
  , ReadConsole stmt var
  , TypeSym typ
  , VariableSym var typ
  , VariableValue var val
  , VariableElim var typ
  , Literal val typ
  ) => ReadConsole (LoggingRepr stmt) (LoggingRepr var) where
  getInput vr = liftLogging $ multi $
    getInput (lowerLogging vr) : logVarUpdate vr
  discardInput = liftLogging discardInput

instance
  (FileHandling stmt var val)
  => FileHandling (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  openFileR = liftLogging openFileR
  openFileW = liftLogging openFileW
  openFileA = liftLogging openFileA
  closeFile = liftLogging closeFile

instance
  (PrintFile stmt val)
  => PrintFile (LoggingRepr stmt) (LoggingRepr val) where
  printFile = liftLogging printFile
  printFileLn = liftLogging printFileLn
  printFileStr = liftLogging printFileStr
  printFileStrLn = liftLogging printFileStrLn

instance
  ( MultiStatement stmt
  , FileHandling stmt var val
  , PrintFile stmt val
  , ReadFile stmt var val
  , TypeSym typ
  , VariableSym var typ
  , VariableValue var val
  , VariableElim var typ
  , Literal val typ
  ) => ReadFile (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  getFileInput file vr = liftLogging $ multi $
    getFileInput (lowerLogging file) (lowerLogging vr)
    : logVarUpdate vr
  discardFileInput = liftLogging discardFileInput
  getFileInputLine = liftLogging getFileInputLine
  discardFileLine = liftLogging discardFileLine
  getFileInputAll = liftLogging getFileInputAll

instance
  ( MultiStatement stmt
  , StringStatement stmt var val
  , FileHandling stmt var val
  , PrintFile stmt val
  , TypeSym typ
  , VariableSym var typ
  , VariableValue var val
  , VariableElim var typ
  , Literal val typ
  ) => StringStatement (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  stringSplit chr vr str  = liftLogging $
    stringSplit (lowerLogging chr) (lowerLogging vr) (lowerLogging str)
  stringListVals vrs strs  = liftLogging $
    stringListVals (lowerLogging vrs) (lowerLogging strs)
  stringListLists vrs strs = liftLogging $ multi $
    stringListLists (lowerLogging vrs) (lowerLogging strs)
    : concatMap logVarUpdate vrs

-- SharedProg Boilerplate

instance
  (VariableSym var typ
  ) => VariableSym (LoggingRepr var) (LoggingRepr typ) where
  var = liftLogging var
  constant = liftLogging constant
  extVar = liftLogging extVar

instance
  (TypeSym typ
  ) => TypeSym (LoggingRepr typ) where
  bool = liftLogging bool
  int = liftLogging int
  float = liftLogging float
  double = liftLogging double
  char = liftLogging char
  string = liftLogging string
  infile = liftLogging infile
  outfile = liftLogging outfile
  referenceType = liftLogging referenceType
  listType = liftLogging listType
  setType = liftLogging setType
  arrayType = liftLogging arrayType
  innerType = liftLogging innerType
  funcType = liftLogging funcType
  void = liftLogging void

instance
  (TypeElim typ
  ) => TypeElim (LoggingRepr typ) where
  getCodeType = liftLogging getCodeType

instance
  (TypeString typ
  ) => TypeString (LoggingRepr typ) where
  getTypeString = liftLogging getTypeString

instance
  (ValueSym val typ
  ) => ValueSym (LoggingRepr val) (LoggingRepr typ) where
  valueType = liftLogging valueType

instance
  (EmptyStatement stmt
  ) => EmptyStatement (LoggingRepr stmt) where
  emptyStmt = liftLogging emptyStmt

instance
  (MultiStatement stmt
  ) => MultiStatement (LoggingRepr stmt) where
  multi = liftLogging multi

instance
  (ValueStatement stmt val
  ) => ValueStatement (LoggingRepr stmt) (LoggingRepr val) where
  valStmt = liftLogging valStmt

instance
  (Argument val
  ) => Argument (LoggingRepr val) where
  pointerArg = liftLogging pointerArg

instance
  (Reference val
  ) => Reference (LoggingRepr val) where
  makeRef = liftLogging makeRef
  maybeDeref = liftLogging maybeDeref

instance
  (Array var val
  ) => Array (LoggingRepr var) (LoggingRepr val) where
  arrayElem = liftLogging arrayElem
  arrayLength = liftLogging arrayLength
  arrayCopy = liftLogging arrayCopy

instance
  (BinderSym binder typ
  ) => BinderSym (LoggingRepr binder) (LoggingRepr typ) where
  binder = liftLogging binder

instance
  (BooleanExpression val
  ) => BooleanExpression (LoggingRepr val) where
  (?!) = liftLogging (?!)
  (?&&) = liftLogging (?&&)
  (?||) = liftLogging (?||)

instance
  (CommandLineArgs val
  ) => CommandLineArgs (LoggingRepr val) where
  arg = liftLogging arg
  argsList = liftLogging argsList
  argExists = liftLogging argExists

instance
  (CommentStatement stmt
  ) => CommentStatement (LoggingRepr stmt) where
  comment = liftLogging comment

instance
  (Comparison val
  ) => Comparison (LoggingRepr val) where
  (?<) = liftLogging (?<)
  (?<=) = liftLogging (?<=)
  (?>) = liftLogging (?>)
  (?>=) = liftLogging (?>=)
  (?==) = liftLogging (?==)
  (?!=) = liftLogging (?!=)

instance
  (BlockSym block stmt
  ) => BlockSym (LoggingRepr block) (LoggingRepr stmt) where
  block = liftLogging block

instance
  (BodySym bod block
  ) => BodySym (LoggingRepr bod) (LoggingRepr block) where
  body = liftLogging body
  addComments = liftLogging addComments

instance
  (ControlStatement bod stmt var val
  ) => ControlStatement (LoggingRepr bod) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  break = liftLogging break
  continue = liftLogging continue
  returnStmt = liftLogging returnStmt
  throw = liftLogging throw
  ifCond = liftLogging ifCond
  switch = liftLogging switch
  ifExists = liftLogging ifExists
  for = liftLogging for
  forRange = liftLogging forRange
  forEach = liftLogging forEach
  while = liftLogging while
  tryCatch = liftLogging tryCatch
  assert = liftLogging assert

instance
  (ScopeSym scope
  ) => ScopeSym (LoggingRepr scope) where
  global = liftLogging global
  mainFn = liftLogging mainFn
  local = liftLogging local

instance
  (FuncAppStatement stmt var val
  ) => FuncAppStatement (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  inOutCall = liftLogging inOutCall
  extInOutCall = liftLogging extInOutCall

instance
  (InternalList block var val
  ) => InternalList (LoggingRepr block) (LoggingRepr var) (LoggingRepr val) where
  listSlice' = liftLogging listSlice'

instance
  (Literal val typ
  ) => Literal (LoggingRepr val) (LoggingRepr typ) where
  litTrue = liftLogging litTrue
  litFalse = liftLogging litFalse
  litChar = liftLogging litChar
  litDouble = liftLogging litDouble
  litFloat = liftLogging litFloat
  litInt = liftLogging litInt
  litString = liftLogging litString
  litArray = liftLogging litArray
  litList = liftLogging litList
  litSet = liftLogging litSet

instance
  (MathConstant val
  ) => MathConstant (LoggingRepr val) where
  pi = liftLogging pi

instance
  (ParameterSym param var
  ) => ParameterSym (LoggingRepr param) (LoggingRepr var) where
  param = liftLogging param
  pointerParam = liftLogging pointerParam

instance
  (VisibilitySym vis
  ) => VisibilitySym (LoggingRepr vis) where
  private = liftLogging private
  public = liftLogging public

instance
  (MethodSym mthd vis param bod var typ
  ) => MethodSym (LoggingRepr mthd) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr var) (LoggingRepr typ) where
  docMain = liftLogging docMain
  function = liftLogging function
  mainFunction = liftLogging mainFunction
  docFunc = liftLogging docFunc
  inOutFunc = liftLogging inOutFunc
  docInOutFunc = liftLogging docInOutFunc

instance
  (NumericExpression val
  ) => NumericExpression (LoggingRepr val) where
  (#~) = liftLogging (#~)
  (#/^) = liftLogging (#/^)
  (#|) = liftLogging (#|)
  (#+) = liftLogging (#+)
  (#-) = liftLogging (#-)
  (#*) = liftLogging (#*)
  (#/) = liftLogging (#/)
  (#%) = liftLogging (#%)
  (#^) = liftLogging (#^)
  log = liftLogging log
  ln = liftLogging ln
  exp = liftLogging exp
  sin = liftLogging sin
  cos = liftLogging cos
  tan = liftLogging tan
  csc = liftLogging csc
  sec = liftLogging sec
  cot = liftLogging cot
  arcsin = liftLogging arcsin
  arccos = liftLogging arccos
  arctan = liftLogging arctan
  floor = liftLogging floor
  ceil = liftLogging ceil

instance (Set val) => Set (LoggingRepr val) where
  contains = liftLogging contains
  setAdd = liftLogging setAdd
  setRemove = liftLogging setRemove
  setUnion = liftLogging setUnion

instance
  (ValueExpression var val binder typ
  ) => ValueExpression (LoggingRepr var) (LoggingRepr val) (LoggingRepr binder) (LoggingRepr typ) where
  inlineIf = liftLogging inlineIf
  funcAppMixedArgs = liftLogging funcAppMixedArgs
  extFuncAppMixedArgs = liftLogging extFuncAppMixedArgs
  libFuncAppMixedArgs = liftLogging libFuncAppMixedArgs
  lambda = liftLogging lambda
  notNull = liftLogging notNull

instance
  (VariableElim var typ
  ) => VariableElim (LoggingRepr var) (LoggingRepr typ) where
  variableName = liftLogging variableName
  variableType = liftLogging variableType

instance
  (VariableValue var val
  ) => VariableValue (LoggingRepr var) (LoggingRepr val) where
  valueOf = liftLogging valueOf

instance
  (IndexTranslator val
  ) => IndexTranslator (LoggingRepr val) where
  intToIndex = liftLogging intToIndex
  indexToInt = liftLogging indexToInt

instance
  (NativeVectorType typ
  ) => NativeVectorType (LoggingRepr typ) where
  vecType = liftLogging vecType

instance
  (NativeVector val typ
  ) => NativeVector (LoggingRepr val) (LoggingRepr typ) where
  litVec = liftLogging litVec
  vecScale = liftLogging vecScale
  vecAdd = liftLogging vecAdd
  vecIndex = liftLogging vecIndex
  vecDot = liftLogging vecDot
  vecMag = liftLogging vecMag
  vecUnit = liftLogging vecUnit

-- GProc

instance
  (P.ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ
  ) => P.ProcProg (LoggingRepr prg) (LoggingRepr file) (LoggingRepr mod) (LoggingRepr mthd) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr block) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) (LoggingRepr binder) (LoggingRepr typ)

instance
  (P.ModuleSym mod mthd
  ) => P.ModuleSym (LoggingRepr mod) (LoggingRepr mthd) where
  buildModule = liftLogging P.buildModule

instance
  (P.FileSym file mod
  ) => P.FileSym (LoggingRepr file) (LoggingRepr mod) where
  fileDoc = liftLogging P.fileDoc
  docMod = liftLogging P.docMod

instance
  (P.ProgramSym prg file
  ) => P.ProgramSym (LoggingRepr prg) (LoggingRepr file) where
  prog = liftLogging P.prog

-- GOOL

instance
  (G.OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
  ) => G.OOProg (LoggingRepr prg) (LoggingRepr file) (LoggingRepr mod) (LoggingRepr cls) (LoggingRepr stvr) (LoggingRepr mthd) (LoggingRepr attch) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr block) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) (LoggingRepr binder) (LoggingRepr typ)

instance
  (G.GetSet var val
  ) => G.GetSet (LoggingRepr var) (LoggingRepr val) where
  get = liftLogging G.get
  set = liftLogging G.set

instance
  (G.InternalValueExp var val typ
  ) => G.InternalValueExp (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  objMethodCallMixedArgs' = liftLogging G.objMethodCallMixedArgs'
  classMethodCallMixedArgs' = liftLogging G.classMethodCallMixedArgs'

instance
  (G.OOTypeSym typ
  ) => G.OOTypeSym (LoggingRepr typ) where
  obj = liftLogging G.obj

instance
  (G.OOVariableSym var val typ
  ) => G.OOVariableSym (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  classVar = liftLogging G.classVar
  classConst = liftLogging G.classConst
  classVarAccess = liftLogging G.classVarAccess
  extClassVarAccess = liftLogging G.extClassVarAccess
  instanceVarAccess = liftLogging G.instanceVarAccess

instance
  (DeclStatement (LoggingRepr bod) (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val)
  , G.OODeclStatement stmt var scope val
  ) => G.OODeclStatement (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr scope) (LoggingRepr val) where
  objDecDef = liftLogging G.objDecDef
  objDecNew = liftLogging G.objDecNew
  extObjDecNew = liftLogging G.extObjDecNew

instance
  (G.OOFuncAppStatement stmt var val
  ) => G.OOFuncAppStatement (LoggingRepr stmt) (LoggingRepr var) (LoggingRepr val) where
  selfInOutCall = liftLogging G.selfInOutCall

instance
  (G.OOValueExpression var val typ
  ) => G.OOValueExpression (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  newObjMixedArgs = liftLogging G.newObjMixedArgs
  extNewObjMixedArgs = liftLogging G.extNewObjMixedArgs
  libNewObjMixedArgs = liftLogging G.libNewObjMixedArgs

instance
  (G.SelfSym var
  ) => G.SelfSym (LoggingRepr var) where
  self = liftLogging G.self

instance
  (G.OOFunctionSym val typ
  ) => G.OOFunctionSym (LoggingRepr val) (LoggingRepr typ) where
  func = liftLogging G.func
  objAccess = liftLogging G.objAccess

instance
  (G.ObserverPattern stmt typ
  ) => G.ObserverPattern (LoggingRepr stmt) (LoggingRepr typ) where
  notifyObservers = liftLogging G.notifyObservers

instance
  (G.AttachmentSym attch
  ) => G.AttachmentSym (LoggingRepr attch) where
  classLevel = liftLogging G.classLevel
  instanceLevel = liftLogging G.instanceLevel

instance
  (G.OOMethodSym mthd attch vis param bod var val typ
  ) => G.OOMethodSym (LoggingRepr mthd) (LoggingRepr attch) (LoggingRepr vis) (LoggingRepr param) (LoggingRepr bod) (LoggingRepr var) (LoggingRepr val) (LoggingRepr typ) where
  method = liftLogging G.method
  getMethod = liftLogging G.getMethod
  setMethod = liftLogging G.setMethod
  constructor = liftLogging G.constructor
  inOutMethod = liftLogging G.inOutMethod
  docInOutMethod = liftLogging G.docInOutMethod

instance
  (G.StateVarSym stvr attch vis var val
  ) => G.StateVarSym (LoggingRepr stvr) (LoggingRepr attch) (LoggingRepr vis) (LoggingRepr var) (LoggingRepr val) where
  stateVar = liftLogging G.stateVar
  stateVarDef = liftLogging G.stateVarDef
  constVar = liftLogging G.constVar

instance
  (G.ClassSym cls stvr mthd
  ) => G.ClassSym (LoggingRepr cls) (LoggingRepr stvr) (LoggingRepr mthd) where
  buildClass = liftLogging G.buildClass
  extraClass = liftLogging G.extraClass
  implementingClass = liftLogging G.implementingClass
  docClass = liftLogging G.docClass

instance
  (G.ModuleSym mod cls mthd
  ) => G.ModuleSym (LoggingRepr mod) (LoggingRepr cls) (LoggingRepr mthd) where
  buildModule = liftLogging G.buildModule

instance
  (G.FileSym file mod
  ) => G.FileSym (LoggingRepr file) (LoggingRepr mod) where
  fileDoc = liftLogging G.fileDoc
  docMod = liftLogging G.docMod

instance
  (G.ProgramSym prg file
  ) => G.ProgramSym (LoggingRepr prg) (LoggingRepr file) where
  prog = liftLogging G.prog

instance
  (G.StrategyPattern bod block var val
  ) => G.StrategyPattern (LoggingRepr bod) (LoggingRepr block) (LoggingRepr var) (LoggingRepr val) where
  runStrategy = liftLogging G.runStrategy

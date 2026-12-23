-- | GOOL PatternTest module. Various tests to make sure equating and
-- the Observer class both work.
module GOOL.PatternTest (patternTest) where

import Drasil.GOOL (GS, OOProg, MS, VS, ProgramSym(..), FileSym(..),
  BodySym(..), oneLiner, BlockSym(..), TypeSym(..), OOTypeSym(..),
  ValueStatement(valStmt), DeclStatement(..), PrintConsole(..), initObserverList,
  addObserver, VariableSym(var), ScopeSym(..), Literal(..), VariableValue(..),
  OOValueExpression(..), extNewObj, OOFunctionSym(..), GetSet(..),
  ObserverPattern(..), StrategyPattern(..), MethodSym(..), ModuleSym(..))
import Prelude hiding (return,print,log,exp,sin,cos,tan)
import GOOL.Observer (observer, observerName, printNum, x)

-- | Variables, program names, and used strings within the program.
progName, strat1, strat2, obs1Name,
  obs2Name, nName :: String
progName = "PatternTest"
strat1 = "myStrat"
strat2 = "yourStrat"
obs1Name = "obs1"
obs2Name = "obs2"
nName = "n"

-- | Initialize Observer variables.
observerType :: (OOTypeSym typ) => VS typ
observerType = obj observerName

-- | Variables used in the generated code.
n :: (TypeSym typ, VariableSym var typ) => VS var
n = var nName int
obs1, obs2 :: (OOTypeSym typ, VariableSym var typ) => VS var
obs1 = var obs1Name observerType
obs2 = var obs2Name observerType

-- | New Observer object.
newObserver :: (OOTypeSym typ, OOValueExpression var val typ) => VS val
newObserver = extNewObj observerName observerType []

-- | Creates the pattern test program.
patternTest
  ::
    ( OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
    , GetSet var val
    , StrategyPattern bod block var val
    , ObserverPattern stmt typ
  ) => GS prg
patternTest = prog progName "" [fileDoc (buildModule progName []
  [patternTestMainMethod] []), observer]

-- | Creates the main function for PatternTest.
patternTestMainMethod
  :: forall prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ.
    ( OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
    , GetSet var val
    , StrategyPattern bod block var val
    , ObserverPattern stmt typ
  ) => MS mthd
patternTestMainMethod = mainFunction (body [block [
  varDec n mainFn],

  runStrategy strat1
    [(strat1, oneLiner $ printStrLn strat1),
     (strat2, oneLiner $ printStrLn strat2)]
    (Just $ litInt 3) (Just n),

  block [
    varDecDef obs1 mainFn newObserver,
    varDecDef obs2 mainFn newObserver],

  block [
    initObserverList observerType [valueOf obs1] mainFn,
    addObserver (valueOf obs2),
    notifyObservers ((func @val) printNum void []) observerType],

  block [
    valStmt $ set (valueOf obs1) x (litInt 10),
    print $ get (valueOf obs1) x]])

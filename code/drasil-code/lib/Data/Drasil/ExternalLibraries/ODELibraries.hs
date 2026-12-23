-- | Define and collect information about ODEs and ODE solvers from various libraries.
module Data.Drasil.ExternalLibraries.ODELibraries (
  -- * SciPy Library (Python)
  scipyODEPckg,
  -- * Oslo Library (C#)
  osloPckg, arrayVecDepVar,
  -- * Apache Commons (Java)
  apacheODEPckg,
  -- * Odeint (C++)
  odeintPckg, diffCodeChunk,
  odeInfoChunks
) where

import Control.Lens ((^.), _1, _2, over)

import Drasil.Database (HasUID(..), (+++), mkUid)
import Language.Drasil (HasSymbol(symbol), MayHaveUnit(getUnit),
  HasSpace(typ), Space (Actor, Natural, Real, Void, Boolean, String, Array,
  Vect, Reference), compoundPhrase, nounPhrase, nounPhraseSP,
  label, sub, Idea(getA), NamedIdea(term), Stage(..), Definition (defn), (+:+),
  Sentence (S), DefinedQuantityDict, dqdWr, sy, idx, matrix, ($+), int, str)
import Language.Drasil.Expr.Development (UFunc(MakeRef))

import Drasil.Code.CodeExpr.Class (field)
import Drasil.Code.CodeExpr.Lang (CodeExpr, CodeExprF(..))
import Drasil.Code.CodeVar (CodeVarChunk (..), CodeFuncChunk, quantvar, quantfunc,
  listToArray, implVar, implVar', implVarAU)
import Language.Drasil.Chunk.NamedArgument (NamedArgument, narg)
import Language.Drasil.Code.Lang (Lang(..))
import Language.Drasil.Code.ExternalLibrary
import Language.Drasil.Code.ExternalLibraryCall
import Language.Drasil.Data.ODEInfo (ODEInfo(..), ODEOptions(..), ODEMethod(..))
import Language.Drasil.Data.ODELibPckg (ODELibPckg(..), mkODELib, mkODELibNoPath)
import Language.Drasil.Mod (pubStateVar, privStateVar, FuncStmt(..))

-- SciPy Library (Python)

-- | [SciPy](https://www.scipy.org/) ODE library package.
scipyODEPckg :: ODELibPckg
scipyODEPckg = mkODELibNoPath "SciPy" "1.4.1" scipyODESymbols scipyODE
  scipyCall [Python]

scipyODE :: ExternalLibrary
scipyODE = externalLib [
  mandatoryStep $ callStep $ libFunctionWithResult scipyImport
    odefunc [
      functionArg f (unnamedParam <$> [Real, Array Real])
      returnExprList] r,
  choiceStep [
    setIntegratorMethod [vode, methodArg "adams", atol, rtol],
    setIntegratorMethod [vode, methodArg "bdf", atol, rtol],
    setIntegratorMethod [lockedArg (str "dopri5"), atol, rtol]],
  mandatorySteps [callStep $ libMethod scipyImport r
      setInitVal [inlineArg Real, inlineArg Real],
    initSolListWithVal,
    solveAndPopulateWhile (libMethod scipyImport r successful []) r t
      (libMethod scipyImport r integrateStep [inlineArg Real]) yList]]

scipyCall :: ODEInfo -> ExternalLibraryCall
scipyCall info = externalLibCall [
  mandatoryStepFill $ callStepFill $ libCallFill [functionArgFill
    (unnamedParamFill <$> [indepVar info, depVar info])
    (returnExprListFill $ odeSyst info)],
  uncurry choiceStepFill (chooseMethod $ solveMethod $ odeOpts info),
  mandatoryStepsFill [callStepFill $ libCallFill $ basicArgFill
      <$> [matrix [initVal info], tInit info],
    initSolListWithValFill (solListVar info False) (matrix [initVal info]),
    solveAndPopulateWhileFill (libCallFill []) (tFinal info)
    (libCallFill [basicArgFill (field r t $+ stepSize (odeOpts info))])
    (solListVar info False)]]
  where chooseMethod Adams = (0, solveMethodFill)
        chooseMethod BDF = (1, solveMethodFill)
        chooseMethod RK45 = (2, solveMethodFill)
        solveMethodFill = callStepFill $ libCallFill $ basicArgFill
          <$> [absTol $ odeOpts info, relTol $ odeOpts info]

scipyImport :: String
scipyImport = "scipy.integrate"

atol, rtol, vode :: Argument
vode = lockedArg (str "vode")
atol = inlineNamedArg atolArg Real
rtol = inlineNamedArg rtolArg Real

methodArg :: String -> Argument
methodArg = lockedNamedArg mthdArg . str

setIntegratorMethod :: [Argument] -> Step
setIntegratorMethod = callStep . libMethod scipyImport r setIntegrator

odeT, numpyArrayT :: Space
odeT = Actor "ode"
numpyArrayT = Actor "numpyArray"

-- | Collects variables needed for SciPy's ODEs as 'DefinedQuantityDict's.
scipyODESymbols :: [DefinedQuantityDict]
scipyODESymbols = fmap dqdWr [mthdArg, atolArg, rtolArg]
  <> fmap dqdWr [r, t, y, yList, xAxis, ut, transpose]
  <> fmap dqdWr [f, odefunc, setIntegrator, setInitVal, successful, integrateStep,
  arange, odeintFunc]

mthdArg, atolArg, rtolArg :: NamedArgument
mthdArg = narg $ implVar (mkUid "method_scipy") (nounPhrase
  "chosen method for solving ODE" "chosen methods for solving ODE")
  "the chosen method for solving the ODE"
  String (label "method")
atolArg = narg $ implVar (mkUid "atol_scipy") (nounPhrase
  "absolute tolerance for ODE solution" "absolute tolerances for ODE solution")
  "the absolute tolerance for the ODE solution"
  Real (label "atol")
rtolArg = narg $ implVar (mkUid "rtol_scipy") (nounPhrase
  "relative tolerance for ODE solution" "relative tolerances for ODE solution")
  "the relative tolerance for the ODE solution"
  Real (label "rtol")

r, yList, xAxis, ut, transpose :: CodeVarChunk
r = quantvar $ implVar (mkUid "r_scipy") (nounPhrase "ODE object" "ODE objects")
  "the ODE object"
  odeT (label "r")
yList = quantvar $ implVar (mkUid "ylist_scipy")
  (nounPhrase "current ODE solution as a Python list"
    "current ODE solutions as Python lists")
  "the current ODE solution converted to a Python list"
  (Array Real) (label "y.tolist()")
xAxis = quantvar $ implVar (mkUid "x_numpy") (nounPhrase "Numpy value" "Numpy value")
  "the x-axis Numpy value"
  (Array Real) (label "x_axis")
ut = quantvar $ implVar (mkUid "ut_scipy")
  (nounPhrase "Scipy integrated value" "Scipy integrated value")
  "the Scipy integrated value"
  numpyArrayT (label "u_t")
transpose = quantvar $ implVar (mkUid "transpose_numpy")
  (nounPhrase "Numpy Array Transpose" "Numpy Array Transpose")
  "the Numpy Array Transpose"
  (Array Real) (label "u_t.T") -- (ccObjVar ut transpose) does not seem to work.

f, odefunc, setIntegrator, setInitVal, successful,
  integrateStep, arange, odeintFunc :: CodeFuncChunk
f = quantfunc $ implVar (mkUid "f_scipy") (nounPhrase "function representing ODE system"
  "functions representing ODE system") "the function representing the ODE system"
  (Array Real) (label "f")
odefunc = quantfunc $ implVar (mkUid "ode_scipy") (nounPhrase
  "function for defining an ODE for SciPy"
  "functions for defining an ODE for SciPy")
  "the function for defining an ODE for SciPy" odeT (label "ode")
setIntegrator = quantfunc $ implVar (mkUid "set_integrator_scipy") (nounPhrase
  "method for setting SciPy integrator" "methods for setting SciPy integrator")
  "the method for setting the SciPy integrator" Void (label "set_integrator")
setInitVal = quantfunc $ implVar (mkUid "set_initial_value_scipy") (nounPhrase
  "method for setting initial value for ODE for SciPy"
  "methods for setting initial value for ODE for SciPy")
  "the method for setting the initial value for the ODE for SciPy"
  Void (label "set_initial_value")
successful = quantfunc $ implVar (mkUid "successful_scipy") (nounPhrase
  "method returning True if integration is current successful"
  "methods returning True if integration is current successful")
  "the method returning True if integration is currently successful"
  Boolean (label "successful")
integrateStep = quantfunc $ implVar (mkUid "integrate_scipy") (nounPhrase
  "method that performs one integration step on an ODE"
  "methods that perform one integration step on an ODE")
  "the method that performs one integration step on an ODE"
  Void (label "integrate")
arange = quantfunc $ implVar (mkUid "arrange_numpy") (nounPhrase
  "method that returns evenly spaced numbers over a specified interval."
  "method that returns evenly spaced numbers over a specified interval.")
  "the method that returns evenly spaced numbers over a specified interval."
  (Array Real) (label "arange")
odeintFunc = quantfunc $ implVar (mkUid "odeint_scipy") (nounPhrase
  "method that solves a system of ODE using lsoda from the FORTRAN library odepack."
  "method that solves a system of ODE using lsoda from the FORTRAN library odepack.")
  "the method that solves a system of ODEs using lsoda from the FORTRAN library odepack."
  (Array Real) (label "odeint")

-- Oslo Library (C#)

-- | [Oslo](https://www.microsoft.com/en-us/research/project/open-solving-library-for-odes/) ODE library package.
osloPckg :: ODELibPckg
osloPckg = mkODELib "OSLO" "1.2" osloSymbols oslo osloCall
  "Microsoft.Research.Oslo.dll" [CSharp]

oslo :: ExternalLibrary
oslo = externalLib [
  mandatoryStep $ callStep $ libConstructor osloImport
    vector [inlineArg Real] initv,
  choiceStep $ (\s -> callStep $ libFunctionWithResult osloImport s odeArgs
    sol) <$> [rk547m, gearBDF],
  mandatorySteps (callStep (libMethodWithResult osloImport sol
      solveFromToStep (inlineArg <$> [Real, Real, Real]) points) :
    populateSolListOslo points sp x xTemp osloIdx)]

osloCall :: ODEInfo -> ExternalLibraryCall
osloCall info = externalLibCall [
  mandatoryStepFill $ callStepFill $ libCallFill [basicArgFill $ matrix [initVal info]],
  choiceStepFill (chooseMethod $ solveMethod $ odeOpts info) $ callStepFill $
    libCallFill [basicArgFill $ tInit info,
      functionArgFill (unnamedParamFill <$> [indepVar info, vecDepVar info]) $
        callStepFill $ libCallFill $ userDefinedArgFill <$> modifiedODESyst "arrayvec" info,
      recordArgFill [absTol $ odeOpts info, relTol $ odeOpts info]],
  mandatoryStepsFill [
    callStepFill (libCallFill $ basicArgFill
      <$> [tInit info, tFinal info, stepSize $ odeOpts info]),
    StatementF [solListVar info False] [],
    StatementF [solListVar info False] [int $ toInteger $ length $ initVal info]
    ]]
  where chooseMethod RK45 = 0
        chooseMethod BDF = 1
        chooseMethod _ = error odeMethodUnavailable

odeArgs :: [Argument]
odeArgs = [inlineArg Real, lockedArg (sy initv),
  functionArg fOslo (unnamedParam <$> [Real, vecT])
    (callStep $ constructAndReturn osloImport vector []),
  recordArg osloImport options opts [aTol, rTol]]

solT, vecT, optT :: Space
solT = Actor "IEnumerable<SolPoint>"
vecT = Actor "Vector"
optT = Actor "Options"

osloImport :: String
osloImport = "Microsoft.Research.Oslo"

-- | Collects variables needed for Oslo's ODEs as 'DefinedQuantityDict's.
osloSymbols :: [DefinedQuantityDict]
osloSymbols = fmap dqdWr [initv, opts, aTol, rTol, sol, points, sp, x, xTemp, osloIdx] <>
  fmap dqdWr [fOslo, options, vector, rk547m, gearBDF, solveFromToStep]

initv, opts, aTol, rTol, sol, points, sp, x, xTemp, osloIdx :: CodeVarChunk
initv = quantvar $ implVar (mkUid "initv_oslo") (nounPhrase
  "vector containing the initial values of the dependent variables"
  "vectors containing the initial values of the dependent variables")
  "the vector containing the initial values of the dependent variables"
  vecT (label "initv")
opts = quantvar $ implVar (mkUid "opts_oslo") (nounPhrase
  "record containing options for ODE solving"
  "records containing options for ODE solving")
  "the record containing options for ODE solving"
  optT (label "opts")
aTol = quantvar $ implVar (mkUid "aTol_oslo") (nounPhrase
  "absolute tolerance for ODE solution" "absolute tolerances for ODE solution")
  "the absolute tolerance for the ODE solution"
  Real (label "AbsoluteTolerance")
rTol = quantvar $ implVar (mkUid "rTol_oslo") (nounPhrase
  "relative tolerance for ODE solution" "relative tolerances for ODE solution")
  "the relative tolerance for the ODE solution"
  Real (label "RelativeTolerance")
sol = quantvar $ implVar (mkUid "sol_oslo") (nounPhrase
  "container for ODE information" "containers for ODE information")
  "the container for ODE information" solT (label "sol")
points = quantvar $ implVar (mkUid "points_oslo") (nounPhrase
  "container holding ODE solution" "containers holding ODE solution")
  "the container holding the ODE solution"
  solT (label "points")
sp = quantvar $ implVar (mkUid "sp_oslo") (nounPhrase "ODE solution point"
  "ODE solution points") "the ODE solution point"
  (Actor "SolPoint") (label "sp")
x = quantvar $ implVar (mkUid "X_oslo") (nounPhrase "dependent variable"
  "dependent variables") "the dependent variable"
  (Array Real) (label "X")
xTemp = quantvar $ implVar (mkUid "xTemp_oslo") (nounPhrase
  "temporary list for converting Oslo Vector to list"
  "temporary lists for converting Oslo Vector to list")
  "the temporary list for converting an Oslo Vector to a list"
  (Vect Real) (label "xTemp")
osloIdx = quantvar $ implVar (mkUid "idx_oslo") (nounPhrase
  "index for iterating over Oslo Vector entries"
  "indices for iterating over Oslo Vector entries")
  "the index for iterating over Oslo Vector entries"
  Natural (label "i")

-- | Oslo-specific version of 'populateSolList' that converts each
-- @Oslo.Vector@ (@sp.X@) to a @List\<double\>@ before appending it to the
-- solution list, because @Oslo.Vector@ cannot be implicitly converted to
-- @List\<double\>@.
populateSolListOslo :: CodeVarChunk -> CodeVarChunk -> CodeVarChunk
                    -> CodeVarChunk -> CodeVarChunk -> [Step]
populateSolListOslo arr el fld temp i =
  [Statement (\cdchs es -> case (cdchs, es) of
    ([s], []) -> FAsg s (Matrix [[]])
    (_,_) -> error popErr),
  Statement (\cdchs es -> case (cdchs, es) of
    ([s], [solDim]) -> FForEach el (sy arr) [FMulti
      [ FDecDef temp (Matrix [[]])
      , FFor i (int 0) solDim (int 1)
        [FAppend (sy temp) (field el fld `idx` sy i)]
      , FAppend (sy s) (sy temp)
      ]]
    (_,_) -> error popErr)]
  where popErr = "Fill for populateSolListOslo should provide one CodeChunk and one dimension Expr"

fOslo, options, vector, rk547m, gearBDF, solveFromToStep :: CodeFuncChunk
fOslo = quantfunc $ implVar (mkUid "f_oslo") (nounPhrase
  "function representing ODE system" "functions representing ODE system")
  "the function representing the ODE system"
  vecT (label "f")
options = quantfunc $ implVar (mkUid "Options_oslo") (nounPhrase
  "constructor for Options record" "constructors for Options record")
  "the constructor for the Options record"
  optT (label "Options")
vector = quantfunc $ implVar (mkUid "Vector_oslo") (nounPhrase
  "constructor for an OSLO Vector" "constructors for an OSLO Vector")
  "the constructor for an OSLO Vector"
  vecT (label "Vector")
rk547m = quantfunc $ implVar (mkUid "RK547M_oslo") (nounPhrase
  "function for initiating an ODE to be solved by Runge-Kutta method"
  "functions for initiating an ODE to be solved by Runge-Kutta method")
  "the function for initiating an ODE to be solved by the Runge-Kutta method"
  solT (label "Ode.RK547M")
gearBDF = quantfunc $ implVar (mkUid "GearBDF_oslo") (nounPhrase
  "function for initiating an ODE to be solved by Gear's BDF method"
  "functions for initiating an ODE to be solved by Gear's BDF method")
  "the function for initiating an ODE to be solved by Gear's BDF method"
  solT (label "Ode.GearBDF")
solveFromToStep = quantfunc $ implVar (mkUid "SolveFromToStep_oslo") (nounPhrase
  "method for solving an ODE given a time range"
  "methods for solving an ODE given a time range")
  "the method for solving an ODE given a time range"
  solT (label "SolveFromToStep")

vecDepVar :: ODEInfo -> CodeVarChunk
vecDepVar info = quantvar $ implVar' (dv ^. uid) (dv ^. term)
  (dv ^. defn) vecT (sub (symbol dv Implementation) (label "vec"))
  where dv = depVar info

-- Hack required because
-- | Oslo's Vector type behaves like an array, so needs to
-- be represented as one or else will hit type errors in GOOL.
arrayVecDepVar :: ODEInfo -> CodeVarChunk
arrayVecDepVar info = quantvar $ implVar' (dv +++ "vec")
  (dv ^. term) (dv ^. defn) (dv ^. typ)
  (sub (symbol dv Implementation) (label "vec"))
  where dv = listToArray $ depVar info

-- Apache Commons (Java)

-- | [Apache Commons](https://commons.apache.org/) ODE library package.
apacheODEPckg :: ODELibPckg
apacheODEPckg = mkODELib "Apache" "3.6.1" apacheODESymbols apacheODE apacheODECall
  "lib/commons-math3-3.6.1.jar" [Java]

apacheODE :: ExternalLibrary
apacheODE = externalLib [
  choiceStep [
    callStep $ libConstructorMultiReqs [apacheImport <> "nonstiff." <> adams,
      foiImp] adamsC (lockedArg (int 3) : itArgs) it,
    callStep $ libConstructorMultiReqs [apacheImport <> "nonstiff." <> dp54,
      foiImp] dp54C itArgs it],
  mandatorySteps [callStep $ libMethod foiImp it addStepHandler [
      customObjArg [shImp, siImp]
        "Class defining additional behaviour for each step of an ODE solution"
        stepHandler stepHandlerCtor (implementation sh [
          methodInfoNoReturn initMethod
            "initializes step handler with initial conditions"
            (lockedParam <$> [t0, y0, t]) [initSolListFromArrayJava y0 y0List y0El],
          methodInfoNoReturn handleStep
            "appends solution point at each ODE solution step"
            (lockedParam <$> [interpolator, isLast])
            [callStep $ libMethodWithResult siImp interpolator getInterpState
              [] curr,
            appendCurrSolFromArrayJava (sy curr) currList currEl]])],
    callStep $ libMethod foiImp it integrate (customObjArg [apacheImport <>
      fode] "Class representing an ODE system" ode odeCtor (implementation fode
        [constructorInfo odeCtor [] [],
        methodInfo getDimension "returns the ODE system dimension"
          [] "dimension of the ODE system" [fixedReturn'],
        methodInfoNoReturn computeDerivatives
          "function representation of an ODE system"
          [lockedParam t, unnamedParam (Array Real), unnamedParam (Array Real)]
          [assignArrayIndex]]) :
      [inlineArg Real, preDefinedArg currVals, inlineArg Real,
        preDefinedArg currVals]),
    assignSolFromObj stepHandler]]

apacheODECall :: ODEInfo -> ExternalLibraryCall
apacheODECall info = externalLibCall [
  choiceStepFill (chooseMethod $ solveMethod $ odeOpts info) $ callStepFill $
    libCallFill (basicArgFill . ($ odeOpts info) <$> [stepSize, stepSize, absTol, relTol]),
  mandatoryStepsFill [callStepFill $ libCallFill [
      customObjArgFill [pubStateVar $ solListVar info False] (implementationFill [
        methodInfoFill [] [initSolListFromArrayFill $ solListVar info False], methodInfoFill []
          [callStepFill $ libCallFill [], appendCurrSolFill $ solListVar info False]])],
    callStepFill $ libCallFill $ customObjArgFill
      (privStateVar <$> otherVars info)
      (implementationFill [
        constructorInfoFill (userDefinedParamFill <$> otherVars info)
          (zip (otherVars info) (sy <$> otherVars info)) [],
        methodInfoFill [] [fixedStatementFill' $ int $ toInteger $ length $ initVal info],
        methodInfoFill (unnamedParamFill . listToArray <$> [depVar info, ddep])
          [assignArrayIndexFill (listToArray ddep) (modifiedODESyst "array" info)]])
      : fmap basicArgFill [tInit info, matrix [initVal info], tFinal info,
        matrix [initVal info]],
    assignSolFromObjFill $ solListVar info False]]
  where chooseMethod Adams = 0
        chooseMethod RK45 = 1
        chooseMethod _ = error odeMethodUnavailable
        ddep = diffCodeChunk $ depVar info

itArgs :: [Argument]
itArgs = inlineArg <$> [Real, Real, Real, Real]

apacheImport, adams, dp54, foi, foiImp, sampling, sh, shImp, si, siImp, fode :: String
apacheImport = "org.apache.commons.math3.ode."
adams = "AdamsBashforthIntegrator"
dp54 = "DormandPrince54Integrator"
foi = "FirstOrderIntegrator"
foiImp = apacheImport <> foi
sampling = "sampling"
sh = "StepHandler"
shImp = apacheImport <> sampling <> "." <> sh
si = "StepInterpolator"
siImp = apacheImport <> sampling <> "." <> si
fode = "FirstOrderDifferentialEquations"

-- | Collects variables needed for Apache's ODEs as 'DefinedQuantityDict's.
apacheODESymbols :: [DefinedQuantityDict]
apacheODESymbols = fmap dqdWr [it, currVals, stepHandler, t0, y0, interpolator,
  isLast, curr, ode, y0List, y0El, currList, currEl] <> fmap dqdWr [adamsC, dp54C, stepHandlerCtor, addStepHandler,
  initMethod, handleStep, getInterpState, integrate, odeCtor, getDimension,
  computeDerivatives]

it, currVals, stepHandler, t0, y0, interpolator, isLast, curr, y0List, y0El,
  currList, currEl :: CodeVarChunk
it = quantvar $ implVar (mkUid "it_apache") (nounPhrase "integrator for solving ODEs"
  "integrators for solving ODEs") "the integrator for solving ODEs"
  (Actor foi) (label "it")
currVals = quantvar $ implVar (mkUid "curr_vals_apache") (nounPhrase
  "array holding ODE solution values for the current step"
  "arrays holding ODE solution values for the current step")
  "the array holding ODE solution values for the current step"
  (Array Real) (label "curr_vals")
stepHandler = quantvar $ implVar (mkUid "stepHandler_apache") (nounPhrase
  "ODE step handler" "ODE step handlers") "the ODE step handler"
  (Actor $ "ODE" <> sh) (label "stepHandler")
t0 = quantvar $ implVar (mkUid "t0_apache") (nounPhrase "initial time for ODE solving"
  "intial times for ODE solving") "the initial time for ODE solving"
   Real (label "t0")
y0 = quantvar $ implVar (mkUid "y0_apache") (nounPhrase
  "array of initial values for ODE solving"
  "arrays of initial values for ODE solving")
  "the array of initial values for ODE solving" (Array Real) (label "y0")
interpolator = quantvar $ implVar (mkUid "interpolator_apache") (nounPhrase
  "step interpolator for ODE solving" "step interpolator for ODE solving")
  "the step interpolator for ODE solving" (Actor si) (label "interpolator")
isLast = quantvar $ implVar (mkUid "isLast_apache") (nounPhrase
  "boolean for whether the current step is the last step"
  "booleans for whether the current step is the last step")
  "the boolean for whether the current step is the last step"
  Boolean (label "isLast")
curr = quantvar $ implVar (mkUid "curr_apache") (nounPhrase
  "ODE solution array for current step" "ODE solution arrays for current step")
  "the ODE solution array for the current step"
  (Array Real) (label "curr")
y0List = quantvar $ implVar (mkUid "y0List_apache") (nounPhrase
  "initial ODE solution list" "initial ODE solution lists")
  "the initial ODE solution converted to a Java list"
  (Vect Real) (label "y0List")
y0El = quantvar $ implVar (mkUid "y0El_apache") (nounPhrase
  "initial ODE solution value" "initial ODE solution values")
  "an initial ODE solution value" Real (label "y0El")
currList = quantvar $ implVar (mkUid "currList_apache") (nounPhrase
  "current ODE solution list" "current ODE solution lists")
  "the current ODE solution converted to a Java list"
  (Vect Real) (label "currList")
currEl = quantvar $ implVar (mkUid "currEl_apache") (nounPhrase
  "current ODE solution value" "current ODE solution values")
  "a current ODE solution value" Real (label "currEl")

adamsC, dp54C, stepHandlerCtor, addStepHandler, initMethod, handleStep,
  getInterpState, integrate, getDimension, computeDerivatives :: CodeFuncChunk
adamsC = quantfunc $ implVar (mkUid "adams_ctor_apache") (nounPhrase
  "constructor for an Adams-Bashforth integrator"
  "constructors for an Adams-Bashforth integrator")
  "the constructors for an Adams-Bashforth integrator"
  (Actor adams) (label adams)
dp54C = quantfunc $ implVar (mkUid "dp54_ctor_apache") (nounPhrase
  "constructor for a Dormand-Prince 5-4 integrator"
  "constructors for a Dormand-Prince 5-4 integrator")
  "the constructors for a Dormand-Prince 5-4 integrator"
  (Actor dp54) (label dp54)
stepHandlerCtor = quantfunc $ implVar (mkUid "StepHandler_ctor_apache") (nounPhrase
  "constructor for StepHandler" "constructors for StepHandler")
  "the constructor for StepHandler"
  (Actor $ "ODE" <> sh) (label $ "ODE" <> sh)
addStepHandler = quantfunc $ implVar (mkUid "addStepHandler_apache") (nounPhrase
  "method for adding a step handler to an integrator"
  "methods for adding a step handler to an integrator")
  "the method for adding a step handler to an integrator"
  Void (label "addStepHandler")
initMethod = quantfunc $ implVar (mkUid "init_apache") (nounPhrase
  "method to initialize step handler" "methods to initialize step handler")
  "the method to initialize the step handler" Void (label "init")
handleStep = quantfunc $ implVar (mkUid "handleStep_apache") (nounPhrase
  "method to call at each ODE step" "methods to call at each ODE step")
  "the method to call at each ODE step" Void (label "handleStep")
getInterpState = quantfunc $ implVar (mkUid "getInterpolatedState_apache") (nounPhrase
  "method for getting current state during ODE solving"
  "methods for getting current state during ODE solving")
  "the method for getting the current state during ODE solving"
  (Array Real) (label "getInterpolatedState")
integrate = quantfunc $ implVar (mkUid "integrate_apache") (nounPhrase
  "method for integrating an ODE" "methods for integrating an ODE")
  "the method for integrating an ODE" Void (label "integrate")
getDimension = quantfunc $ implVar (mkUid "getDimension_apache") (nounPhrase
  "method returning the dimension of an ODE system"
  "methods returning the dimension of an ODE system")
  "the method returning the dimension of an ODE system"
  Natural (label "getDimension")
computeDerivatives = quantfunc $ implVar (mkUid "computeDerivatives_apache") (nounPhrase
  "method encoding an ODE system" "methods encoding an ODE system")
  "the method encoding an ODE system" Void (label "computeDerivatives")

initSolListFromArrayJava :: CodeVarChunk -> CodeVarChunk -> CodeVarChunk -> Step
initSolListFromArrayJava arr temp el = Statement (\cdchs es -> case (cdchs, es) of
  ([s], []) -> FMulti
    [ FAsg s (Matrix [[]])
    , FDecDef temp (Matrix [[]])
    , FForEach el (sy arr) [FAppend (sy temp) (sy el)]
    , FAppend (sy s) (sy temp)
    ]
  _ -> error "Fill for initSolListFromArrayJava should provide one CodeChunk and no Exprs")

appendCurrSolFromArrayJava :: CodeExpr -> CodeVarChunk -> CodeVarChunk -> Step
appendCurrSolFromArrayJava arr temp el = Statement (\cdchs es -> case (cdchs, es) of
  ([s], []) -> FMulti
    [ FDecDef temp (Matrix [[]])
    , FForEach el arr [FAppend (sy temp) (sy el)]
    , FAppend (sy s) (sy temp)
    ]
  _ -> error "Fill for appendCurrSolFromArrayJava should provide one CodeChunk and no Exprs")

-- odeint (C++)

-- | [odeint](https://headmyshoulder.github.io/odeint-v2/) ODE library package.
odeintPckg :: ODELibPckg
odeintPckg = mkODELib "odeint" "v2" odeintSymbols odeint odeintCall "." [Cpp]

odeint :: ExternalLibrary
odeint = externalLib [
  choiceSteps [
    [callStep $ libConstructor (odeintImport <> "/stepper/runge_kutta_dopri5") rkdp5C [] rk,
    callStep $ libFunctionWithResult (odeintImport <> "/stepper/generation") makeControlled
      [inlineArg Real, inlineArg Real, lockedArg (sy rk)] stepper],
    [callStep $ libConstructor (odeintImport <> "/stepper/adams_bashforth") adamsBashC [] stepper]],
  mandatoryStep $ callStep $ libFunction (odeintImport <> "/integrate/integrate_const")
    integrateConst [
      lockedArg (sy stepper),
      customObjArg [] "Class representing an ODE system" ode odeCtor
        (customClass [constructorInfo odeCtor [] [],
          methodInfoNoReturn odeOp "function representation of ODE system"
            [unnamedParam (Vect Real), unnamedParam (Vect Real), lockedParam t]
            [assignArrayIndex]]),
      -- Need to declare variable holding initial value because odeint will update this variable at each step
      preDefinedArg odeintCurrVals,
      inlineArg Real, inlineArg Real, inlineArg Real,
      customObjArg []
        "Class for populating a list during an ODE solution process"
        pop popCtor (customClass [
          constructorInfo popCtor [unnamedParam (Vect Real)] [],
          methodInfoNoReturn popOp
            "appends solution point for current ODE solution step"
            [lockedParam y, lockedParam t] [appendCurrSol (sy y)]])]]

odeintCall :: ODEInfo -> ExternalLibraryCall
odeintCall info = externalLibCall [
  uncurry choiceStepsFill (chooseMethod $ solveMethod $ odeOpts info),
  mandatoryStepFill $ callStepFill $ libCallFill $
    customObjArgFill (privStateVar <$> otherVars info) (customClassFill [
      constructorInfoFill (userDefinedParamFill <$> otherVars info)
        (zip (otherVars info) (sy <$> otherVars info)) [],
      methodInfoFill [unnamedParamPBVFill $ depVar info, unnamedParamFill ddep]
        [assignArrayIndexFill ddep (odeSyst info)]]) :
    fmap basicArgFill [matrix [initVal info], tInit info, tFinal info,
      stepSize $ odeOpts info] <> [
    customObjArgFill [privStateVar $ solListVar info True]
      (customClassFill [constructorInfoFill [unnamedParamFill $ solListVar info False]
         [(solListVar info True, UnaryOp MakeRef (sy $ solListVar info False))] [],
         methodInfoFill [] [appendCurrSolFill $ solListVar info True]])]]
  where chooseMethod RK45 = (0, callStepFill . libCallFill . fmap
          basicArgFill <$> [[], [absTol $ odeOpts info, relTol $ odeOpts info]])
        chooseMethod Adams = (1, [callStepFill $ libCallFill []])
        chooseMethod _ = error odeMethodUnavailable
        ddep = diffCodeChunk $ depVar info

odeintImport, odeNameSpace, rkdp5, adamsBash :: String
odeintImport = "boost/numeric/odeint"
odeNameSpace = "boost::numeric::odeint::"
rkdp5 = odeNameSpace <> "runge_kutta_dopri5<vector<double>>"
adamsBash = odeNameSpace <> "adams_bashforth<3,vector<double>>"

popT :: Space
popT = Actor "Populate"

-- | Collects variables needed for odeint's ODEs as 'DefinedQuantityDict's.
odeintSymbols :: [DefinedQuantityDict]
odeintSymbols = fmap dqdWr [odeintCurrVals, rk, stepper, pop] <> fmap dqdWr
  [rkdp5C, makeControlled, adamsBashC, integrateConst, odeOp, popCtor,
  popOp]

odeintCurrVals, rk, stepper, pop :: CodeVarChunk
odeintCurrVals = quantvar $ implVar (mkUid "currVals_odeint") (nounPhrase
  "vector holding ODE solution values for the current step"
  "vectors holding ODE solution values for the current step")
  "the vector holding the ODE solution values for the current step"
  (Vect Real) (label "currVals")
rk = quantvar $ implVar (mkUid "rk_odeint") (nounPhrase
  "stepper for solving ODE system using Runge-Kutta-Dopri5 method"
  "steppers for solving ODE system using Runge-Kutta-Dopri5 method")
  "the stepper for solving the ODE system using the Runge-Kutta-Dopri5 method"
  (Actor rkdp5) (label "rk")
stepper = quantvar $ implVar (mkUid "stepper_odeint") (nounPhrase
  "stepper for solving ODE system" "steppers for solving ODE system")
  "the stepper for solving the ODE system" (Actor "auto") (label "stepper")
pop = quantvar $ implVar (mkUid "pop_odeint") (nounPhrase
  "object to populate ODE solution vector"
  "objects to populate ODE solution vector")
  "the object to populate the ODE solution vector" popT (label "pop")

rkdp5C, makeControlled, adamsBashC, integrateConst, odeOp, popCtor,
  popOp :: CodeFuncChunk
rkdp5C = quantfunc $ implVar (mkUid "rkdp5_odeint") (nounPhrase
  "constructor for stepper using Runge-Kutta-Dopri5 method"
  "constructors for stepper using Runge-Kutta-Dopri5 method")
  "the constructor for stepper using the Runge-Kutta-Dopri5 method"
  (Actor rkdp5) (label rkdp5)
makeControlled = quantfunc $ implVar (mkUid "make_controlled_odeint") (nounPhrase
  "function for adding error control to a stepper"
  "functions for adding error control to a stepper")
  "the function for adding error control to a stepper"
  (Actor "auto") (label $ odeNameSpace <> "make_controlled")
adamsBashC = quantfunc $ implVar (mkUid "adamsBash_odeint") (nounPhrase
  "constructor for stepper using Adams-Bashforth method"
  "constructors for stepper using Adams-Bashforth method")
  "the constructor for stepper using the Adams-Bashforth method"
  (Actor adamsBash) (label adamsBash)
integrateConst = quantfunc $ implVar (mkUid "integrate_const_odeint") (nounPhrase
  "function for integrating with a constant step size"
  "functions for integrating with a constant step size")
  "the function for integrating with a constant step size"
  Void (label $ odeNameSpace <> "integrate_const")
odeOp = quantfunc $ implVar (mkUid "ode_operator_odeint") (nounPhrase
  "method defining override for calling ODE object"
  "methods defining override for calling ODE object")
  "the method defining override for calling an ODE object"
  Void (label "operator()")
popCtor = quantfunc $ implVar (mkUid "Populate_odeint") (nounPhrase
  "constructor for Populate object for ODE solving with odeint"
  "constructors for Populate object for ODE solving with odeint")
  "the constructor for the Populate object for ODE solving with odeint"
  popT (label "Populate")
popOp = quantfunc $ implVar (mkUid "pop_operator_odeint") (nounPhrase
  "method defining override for calling Populate object"
  "methods defining override for calling Populate object")
  "the method defining override for calling a Populate object"
  Void (label "operator()")

-- 'CodeChunk's used in multiple external ODE libraries

ode, t, y :: CodeVarChunk
-- | ODE object & definition.
ode = quantvar $ implVar (mkUid "ode_obj") (nounPhrase
  "object representing an ODE system" "objects representing an ODE system")
  "the object representing an ODE system" odeObj (label "ode")
-- | Independent variable in an ODE.
t = quantvar $ implVar (mkUid "t_ode") (nounPhrase
  "current independent variable value in ODE solution"
  "current independent variable value in ODE solution")
  "the current independent variable value in the ODE solution"
  Real (label "t")
-- | Dependent variable in an ODE.
y = quantvar $ implVar (mkUid "y_ode") (nounPhrase
  "current dependent variable value in ODE solution"
  "current dependent variable value in ODE solution")
  "the current dependent variable value in the ODE solution"
  (Vect Real) (label "y")

-- | ODE object constructor.
odeCtor :: CodeFuncChunk
odeCtor = quantfunc $ implVar (mkUid "ODE_constructor") (nounPhrase
  "constructor for ODE object" "constructors for ODE object")
  "the constructor for the ODE object" odeObj (label "ODE")

-- | ODE object.
odeObj :: Space
odeObj = Actor "ODE"

-- | ODE method unavailable message.
odeMethodUnavailable :: String
odeMethodUnavailable = "Chosen ODE solving method is not available" <>
          " in chosen ODE solving library"

-- | Solution list chunk constructor. Wraps the dependent variable's type in
-- an extra 'Vect' so that the generated code declares a list-of-vectors
-- (e.g. @vector<vector<double>>@) instead of a flat list.
solListVar :: ODEInfo -> Bool -> CodeVarChunk
solListVar info isRef =
  let suffix  = "sol" <> if isRef then "ref" else ""
      np      = (if isRef then "reference to the " else "") <> "solution list"
      desc    = (if isRef then "reference to the " else "") <> "list of solutions for"
      outerTp = if isRef then Reference . Vect else Vect
  in quantvar $ implVarAU (dv +++ suffix)
    (compoundPhrase (dv ^. term) (nounPhraseSP np))
    (S desc +:+ (dv ^. defn)) (getA dv)
    (outerTp (dv ^. typ)) (symbol dv Implementation) (getUnit dv)
  where dv = depVar info

-- | Change in @X@ chunk constructor (where @X@ is a given argument).
diffCodeChunk :: CodeVarChunk -> CodeVarChunk
diffCodeChunk c = quantvar $ implVarAU (c +++ "d" )
  (compoundPhrase (nounPhraseSP "change in") (c ^. term))
  (S "the change in" +:+ (c ^. defn)) (getA c)
  (c ^. typ) (label "d" <> symbol c Implementation) (getUnit c)

-- FIXME: This is surely a hack, but I can't think of a better way right now.
-- | Some libraries use an array instead of a list to internally represent the ODE.
-- So we need a way to switch the dependent variable from list to array,
-- and the array version must have a distinct UID so it can be stored in the DB.
modifiedODESyst :: String -> ODEInfo -> [CodeExpr]
modifiedODESyst sufx info = replaceDepVar <$> odeSyst info
  where
    replaceDepVar cc@(C c) | c == depVar info ^. uid = C $ depVar info +++ ("_" <> sufx)
                           | otherwise               = cc
    replaceDepVar (AssocA a es)           = AssocA a (replaceDepVar <$> es)
    replaceDepVar (AssocB b es)           = AssocB b (replaceDepVar <$> es)
    replaceDepVar (FCall u es nes)        = FCall u (replaceDepVar <$> es)
      (over _2 replaceDepVar <$> nes)
    replaceDepVar (New u es nes)          = New u (replaceDepVar <$> es)
      (over _2 replaceDepVar <$> nes)
    replaceDepVar (Message au mu es nes)  = Message au mu (replaceDepVar <$> es)
      (over _2 replaceDepVar <$> nes)
    replaceDepVar (Case c cs)             = Case c (over _1 replaceDepVar <$> cs)
    replaceDepVar (Matrix es)             = Matrix $ fmap replaceDepVar <$> es
    replaceDepVar (UnaryOp u e)           = UnaryOp u $ replaceDepVar e
    replaceDepVar (UnaryOpB u e)          = UnaryOpB u $ replaceDepVar e
    replaceDepVar (UnaryOpVV u e)         = UnaryOpVV u $ replaceDepVar e
    replaceDepVar (UnaryOpVN u e)         = UnaryOpVN u $ replaceDepVar e
    replaceDepVar (ArithBinaryOp b e1 e2) = ArithBinaryOp b
      (replaceDepVar e1) (replaceDepVar e2)
    replaceDepVar (EqBinaryOp b e1 e2)    = EqBinaryOp b
      (replaceDepVar e1) (replaceDepVar e2)
    replaceDepVar (LABinaryOp b e1 e2)    = LABinaryOp b
      (replaceDepVar e1) (replaceDepVar e2)
    replaceDepVar (OrdBinaryOp b e1 e2)   = OrdBinaryOp b
      (replaceDepVar e1) (replaceDepVar e2)
    replaceDepVar (VVNBinaryOp b e1 e2)   = VVNBinaryOp b
      (replaceDepVar e1) (replaceDepVar e2)
    replaceDepVar (VVVBinaryOp b e1 e2)   = VVVBinaryOp b
      (replaceDepVar e1) (replaceDepVar e2)
    replaceDepVar (Operator ao dd e)      = Operator ao dd $ replaceDepVar e
    replaceDepVar e = e

-- | Collect all chunks related to a specific ODE
--
-- FIXME: HACK: Rather than being tied to 'ODEInfo', this should be tied to the
-- 'ODELibPckg', which contains the know-how of code generation for ODEs and
-- really knows which "ODEInfo-required-chunks" are necessary to add to the
-- `ChunkDB`. This currently throws more than necessary.
odeInfoChunks :: ODEInfo -> [DefinedQuantityDict]
odeInfoChunks info =
  let dv = depVar info
  in dqdWr <$> [ listToArray dv
               , arrayVecDepVar info
               , diffCodeChunk dv
               , listToArray $ diffCodeChunk dv
               , solListVar info False
               , solListVar info True
               ]

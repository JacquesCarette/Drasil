{-# LANGUAGE NoOverloadedStrings #-}
-- | GOOL test program for various OO program functionality.
-- Should run print statements, basic loops, math, and create a helper module without errors.
module HelloWorld (helloWorldOO, helloWorldProc) where

import Drasil.GOOL (VS, CS, MS, OOProg, BodySym(..), bodyStatements, oneLiner,
  BlockSym(..), listSlice, listLast, TypeSym(..), OOTypeSym(..),
  MultiStatement(multi), AssignStatement(..), (&=), DeclStatement(..),
  PrintConsole(..), ReadConsole(..), StringStatement(..), CommentStatement(..),
  ControlStatement(..), VariableSym(..), OOVariableSym(..), SelfSym(..),
  StateVarSym(..), ClassSym(..), ScopeSym(..), Literal(..), VariableValue(..),
  VisibilitySym(..), CommandLineArgs(..), AttachmentSym(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), extFuncApp, newObj, Reference(..), Array(..), List(..),
  ListStatement(..), InternalList, MethodSym(..), OOMethodSym(..), objMethodCall,
  classMethodCall, initializer, OODeclStatement(objDecDef), Set(..),
  ParameterSym(..), BinderSym(..))
import qualified Drasil.GOOL as OO (GSProgram, ProgramSym(..), FileSym(..),
  ModuleSym(..))
import Drasil.GProc (ProcProg)
import Drasil.Metadata (watermark)
import qualified Drasil.GProc as GProc (GSProgram, ProgramSym(..), FileSym(..),
  ModuleSym(..))

import Prelude hiding (return,print,log,exp,sin,cos,tan,const)
import Helper (helperOO, helperProc)

-- | Creates the HelloWorld program and necessary files.
helloWorldOO
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => OO.GSProgram r prg
helloWorldOO = OO.prog "HelloWorld" "" [OO.docMod description watermark
  ["Brooks MacLachlan"] "" $ OO.fileDoc (OO.buildModule "HelloWorld" []
  [helloWorldMainOO] [helloWorldClass]), helperOO]

-- | Creates the HelloWorld program and necessary files.
helloWorldProc
  :: (ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ)
  => GProc.GSProgram r prg
helloWorldProc = GProc.prog "HelloWorld" "" [GProc.docMod descriptionProc
  watermark
  ["Brooks MacLachlan", "Brandon Bosman", "Xinlu Yan"] "" $ GProc.fileDoc (GProc.buildModule "HelloWorld" []
  [helloWorldMainProc]), helperProc]

-- | Description of program.
description, descriptionProc :: String
description = "Tests various GOOL functions. It should run without errors."
descriptionProc = "Tests various GProc functions. It should run without errors."

-- | Variable for a list of doubles
myOtherList :: (TypeSym r typ, VariableSym r var typ) => VS (r var)
myOtherList = var "myOtherList" (listType double)

-- | Main function. Initializes variables and combines all the helper functions defined below.
helloWorldMainOO
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => MS (r mthd)
helloWorldMainOO = mainFunction (body ([ helloInitVariables, objectTests] <> listSliceTests
    <> [block [printLn $ litString "", ifCond [
      (valueOf (var "b" int) ?>= litInt 6, bodyStatements [
        varDecDef (var "dummy" string) mainFn (litString "dummy"),
        objDecDef (var "myObj" char) mainFn (litChar 'o')]),
      (valueOf (var "b" int) ?== litInt 5, helloIfBody)] helloElseBody,
      helloIfExists, helloSwitch, helloForLoop, helloWhileLoop,
      helloForEachLoop, helloTryCatch]]))

-- | Main function. Initializes variables and combines all the helper functions defined below.
helloWorldMainProc
  :: (ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ)
  => MS (r mthd)
helloWorldMainProc = mainFunction (body ([ helloInitVariables, setTests, lambdaTests] <> listSliceTests
    <> [block [printLn $ litString "", ifCond [
      (valueOf (var "b" int) ?>= litInt 6, bodyStatements [
        varDecDef (var "dummy" string) mainFn (litString "dummy")]),
      (valueOf (var "b" int) ?== litInt 5, helloIfBody)] helloElseBody,
      helloIfExists, helloSwitch, helloForLoop, helloWhileLoop,
      helloForEachLoop, helloTryCatch]]))

-- | Initialize variables used in the generated program.
helloInitVariables
  ::
    ( BlockSym r block stmt
    , TypeSym r typ
    , Literal r val typ
    , ScopeSym r scope
    , VariableSym r var typ
    , VariableValue r var val
    , Comparison r val
    , Array r var val
    , List r val
    , ListStatement r stmt val
    , Set r val
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , StringStatement r stmt var val
    , CommentStatement r stmt
    , PrintConsole r stmt val
    )
  => MS (r block)
helloInitVariables = block [comment "Initializing variables",
  varDec (var "a" int) mainFn,
  varDecDef (var "b" int) mainFn (litInt 5),
  arrayDecDef (var "arr" (arrayType int)) mainFn (litInt <$> [1..3]),
  printStr "Value of arr: ",
  printLn $ valueOf (var "arr" (arrayType int)),
  printStr "Length of arr: ",
  printLn $ arrayLength (valueOf $ var "arr" (arrayType int)),
  arrayDec 3 (litInt 0) (var "arr2" (arrayType int)) mainFn,
  arrayElem (valueOf $ var "arr2" (arrayType int)) (litInt 0) &= litInt 4,
  arrayElem (valueOf $ var "arr2" (arrayType int)) (litInt 1) &= litInt 5,
  arrayElem (valueOf $ var "arr2" (arrayType int)) (litInt 2) &= litInt 6,
  printStr "Value of arr2: ",
  printLn $ valueOf (var "arr2" (arrayType int)),
  printStr "Length of arr2: ",
  printLn $ arrayLength (valueOf $ var "arr2" (arrayType int)),
  listDecDef myOtherList mainFn [litDouble 1.0,
    litDouble 1.5],
  arrayDec 3 (litInt 0) (var "arr_copy" (arrayType int)) mainFn,
  var "arr_copy" (arrayType int) &= arrayCopy (valueOf (var "arr" (arrayType int))),
  printStr "Value of arr_copy: ",
  printLn $ valueOf (var "arr_copy" (arrayType int)),
  arrayElem (valueOf $ var "arr" (arrayType int)) (litInt 1) &= litInt 42,
  printStr "Value of arr after modifying arr: ",
  printLn $ valueOf (var "arr" (arrayType int)),
  printStr "Value of arr_copy after modifying arr: ",
  printLn $ valueOf (var "arr_copy" (arrayType int)),
  varDecDef (var "oneIndex" int) mainFn (indexOf (valueOf myOtherList) (litDouble 1.0)),
  printLn (valueOf $ var "oneIndex" int),
  var "a" int &= listSize (valueOf myOtherList),
  assert (valueOf (var "a" int) ?== litInt 2) (litString "List size should be 2"),
  listAdd (valueOf myOtherList) (litInt 2) (litDouble 2.0),
  listAppend (valueOf myOtherList) (litDouble 2.5),
  varDec (var "e" double) mainFn,
  var "e" int &= listAccess (valueOf myOtherList) (litInt 1),
  printStr "Last element of myOtherList: ",
  printLn $ listLast (valueOf myOtherList),
  printStr "Second-last element of myOtherList: ",
  printLn $ listAccessFromEnd (valueOf myOtherList) (litInt 1),
  varDecDef (var "thirdLast" int) mainFn (litInt 2),
  printStr "Third-last element of myOtherList (using a variable): ",
  printLn $ listAccessFromEnd (valueOf myOtherList) (valueOf (var "thirdLast" int)),
  listSet (valueOf myOtherList) (litInt 1) (litDouble 17.4),
  listDec 7 (var "myName" (listType string)) mainFn,
  stringSplit ' ' (var "myName" (listType string)) (litString "Brooks Mac"),
  printLn (valueOf $ var "myName" (listType string)),
  listDecDef (var "boringList" (listType bool)) mainFn
    [litFalse, litFalse, litFalse, litFalse, litFalse],
  printLn (valueOf $ var "boringList" (listType bool)),
  assert (valueOf (var "b" int) ?== litInt 5) (litString "b should be 5"),
  assert (listSize (valueOf myOtherList) ?== litInt 4) (litString "myOtherList should have 4 elements"),
  assert (valueOf (var "oneIndex" int) ?== litInt 0) (litString "oneIndex should be 0"),
  setDecDef (var "s" (setType int)) mainFn (litSet int [litInt 4, litInt 7, litInt 5]),
  assert (contains (valueOf (var "s" (setType int))) (litInt 7))
    (litString "Set s should contain 7")]

setTests
  ::
    ( BlockSym r block stmt
    , Literal r val typ
    , VariableValue r var val
    , Set r val
    , TypeSym r typ
    , VariableSym r var typ
    , AssignStatement r stmt var val
    , CommentStatement r stmt
    , PrintConsole r stmt val
    )
  => MS (r block)
setTests = block
  [ comment "Set operation tests"
  , sVar &= setAdd sVal (litInt 10)
  , sVar &= setRemove sVal (litInt 7)
  , sVar &= setUnion sVal tVal
  , printStr "Set after operations: "
  , printLn sVal
  ]
  where
    sVar = var "s" (setType int)
    sVal = valueOf sVar
    tVal = litSet int [litInt 20, litInt 30]

lambdaTests
  ::
    ( BlockSym r block stmt
    , Literal r val typ
    , VariableValue r var val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , TypeSym r typ
    , ScopeSym r scope
    , BinderSym r binder typ
    , VariableSym r var typ
    , DeclStatement r bod stmt var scope val
    , CommentStatement r stmt
    , PrintConsole r stmt val
    )
  => MS (r block)
lambdaTests = block
  [ comment "Lambda test"
  , varDecDef myLambdaVar mainFn (lambda [xBinder] (xVal #* litDouble 2.0))
  , printLn $ litString "Lambda defined successfully"
  ]
  where
    myLambdaVar = var "myLambda" (funcType [double] double)
    xBinder = binder "x" double
    xVal = valueOf (var "x" double)

objectTests
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => MS (r block)
objectTests = block [comment "Object tests",
  varDecDef (var "t1" (obj "TestClass")) mainFn (newObj (obj "TestClass") [litInt 5]),
  varDecDef (var "t2" (obj "TestClass")) mainFn (newObj (obj "TestClass") [litInt 4]),
  varDecDef (var "t3" (obj "TestClass")) mainFn
    (classMethodCall (obj "TestClass") (obj "TestClass") "add"
      [valueOf $ var "t1" (obj "TestClass"), valueOf $ var "t2" (obj "TestClass")]),
  printStr "Value of t3.a: ",
  printLn $ valueOf $ instanceVarAccess (valueOf (var "t3" (obj "TestClass"))) (var "a" int),
  varDecDef (var "t4" (obj "TestClass")) mainFn (objMethodCall (obj "TestClass")
    (valueOf (var "t3" (obj "TestClass"))) "addToInstance" [valueOf $ var "t2" (obj "TestClass")]),
  printStr "Value of t4.a: ",
  printLn $ valueOf $ instanceVarAccess (valueOf (var "t4" (obj "TestClass"))) (var "a" int),
  varDecDef (var "t5" (obj "TestClass")) mainFn (classMethodCall
    (obj "TestClass") (obj "TestClass") "addWithReferences"
    [makeRef $ valueOf $ var "t3" (obj "TestClass"), makeRef $ valueOf $ var "t4" (obj "TestClass")]),
  printStr "Value of t5.a: ",
  printLn $ valueOf $ instanceVarAccess (valueOf (var "t5" (obj "TestClass"))) (var "a" int)]

mySlicedList, mySlicedList2, mySlicedList3, mySlicedList4, mySlicedList5,
  mySlicedList6, mySlicedList7, mySlicedList8, mySlicedList9,
  mySlicedList10, mySlicedList11
  :: (TypeSym r typ, VariableSym r var typ)
  => VS (r var)
mySlicedList = var "mySlicedList" (listType double)
mySlicedList2 = var "mySlicedList2" (listType double)
mySlicedList3 = var "mySlicedList3" (listType double)
mySlicedList4 = var "mySlicedList4" (listType double)
mySlicedList5 = var "mySlicedList5" (listType double)
mySlicedList6 = var "mySlicedList6" (listType double)
mySlicedList7 = var "mySlicedList7" (listType double)
mySlicedList8 = var "mySlicedList8" (listType double)
mySlicedList9 = var "mySlicedList9" (listType double)
mySlicedList10 = var "mySlicedList10" (listType double)
mySlicedList11 = var "mySlicedList11" (listType double)

listSliceTests
  ::
    ( TypeSym r typ
    , Literal r val typ
    , ScopeSym r scope
    , VariableSym r var typ
    , VariableValue r var val
    , InternalList r block var val
    , DeclStatement r bod stmt var scope val
    , CommentStatement r stmt
    , PrintConsole r stmt val
    , BlockSym r block stmt
    )
  => [MS (r block)]
listSliceTests = [

  -- | Declare variables for list slices
  block [
    comment "List slicing tests",
    comment "Create variables for list slices",
    listDec 2 mySlicedList mainFn,
    listDec 2 mySlicedList2 mainFn,
    listDec 3 mySlicedList3 mainFn,
    listDec 0 mySlicedList4 mainFn,
    listDec 2 mySlicedList5 mainFn,
    listDec 2 mySlicedList6 mainFn,
    listDec 4 mySlicedList7 mainFn,
    listDec 3 mySlicedList8 mainFn,
    listDec 2 mySlicedList9 mainFn,
    listDec 3 mySlicedList10 mainFn,
    listDec 0 mySlicedList11 mainFn],

  -- | Initialize and assign any variables necessary for list slices
  block [
    comment "Create some variables for later tests",
    varDecDef (var "x" int) mainFn (litInt 3),
    varDecDef (var "y" int) mainFn (litInt 1),
    varDecDef (var "z" int) mainFn (litInt (-1))],

  -- | Initialize and assign a value to a new variable @mySlicedList@.
  --   Both bounds are set, end > start, with step defaulting to 1
  listSlice mySlicedList
    (valueOf myOtherList) (Just (litInt 1))
    (Just (litInt 3)) Nothing,

  -- List slicing with step > 1
  listSlice mySlicedList2
    (valueOf myOtherList) (Just (litInt 1))
    (Just (litInt 4)) (Just (litInt 2)),

  -- List slicing with positive step, no end given
  listSlice mySlicedList3
    (valueOf myOtherList) (Just (litInt 1))
    Nothing Nothing,

  -- | List slicing with start > end but positive step
  listSlice mySlicedList4
    (valueOf myOtherList) (Just (litInt 3))
    (Just (litInt 1)) Nothing,

  -- | List slicing with start > end and negative step
  listSlice mySlicedList5
    (valueOf myOtherList) (Just (litInt 3))
    (Just (litInt 1)) (Just (litInt (-1))),

  -- | List slicing with no start given and negative step
  listSlice mySlicedList6
    (valueOf myOtherList) Nothing
    (Just (litInt 1)) (Just (litInt (-1))),

  -- | List slicing with no end given and negative step
  listSlice mySlicedList7
    (valueOf myOtherList) (Just (litInt 3))
    Nothing (Just (litInt (-1))),

  -- | List slicing where the step is a variable with negative value
  listSlice mySlicedList8
    (valueOf myOtherList) (Just (litInt 3))
    (Just (litInt 0)) (Just (valueOf (var "z" int))),

  -- | List slicing where the bounds are variables with start > end, and step is a variable < 0
  listSlice mySlicedList9
    (valueOf myOtherList) (Just (valueOf (var "x" int)))
    (Just (valueOf (var "y" int))) (Just (valueOf (var "z" int))),

  -- | List slicing where end isn't given and step is a variable < 0
  listSlice mySlicedList10
    (valueOf myOtherList) (Just (litInt 2))
    Nothing (Just (valueOf (var "z" int))),

  -- | Do it again, to make sure a unique variable name for endIdx is being generated
  listSlice mySlicedList10
  (valueOf myOtherList) (Just (litInt 2))
  Nothing (Just (valueOf (var "z" int))),

  -- | List slicing where end > beg, but step is a variable < 0
  listSlice mySlicedList11
    (valueOf myOtherList) (Just (valueOf (var "y" int)))
    (Just (valueOf (var "x" int))) (Just (valueOf (var "z" int))),

  -- | Print results of list slicing tests
  block [
    comment "Print results of list slicing tests",
    printLn $ litString "",
    printLn $ litString "List slicing:",
    print $ litString "myOtherList: ",
    printLn $ valueOf myOtherList,
    print $ litString "mySlicedList: ",
    printLn $ valueOf mySlicedList,
    print $ litString "mySlicedList2: ",
    printLn $ valueOf mySlicedList2,
    print $ litString "mySlicedList3: ",
    printLn $ valueOf mySlicedList3,
    print $ litString "mySlicedList4: ",
    printLn $ valueOf mySlicedList4,
    print $ litString "mySlicedList5: ",
    printLn $ valueOf mySlicedList5,
    print $ litString "mySlicedList6: ",
    printLn $ valueOf mySlicedList6,
    print $ litString "mySlicedList7: ",
    printLn $ valueOf mySlicedList7,
    print $ litString "mySlicedList8: ",
    printLn $ valueOf mySlicedList8,
    print $ litString "mySlicedList9: ",
    printLn $ valueOf mySlicedList9,
    print $ litString "mySlicedList10: ",
    printLn $ valueOf mySlicedList10,
    print $ litString "mySlicedList11: ",
    printLn $ valueOf mySlicedList11]]

-- | Create an If statement.
{-# ANN module "HLint: ignore Evaluate" #-}
helloIfBody
  ::
    ( TypeSym r typ
    , Literal r val typ
    , ScopeSym r scope
    , VariableSym r var typ
    , VariableValue r var val
    , BooleanExpression r val
    , NumericExpression r val
    , ValueExpression r var val binder typ
    , MultiStatement r stmt
    , DeclStatement r bod stmt var scope val
    , AssignStatement r stmt var val
    , PrintConsole r stmt val
    , ReadConsole r stmt var
    , BlockSym r block stmt
    , BodySym r bod block
    )
  => MS (r bod)
helloIfBody = addComments "If body" (body [
  block [
    varDec (var "c" int) mainFn,
    varDec (var "d" int) mainFn,
    assign (var "a" int) (litInt 5),
    var "b" int &= (valueOf (var "a" int) #+ litInt 2),
    var "c" int &= (valueOf (var "b" int) #+ litInt 3),
    var "d" int &= valueOf (var "b" int),
    var "d" int &-= valueOf (var "a" int),
    var "c" int &-= valueOf (var "d" int),
    var "b" int &+= litInt 17,
    var "c" int &+= litInt 17,
    (&++) (var "a" int),
    (&++) (var "d" int),
    (&--) (var "c" int),
    (&--) (var "b" int),

    listDec 5 (var "myList" (listType int)) mainFn,
    constDecDef (constant "myConst" string) mainFn (litString "Imconstant"),

    printLn (valueOf $ constant "myConst" string),
    printLn (valueOf $ var "a" int),
    printLn (valueOf $ var "b" int),
    printLn (valueOf $ var "c" int),
    printLn (valueOf $ var "d" int),
    printLn (valueOf myOtherList),
    printLn (valueOf mySlicedList),

    printStrLn "Type an int",
    getInput (var "d" int),
    printStrLn "Type another",
    discardInput],
  block [
    printLn (litString " too"),
    printStr "boo",
    print litTrue,
    print (litInt 0),
    print (litChar 'c'),
    printLn (litTrue ?!),
    printLn (litInt 1 #~),
    printLn (litDouble 4.0 #/^),
    printLn (litInt (-4) #|),
    printLn (log (litDouble 2.0)),
    multi [printLn (ln (litDouble 2.0)),
    printLn (exp (litDouble 2.0 #~)),
    printLn (sin (litDouble 2.0)),
    printLn (cos (litDouble 2.0)),
    printLn (tan (litDouble 2.0))],
    printLn (tan (litDouble 2.0)),
    printLn (litTrue ?&& litFalse),
    printLn (litTrue ?|| litFalse),
    printLn (litTrue ?&& (litFalse ?!)),
    printLn ((litTrue ?&& litTrue) ?!),
    printLn (litInt 6 #+ litInt 2),
    printLn (litInt 6 #- litInt 2),
    printLn (litInt 6 #* litInt 2),
    printLn (litInt 6 #/ litInt 2),
    printLn (litInt 6 #% litInt 4),
    printLn (litInt 6 #^ litInt 2),
    printLn (litInt 6 #+ (litInt 2 #* litInt 3)),
    printLn (csc (litDouble 1.0)),
    printLn (sec (litDouble 1.0)),
    printLn (valueOf $ var "a" int),
    printLn (inlineIf litTrue (litInt 5) (litInt 0)),
    printLn (cot (litDouble 1.0))]])

-- | Print the 5th given argument.
helloElseBody
  ::
    ( CommandLineArgs r val
    , PrintConsole r stmt val
    , BlockSym r block stmt
    , BodySym r bod block
    )
  => MS (r bod)
helloElseBody = bodyStatements [printLn (arg 5)]

-- | If-else statement checking if a list is empty.
helloIfExists
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , VariableSym r var typ
    , VariableValue r var val
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    )
  => MS (r stmt)
helloIfExists = ifExists (valueOf $ var "boringList" (listType bool))
  (oneLiner (printStrLn "Ew, boring list!")) (oneLiner (printStrLn "Great, no bores!"))

-- | Creates a switch statement.
helloSwitch
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    )
  => MS (r stmt)
helloSwitch = switch (valueOf $ var "a" int) [(litInt 5, oneLiner (var "b" int &= litInt 10)),
  (litInt 0, oneLiner (var "b" int &= litInt 5))]
  (oneLiner (var "b" int &= litInt 0))

-- | Creates a for loop.
helloForLoop
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    )
  => MS (r stmt)
helloForLoop = forRange i (litInt 0) (litInt 9) (litInt 1) (oneLiner (printLn
  (valueOf i)))
  where i = var "i" int

-- | Creates a while loop.
helloWhileLoop
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , Comparison r val
    , AssignStatement r stmt var val
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    )
  => MS (r stmt)
helloWhileLoop = while (valueOf (var "a" int) ?< litInt 13) (bodyStatements
  [printStrLn "Hello", (&++) (var "a" int)])

-- | Creates a for-each loop.
helloForEachLoop
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , TypeSym r typ
    , Literal r val typ
    , VariableSym r var typ
    , VariableValue r var val
    , ValueExpression r var val binder typ
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    )
  => MS (r stmt)
helloForEachLoop = forEach i (valueOf myOtherList)
  (oneLiner (printLn (extFuncApp "Helper" "doubleAndAdd" double [valueOf i,
  litDouble 1.0])))
  where i = var "num" double

-- | Creates a try statement to catch an intentional error.
helloTryCatch
  ::
    ( BlockSym r block stmt
    , BodySym r bod block
    , ControlStatement r bod stmt var val
    , PrintConsole r stmt val
    )
  => MS (r stmt)
helloTryCatch = tryCatch (oneLiner (throw "Good-bye!"))
  (oneLiner (printStrLn "Caught intentional error"))

helloWorldClass
  :: (OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => CS (r cls)
helloWorldClass = extraClass "TestClass" Nothing
  [stateVar public instanceLevel (var "a" int)]
  [initializer [param $ var "a" int]
    [(var "a" int, valueOf (var "a" int))]]
  [ method "add" public classLevel (obj "TestClass")
      [param $ var "t1" (obj "TestClass"), param $ var "t2" (obj "TestClass")]
      (oneLiner $ returnStmt $ newObj (obj "TestClass")
        [valueOf (instanceVarAccess (valueOf (var "t1" (obj "TestClass"))) (var "a" int)) #+
         valueOf (instanceVarAccess (valueOf (var "t2" (obj "TestClass"))) (var "a" int))])
  , method "addToInstance" public instanceLevel (obj "TestClass")
      [param $ var "t" (obj "TestClass")]
      (oneLiner $ returnStmt $ classMethodCall (obj "TestClass") (obj "TestClass")
       "add" [maybeDeref $ valueOf self, valueOf (var "t" (obj "TestClass"))])
  , let t1 = var "t1" (referenceType (obj "TestClass"))
        t2 = var "t2" (referenceType (obj "TestClass"))
    in method "addWithReferences" public classLevel (obj "TestClass")
         [param t1, param t2]
         (oneLiner $ returnStmt $ newObj (obj "TestClass")
         [valueOf (instanceVarAccess (valueOf t1) (var "a" int)) #+
          valueOf (instanceVarAccess (valueOf t2) (var "a" int))])]

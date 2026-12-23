{-# LANGUAGE FunctionalDependencies #-}

module Drasil.Shared.InterfaceCommon (
  -- Types
  Label, Library, Body, Block, Variable, Value, NamedArgs, MixedCall,
  MixedCtorCall, PosCall, PosCtorCall, InOutCall, InOutFunc, DocInOutFunc,
  -- Typeclasses
  BodySym(..), bodyStatements, oneLiner, BlockSym(..), TypeSym(..),
  TypeString(..), TypeElim(..), VariableSym(..), ScopeSym(..), convScope,
  VariableElim(..), listOf, listVar, ValueSym(..), Argument(..), Literal(..),
  litZero, MathConstant(..), VariableValue(..), CommandLineArgs(..),
  NumericExpression(..), BooleanExpression(..), Comparison(..),
  ValueExpression(..), funcApp, funcAppNamedArgs, extFuncApp, libFuncApp, exists,
  IndexTranslator(..), Reference(..), Array(..), List(..), ListStatement(..),
  Set(..), NativeVectorType(..), NativeVector(..), InternalList(..), listSlice,
  listLast, listIndexExists, at, EmptyStatement(..), MultiStatement(..),
  ValueStatement(..), AssignStatement(..), (&=), DeclStatement(..),
  PrintConsole(..), ReadConsole(..), FileHandling(..), PrintFile(..),
  ReadFile(..), StringStatement(..), FuncAppStatement(..), CommentStatement(..),
  ControlStatement(..), ifNoElse, switchAsIf, VisibilitySym(..),
  ParameterSym(..), MethodSym(..), BinderSym(..), BinderElim(..), convType
  ) where

import Data.Bifunctor (first)
import Text.PrettyPrint.HughesPJ (Doc)

import Drasil.Shared.AST (ScopeData(..), ScopeTag(..), VarData, ValData)
import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.State (MS, VS)

type Label = String
type Library = String

-- Functions in GOOL's interface beginning with "ext" are to be used to access items from other modules in the same program/project
-- Functions in GOOL's interface beginning with "lib" are to be used to access items from different libraries/projects

type Body = Doc

-- | Class for representing a `Body`, which is basically a lexical scope of code.
-- Examples include a function body, the branch(es) of an `if`-statement, etc.
class BodySym bod block | bod -> block where
  -- | Given a list of `block`s, create a `Body` of them.
  body           :: [MS block] -> MS bod
  -- | Given a comment and a body, add the comment as a header for the body.
  addComments :: Label -> MS bod -> MS bod

bodyStatements
  :: (BlockSym block stmt, BodySym bod block) => [MS stmt] -> MS bod
bodyStatements sts = body [block sts]

oneLiner
  :: (BlockSym block stmt, BodySym bod block) => MS stmt -> MS bod
oneLiner tp = bodyStatements [tp]

type Block = Doc

-- | Class for representing a `block` of code.
-- A `block` is a series of statements grouped together,
-- not for use by the compiler/interpreter
-- but to improve readability of the generated code.
-- See the bottom of page 2 of Brook's GOOL paper from 2020 for more details.
class BlockSym block stmt | block -> stmt where
  block   :: [MS stmt] -> MS block

-- | Class for representing a type.
class TypeSym typ where
  bool          :: VS typ
  int           :: VS typ -- This is 32-bit signed ints except in Python,
                            -- which has unlimited precision ints; and Julia,
                            -- Which defaults to 64-bit signed ints
  float         :: VS typ
  double        :: VS typ
  char          :: VS typ
  string        :: VS typ
  infile        :: VS typ
  outfile       :: VS typ
  referenceType :: VS typ -> VS typ
  listType      :: VS typ -> VS typ
  setType       :: VS typ -> VS typ
  arrayType     :: VS typ -> VS typ
  innerType     :: VS typ -> VS typ
  funcType      :: [VS typ] -> VS typ -> VS typ
  void          :: VS typ

class TypeString typ where
  getTypeString :: typ -> String

-- TODO [Brandon Bosman, 06/09/2026]: Think about separating GOOL and GProc implementations of this
-- | A helper function for extracting the String representation from a `typ`

-- TODO [Brandon Bosman, 07/22/2026]: rework this so that GOOL handles scopes automatically
-- | Class for representing the lexical scope of a variable.
-- Currently only differentiates `global` and `local`,
-- allowing individual renderers to define which of them the main function is.
class ScopeSym scope where
  global :: scope -- Definite global scope
  mainFn :: scope -- Main program - either main function or global scope
  local  :: scope -- Definite local scope

type Variable = VarData

-- | Class for representing variables.
class VariableSym var typ | var -> typ where
  -- | An instance- or function-level variable, separate from its instance (i.e. `v`, not `o.v`)
  var       :: Label -> VS typ -> VS var
  -- | An instance- or function-level constant, separate from its instance (i.e. `v`, not `o.v`)
  constant  :: Label -> VS typ -> VS var
  -- | An instance- or module-level variable from an external library.
  -- Given library `Lib`, variable name `v`, and variable type `t`,
  -- it performs the necessary imports and creates `Lib.v`
  extVar    :: Library -> Label -> VS typ -> VS var

class VariableElim var typ | typ -> var, var -> typ where
  variableName :: var -> String
  variableType :: var -> typ

listVar
  :: (TypeSym typ, VariableSym var typ)
  => Label -> VS typ -> VS var
listVar n t = var n (listType t)

listOf
  :: (TypeSym typ, VariableSym var typ)
  => Label -> VS typ -> VS var
listOf = listVar

type Value = ValData

-- | Class for representing a value.
class ValueSym val typ | val -> typ where
  valueType :: val -> typ

class TypeElim typ where
  getCodeType :: typ -> CodeType

class Argument val where
  pointerArg :: VS val -> VS val

class Literal val typ | val -> typ, typ -> val where
  litTrue   :: VS val
  litFalse  :: VS val
  litChar   :: Char -> VS val
  litDouble :: Double -> VS val
  litFloat  :: Float -> VS val
  litInt    :: Integer -> VS val
  litString :: String -> VS val
  litArray  :: VS typ -> [VS val] -> VS val
  litList   :: VS typ -> [VS val] -> VS val
  litSet    :: VS typ -> [VS val] -> VS val

litZero :: (Literal val typ, TypeElim typ) => VS typ -> VS val
litZero t = do
  t' <- t
  case getCodeType t' of
    Integer -> litInt 0
    Float -> litFloat 0
    Double -> litDouble 0
    _ -> error "litZero expects a numeric type"

class MathConstant val where
  pi :: VS val

class VariableValue var val | val -> var where
  valueOf       :: VS var -> VS val

class CommandLineArgs val where
  arg          :: Integer -> VS val
  argsList     :: VS val
  argExists    :: Integer -> VS val

class NumericExpression val where
  (#~)  :: VS val -> VS val
  infixl 8 #~ -- Negation
  (#/^) :: VS val -> VS val
  infixl 7 #/^ -- Square root
  (#|)  :: VS val -> VS val
  infixl 7 #| -- Absolute value
  (#+)  :: VS val -> VS val -> VS val
  infixl 5 #+
  (#-)  :: VS val -> VS val -> VS val
  infixl 5 #-
  (#*)  :: VS val -> VS val -> VS val
  infixl 6 #*
  (#/)  :: VS val -> VS val -> VS val
  infixl 6 #/
  (#%)  :: VS val -> VS val -> VS val
  infixl 6 #% -- Modulo
  (#^)  :: VS val -> VS val -> VS val
  infixl 7 #^ -- Exponentiation

  log    :: VS val -> VS val
  ln     :: VS val -> VS val
  exp    :: VS val -> VS val
  sin    :: VS val -> VS val
  cos    :: VS val -> VS val
  tan    :: VS val -> VS val
  csc    :: VS val -> VS val
  sec    :: VS val -> VS val
  cot    :: VS val -> VS val
  arcsin :: VS val -> VS val
  arccos :: VS val -> VS val
  arctan :: VS val -> VS val
  floor  :: VS val -> VS val
  ceil   :: VS val -> VS val

class BooleanExpression val where
  (?!)  :: VS val -> VS val
  infixr 6 ?! -- Boolean 'not'
  (?&&) :: VS val -> VS val -> VS val
  infixl 2 ?&&
  (?||) :: VS val -> VS val -> VS val
  infixl 1 ?||

class Comparison val where
  (?<)  :: VS val -> VS val -> VS val
  infixl 4 ?<
  (?<=) :: VS val -> VS val -> VS val
  infixl 4 ?<=
  (?>)  :: VS val -> VS val -> VS val
  infixl 4 ?>
  (?>=) :: VS val -> VS val -> VS val
  infixl 4 ?>=
  (?==) :: VS val -> VS val -> VS val
  infixl 3 ?==
  (?!=) :: VS val -> VS val -> VS val
  infixl 3 ?!=

type NamedArgs var val = [(VS var, VS val)]
-- Function call with both positional and named arguments
type MixedCall var val typ = Label -> VS typ -> [VS val] -> NamedArgs var val -> VS val
-- Constructor call with both positional and named arguments
type MixedCtorCall var val typ = VS typ -> [VS val] -> NamedArgs var val -> VS val
-- Function call with only positional arguments
type PosCall val typ = Label -> VS typ -> [VS val] -> VS val
-- Constructor call with only positional arguments
type PosCtorCall val typ = VS typ -> [VS val] -> VS val

-- | A class for representing a binder, i.e. the binding of a variable name
-- to a type, scope, etc.
-- As of July 2026, integration of this typeclass is still WIP, blocked
-- by issues with our variable map.
class BinderSym binder typ | binder -> typ where
  binder :: Label -> VS typ -> VS binder

class BinderElim binder typ | binder -> typ, typ -> binder where
  binderName :: binder -> String
  binderType :: binder -> typ

-- | A class for representing values that can include expressions
class ValueExpression var val binder typ | val -> var binder typ where
  -- An inline if-statement, aka the ternary operator.  Inputs:
  -- Condition, True-value, False-value
  inlineIf     :: VS val -> VS val -> VS val -> VS val

  funcAppMixedArgs     ::            MixedCall var val typ
  extFuncAppMixedArgs  :: Library -> MixedCall var val typ
  libFuncAppMixedArgs  :: Library -> MixedCall var val typ

  lambda :: [VS binder] -> VS val -> VS val

  notNull :: VS val -> VS val

funcApp          :: (ValueExpression var val binder typ) => PosCall val typ
funcApp n t vs = funcAppMixedArgs n t vs []

funcAppNamedArgs
  :: (ValueExpression var val binder typ)
  => Label -> VS typ -> NamedArgs var val -> VS val
funcAppNamedArgs n t = funcAppMixedArgs n t []

extFuncApp :: (ValueExpression var val binder typ) => Library -> PosCall val typ
extFuncApp l n t vs = extFuncAppMixedArgs l n t vs []

libFuncApp :: (ValueExpression var val binder typ) => Library -> PosCall val typ
libFuncApp l n t vs = libFuncAppMixedArgs l n t vs []

exists :: (ValueExpression var val binder typ) => VS val -> VS val
exists = notNull

-- | Helper class for representing the conversion between integers and array indices.
-- GOOL is 0-indexed, so languages like Julia that are not 0-indexed
-- need to convert between integers and indices.
class IndexTranslator val where
  -- | Does any necessary conversions from GOOL's zero-indexed assumptions to
  --   the target language's assumptions
  intToIndex :: VS val -> VS val
  -- | Does any necessary conversions from the target language's indexing
  --   assumptions assumptions to GOOL's zero-indexed assumptions
  indexToInt :: VS val -> VS val

-- | A class for representing references.
-- By "reference" we basically mean "C++ pointer" or "OCaml reference".
class Reference val where
  -- | Given a value, convert it to a reference to that value
  makeRef :: VS val -> VS val
  -- | Given a value that may be a reference type,
  -- apply any necessary dereference operation.
  maybeDeref :: VS val -> VS val

class Array var val | var -> val, val -> var where
  -- TODO [Brandon Bosman, 05/19/2026]: Change return type to VS val
  -- | Given array `a` and index `i`, creates `a[i]`
  arrayElem :: VS val -> VS val -> VS var
  -- TODO [Brandon Bosman, 06/03/2026]: Consider switching to a polymorphic `length`
  -- for Array, List, and Set
  -- | Given an array, return its length
  arrayLength :: VS val -> VS val
  -- TODO [Brandon Bosman, 05/21/2026]: Consider switching this to a polymorphic `copy`,
  -- more like how `print` currently works
  -- | Given a source array, create a (shallow) copy of it
  arrayCopy :: VS val -> VS val

class List val where
  -- | Finds the size of a list.
  --   Arguments are: List
  listSize   :: VS val -> VS val
  -- | Gets the value of an index of a list.
  --   Arguments are: List, Index
  listAccess :: VS val -> VS val -> VS val
  -- | Gets an element from the end of a list.
  --   Arguments are: List, Offset (0 = last, 1 = second-to-last, ...)
  listAccessFromEnd :: VS val -> VS val -> VS val
  -- | Finds the index of the first occurrence of a value in a list.
  --   Arguments are: List, val
  indexOf :: VS val -> VS val -> VS val

class ListStatement stmt val | stmt -> val where
  -- | Inserts a value into a list.
  --   Arguments are: List, Index, val
  listAdd    :: VS val -> VS val -> VS val -> MS stmt
  -- | Appens a value to a list.
  --   Arguments are: List, val
  listAppend :: VS val -> VS val -> MS stmt
  -- | Sets the value of an index of a list.
  --   Arguments are: List, Index, val
  listSet    :: VS val -> VS val -> VS val -> MS stmt

class Set val where
  -- | Checks membership
  -- Arguments are: Set, val
  contains :: VS val -> VS val -> VS val
  -- | Inserts a value into a set
  -- Arguments are: Set, val
  setAdd :: VS val -> VS val -> VS val -- TODO [Brandon Bosman, 06/24/2026]: Make this a Statement
  -- | Removes a value from a set
  -- Arguments are: Set, val
  setRemove :: VS val -> VS val -> VS val -- TODO [Brandon Bosman, 06/24/2026]: Make this a SStatement
  -- | Removes a value from a set
  -- Arguments are: Set, Set
  setUnion :: VS val -> VS val -> VS val -- TODO [Brandon Bosman, 06/24/2026]: See if we should make this a Statement

-- | Vector type for languages with native vector support
class NativeVectorType typ where
  vecType :: VS typ -> VS typ
  -- | A vector literal with the given element type and elements.
  --   For most languages it will be 'litList'.

-- | Vector operations for languages with native vector support (e.g. MATLAB,
--   Julia). Expression-based: every operation takes and returns 'VS val's, so
--   operations compose like math (e.g. @vecAdd (vecScale s a) b@).
--   Vectors have their own 'vecType' and 'litVec' so callers don't depend on
--   how vectors are represented; these default to 'listType' and 'litList'.
class NativeVector val typ | val -> typ where
  -- | The type of a vector with the given element type.
  --   For most languages it will be 'listType'
  litVec :: VS typ -> [VS val] -> VS val
  -- | Scales a vector by a scalar.
  --   Arguments are: Scalar, Vector
  vecScale :: VS val -> VS val -> VS val
  -- | Adds two vectors elementwise.
  --   Arguments are: Vector, Vector
  vecAdd :: VS val -> VS val -> VS val
  -- | Gets the element of a vector at an index.
  --   Arguments are: Vector, Index
  vecIndex :: VS val -> VS val -> VS val
  -- | Dot product of two vectors (returns a scalar).
  --   Arguments are: Vector, Vector
  vecDot :: VS val -> VS val -> VS val
  -- | Euclidean norm (magnitude) of a vector (returns a scalar).
  --   Argument is: Vector
  vecMag :: VS val -> VS val
  -- | Unit vector in the direction of a vector (returns a vector).
  --   Argument is: Vector
  vecUnit :: VS val -> VS val

class InternalList block var val | block -> var val, var -> block val where
  listSlice'      :: Maybe (VS val) -> Maybe (VS val) -> Maybe (VS val)
    -> VS var -> VS val -> MS block

-- | Creates a slice of a list and assigns it to a variable.
--   Arguments are:
--   Variable to assign
--   List to read from
--   (optional) Start index inclusive.
--      (if Nothing, then list start if step > 0, list end if step < 0)
--   (optional) End index exclusive.
--      (if Nothing, then list end if step > 0, list start if step > 0)
--   (optional) Step (if Nothing, then defaults to 1)
listSlice
  :: (InternalList block var val)
  => VS var
  -> VS val
  -> Maybe (VS val)
  -> Maybe (VS val)
  -> Maybe (VS val)
  -> MS block
listSlice vnew vold b e tp = listSlice' b e tp vnew vold

-- | Gets the last element of a list.
listLast :: (List val, Literal val typ) => VS val -> VS val
listLast v = listAccessFromEnd v (litInt 0)

listIndexExists
  :: (List val, Comparison val)
  => VS val -> VS val -> VS val
listIndexExists lst index = listSize lst ?> index

at :: (List val) => VS val -> VS val -> VS val
at = listAccess

class EmptyStatement stmt where
  -- | Empty statement
  emptyStmt :: MS stmt

class MultiStatement stmt where
  -- | Consolidates a list of statements into a single statement
  multi     :: [MS stmt] -> MS stmt

class ValueStatement stmt val | stmt -> val where
  -- | Converts a value to statement
  valStmt :: VS val -> MS stmt

class AssignStatement stmt var val | stmt -> var val, var -> stmt val, val -> stmt var where
  (&-=)  :: VS var -> VS val -> MS stmt
  infixl 1 &-=
  (&+=)  :: VS var -> VS val -> MS stmt
  infixl 1 &+=
  (&++)  :: VS var -> MS stmt
  infixl 8 &++
  (&--)  :: VS var -> MS stmt
  infixl 8 &--

  assign :: VS var -> VS val -> MS stmt

(&=)
  :: (AssignStatement stmt var val)
  => VS var -> VS val -> MS stmt
infixr 1 &=
(&=) = assign

class DeclStatement bod stmt var scope val | stmt -> bod var scope val, var -> bod stmt scope val where
  -- | Declare a variable without giving it a value.
  -- Not for use with arrays; use `arrayDec` instead.
  varDec       :: VS var -> scope -> MS stmt
  -- | Declare a variable and give it a value.
  -- Not for use with arrays; use `arrayDecDef` instead.
  varDecDef    :: VS var -> scope -> VS val -> MS stmt
  -- | Given the size of the list, the variable to store the list in,
  -- and the scope of the variable, declare a list of the given size.
  listDec      :: Integer -> VS var -> scope -> MS stmt
  listDecDef   :: VS var -> scope -> [VS val] -> MS stmt
  setDec       :: VS var -> scope -> MS stmt
  setDecDef    :: VS var -> scope -> VS val -> MS stmt
  -- | Given the size of the aray, the default value to fill the array with,
  -- the variable to store the array in, and the scope of the variable,
  -- declare an array of the given size.
  arrayDec     :: Integer -> VS val -> VS var -> scope -> MS stmt
  arrayDecDef  :: VS var -> scope -> [VS val] -> MS stmt
  constDecDef  :: VS var -> scope -> VS val -> MS stmt
  funcDecDef   :: VS var -> scope -> [VS var] -> MS bod -> MS stmt

class PrintConsole stmt val | stmt -> val where
  print      :: VS val -> MS stmt
  printLn    :: VS val -> MS stmt
  -- TODO [Brandon Bosman, 07/23/2026]: Could these be helpers?
  printStr   :: String -> MS stmt
  printStrLn :: String -> MS stmt

class ReadConsole stmt var | stmt -> var where
  getInput         :: VS var -> MS stmt
  discardInput     :: MS stmt

class FileHandling stmt var val | stmt -> var val where
  openFileR :: VS var -> VS val -> MS stmt
  openFileW :: VS var -> VS val -> MS stmt
  openFileA :: VS var -> VS val -> MS stmt
  closeFile :: VS val -> MS stmt

class PrintFile stmt val | stmt -> val where
  -- | Given the file handle and value to print, print the value to the file.
  printFile      :: VS val -> VS val -> MS stmt
  printFileLn    :: VS val -> VS val -> MS stmt
  printFileStr   :: VS val -> String -> MS stmt
  printFileStrLn :: VS val -> String -> MS stmt

class ReadFile stmt var val | stmt -> var val where
  getFileInput     :: VS val -> VS var -> MS stmt
  discardFileInput :: VS val -> MS stmt
  getFileInputLine :: VS val -> VS var -> MS stmt
  discardFileLine  :: VS val -> MS stmt
  getFileInputAll  :: VS val -> VS var -> MS stmt

class StringStatement stmt var val | stmt -> var val where
  -- | Given a char to split on, variable to store result in, and string to split,
  -- generates a statement splitting the string into a list of strings
  -- delimited by the char.
  stringSplit :: Char -> VS var -> VS val -> MS stmt
  stringListVals  :: [VS var] -> VS val -> MS stmt
  -- | Given a list of variables and a value containing a list of strings,
  -- assign the ith element of the list of strings into the ith variable
  stringListLists :: [VS var] -> VS val -> MS stmt

-- The three lists are inputs, outputs, and both, respectively
type InOutCall stmt var val =
     Label
  -> [VS val]
  -> [VS var]
  -> [VS var]
  -> MS stmt

class FuncAppStatement stmt var val | stmt -> var val where
  inOutCall    ::            InOutCall stmt var val
  extInOutCall :: Library -> InOutCall stmt var val

class CommentStatement stmt where
  comment :: String -> MS stmt

class ControlStatement bod stmt var val | stmt -> bod var val, var -> bod stmt val, val -> bod stmt var, bod -> stmt var val where
  break :: MS stmt
  continue :: MS stmt

  returnStmt :: VS val -> MS stmt

  throw :: Label -> MS stmt

  -- | String of if-else statements.
  --   Arguments: List of predicates and bodies (if this then that),
  --   Body for else branch
  ifCond     :: [(VS val, MS bod)] -> MS bod -> MS stmt
  switch     :: VS val -> [(VS val, MS bod)] -> MS bod -> MS stmt

  ifExists :: VS val -> MS bod -> MS bod -> MS stmt

  for      :: MS stmt -> VS val -> MS stmt -> MS bod -> MS stmt
  -- Iterator variable, start value, end value, step value, loop body
  forRange :: VS var -> VS val -> VS val -> VS val -> MS bod -> MS stmt
  forEach  :: VS var -> VS val -> MS bod -> MS stmt
  while    :: VS val -> MS bod -> MS stmt

  tryCatch :: MS bod -> MS bod -> MS stmt

  assert :: VS val -> VS val -> MS stmt

ifNoElse
  :: (BodySym bod block, ControlStatement bod stmt var val)
  => [(VS val, MS bod)] -> MS stmt
ifNoElse bs = ifCond bs $ body []

switchAsIf
  :: (ControlStatement bod stmt var val, Comparison val)
  => VS val -> [(VS val, MS bod)] -> MS bod -> MS stmt
switchAsIf v = ifCond . fmap (first (v ?==))

-- TODO [Brandon Bosman, 07/22/2026]: move this to InterfaceGOOL
-- | A class for representing "Visibility", of a class member,
-- i.e. whether it is public or private.
class VisibilitySym vis where
  private :: vis
  public  :: vis

-- | A class for representing function/method parameters.
class ParameterSym param var | param -> var where
  param :: VS var -> MS param
  -- | A parameter that is an "alias" type, e.g. a C++ reference.
  -- This is a minor hack, to get around us not having/wanting
  -- "alias types" in GOOL.
  pointerParam :: VS var -> MS param

-- The three lists are inputs, outputs, and both, respectively
type InOutFunc mthd bod var = [VS var] -> [VS var] -> [VS var] ->
  MS bod -> MS mthd
-- Parameters are: brief description of function, input descriptions and
-- variables, output descriptions and variables, descriptions and variables
-- for parameters that are both input and output, function body
type DocInOutFunc mthd bod var = String -> [(String, VS var)] ->
  [(String, VS var)] -> [(String, VS var)] -> MS bod -> MS mthd

-- | A class for representing functions/methods.
-- Usually 'MethodData' is used for the representation.
class MethodSym mthd vis param bod var typ | mthd -> vis param bod var typ, bod -> mthd vis param var typ, param -> mthd vis bod var typ where
  docMain :: MS bod -> MS mthd

  function :: Label -> vis -> VS typ -> [MS param] -> MS bod -> MS mthd
  mainFunction  :: MS bod -> MS mthd
  -- Parameters are: function description, parameter descriptions,
  --   return value description if applicable, function
  docFunc :: String -> [String] -> Maybe String -> MS mthd -> MS mthd

  inOutFunc :: Label -> vis -> InOutFunc mthd bod var
  docInOutFunc :: Label -> vis -> DocInOutFunc mthd bod var

-- Utility

convType :: (TypeSym typ) => CodeType -> VS typ
convType Boolean = bool
convType Integer = int
convType Float = float
convType Double = double
convType Char = char
convType String = string
convType (Reference t) = referenceType (convType t)
convType (List t) = listType (convType t)
convType (Set t) = setType (convType t)
convType (Array t) = arrayType (convType t)
convType (Func ps r) = funcType (convType <$> ps) (convType r)
convType Void = void
convType InFile = infile
convType OutFile = outfile
convType (Object _) = error "Objects not supported"

convScope :: (ScopeSym scope) => ScopeData -> scope
convScope (SD {scopeTag = Global}) = global
convScope (SD {scopeTag = Local}) = local

{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE FlexibleContexts #-}

module Drasil.GOOL.InterfaceGOOL (
  -- Types
  Class, StateVar, CSStateVar, Initializers,
  -- Typeclasses
  OOProg, ProgramSym(..), FileSym(..), ModuleSym(..), ClassSym(..),
  OOTypeSym(..), OOVariableSym(..), ($->), SelfSym(..), instanceVarSelf,
  OOValueExpression(..), selfMethodCall, newObj, extNewObj, libNewObj,
  OODeclStatement(..), objDecNewNoParams, extObjDecNewNoParams,
  OOFuncAppStatement(..), GetSet(..), InternalValueExp(..), objMethodCall,
  objMethodCallNamedArgs, objMethodCallMixedArgs, objMethodCallNoParams,
  classMethodCall, classMethodCallNamedArgs, classMethodCallMixedArgs,
  classMethodCallNoParams, OOMethodSym(..), privMethod, pubMethod, initializer,
  nonInitConstructor, StateVarSym(..), privDVar, pubDVar, pubSVar,
  AttachmentSym(..), attachmentTag, OOFunctionSym(..), ($.), selfAccess,
  ObserverPattern(..), observerListName, initObserverList, addObserver,
  StrategyPattern(..), convTypeOO
  ) where

import Drasil.Shared.InterfaceCommon (
  -- Types
  Label, Library, var, NamedArgs, MixedCtorCall, PosCall, PosCtorCall,
  InOutCall, InOutFunc, DocInOutFunc,
  -- Typeclasses
  BodySym(body), BlockSym, TypeSym(..), MethodSym(..), VariableSym(var),
  ValueSym(valueType), VariableValue(valueOf), ValueExpression, IndexTranslator,
  Array, List(listSize), ListStatement(listAdd), listOf, EmptyStatement,
  MultiStatement, ValueStatement, AssignStatement, DeclStatement(listDecDef),
  FuncAppStatement, VisibilitySym(..), Argument, BooleanExpression,
  CommandLineArgs, CommentStatement, Comparison, ControlStatement, PrintConsole,
  ReadConsole, FileHandling, PrintFile, ReadFile, Literal, MathConstant,
  NumericExpression, ParameterSym, Reference, Set, StringStatement, convType,
  ScopeSym, BinderSym, InternalList, TypeElim, TypeString, VariableElim)

import Drasil.Shared.CodeType (CodeType(..), ClassName)
import Drasil.Shared.Helpers (onStateValue)
import Drasil.Shared.State (GS, FS, CS, MS, VS)
import Drasil.Shared.AST (AttachmentTag(..), FuncData)

import Text.PrettyPrint.HughesPJ (Doc)

-- | Wrapper typeclass that bundles everything essential
-- for generating an object-oriented program.
class (Argument val, BodySym bod block, BlockSym block stmt,
  CommandLineArgs val, Literal val typ, MathConstant val,
  VariableValue var val, VariableSym var typ, TypeSym typ, OOTypeSym typ,
  OOVariableSym var val typ, SelfSym var, BooleanExpression val,
  Comparison val, NumericExpression val, ValueSym val typ,
  InternalValueExp var val typ, ValueExpression var val binder typ,
  OOValueExpression var val typ, IndexTranslator val, Array var val,
  List val, ListStatement stmt val, Reference val, Set val,
  OOFunctionSym val typ, ParameterSym param var, ScopeSym scope,
  BinderSym binder typ, InternalList block var val,
  MethodSym mthd vis param bod var typ,
  OOMethodSym mthd attch vis param bod var val typ, AttachmentSym attch,
  VisibilitySym vis, StateVarSym stvr attch vis var val,
  ClassSym cls stvr mthd, TypeElim typ, TypeString typ,
  VariableElim var typ, EmptyStatement stmt, MultiStatement stmt,
  ValueStatement stmt val, CommentStatement stmt,
  DeclStatement bod stmt var scope val, OODeclStatement stmt var scope val,
  AssignStatement stmt var val, FuncAppStatement stmt var val,
  OOFuncAppStatement stmt var val, ControlStatement bod stmt var val,
  StringStatement stmt var val, PrintConsole stmt val,
  ReadConsole stmt var, FileHandling stmt var val, PrintFile stmt val,
  ReadFile stmt var val, ModuleSym mod cls mthd, FileSym file mod,
  ProgramSym prg file
  ) => OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ

-- | Class for representing a program.
-- Usually 'ProgData' is used for the representation.
class ProgramSym prg file | prg -> file, file -> prg where
  -- | Given program name, program purpose, and list of files,
  -- Generates a representation of a program.
  prog :: Label -> Label -> [FS file] -> GS prg

-- | Class for representing a file
class FileSym file mod | file -> mod, mod -> file where
  -- | Given a module, generates a representation of a file.
  -- (Implicit assumption: exactly one module per file)
  fileDoc :: FS mod -> FS file

  -- | Given module description, watermark, list of author names,
  -- date as a String, and file to comment, creates a __documented module__
  -- (i.e. module with a header comment)
  docMod :: String -> String -> [String] -> String -> FS file -> FS file

-- | Class for representing a module.
class ModuleSym mod cls mthd | mod -> cls mthd, mthd -> mod cls where
  -- | Given module name, list of import names, list of module functions,
  -- and list of module classes, generates a representation of a module.
  buildModule :: Label -> [Label] -> [MS mthd] -> [CS cls] -> FS mod

type Class = Doc

-- | Class for representing an OO class.
class ClassSym cls stvr mthd | cls -> stvr mthd where
  -- | Main external method for creating a class.
  -- Inputs: parent class, variables, constructor(s), methods
  buildClass :: Maybe Label -> [CSStateVar stvr] -> [MS mthd] ->
    [MS mthd] -> CS cls
  -- | Creates an extra class, i.e. with a different name than the module name.
  -- Inputs: class name, the rest are the same as buildClass.
  extraClass :: Label -> Maybe Label -> [CSStateVar stvr] -> [MS mthd] ->
    [MS mthd] -> CS cls
  -- | Creates a class implementing a list of interfaces.
  -- Inputs: class name, interface names, variables, constructor(s), methods
  implementingClass :: Label -> [Label] -> [CSStateVar stvr] -> [MS mthd] ->
    [MS mthd] -> CS cls

  docClass :: String -> CS cls -> CS cls

type Initializers var val = [(VS var, VS val)]

class OOMethodSym mthd attch vis param bod var val typ | mthd -> attch vis param bod var val typ where
  method      :: Label -> vis -> attch -> VS typ ->
    [MS param] -> MS bod -> MS mthd
  getMethod   :: VS var -> MS mthd
  setMethod   :: VS var -> MS mthd
  constructor :: [MS param] -> Initializers var val -> MS bod -> MS mthd

  -- inOutMethod and docInOutMethod both need AttachmentSym
  inOutMethod :: Label -> vis -> attch -> InOutFunc mthd bod var
  docInOutMethod :: Label -> vis -> attch -> DocInOutFunc mthd bod var

privMethod
  ::
    ( OOMethodSym mthd attch vis param bod var val typ
    , AttachmentSym attch
    , VisibilitySym vis
    )
  => Label -> VS typ -> [MS param] -> MS bod -> MS mthd
privMethod n = method n private instanceLevel

pubMethod
  ::
    ( OOMethodSym mthd attch vis param bod var val typ
    , AttachmentSym attch
    , VisibilitySym vis
    )
  => Label -> VS typ -> [MS param] -> MS bod -> MS mthd
pubMethod n = method n public instanceLevel

initializer
  :: (OOMethodSym mthd attch vis param bod var val typ, BodySym bod block)
  => [MS param] -> Initializers var val -> MS mthd
initializer ps is = constructor ps is (body [])

nonInitConstructor
  :: (OOMethodSym mthd attch vis param bod var val typ)
  => [MS param] -> MS bod -> MS mthd
nonInitConstructor ps = constructor ps []

type StateVar = Doc
type CSStateVar stvr = CS stvr

-- | Class for representing class variables, both instance- and class-level.
-- Used when creating a class, to hold extra information about `Attachment`
-- and `Visibility`.
-- Usually 'Doc' is used for the representation.
class StateVarSym stvr attch vis var val | stvr -> attch vis var val where
  -- | Given a visibility, attachment, and variable, represent the declaration
  -- of a state variable with no initial value.
  stateVar :: vis -> attch -> VS var -> CSStateVar stvr
  -- | Given a visibility, attachment, variable, and initial value,
  -- represent the declaration of a state variable with the given initial value.
  stateVarDef :: vis -> attch -> VS var -> VS val -> CSStateVar stvr
  -- | Given a visibility, variable, and value, represent the declaration of
  -- a state constant with the given value.
  constVar :: vis ->  VS var -> VS val -> CSStateVar stvr

privDVar
  ::
    ( AttachmentSym attch
    , VisibilitySym vis
    , StateVarSym stvr attch vis var val
    )
  => VS var -> CSStateVar stvr
privDVar = stateVar private instanceLevel

pubDVar
  ::
    ( AttachmentSym attch
    , VisibilitySym vis
    , StateVarSym stvr attch vis var val
    )
  => VS var -> CSStateVar stvr
pubDVar = stateVar public instanceLevel

pubSVar
  ::
    ( AttachmentSym attch
    , VisibilitySym vis
    , StateVarSym stvr attch vis var val
    )
  => VS var -> CSStateVar stvr
pubSVar = stateVar public classLevel

-- | Used to differentiate whether a member is attached to the class or the instance
class AttachmentSym attch where
  classLevel  :: attch
  instanceLevel :: attch

attachmentTag :: (AttachmentSym attch) => AttachmentTag -> attch
attachmentTag ClassLevel = classLevel
attachmentTag InstanceLevel = instanceLevel

class OOTypeSym typ where
  obj :: ClassName -> VS typ

class OOVariableSym var val typ | var -> val typ where
  -- | A class-level variable, separate from its class (i.e. `v`, not `C.v`)
  classVar          :: Label -> VS typ -> VS var
  -- | A class-level constant, separate from its class (i.e. `v`, not `C.v`)
  classConst        :: Label -> VS typ -> VS var
  -- | Given a class `C` and a class-level variable `v`, creates `C.v`
  classVarAccess    :: VS typ -> VS var -> VS var
  -- | Given a class `C` from an external module and a class-level variable `v`,
  -- performs any necessary imports and creates `C.v`
  extClassVarAccess :: VS typ -> VS var -> VS var
  -- | Given an instance `i` and an instance-level variable `v`, creates `i.v`
  instanceVarAccess :: VS val -> VS var -> VS var

($->)
  :: (OOVariableSym var val typ)
  => VS val -> VS var -> VS var
infixl 9 $->
($->) = instanceVarAccess

class SelfSym var where
  -- | `self` keyword
  self              :: VS var

-- | Given a variable `v`, creates `self.v`
instanceVarSelf
  :: (OOVariableSym var val typ, SelfSym var, VariableValue var val)
  => VS var -> VS var
instanceVarSelf = instanceVarAccess (valueOf self)

-- for values that can include expressions
class OOValueExpression var val typ | typ -> var val, var -> val typ, val -> var typ where
  newObjMixedArgs         ::            MixedCtorCall var val typ
  extNewObjMixedArgs      :: Library -> MixedCtorCall var val typ
  libNewObjMixedArgs      :: Library -> MixedCtorCall var val typ

selfMethodCall
  :: (InternalValueExp var val typ, VariableValue var val, SelfSym var)
  => PosCall val typ
selfMethodCall n t = objMethodCall t (valueOf self) n

newObj
  :: (OOValueExpression var val typ) => PosCtorCall val typ
newObj t vs = newObjMixedArgs t vs []

extNewObj
  :: (OOValueExpression var val typ) => Library -> PosCtorCall val typ
extNewObj l t vs = extNewObjMixedArgs l t vs []

libNewObj
  :: (OOValueExpression var val typ) => Library -> PosCtorCall val typ
libNewObj l t vs = libNewObjMixedArgs l t vs []

-- TODO [Brandon Bosman, 07/22/2026]: Give this a better name
-- | A class for representing method calls, both instance- and class-level
class InternalValueExp var val typ | val -> var typ where
  -- TODO [Brandon Bosman, 07/22/2026]: rename this to `instanceMethodCallMixedArgs'`
  -- | Generic function for calling a method.
  --   Takes the function name, the return type, the object, a list of
  --   positional arguments, and a list of named arguments.
  objMethodCallMixedArgs'
    :: Label -> VS typ -> VS val -> [VS val] -> NamedArgs var val -> VS val
  -- | Generic function for calling a class method.
  --   Takes the function name, the return type, the class type,
  --   a list of positional arguments, and a list of named arguments.
  classMethodCallMixedArgs'
    :: Label -> VS typ -> VS typ -> [VS val] -> NamedArgs var val -> VS val

-- | Calling a method. t is the return type of the method, o is the
--   object, f is the method name, and ps is a list of positional arguments.
objMethodCall
  :: (InternalValueExp var val typ)
  => VS typ -> VS val -> Label -> [VS val] -> VS val
objMethodCall t o f ps = objMethodCallMixedArgs' f t o ps []

-- | Calling a method with named arguments.
objMethodCallNamedArgs
  :: (InternalValueExp var val typ)
  => VS typ -> VS val -> Label -> NamedArgs var val -> VS val
objMethodCallNamedArgs t o f = objMethodCallMixedArgs' f t o []

-- | Calling a method with a mix of positional and named arguments.
objMethodCallMixedArgs
  :: (InternalValueExp var val typ)
  => VS typ -> VS val -> Label -> [VS val] -> NamedArgs var val -> VS val
objMethodCallMixedArgs t o f = objMethodCallMixedArgs' f t o

-- | Calling a method with no parameters.
objMethodCallNoParams
  :: (InternalValueExp var val typ)
  => VS typ -> VS val -> Label -> VS val
objMethodCallNoParams t o f = objMethodCall t o f []

-- | Calling a class method. t is the return type of the method, c is the
--   class, f is the method name, and ps is a list of positional arguments.
classMethodCall
  :: (InternalValueExp var val typ)
  => VS typ -> VS typ -> Label -> [VS val] -> VS val
classMethodCall t c f ps = classMethodCallMixedArgs' f t c ps []

-- | Calling a class method with named arguments.
classMethodCallNamedArgs
  :: (InternalValueExp var val typ)
  => VS typ -> VS typ -> Label -> NamedArgs var val -> VS val
classMethodCallNamedArgs t c f = classMethodCallMixedArgs' f t c []

-- | Calling a class method with a mix of positional and named arguments.
classMethodCallMixedArgs
  :: (InternalValueExp var val typ)
  => VS typ
  -> VS typ
  -> Label
  -> [VS val]
  -> NamedArgs var val
  -> VS val
classMethodCallMixedArgs t c f = classMethodCallMixedArgs' f t c

-- | Calling a class method with no parameters.
classMethodCallNoParams
  :: (InternalValueExp var val typ)
  => VS typ -> VS typ -> Label -> VS val
classMethodCallNoParams t c f = classMethodCall t c f []

class OODeclStatement stmt var scope val | stmt -> var scope val where
  objDecDef    :: VS var -> scope -> VS val -> MS stmt
  -- Parameters: variable to store the object, scope of the variable,
  --             constructor arguments.  Object type is not needed,
  --             as it is inferred from the variable's type.
  objDecNew    :: VS var -> scope -> [VS val] -> MS stmt
  extObjDecNew :: Library -> VS var -> scope -> [VS val] -> MS stmt

objDecNewNoParams
  :: (OODeclStatement stmt var scope val)
  => VS var -> scope
  -> MS stmt
objDecNewNoParams v tp = objDecNew v tp []

extObjDecNewNoParams
  :: (OODeclStatement stmt var scope val)
  => Library -> VS var -> scope -> MS stmt
extObjDecNewNoParams l v tp = extObjDecNew l v tp []

class OOFuncAppStatement stmt var val | stmt -> var val where
  selfInOutCall :: InOutCall stmt var val

class ObserverPattern stmt typ | stmt -> typ where
  notifyObservers :: VS FuncData -> VS typ -> MS stmt

observerListName :: Label
observerListName = "observerList"

initObserverList
  :: (TypeSym typ, VariableSym var typ, DeclStatement bod stmt var scope val)
  => VS typ -> [VS val] -> scope -> MS stmt
initObserverList t os scp = listDecDef (var observerListName (listType t)) scp os

addObserver
  ::
    ( TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    , ValueSym val typ
    , List val
    , ListStatement stmt val
    )
  => VS val -> MS stmt
addObserver o = listAdd obsList lastelem o
  where obsList = valueOf $ listOf observerListName (onStateValue valueType o)
        lastelem = listSize obsList

class StrategyPattern bod block var val | block -> bod var val where
  runStrategy
    :: Label -> [(Label, MS bod)] -> Maybe (VS val) -> Maybe (VS var) -> MS block

class OOFunctionSym val typ | val -> typ, typ -> val where
  func :: Label -> VS typ -> [VS val] -> VS FuncData
  objAccess :: VS val -> VS FuncData -> VS val

($.) :: (OOFunctionSym val typ) => VS val -> VS FuncData -> VS val
infixl 9 $.
($.) = objAccess

selfAccess
  :: (VariableValue var val, SelfSym var, OOFunctionSym val typ)
  => VS FuncData -> VS val
selfAccess = objAccess (valueOf self)

class GetSet var val | val -> var where
  get :: VS val -> VS var -> VS val
  set :: VS val -> VS var -> VS val -> VS val

convTypeOO :: (TypeSym typ, OOTypeSym typ) => CodeType -> VS typ
convTypeOO (Object n) = obj n
convTypeOO (Reference t) = referenceType (convTypeOO t)
convTypeOO t = convType t

-- | Part of the PatternTest GOOL tests. Defines an Observer class.
module GOOL.Observer (observer, observerName, printNum, x) where

import Drasil.GOOL (OOProg, VS, CS, FS, MS, FileSym(..), AttachmentSym(..),
  BodySym, BlockSym, oneLiner, TypeSym(..), PrintConsole(..), VariableSym(..),
  OOVariableSym, SelfSym(..), instanceVarSelf, Literal(..), VariableValue(..),
  VisibilitySym(..), OOMethodSym(..), initializer, StateVarSym(..), ClassSym(..),
  ModuleSym(..))
import Prelude hiding (return,print,log,exp,sin,cos,tan)

observerName, observerDesc, printNum :: String
-- | Class name.
observerName = "Observer"
-- | Class description.
observerDesc = "This is an arbitrary class acting as an Observer"
-- | A method name within the class.
printNum = "printNum"

-- | Creates the observer class.
observer
  :: (OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => FS file
observer = fileDoc (buildModule observerName [] [] [docClass observerDesc
  helperClass])

-- | Makes a variable @x@.
x :: (TypeSym typ, VariableSym var typ) => VS var
x = var "x" int

-- | Acces the @x@ attribute of @self@.
selfX ::
  ( TypeSym typ
  , VariableSym var typ
  , OOVariableSym var val typ
  , SelfSym var
  , VariableValue var val
  )
  => VS var
selfX = instanceVarSelf x

-- | Helper function to create the class.
helperClass
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , AttachmentSym attch
    , VisibilitySym vis
    , StateVarSym stvr attch vis var val
    , ClassSym cls stvr mthd
    , OOMethodSym mthd attch vis param bod var val typ
    , PrintConsole stmt val
    , TypeSym typ
    , Literal val typ
    , VariableSym var typ
    , OOVariableSym var val typ
    , SelfSym var
    , VariableValue var val
    )
  => CS cls
helperClass = buildClass Nothing [stateVar public instanceLevel x]
  [observerConstructor] [printNumMethod, getMethod x, setMethod x]

-- | Default value for observer class is 5.
observerConstructor
  ::
    ( BodySym bod block
    , TypeSym typ
    , VariableSym var typ
    , OOMethodSym mthd attch vis param bod var val typ
    , Literal val typ
    )
  => MS mthd
observerConstructor = initializer [] [(x, litInt 5)]

-- | Create the @printNum@ method.
printNumMethod
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , TypeSym typ
    , OOMethodSym mthd attch vis param bod var val typ
    , AttachmentSym attch
    , VisibilitySym vis
    , PrintConsole stmt val
    , VariableSym var typ
    , OOVariableSym var val typ
    , SelfSym var
    , VariableValue var val
    )
  => MS mthd
printNumMethod = method printNum public instanceLevel void [] $
  oneLiner $ printLn $ valueOf selfX

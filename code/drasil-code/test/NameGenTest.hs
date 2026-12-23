module NameGenTest (nameGenTestOO, nameGenTestProc) where

import Drasil.GOOL (OOProg, MS, BodySym(..), BlockSym(..), TypeSym(..),
  VariableSym(var), Literal(..), DeclStatement(..), ControlStatement(..),
  MethodSym(..), VariableValue(..), Comparison(..), listSlice, List(..),
  ParameterSym(..), VisibilitySym(..), ScopeSym(..), InternalList)
import qualified Drasil.GOOL as OO (GS, ProgramSym(..), FileSym(..),
  ModuleSym(..))
import Drasil.GProc (ProcProg)
import qualified Drasil.GProc as GProc (GS, ProgramSym(..), FileSym(..),
  ModuleSym(..))

nameGenTestOO
  :: OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
  => OO.GS prg
nameGenTestOO = OO.prog "NameGenTest" "" [OO.fileDoc $ OO.buildModule
  "NameGenTest" [] [main, helper] []]

nameGenTestProc
  :: (ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ)
  => GProc.GS prg
nameGenTestProc = GProc.prog "NameGenTest" "" [GProc.fileDoc $ GProc.buildModule
  "NameGenTest" [] [main, helper]]

helper
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , TypeSym typ
    , Literal val typ
    , ScopeSym scope
    , VariableSym var typ
    , VariableValue var val
    , Comparison val
    , List val
    , InternalList block var val
    , ParameterSym param var
    , VisibilitySym vis
    , DeclStatement bod stmt var scope val
    , ControlStatement bod stmt var val
    , MethodSym mthd vis param bod var typ
    )
  => MS mthd
helper = function "helper" private void [param temp] $ body
  [block [listDec 2 result local],
    listSlice result (valueOf temp) (Just (litInt 1)) (Just (litInt 3)) Nothing,
    block [assert (listSize (valueOf result) ?== litInt 2) (litString "Result list should have 2 elements after slicing.")]]
  where
    temp = var "temp" (listType int)
    result = var "result" (listType int)

main
  ::
    ( BlockSym block stmt
    , BodySym bod block
    , TypeSym typ
    , Literal val typ
    , ScopeSym scope
    , VariableSym var typ
    , VariableValue var val
    , Comparison val
    , List val
    , InternalList block var val
    , DeclStatement bod stmt var scope val
    , ControlStatement bod stmt var val
    , MethodSym mthd vis param bod var typ
    )
  => MS mthd
main = mainFunction $ body
  [block [
    listDecDef temp mainFn [litInt 1, litInt 2, litInt 3],
    listDec 2 result mainFn],
    listSlice result (valueOf temp) (Just (litInt 1)) (Just (litInt 3)) Nothing,
    block [assert (listSize (valueOf result) ?== litInt 2) (litString "Result list should have 2 elements after slicing.")],
    block [assert (listAccess (valueOf result) (litInt 0) ?== litInt 2) (litString "First element of result should be 2.")]]
  where
    temp = var "temp" (listType int)
    result = var "result" (listType int)

-- | Language-polymorphic functions that are defined by GOOL code
module Drasil.Shared.LanguageRenderer.Macros (
  ifExists, decrement1, increment1, runStrategy,
  listSlice, makeSetterVal, stringListVals, stringListLists, forRange,
  notifyObservers, notifyObservers', arrayDecAsList
) where

import Drasil.Shared.CodeType (CodeType(..))
import Drasil.Shared.InterfaceCommon (Label, bodyStatements, oneLiner,
  VariableSym, VariableElim(..), getCodeType, listOf, ValueSym(valueType),
  NumericExpression((#+), (#-), (#*), (#/)), Comparison(..),
  BooleanExpression((?&&), (?||)), List, at, EmptyStatement(emptyStmt),
  MultiStatement(multi), ValueStatement(valStmt),
  AssignStatement((&+=), (&-=), (&++)), (&=), convScope, VariableValue, BodySym,
  ControlStatement, DeclStatement, Literal)
import qualified Drasil.Shared.InterfaceCommon as IC
import Drasil.GOOL.InterfaceGOOL (($.), observerListName, OOFunctionSym)
import Drasil.Shared.RendererClassesCommon (RenderValue(cast),
  ValueElim(valueInt))
import qualified Drasil.Shared.RendererClassesCommon as S (RenderValue)
import qualified Drasil.Shared.RendererClassesCommon as RC (BodyElim(..),
  StatementElim(statement))
import Drasil.Shared.Helpers (onStateValue, on2StateValues)
import Drasil.Shared.State (MS, VS, MS, lensMStoVS, genVarName, genLoopIndex,
  genVarNameIf, getVarScope)
import Drasil.Shared.AST (FuncData)

import Data.Maybe (fromMaybe, isNothing)
import Data.Functor ((<&>))
import Control.Lens.Zoom (zoom)
import Text.PrettyPrint.HughesPJ (Doc, vcat)

ifExists
  ::
    ( IC.ControlStatement bod stmt var val
    , IC.ValueExpression var val binder typ
    )
  => VS val -> MS bod -> MS bod -> MS stmt
ifExists v ifBody = IC.ifCond [(IC.notNull v, ifBody)]

decrement1
  :: (IC.AssignStatement stmt var val, IC.Literal val typ)
  => VS var -> MS stmt
decrement1 v = v &-= IC.litInt 1

increment1
  :: (IC.AssignStatement stmt var val, IC.Literal val typ)
  => VS var -> MS stmt
increment1 vr = vr &+= IC.litInt 1

strat
  :: (RC.BodyElim bod, RC.StatementElim stmt)
  => MS stmt -> MS bod -> MS Doc
strat = on2StateValues (\result b -> vcat [RC.body b,
  RC.statement result])

runStrategy
  :: ( EmptyStatement stmt
     , IC.AssignStatement stmt var val
     , RC.BodyElim bod
     , RC.StatementElim stmt
     )
  => Label
  -> [(Label, MS bod)]
  -> Maybe (VS val)
  -> Maybe (VS var)
  -> MS Doc
runStrategy l strats rv av = maybe
  (strError l "RunStrategy called on non-existent strategy")
  (strat resultState) (lookup l strats)
  where resultState = maybe emptyStmt asgState av
        asgState v = maybe (strError l
          "Attempt to assign null return to a Value") (v &=) rv
        strError n s = error $ "Strategy '" <> n <> "': " <> s <> "."

listSlice
  ::
    ( BodySym bod block
    , IC.BlockSym block stmt
    , EmptyStatement stmt
    , IC.ScopeSym scp
    , IC.DeclStatement bod stmt var scp val
    , AssignStatement stmt var val
    , IC.ControlStatement bod stmt var val
    , IC.TypeSym typ
    , IC.Literal val typ
    , BooleanExpression val
    , Comparison val
    , NumericExpression val
    , IC.ValueExpression var val binder typ
    , VariableSym var typ
    , IC.VariableValue var val
    , IC.IndexTranslator val
    , IC.List val
    , IC.ListStatement stmt val
    , ValueElim val
    , VariableElim var typ
    )
  => Maybe (VS val)
  -> Maybe (VS val)
  -> Maybe (VS val)
  -> VS var
  -> VS val
  -> MS block
listSlice beg end step vnew vold = do

  l_temp <- genVarName [] "temp"
  l_i <- genLoopIndex
  vn <- zoom lensMStoVS vnew
  scpData <- getVarScope $ variableName vn
  let scp = convScope scpData
      var_temp = IC.var l_temp (onStateValue variableType vnew)
      v_temp = IC.valueOf var_temp
      var_i = IC.var l_i IC.int
      v_i = IC.valueOf var_i

  let step' = fromMaybe (IC.litInt 1) step
  stepV <- zoom lensMStoVS step'
  let mbStepV = valueInt stepV

  -- Generate fresh variable names if required
  begName <- genVarNameIf (isNothing beg && isNothing mbStepV) "begIdx"
  endName <- genVarNameIf (isNothing end && isNothing mbStepV) "endIdx"

  let (setBeg, begVal) = makeSetterVal begName step' mbStepV beg (IC.litInt 0)    (IC.listSize vold #- IC.litInt 1) scp
      (setEnd, endVal) = makeSetterVal endName step' mbStepV end (IC.listSize vold) (IC.litInt (-1)) scp

  mbBegV <- case beg of
        Nothing -> pure Nothing
        (Just b) -> zoom lensMStoVS b <&> valueInt
  mbEndV <- case end of
        Nothing -> pure Nothing
        (Just e) -> zoom lensMStoVS e <&> valueInt
  -- Get the condition for the for-loop
  let cond = case mbStepV of
              -- If step is a litInt, do a one-sided check
              (Just s) -> if s >= 0 then v_i ?< endVal else v_i ?> endVal
              Nothing -> case (mbBegV, mbEndV) of
                -- If both bounds are litInt's, do a two-sided check.
                -- Also, make sure step is in same direction as check.
                (Just b, Just e) -> if e >= b
                    then begVal ?<= v_i ?&& v_i ?< endVal ?&& step' ?> IC.litInt 0
                    else endVal ?< v_i ?&& v_i ?<= begVal ?&& step' ?< IC.litInt 0
                -- If bounds are not litInt's, do both two-sided checks
                _ ->  begVal ?<= v_i ?&& v_i ?< endVal ?&& step' ?> IC.litInt 0 ?||
                      endVal ?< v_i ?&& v_i ?<= begVal ?&& step' ?< IC.litInt 0

  IC.block [
    IC.listDec 0 var_temp scp,
    setBeg, setEnd,
    IC.for (IC.varDecDef var_i IC.local begVal) cond
      (maybe (var_i &++) (var_i &+=) step)
      (oneLiner $ IC.listAppend v_temp (IC.listAccess vold v_i)),
    vnew &= v_temp]

-- Java, C#, C++, and Swift --
-- | Gets the expression and code for setting bounds in a list slice
--   Input:
--   - String: var name for bound (to be created if necessary),
--   - VS val: step value
--   - Maybe Integer: literal value of step, if exists
--   - Maybe VS val: given value of bound
--   - VS val: value of bound if bound not given and step is positive
--   - VS val: value of bound if bound not given and step is negative
--   Output: (VS val): (setter, value) of bound
makeSetterVal
  ::
    ( EmptyStatement stmt
    , VariableSym var typ
    , IC.DeclStatement bod stmt var scope val
    , IC.TypeSym typ
    , Comparison val
    , IC.IndexTranslator val
    , IC.Literal val typ
    , IC.ValueExpression var val binder typ
    , IC.VariableValue var val
    )
  => Label
  -> VS val
  -> Maybe Integer
  -> Maybe (VS val)
  -> VS val
  -> VS val
  -> scope
  -> (MS stmt, VS val)
makeSetterVal _     _    _      (Just v) _  _  _   = (emptyStmt, v)
makeSetterVal _     _   (Just s) _       lb rb _   = (emptyStmt, if s > 0 then lb else rb)
makeSetterVal vName step _       _       lb rb  scp =
  let theVar = IC.var vName IC.int
      theSetter = IC.varDecDef theVar scp $ IC.inlineIf (step ?> IC.litInt 0) lb rb
  in (theSetter, IC.intToIndex $ IC.valueOf theVar)

stringListVals
  :: ( MultiStatement stmt
     , IC.AssignStatement stmt var val
     , IC.List val
     , ValueSym val typ
     , IC.Literal val typ
     , RenderValue var val typ
     , IC.TypeElim typ
     , VariableElim var typ
     )
  => [VS var] -> VS val -> MS stmt
stringListVals vars sl = zoom lensMStoVS sl >>= (\slst -> multi $ checkList
  (getCodeType $ valueType slst))
  where checkList (List String) = assignVals vars 0
        checkList _ = error
          "Value passed to stringListVals must be a list of strings"
        assignVals [] _ = []
        assignVals (v:vs) n = IC.assign v (cast (onStateValue variableType v)
          (IC.listAccess sl (IC.litInt n))) : assignVals vs (n+1)

stringListLists
  ::
    ( BodySym bod block
    , IC.BlockSym block stmt
    , IC.ControlStatement bod stmt var val
    , IC.TypeSym typ
    , ValueSym val typ
    , IC.Literal val typ
    , NumericExpression val
    , VariableSym var typ
    , IC.VariableValue var val
    , IC.List val
    , IC.ListStatement stmt val
    , IC.TypeElim typ
    , VariableElim var typ
    , S.RenderValue var val typ
    )
  => [VS var] -> VS val -> MS stmt
stringListLists lsts sl = do
  slst <- zoom lensMStoVS sl
  l_i <- genLoopIndex
  let
    checkList (List String) = mapM (zoom lensMStoVS) lsts >>= listVals .
      fmap (getCodeType . variableType)
    checkList _ = error
      "Value passed to stringListLists must be a list of strings"
    listVals [] = loop
    listVals (List _:vs) = listVals vs
    listVals _ = error
      "All values passed to stringListLists must have list types"
    loop = IC.forRange var_i (IC.litInt 0) (IC.listSize sl #/ numLists)
      (IC.litInt 1) (bodyStatements $ appendLists (IC.valueOf <$> lsts) 0)
    appendLists [] _ = []
    appendLists (v:vs) n = IC.listAppend v (cast
      (IC.innerType $ onStateValue valueType v)
      (IC.listAccess sl ((v_i #* numLists) #+ IC.litInt n)))
      : appendLists vs (n+1)
    numLists = IC.litInt (toInteger $ length lsts)
    var_i = IC.var l_i IC.int
    v_i = IC.valueOf var_i
  checkList (getCodeType $ valueType slst)

forRange
  ::
    ( IC.ScopeSym scope
    , IC.DeclStatement bod stmt var scope val
    , AssignStatement stmt var val
    , IC.ControlStatement bod stmt var val
    , Comparison val
    , IC.VariableValue var val
    )
  => VS var
  -> VS val
  -> VS val
  -> VS val
  -> MS bod
  -> MS stmt
forRange i initv finalv stepv = IC.for (IC.varDecDef i IC.local initv)
  (IC.valueOf i ?< finalv) (i &+= stepv)

observerIndex :: (IC.TypeSym typ, VariableSym var typ) => VS var
observerIndex = IC.var "observerIndex" IC.int

observerIdxVal
  :: (IC.TypeSym typ, VariableSym var typ, IC.VariableValue var val)
  => VS val
observerIdxVal = IC.valueOf observerIndex

obsList
  :: (IC.TypeSym typ, VariableSym var typ, IC.VariableValue var val)
  => VS typ -> VS val
obsList t = IC.valueOf $ listOf observerListName t

notify
  ::
    ( ValueStatement stmt val
    , IC.TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    , List val
    , OOFunctionSym val typ
    , BodySym bod block
    , IC.BlockSym block stmt
    )
  => VS typ -> VS FuncData -> MS bod
notify t f = oneLiner $ valStmt $ at (obsList t) observerIdxVal $. f

notifyObservers
  ::
    ( BodySym bod block
    , IC.BlockSym block stmt
    , IC.TypeSym typ
    , Literal val typ
    , VariableSym var typ
    , VariableValue var val
    , Comparison val
    , List val
    , ValueStatement stmt val
    , IC.ScopeSym scope
    , DeclStatement bod stmt var scope val
    , AssignStatement stmt var val
    , ControlStatement bod stmt var val
    , OOFunctionSym val typ
    )
  => VS FuncData -> VS typ -> MS stmt
notifyObservers f t = IC.for initv (observerIdxVal ?< IC.listSize (obsList t))
  (observerIndex &++) (notify t f)
  where initv = IC.varDecDef observerIndex IC.local $ IC.litInt 0

notifyObservers'
  ::
    ( BodySym bod block
    , IC.BlockSym block stmt
    , ValueStatement stmt val
    , IC.TypeSym typ
    , Literal val typ
    , VariableSym var typ
    , VariableValue var val
    , List val
    , ControlStatement bod stmt var val
    , OOFunctionSym val typ
    )
  => VS FuncData -> VS typ -> MS stmt
notifyObservers' f t = IC.forRange observerIndex initv (IC.listSize $ obsList t )
    (IC.litInt 1) (notify t f)
    where initv = IC.litInt 0

arrayDecAsList
  ::
    ( BodySym bod block
    , IC.BlockSym block stmt
    , MultiStatement stmt
    , IC.DeclStatement bod stmt var scope val
    , IC.ControlStatement bod stmt var val
    , IC.TypeSym typ
    , IC.Literal val typ
    , VariableSym var typ
    , IC.VariableValue var val
    , IC.ListStatement stmt val
    , VariableElim var typ
    )
  => Integer -> VS val -> VS var -> scope -> MS stmt
arrayDecAsList len dflt vr scp = do
  vr' <- zoom lensMStoVS vr
  let innerTp = IC.innerType $ pure $ variableType vr'
  i <- genVarName [] "i"
  multi [
    IC.varDecDef vr scp (IC.litList innerTp []),
    IC.forRange (IC.var i IC.int) (IC.litInt 0) (IC.litInt len) (IC.litInt 1)
      (oneLiner $ IC.listAppend (IC.valueOf vr) dflt)]

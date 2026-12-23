module Language.Drasil.Code.Imperative.Logging (
  logBody, loggedMethod, varLogFile
) where

import Control.Lens ((^.))
import Control.Lens.Zoom (zoom)
import Control.Monad.State (get)

import Language.Drasil.Code.Imperative.DrasilState (GenState, HasChoices(..))
import Language.Drasil.Choices (Logging(..))

import Drasil.GOOL (Label, block, VS, MS, BodySym(..), BlockSym(..), TypeSym(..),
  var, VariableElim(..), Literal(..), VariableValue(..), MultiStatement(..),
  DeclStatement(..), FileHandling(..), PrintFile(..), lensMStoVS, ScopeSym(..),
  VariableSym)

-- | Generates the body of a function with the given name, list of parameters,
-- and blocks to include in the body. If the user chose to turn on logging of
-- function calls, statements that log how the function was called are added to
-- the beginning of the body.
logBody
  ::
    ( TypeSym typ
    , Literal val typ
    , VariableSym var typ
    , VariableValue var val
    , ScopeSym scope
    , MultiStatement stmt
    , DeclStatement bod stmt var scope val
    , FileHandling stmt var val
    , PrintFile stmt val
    , BlockSym block stmt
    , BodySym bod block
    , VariableElim var typ
    )
  => Label -> [VS var] -> [MS block] -> GenState (MS bod)
logBody n vars b = do
  g <- get
  pure $ body $
    [loggedMethod (g ^. logName) n vars | LogFunc `elem` g ^. logKind] <> b

-- | Generates a block that logs, to the given 'FilePath', the name of a function,
-- and the names and values of the passed list of variables. Intended to be
-- used as the first block in the function, to log that it was called and what
-- inputs it was called with.
loggedMethod
  ::
    ( TypeSym typ
    , Literal val typ
    , VariableSym var typ
    , VariableValue var val
    , ScopeSym scope
    , MultiStatement stmt
    , DeclStatement bod stmt var scope val
    , FileHandling stmt var val
    , PrintFile stmt val
    , BlockSym block stmt
    , VariableElim var typ
    )
  => FilePath -> Label -> [VS var] -> MS block
loggedMethod lName n vars = block [
      varDec varLogFile local,
      openFileA varLogFile (litString lName),
      printFileStrLn valLogFile ("function " <> n <> " called with inputs: {"),
      multi $ printInputs vars,
      printFileStrLn valLogFile "  }",
      closeFile valLogFile]
  where
    printInputs [] = []
    printInputs [v] = [
      zoom lensMStoVS v >>= (\v' -> printFileStr valLogFile ("  " <>
        variableName v' <> " = ")),
      printFileLn valLogFile (valueOf v)]
    printInputs (v:vs) = [
      zoom lensMStoVS v >>= (\v' -> printFileStr valLogFile ("  " <>
        variableName v' <> " = ")),
      printFile valLogFile (valueOf v),
      printFileStrLn valLogFile ", "] <> printInputs vs

-- | The variable representing the log file in write mode.
varLogFile :: (TypeSym typ, VariableSym var typ) => VS var
varLogFile = var "outfile" outfile

-- | The value of the variable representing the log file in write mode.
valLogFile
  :: (TypeSym typ, VariableSym var typ, VariableValue var val)
  => VS val
valLogFile = valueOf varLogFile

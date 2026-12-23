-- | Simple GOOL test program for making sure generated programs can read
-- and write to files. See stable/gooltest for more details on what is generated through this.
module FileTests (fileTestsOO, fileTestsProc) where

import Drasil.GOOL (MS, OOProg, BodySym(..), BlockSym(..), TypeSym(..),
  DeclStatement(..), PrintConsole(..), FileHandling(..), PrintFile(..),
  ReadFile(..), ControlStatement(..), VariableSym(var), Literal(..),
  VariableValue(..), Comparison(..), List(..), MethodSym(..), ScopeSym(..))
import qualified Drasil.GOOL as OO (GS, ProgramSym(..), FileSym(..),
  ModuleSym(..))
import Drasil.GProc (ProcProg)
import qualified Drasil.GProc as GProc (GS, ProgramSym(..), FileSym(..),
  ModuleSym(..))

-- | Creates a program in GOOL to test reading and writing to files.
fileTestsOO
  :: (OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ)
  => OO.GS prg
fileTestsOO = OO.prog "FileTests" "" [OO.fileDoc (OO.buildModule "FileTests" []
  [fileTestMethod] [])]

-- | Creates a program in GProc to test reading and writing to files.
fileTestsProc
  :: (ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ)
  => GProc.GS prg
fileTestsProc = GProc.prog "FileTests" "" [GProc.fileDoc (GProc.buildModule
  "FileTests" [] [fileTestMethod])]

-- | File test method starts with 'writeStory' and ends with 'goodBye'.
fileTestMethod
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
    , DeclStatement bod stmt var scope val
    , ControlStatement bod stmt var val
    , PrintConsole stmt val
    , FileHandling stmt var val
    , PrintFile stmt val
    , ReadFile stmt var val
    , MethodSym mthd vis param bod var typ
    )
  => MS mthd
fileTestMethod = mainFunction (body [writeStory, block [readStory], goodBye])

-- | Generates functions that write to the file.
writeStory
  ::
    ( BlockSym block stmt
    , TypeSym typ
    , Literal val typ
    , ScopeSym scope
    , VariableSym var typ
    , VariableValue var val
    , Comparison val
    , DeclStatement bod stmt var scope val
    , ControlStatement bod stmt var val
    , FileHandling stmt var val
    , PrintFile stmt val
    , ReadFile stmt var val
    )
  => MS block
writeStory = block [
  varDec (var "fileToWrite" outfile) mainFn,

  openFileW (var "fileToWrite" outfile) (litString "testText.txt"),
  printFile (valueOf $ var "fileToWrite" outfile) (litInt 0),
  printFileLn (valueOf $ var "fileToWrite" outfile) (litDouble 0.89),
  printFileStr (valueOf $ var "fileToWrite" outfile) "ello",
  printFileStrLn (valueOf $ var "fileToWrite" outfile) "bye",
  printFileStrLn (valueOf $ var "fileToWrite" outfile) "!!",
  closeFile (valueOf $ var "fileToWrite" outfile),

  varDec (var "fileToRead" infile) mainFn,
  openFileR (var "fileToRead" infile) (litString "testText.txt"),
  varDec (var "fileLine" string) mainFn,
  getFileInput (valueOf $ var "fileToRead" infile)
                    (var "fileLine" string),
  discardFileLine (valueOf $ var "fileToRead" infile),
  assert (valueOf (var "fileLine" string) ?!= litString "") (litString "First line should not be empty."),
  listDec 0 (var "fileContents" (listType string)) mainFn]

-- | Generates functions to read from a file.
readStory
  ::
    ( TypeSym typ
    , VariableSym var typ
    , VariableValue var val
    , ReadFile stmt var val
    )
  => MS stmt
readStory = getFileInputAll (valueOf $ var "fileToRead" infile)
  (var "fileContents" (listType string))

-- | Prints the result of the 'readStory' function. Should be the same as
-- what was given in 'writeStory'.
goodBye
  ::
    ( BlockSym block stmt
    , TypeSym typ
    , Comparison val
    , Literal val typ
    , VariableSym var typ
    , VariableValue var val
    , List val
    , ControlStatement bod stmt var val
    , PrintConsole stmt val
    , FileHandling stmt var val
    )
  => MS block
goodBye = block [
  printLn (valueOf $ var "fileContents" (listType string)),
  assert (listSize (valueOf (var "fileContents" (listType string))) ?> litInt 0)
  (litString "fileContents should not be empty."),
  closeFile (valueOf $ var "fileToRead" infile)]

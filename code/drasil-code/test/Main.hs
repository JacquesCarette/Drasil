{-# LANGUAGE QuasiQuotes #-}

-- | Main module to gather all the GOOL tests and generate them.
module Main (main) where

import Control.Monad.State (evalState, runState)
import Control.Lens ((^.))
import System.OsPath (osp)
import Prelude hiding (return,print,log,exp,sin,cos,tan)

import Drasil.FileHandling (FileLayout, directory, ps, ps, (</>))
import Drasil.GOOL (OOProg, Literal, Comparison, GetSet, StrategyPattern,
  ObserverPattern, DeclStatement, ControlStatement, javaProg, pyProg, csProg,
  cppSProg, cppHProg, swiftProg, initialState, ProgData(..), headers, sources,
  mainMod, GOOLState)
import qualified Drasil.GOOL as OO (gsUnwrap, GS)
import Drasil.GProc (ProcProg, NativeVectorType, NativeVector, jlProg, mlProg)
import qualified Drasil.GProc as Proc (GS)
import Drasil.TestingKit (testMain)
import Drasil.TestingKit.Golden (goldenTestingGroup, goldenTest)
import Language.Drasil.Code (ImplementationType(..), Lang(..), genMakefile,
  mkSourceManifest, toFileLayout)

import HelloWorld (helloWorldOO, helloWorldProc)
import GOOL.PatternTest (patternTest)
import FileTests (fileTestsOO, fileTestsProc)
import OOVector (ooVector)
import NameGenTest (nameGenTestOO, nameGenTestProc)
import VectorTest (vectorTestProc)
import Test.Tasty (TestTree, testGroup)

-- | Renders five GOOL tests (FileTests, HelloWorld, OOVector, PatternTest, and NameGenTest)
-- in Java, Python, C#, C++, Swift, and Julia.
main :: IO ()
main = testMain codeGenTestGroup

codeGenTestGroup :: TestTree
codeGenTestGroup =
  testGroup
    "Codegen Test"
    [ testGroup
        "GOOL"
        [ goolTestGroup "HelloWorldOO" helloWorldOO,
          goolTestGroup "PatternTestOO" patternTest,
          goolTestGroup "FileTestsOO" fileTestsOO,
          goolTestGroup "NameGenTestOO" nameGenTestOO,
          goolTestGroup "OOVector" ooVector
        ],
      testGroup
        "GProc"
        [ gProcTestGroup "HelloWorldProc" helloWorldProc,
          gProcTestGroup "FileTestsProc" fileTestsProc,
          gProcTestGroup "NameGenTestProc" nameGenTestProc,
          gProcVectorTestGroup "VectorTestProc" vectorTestProc
        ]
    ]

goolTestGroup
  :: String
  -> ( forall prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ.
       ( OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
       , GetSet var val
       , StrategyPattern bod block var val
       , ObserverPattern stmt typ
       ) => OO.GS prg
     )
  -> TestTree
goolTestGroup n p =
  goldenTestingGroup
    ([osp|test/build|] </> [ps|{n}|])
    ([osp|test/golden|] </> [ps|{n}|])
    n
    [ goldenTest "java" $ directory [ps|java|] $ genCodeGOOL Java javaProg p,
      goldenTest "python" $ directory [ps|python|] $ genCodeGOOL Python pyProg p,
      goldenTest "csharp" $ directory [ps|csharp|] $ genCodeGOOL CSharp csProg p,
      goldenTest "cpp" $ directory [ps|cpp|] $ genCodeCpp p,
      goldenTest "swift" $ directory [ps|swift|] $ genCodeGOOL Swift swiftProg p
    ]

genCodeCpp
  :: ( forall prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'.
       ( OOProg prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'
       , GetSet var' val'
       , StrategyPattern bod' block' var' val'
       , ObserverPattern stmt' typ'
       ) => OO.GS prg'
     )
  -> [FileLayout]
genCodeCpp p =
  let
    gs = OO.gsUnwrap (evalState p initialState)
    (pHdr, _) = runState p gs
    pdHdr = cppHProg pHdr
    (pSrc, gsSrc) = runState p gs
    pdSrc = cppSProg pSrc
    fileInfoState = mkSourceManifest (reverse $ gsSrc ^. headers) (reverse $ gsSrc ^. sources) (gsSrc ^. mainMod)
  in toFileLayout (progMods pdSrc <> progMods pdHdr) <> [genMakefile Cpp [] Program Nothing fileInfoState (pdSrc {progMods = progMods pdHdr <> progMods pdSrc})]

gProcTestGroup
  :: String
  ->
    ( forall prg file mod mthd vis param bod block stmt var scope val binder typ.
      -- TODO [Brandon Bosman, 09/21/2026]: Add Literal, Comparision, DeclStatement, ControlStatement to ProcProg
      ( Literal val typ
      , Comparison val
      , DeclStatement bod stmt var scope val
      , ControlStatement bod stmt var val
      , ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ
      ) => Proc.GS prg)
  -> TestTree
gProcTestGroup n p =
  goldenTestingGroup
    ([osp|test/build|] </> [ps|{n}|])
    ([osp|test/golden|] </> [ps|{n}|])
    n
    [ goldenTest "julia" $ directory [ps|julia|] $ genCodeProc Julia jlProg p,
      goldenTest "matlab" $ directory [ps|matlab|] $ genCodeProc Matlab mlProg p
    ]

gProcVectorTestGroup
  :: String
  ->
    ( forall prg file mod mthd vis param bod block stmt var scope val binder typ.
      ( Comparison val
      , NativeVectorType typ
      , NativeVector val typ
      , DeclStatement bod stmt var scope val
      , ControlStatement bod stmt var val
      , ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ
      ) => Proc.GS prg
    )
  -> TestTree
gProcVectorTestGroup n p =
  goldenTestingGroup
    ([osp|test/build|] </> [ps|{n}|])
    ([osp|test/golden|] </> [ps|{n}|])
    n
    [ goldenTest "julia" $ directory [ps|julia|] $ genCodeProcNoMake jlProg p,
      goldenTest "matlab" $ directory [ps|matlab|] $ genCodeProcNoMake mlProg p
    ]

genCodeProcNoMake
  ::
    ( NativeVectorType typ
    , NativeVector val typ
    , ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => (prg -> ProgData)
  ->
    ( forall prg' file' mod' mthd' vis' param' bod' block' stmt' var' scope' val' binder' typ'.
      ( Comparison val'
      , NativeVectorType typ'
      , NativeVector val' typ'
      , DeclStatement bod' stmt' var' scope' val'
      , ProcProg prg' file' mod' mthd' vis' param' bod' block' stmt' var' scope' val' binder' typ'
      ) => Proc.GS prg'
    )
  -> [FileLayout]
genCodeProcNoMake unRepr p =
  let
    (p', gs') = runState p initialState
    prog = unRepr p'
  in seq gs' $ toFileLayout (progMods prog)

genCodeGOOL
  ::
    ( OOProg prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
    , GetSet var val
    , StrategyPattern bod block var val
    , ObserverPattern stmt typ
    )
  => Lang
  -> (prg -> ProgData)
  -> ( forall prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'.
       ( OOProg prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'
       , GetSet var' val'
       , StrategyPattern bod' block' var' val'
       , ObserverPattern stmt' typ'
       ) => OO.GS prg'
     )
  -> [FileLayout]
genCodeGOOL l unRepr p =
  let
    gs = OO.gsUnwrap (evalState p initialState)
    (p', gs') = runState p gs
  in genCode' l (unRepr p') gs'

genCodeProc
  :: (ProcProg prg file mod mthd vis param bod block stmt var scope val binder typ)
  => Lang
  -> (prg -> ProgData)
  -> ( forall prg' file' mod' mthd' vis' param' bod' block' stmt' scope' typ' val' var' binder'.
       ( ProcProg prg' file' mod' mthd' vis' param' bod' block' stmt' scope' typ' val' var' binder'
       ) => Proc.GS prg'
     )
  -> [FileLayout]
genCodeProc l unRepr p =
  let
    (p', gs') = runState p initialState
  in genCode' l (unRepr p') gs'

genCode' :: Lang -> ProgData -> GOOLState -> [FileLayout]
genCode' l pd gs' =
  let
    fileInfoState = mkSourceManifest (gs' ^. headers) (gs' ^. sources) (gs' ^. mainMod)
  in toFileLayout (progMods pd) <> [genMakefile l [] Program Nothing fileInfoState pd]

{-# LANGUAGE QuasiQuotes #-}

-- | Main module to gather all the GOOL tests and generate them.
module Main (main) where

import Control.Monad.State (evalState, runState)
import Control.Lens ((^.))
import System.OsPath (osp)
import Prelude hiding (return,print,log,exp,sin,cos,tan)

import Drasil.FileHandling (FileLayout, directory, ps, ps, (</>))
import Drasil.GOOL (OOProg, Literal, Comparison, GetSet, StrategyPattern,
  ObserverPattern, DeclStatement, ControlStatement, unJC, javaProg, unPC, pyProg,
  unCSC, csProg, unCPPSC, cppSProg, unCPPHC, cppHProg, unSC, swiftProg,
  initialState, ProgData(..), headers, sources, mainMod, GOOLState)
import qualified Drasil.GOOL as OO (unCI, gsUnwrap, GSProgram)
import Drasil.GProc (ProcProg, NativeVectorType, NativeVector, unJLC, jlProg,
  unMLC, mlProg)
import qualified Drasil.GProc as Proc (GSProgram)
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
  -> ( forall r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ.
       ( OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
       , GetSet r var val
       , StrategyPattern r bod block var val
       , ObserverPattern r stmt typ
       ) => OO.GSProgram r prg
     )
  -> TestTree
goolTestGroup n p =
  goldenTestingGroup
    ([osp|test/build|] </> [ps|{n}|])
    ([osp|test/golden|] </> [ps|{n}|])
    n
    [ goldenTest "java" $ directory [ps|java|] $ genCodeGOOL Java (javaProg . unJC) p,
      goldenTest "python" $ directory [ps|python|] $ genCodeGOOL Python (pyProg . unPC) p,
      goldenTest "csharp" $ directory [ps|csharp|] $ genCodeGOOL CSharp (csProg . unCSC) p,
      goldenTest "cpp" $ directory [ps|cpp|] $ genCodeCpp p,
      goldenTest "swift" $ directory [ps|swift|] $ genCodeGOOL Swift (swiftProg . unSC) p
    ]

genCodeCpp
  :: ( forall s prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'.
       ( OOProg s prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'
       , GetSet s var' val'
       , StrategyPattern s bod' block' var' val'
       , ObserverPattern s stmt' typ'
       ) => OO.GSProgram s prg'
     )
  -> [FileLayout]
genCodeCpp p =
  let
    gs = OO.gsUnwrap $ OO.unCI (evalState p initialState)
    (pSrc, gsSrc) = runState p gs
    pdSrc = cppSProg $ unCPPSC pSrc
    (pHdr, _) = runState p gsSrc
    pdHdr = cppHProg $ unCPPHC pHdr
    fileInfoState = mkSourceManifest (reverse $ gsSrc ^. headers) (reverse $ gsSrc ^. sources) (gsSrc ^. mainMod)
  in toFileLayout (progMods pdSrc ++ progMods pdHdr) <> [genMakefile Cpp [] Program Nothing fileInfoState (pdSrc {progMods = progMods pdHdr ++ progMods pdSrc})]

gProcTestGroup
  :: String
  ->
    ( forall r prg file mod mthd vis param bod block stmt var scope val binder typ.
      -- TODO [Brandon Bosman, 09/21/2026]: Add Literal, Comparision, DeclStatement, ControlStatement to ProcProg
      ( Literal r val typ
      , Comparison r val
      , DeclStatement r bod stmt var scope val
      , ControlStatement r bod stmt var val
      , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
      ) => Proc.GSProgram r prg)
  -> TestTree
gProcTestGroup n p =
  goldenTestingGroup
    ([osp|test/build|] </> [ps|{n}|])
    ([osp|test/golden|] </> [ps|{n}|])
    n
    [ goldenTest "julia" $ directory [ps|julia|] $ genCodeProc Julia (jlProg . unJLC) p,
      goldenTest "matlab" $ directory [ps|matlab|] $ genCodeProc Matlab (mlProg . unMLC) p
    ]

gProcVectorTestGroup
  :: String
  ->
    ( forall r prg file mod mthd vis param bod block stmt var scope val binder typ.
      ( Comparison r val
      , NativeVectorType r typ
      , NativeVector r val typ
      , DeclStatement r bod stmt var scope val
      , ControlStatement r bod stmt var val
      , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
      ) => Proc.GSProgram r prg
    )
  -> TestTree
gProcVectorTestGroup n p =
  goldenTestingGroup
    ([osp|test/build|] </> [ps|{n}|])
    ([osp|test/golden|] </> [ps|{n}|])
    n
    [ goldenTest "julia" $ directory [ps|julia|] $ genCodeProcNoMake (jlProg . unJLC) p,
      goldenTest "matlab" $ directory [ps|matlab|] $ genCodeProcNoMake (mlProg . unMLC) p
    ]

genCodeProcNoMake
  ::
    ( NativeVectorType r typ
    , NativeVector r val typ
    , ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ
    )
  => (r prg -> ProgData)
  ->
    ( forall s prg' file' mod' mthd' vis' param' bod' block' stmt' var' scope' val' binder' typ'.
      ( Comparison s val'
      , NativeVectorType s typ'
      , NativeVector s val' typ'
      , DeclStatement s bod' stmt' var' scope' val'
      , ProcProg s prg' file' mod' mthd' vis' param' bod' block' stmt' var' scope' val' binder' typ'
      ) => Proc.GSProgram s prg'
    )
  -> [FileLayout]
genCodeProcNoMake unRepr p =
  let
    (p', gs') = runState p initialState
    prog = unRepr p'
  in seq gs' $ toFileLayout (progMods prog)

genCodeGOOL
  ::
    ( OOProg r prg file mod cls stvr mthd attch vis param bod block stmt var scope val binder typ
    , GetSet r var val
    , StrategyPattern r bod block var val
    , ObserverPattern r stmt typ
    )
  => Lang
  -> (r prg -> ProgData)
  -> ( forall s prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'.
       ( OOProg s prg' file' mod' cls' stvr' mthd' attch' vis' param' bod' block' stmt' var' scope' val' binder' typ'
       , GetSet s var' val'
       , StrategyPattern s bod' block' var' val'
       , ObserverPattern s stmt' typ'
       ) => OO.GSProgram s prg'
     )
  -> [FileLayout]
genCodeGOOL l unRepr p =
  let
    gs = OO.gsUnwrap $ OO.unCI (evalState p initialState)
    (p', gs') = runState p gs
  in genCode' l (unRepr p') gs'

genCodeProc
  :: (ProcProg r prg file mod mthd vis param bod block stmt var scope val binder typ)
  => Lang
  -> (r prg -> ProgData)
  -> ( forall s prg' file' mod' mthd' vis' param' bod' block' stmt' scope' typ' val' var' binder'.
       ( ProcProg s prg' file' mod' mthd' vis' param' bod' block' stmt' scope' typ' val' var' binder'
       ) => Proc.GSProgram s prg'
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

module Main (main) where

import Interface
import JavaRenderer (JavaProject)
import Prettyprinter
import Prelude hiding (print)
import qualified Prelude as P (print)

main :: IO ()
main = P.print $ pretty (testFolder :: JavaProject)

testFolder
  :: (Prog l3out l3in l2 l2Vis l1 l1Vis l0 l1Var
           l1MemberVis var attch val bod stmt)
  => l3out
testFolder =
  let testFunc =
        function "MyFunc" l1MemberVisP [var "v1", var "v2"]
          (body [returnStmt $ valueOf (var "v1") #+ valueOf (var "v2")])
      testClass =
        level1 "MyClass" l1VisP
          [ level1Var "attr1" l1MemberVisP
          , level1Var "attr2" l1MemberVisP
          ]
          [ method "MyMethod" l1MemberVisP instanceLevel [var "param1"]
              (body [returnStmt $ valueOf (var "param1")])
          ]
      testFile =
        level2 "MyFile" l2VisP
          [testClass]
          [testFunc]
  in level3 "MyProject"
       [level3 "SubFolder" [] []]
       [testFile]

module Main (main) where

import Interface
import JavaRenderer (JavaProject)

main :: IO ()
main = putStrLn $ show $ (testFolder :: JavaProject)


testFolder
  :: (Prog l3out l3in l2 l1 l0 var attch val bod stmt) => l3out
testFolder =
  let testFunc =
        function "MyFunc" [var "v1", var "v2"]
          (body [returnStmt $ arbitraryVal "v1 + v2"])
      testClass =
        level1 "MyClass"
          [classVar "attr1", classVar "attr2"]
          [
            method "MyMethod" instanceLevel [var "param1"]
              (body [returnStmt $ arbitraryVal "param1"])
          ]
      testFile =
        level2 "MyFile"
          [testClass]
          [testFunc]
  in level3 "MyFolder"
       [level3 "SubFolder" [] []]
       [testFile]

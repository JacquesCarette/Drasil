module Main (main) where

import Interface
import JavaRenderer (JavaProject)
import Prettyprinter
import Prelude hiding (print)
import qualified Prelude as P (print)

main :: IO ()
main = P.print $ pretty (testFolder :: JavaProject)

test2 :: IO ()
test2 = P.print $ pretty (testProg :: JavaProject)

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
testProg :: Prog l3out l3in l2 l2Vis l1 l1Vis l0 l1Var
                 l1MemberVis var attch val bod stmt => l3out
testProg =
  level3 "Geometry"
    [ level3 "Shapes"
        [ level3 "Internal" []
            [ level2 "Validation" l2Vis3 []
                [ function "reportValidation" l1MemberVis3
                    [var "dimension"]
                    (body
                      [ print "Validating dimension"
                      , returnStmt (valueOf (var "dimension"))
                      ])
                ]
            ]
        ]
        [ level2 "Rectangle" l2VisP
            [ level1 "Rectangle" l1VisP
                [ level1Var "width" l1MemberVis1
                , level1Var "height" l1MemberVis2
                ]
                [ method "perimeter" l1MemberVisP instanceLevel []
                    (body
                      [ varDecDef (var "halfPerimeter")
                          (valueOf (var "width") #+
                           valueOf (var "height"))
                      , returnStmt
                          (valueOf (var "halfPerimeter") #+
                           valueOf (var "halfPerimeter"))
                      ])

                , method "combinedWidth" l1MemberVis3 classLevel
                    [var "w1", var "w2"]
                    (body
                      [ returnStmt
                          (valueOf (var "w1") #+
                           valueOf (var "w2"))
                      ])

                , method "describe" l1MemberVis1 instanceLevel []
                    (body
                      [ print "This is a rectangle" ])
                ]

            , level1 "RectangleHelper" l1Vis2 []
                [ method "addDimensions" l1MemberVis2 classLevel
                    [var "x", var "y"]
                    (body
                      [ returnStmt
                          (valueOf (var "x") #+
                           valueOf (var "y"))
                      ])
                ]
            ]
            []
        ]

    , level3 "Utils" []
        [ level2 "Arithmetic" l2VisP []
            [ function "addThree" l1MemberVisP
                [var "x", var "y", var "z"]
                (body
                  [ varDecDef (var "partial")
                      (valueOf (var "x") #+
                       valueOf (var "y"))
                  , returnStmt
                      (valueOf (var "partial") #+
                       valueOf (var "z"))
                  ])

            , function "addTwo" l1MemberVis3
                [var "x", var "y"]
                (body
                  [ returnStmt
                      (valueOf (var "x") #+
                       valueOf (var "y"))
                  ])
            ]
        ]
    ]

    [ level2 "Main" l2VisP
        [ level1 "Application" l1Vis3 []
            [ method "run" l1MemberVisP classLevel []
                (body
                  [ print "Running geometry application" ])
            ]
        ]
        [ function "main" l1MemberVisP []
            (body
              [ print "Welcome to Geometry"
              , print "Geometry application finished"
              ])
        ]
    ]

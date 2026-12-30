{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module Spec.Drasil.Data.Formats.HTML (htmlTests) where

import Control.Exception (ErrorCall(..), evaluate, try)
import Data.Either (isRight)
import Drasil.Data.Formats.HTML (
    HTML(..), HTMLBody(..), HTMLHead(..), TagType(..), HeadingLevel(..),
    CustomTag, attr, htmlScript, htmlAnchor, bold_, h1, h2, h3, h4, h5, h6,
    Row(..), Cell(..), LItem(..), DItem(..), ListType(..), Attr, renderHTML,
    bold, emphasis, subscript, superscript, figureImage, customTag, htmlComment,
    HTMLRenderOptions(..), defaultHTMLRO, HTMLLayout(..), renderHTMLFragment,
    InnerHTMLPlacement(..), defaultInnerHTMLPlacements
  )

import qualified Drasil.Data.Formats.HTML as HTML (span)
import Drasil.TestingKit.Golden (file, goldenTest, goldenTestingGroup, ps)
import System.OsPath (osp)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T

htmlTests :: TestTree
htmlTests =
  testGroup
    "Drasil.Data.Formats.HTML"
    [ customTagTests,
      attrTests,
      htmlCommentTests,
      htmlScriptTests,
      htmlAnchorTests,
      testCase "heading helpers match their levels" $
        [h [] ["x"] | h <- [h1, h2, h3, h4, h5, h6]]
          @?= [Heading level [] ["x"] | level <- [H1, H2, H3, H4, H5, H6]],
      renderHTMLTests
    ]

customTagTests :: TestTree
customTagTests = testGroup "customTag"
  [ testCase "reject a leading digit" $
      expectError "Bad custom tag name: 1a" (customTag "1a")
  ]

attrTests :: TestTree
attrTests = testGroup "attr"
  [ testCase "reject a space" $
      expectError "Bad attribute name: a b" (attr "a b" "x")
  ]

-- | Check that a value calls 'error' with the given message. 'evaluate'
-- forces the value inside 'try', so the error is caught here.
expectError :: String -> a -> Assertion
expectError expected value = do
  result <- try (evaluate value)
  case result of
    Left (ErrorCall message) -> message @?= expected
    Right _ -> assertFailure $ "Expected error: " <> expected

htmlCommentTests :: TestTree
htmlCommentTests = testGroup "htmlComment"
  [ testCase "reject a comment terminator" $
      htmlComment "a --> b" @?= Left "Comments cannot contain \"-->\".",
    testCase "accept a space before the closing angle bracket" $
      assertBool "expected Right" $ isRight $ htmlComment "a -- > b"
  ]

htmlScriptTests :: TestTree
htmlScriptTests = testGroup "htmlScript"
  [ testCase "reject an uppercase closing tag" $
      htmlScript [] "a</SCRIPT>b"
        @?= Left "Scripts cannot contain \"</script\".",
    testCase "accept a less-than comparison" $
      assertBool "expected Right" $ isRight $
        htmlScript [] "if (a < b) { c(); }"
  ]

htmlAnchorTests :: TestTree
htmlAnchorTests = testGroup "htmlAnchor"
  [ testCase "reject a direct child anchor" $
      htmlAnchor "/a" [] [inner] @?= Left message,
    testCase "reject an anchor in bold text inside a list item" $
      htmlAnchor "/a" [] [list] @?= Left message
  ]
  where
    inner = anchor "/b" [] ["x"]
    listItem = LItem [] [bold_ [inner]]
    list = List Unordered [] [listItem]
    message = "Anchors cannot contain anchors."

-- | Unwrap the result of a checked constructor that is known to be valid.
valid :: Either String a -> a
valid = either error id

-- | A comment whose text is known to be valid.
comment :: Text -> HTMLBody
comment text = valid (htmlComment text)

-- | A script whose text is known to be valid.
script :: [Attr] -> Text -> HTMLHead
script attrs text = valid (htmlScript attrs text)

-- | A link whose contents are known to hold no link.
anchor :: Text -> [Attr] -> [HTMLBody] -> HTMLBody
anchor url attrs contents = valid (htmlAnchor url attrs contents)

blockquoteTag, inputTag :: CustomTag
blockquoteTag = customTag "blockquote"
inputTag      = customTag "input"

testRenderOptions :: HTMLRenderOptions
testRenderOptions = defaultHTMLRO
  {customElementTagTypes = M.fromList [
    (blockquoteTag, Standard),
    (inputTag, Void)
  ]}

-- | Render the custom tags test inline.
inlineTestRenderOptions :: HTMLRenderOptions
inlineTestRenderOptions = testRenderOptions {htmlLayout = InlineLayout}

-- | Render the multi-line document and fragment inline.
inlineRO :: HTMLRenderOptions
inlineRO = defaultHTMLRO {htmlLayout = InlineLayout}

-- | Keep paragraphs, list items and description details on one line
-- when they fit.
fragmentVerticalRO :: HTMLRenderOptions
fragmentVerticalRO = defaultHTMLRO {htmlLayout = VerticalLayout 2 $
  M.fromList [(tag, SameLineIfFits) | tag <- ["p", "li", "dd"]]
    `M.union` defaultInnerHTMLPlacements}

emptyHTML :: HTML
emptyHTML = HTML [] []

tagsHTMLTest :: HTML
tagsHTMLTest =
  HTML
    [ Link   "stylesheet" "style.css" [],
      Title  "Test File", Meta [attr "charset" "utf-8"],
      script [] "/* The script should be here */",
      script [attr "src" "source/script.hs", attr "async" ""] ""
    ]
    [ Div [attr "id" "main-section"]
      [ Heading H1 [attr "class" "title"] [RawText "tagsHTMLTest"],
        Heading H2 [attr "class" "h2"] [RawText "tagsHTMLTest"],
        Heading H3 [attr "class" "h3"] [RawText "tagsHTMLTest"],

        Paragraph [attr "class" "paragraph"]
          [ RawText "Testing paragraph and text formats: ",
            bold        [attr "id" "bold"]        "bold, ",
            emphasis    [attr "id" "emphasis"]    "emphasis, ",
            subscript   [attr "id" "subscript"]   "subscript, ",
            superscript [attr "id" "superscript"] "superscript, ",
            HTML.span   [attr "id" "span"]        "span."
          ],

        List Ordered [attr "id" "ordered-list"]
          [ LItem [] [RawText "Item 1"],
            LItem [] [RawText "Item 2"],
            LItem [] [RawText "Item 3"]
          ],

        List Unordered [attr "id" "unordered-list"]
          [ LItem [] [RawText "Item 1"],
            LItem [] [RawText "Item 2"],
            LItem [] [RawText "Item 3"]
          ],

       Table [attr "class" "table"]
         [ Row [attr "class" "row"]
           [ THeader [attr "class" "table-header"] [RawText "Header1"],
             TData [attr "class" "data-cell"]      [RawText "Data cell 1"]
           ],
           Row [attr "class" "row"]
           [ THeader [attr "class" "table-header"] [RawText "Header2"],
             TData [attr "class" "data-cell"]      [RawText "Data cell 2"]]
         ],

       DescriptionList [attr "id" "dlist"]
         [ DTerm [attr "id" "dterm"]       [RawText "Description Term"],
           DDetails [attr "id" "ddetails"] [RawText "Description Details"]
         ],

       Paragraph []
         [ anchor "https://jacquescarette.github.io/Drasil/"
             [attr "id" "anchor"] [RawText "Anchor"]
         ],

       figureImage [attr "id" "figure-image"] []
         "source.png" "Alternative Text" "Figure Caption",

       Custom blockquoteTag [attr "class" "quote"]
         [Paragraph [] [RawText "This is a quote."]],

       Custom inputTag [attr "class" "input"] []
      ]
    ]

multiLineHTMLTest :: HTML
multiLineHTMLTest =
  HTML
    [script [] "let a = 1;\nlet b = 2;"]
    [ comment "first line\nsecond line",
      Custom (customTag "code") [] [RawText "x = 1\n  y = 2"]
    ]

escapingHTMLTest :: HTML
escapingHTMLTest =
  HTML
    [ Title "Escaping Characters" ]
    [ Paragraph []
        [ RawText "These characters should be escaped: <, >, &, \", and '." ]]

fragmentHTMLTest :: [HTMLBody]
fragmentHTMLTest =
  [ Div [attr "id" "main"] [Paragraph [] [RawText "First"]],
    Paragraph [] [RawText "Second"]
  ]

fragmentVerticalHTMLTest :: [HTMLBody]
fragmentVerticalHTMLTest = fragmentHTMLTest <>
  [ List Ordered []
      [LItem [] [List Unordered [] [LItem [] [RawText "nested"]]]],
    Paragraph [] [RawText "alpha\nbeta"],
    List Ordered []
      [ LItem [] [RawText "Short item"],
        LItem []
          [ RawText "This item is deliberately longer than eighty columns, ",
            RawText "to show what each layout does with long content."
          ]
      ]
  ]

-- | Name of a placement, for the layout label.
placementName :: InnerHTMLPlacement -> Text
placementName SameLine = "SameLine"
placementName OwnLines = "OwnLines"
placementName SameLineIfFits = "SameLineIfFits"

-- | Describe a layout using its own values.
describeLayout :: HTMLLayout -> Text
describeLayout InlineLayout = "InlineLayout"
describeLayout (VerticalLayout indentation placements) =
  T.intercalate "; " $
    ["VerticalLayout, indent " <> T.pack (show indentation)]
      <> [ name <> ": " <> T.intercalate ", " tags
         | name <- ["SameLine", "SameLineIfFits", "OwnLines"],
           let tags =
                 M.keys (M.filter ((== name) . placementName) placements),
           not (null tags)
         ]
      <> ["other tags: OwnLines"]

-- | Put a comment describing the layout at the top of a fragment.
labelFragment :: HTMLRenderOptions -> [HTMLBody] -> [HTMLBody]
labelFragment ro body =
  comment ("Layout: " <> describeLayout (htmlLayout ro)) : body

-- | Put a comment describing the layout at the top of a document body.
labelHTML :: HTMLRenderOptions -> HTML -> HTML
labelHTML ro (HTML hd body) = HTML hd (labelFragment ro body)

renderHTMLTests :: TestTree
renderHTMLTests =
  testGroup
    "renderHTML"
    [ goldenTestingGroup
      [osp|test/build/html|]
      [osp|test/golden/html|]
      "Golden Tests"
      [ goldenTest "empty HTML" $
          file [ps|empty.html|] $ renderHTML defaultHTMLRO emptyHTML,

        goldenTest "tagsHTMLTest" $
          file [ps|tags.html|] $
            renderHTML testRenderOptions
              (labelHTML testRenderOptions tagsHTMLTest),

        goldenTest "tagsInlineHTMLTest" $
          file [ps|tags-inline.html|] $
            renderHTML inlineTestRenderOptions
              (labelHTML inlineTestRenderOptions tagsHTMLTest),

        goldenTest "multiLineInlineHTMLTest" $
          file [ps|multi-line-inline.html|] $
            renderHTML inlineRO
              (labelHTML inlineRO multiLineHTMLTest),

        goldenTest "escapingHTMLTest" $
          file [ps|escaping.html|] $
            renderHTML testRenderOptions
              (labelHTML testRenderOptions escapingHTMLTest),

        goldenTest "fragmentVerticalHTMLTest" $
          file [ps|fragment-vertical.html|] $
            renderHTMLFragment
              fragmentVerticalRO
              (labelFragment fragmentVerticalRO fragmentVerticalHTMLTest),

        goldenTest "fragmentVerticalOwnLinesHTMLTest" $
          file [ps|fragment-vertical-own-lines.html|] $
            renderHTMLFragment
              defaultHTMLRO
              (labelFragment defaultHTMLRO fragmentVerticalHTMLTest),

        goldenTest "fragmentInlineHTMLTest" $
          file [ps|fragment-inline.html|] $
            renderHTMLFragment inlineRO
              (labelFragment inlineRO fragmentHTMLTest),

        goldenTest "Issue #1172 Regression Test" $
          file [ps|issue1172.html|] $
            renderHTML issue1172RO
              (labelHTML issue1172RO issue1172HTML),

        goldenTest "Issue #1172 default layout" $
          file [ps|issue1172-default.html|] $
            renderHTML
              issue1172DefaultRO
              (labelHTML issue1172DefaultRO issue1172HTML)
      ]
    ]

codeTag :: CustomTag
codeTag = customTag "code"

issue1172RO :: HTMLRenderOptions
issue1172RO = defaultHTMLRO
  { customElementTagTypes = M.fromList [(codeTag, Standard)],
    htmlLayout = VerticalLayout 2 $
      M.fromList [(tag, SameLineIfFits) | tag <-
        [ "p", "li", "dd", "dt", "td", "th", "h1", "h2", "h3", "h4",
          "h5", "h6", "div", "section"
        ]] `M.union` defaultInnerHTMLPlacements
  }

-- | Render the issue #1172 custom tags with the default layout.
issue1172DefaultRO :: HTMLRenderOptions
issue1172DefaultRO = defaultHTMLRO
  {customElementTagTypes = customElementTagTypes issue1172RO}

issue1172HTML :: HTML
issue1172HTML =
  HTML
    [ script [attr "src" "app.js", attr "defer" ""] ""
    ]
    [ comment "0. Empty external <script> in <head> above stays on one line",

      comment "1. Specific Issue #1172 example at GlassBR SRS nesting depth",
      Section [] [Section [] [Section [] [Div [attr "class" "list"]
        [ Paragraph []
            [ HTML.span [attr "title" "physical system description"] "PS",
              RawText "1: The glass slab."
            ]
        ]]]],

      comment "2. Basic Section",
      Section []
        [ Paragraph []
            [RawText "This section records information for easy reference."]
        ],

      comment "3. Similar sentences at depth 0 and nested three levels deep",
      Paragraph []
        [ RawText "A moderately long sentence that fits at 0 depth, is okay here." ],
      Div [] [Div [] [Div []
        [ Paragraph []
            [ RawText "A moderately long sentence that fits at 0 depth but breaks here." ]
        ]]],

      comment "4. Stress testing inlining text and sequenced nodes",
      DescriptionList []
        [ DTerm [] [RawText "Short term"],
          DDetails []
            [ Paragraph [] [RawText "A"],
              Paragraph [] [RawText "B"]
            ],
          DDetails []
            [ Paragraph [] [RawText "Short first paragraph."],
              Paragraph [] [RawText "Second paragraph that is long enough to force breaking past eighty characters."]
            ]
        ],

      comment "5. GlassBR Glass Types",
      List Ordered []
        [ LItem []
            [ RawText "Glass Type:",
              List Unordered [] [LItem [] [RawText "Annealed"]]
            ]
        ],

      comment "6. Ordered nested in Unordered",
      List Unordered []
        [ LItem [] [RawText "This unordered list item is deliberately far longer than eighty characters, to show what each layout does."],
          LItem [] [List Ordered [] [LItem [] [RawText "Sub"]]]
        ],

      comment "7. GlassBR `isSafeProb` definition",
      Table []
        [ Row []
            [ THeader [] [RawText "Notes"],
              TData []
                [ Paragraph [attr "class" "paragraph"]
                    [ RawText "If ", emphasis [] "isSafeProb", RawText ", the structure is considered safe." ]
                ]
            ],
          Row []
            [ THeader [] [RawText "Multi"],
              TData []
                [ Paragraph [] [RawText "First."],
                  Paragraph [] [RawText "Second."]
                ]
            ]
        ],

      comment "8. Stress testing Divs, Text, and Links",
      Div [] [],
      Div [] [RawText "Hi"],
      Div [] [RawText "See ",
        anchor "https://example.com" [] [RawText "docs"],
        RawText "."]
    ]

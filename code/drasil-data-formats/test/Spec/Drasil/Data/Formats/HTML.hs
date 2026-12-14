{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module Spec.Drasil.Data.Formats.HTML (htmlTests) where

import Drasil.Data.Formats.HTML (
    HTML(..), HTMLBody(..), HTMLHead(..), TagType(..), HeadingLevel(..), CustomTag(..),
    Row(..), Cell(..), LItem(..), DItem(..), ListType(..), Attr(..), renderHTML,
    bold, emphasis, subscript, superscript, figureImage, customTag,
    HTMLRenderOptions(..), defaultHTMLRO, HTMLLayout(..), renderHTMLFragment,
    InnerHTMLPlacement(..), defaultInnerHTMLPlacements
  )

import qualified Drasil.Data.Formats.HTML as HTML (span)
import Drasil.TestingKit.Golden (file, goldenTest, goldenTestingGroup, ps)
import System.OsPath (osp)
import Test.Tasty (TestTree, testGroup)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T

htmlTests :: TestTree
htmlTests =
  testGroup
    "Drasil.Data.Formats.HTML"
    [ renderHTMLTests
    ]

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
      Title  "Test File", Meta [Attr "charset" "utf-8"],
      Script [] "/* The script should be here */",
      Script [Attr "src" "source/script.hs", Attr "async" ""] ""
    ]
    [ Div [Attr "id" "main-section"]
      [ Heading H1 [Attr "class" "title"] [RawText "tagsHTMLTest"],
        Heading H2 [Attr "class" "h2"] [RawText "tagsHTMLTest"],
        Heading H3 [Attr "class" "h3"] [RawText "tagsHTMLTest"],

        Paragraph [Attr "class" "paragraph"]
          [ RawText "Testing paragraph and text formats: ",
            bold        [Attr "id" "bold"]        "bold, ",
            emphasis    [Attr "id" "emphasis"]    "emphasis, ",
            subscript   [Attr "id" "subscript"]   "subscript, ",
            superscript [Attr "id" "superscript"] "superscript, ",
            HTML.span   [Attr "id" "span"]        "span."
          ],

        List Ordered [Attr "id" "ordered-list"]
          [ LItem [] [RawText "Item 1"],
            LItem [] [RawText "Item 2"],
            LItem [] [RawText "Item 3"]
          ],

        List Unordered [Attr "id" "unordered-list"]
          [ LItem [] [RawText "Item 1"],
            LItem [] [RawText "Item 2"],
            LItem [] [RawText "Item 3"]
          ],

       Table [Attr "class" "table"]
         [ Row [Attr "class" "row"]
           [ THeader [Attr "class" "table-header"] [RawText "Header1"],
             TData [Attr "class" "data-cell"]      [RawText "Data cell 1"]
           ],
           Row [Attr "class" "row"]
           [ THeader [Attr "class" "table-header"] [RawText "Header2"],
             TData [Attr "class" "data-cell"]      [RawText "Data cell 2"]]
         ],

       DescriptionList [Attr "id" "dlist"]
         [ DTerm [Attr "id" "dterm"]       [RawText "Description Term"],
           DDetails [Attr "id" "ddetails"] [RawText "Description Details"]
         ],

       Paragraph []
         [Anchor "https://jacquescarette.github.io/Drasil/" [Attr "id" "anchor"] [RawText "Anchor"]],

       figureImage [Attr "id" "figure-image"] [] "source.png" "Alternative Text" "Figure Caption",

       Custom blockquoteTag [Attr "class" "quote"]
         [Paragraph [] [RawText "This is a quote."]],

       Custom inputTag [Attr "class" "input"] []
      ]
    ]

multiLineHTMLTest :: HTML
multiLineHTMLTest =
  HTML
    [Script [] "let a = 1;\nlet b = 2;"]
    [ Comment "first line\nsecond line",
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
  [ Div [Attr "id" "main"] [Paragraph [] [RawText "First"]],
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
  Comment ("Layout: " <> describeLayout (htmlLayout ro)) : body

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
    [ Script [Attr "src" "app.js", Attr "defer" ""] ""
    ]
    [ Comment "0. Empty external <script> in <head> above stays on one line",

      Comment "1. Specific Issue #1172 example at GlassBR SRS nesting depth",
      Section [] [Section [] [Section [] [Div [Attr "class" "list"]
        [ Paragraph []
            [ HTML.span [Attr "title" "physical system description"] "PS",
              RawText "1: The glass slab."
            ]
        ]]]],

      Comment "2. Basic Section",
      Section []
        [ Paragraph []
            [RawText "This section records information for easy reference."]
        ],

      Comment "3. Similar sentences at depth 0 and nested three levels deep",
      Paragraph []
        [ RawText "A moderately long sentence that fits at 0 depth, is okay here." ],
      Div [] [Div [] [Div []
        [ Paragraph []
            [ RawText "A moderately long sentence that fits at 0 depth but breaks here." ]
        ]]],

      Comment "4. Stress testing inlining text and sequenced nodes",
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

      Comment "5. GlassBR Glass Types",
      List Ordered []
        [ LItem []
            [ RawText "Glass Type:",
              List Unordered [] [LItem [] [RawText "Annealed"]]
            ]
        ],

      Comment "6. Ordered nested in Unordered",
      List Unordered []
        [ LItem [] [RawText "This unordered list item is deliberately far longer than eighty characters, to show what each layout does."],
          LItem [] [List Ordered [] [LItem [] [RawText "Sub"]]]
        ],

      Comment "7. GlassBR `isSafeProb` definition",
      Table []
        [ Row []
            [ THeader [] [RawText "Notes"],
              TData []
                [ Paragraph [Attr "class" "paragraph"]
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

      Comment "8. Stress testing Divs, Text, and Links",
      Div [] [],
      Div [] [RawText "Hi"],
      Div [] [RawText "See ", Anchor "https://example.com" [] [RawText "docs"], RawText "."]
    ]

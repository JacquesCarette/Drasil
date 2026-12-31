{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module Spec.Drasil.Data.Formats.Markdown.CommonMark.Render
  ( commonMarkRenderTests ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark
  ( Block (..), CodeFenceStyle (..), CommonMark, CommonMarkRenderOptions (..),
    EmphasisDelimiter (..), HeadingLevel (..), Inline (..), ListItem (..),
    defaultCommonMarkRO, layoutCommonMark, mkCodeBlock, mkCommonMark,
    mkCodeSpan, mkEmphasis, mkHeading, mkImage, mkLink, mkParagraph,
    mkPlain, mkStrong, renderCommonMark )
import Drasil.TestingKit.Golden (file, goldenTest, goldenTestingGroup, ps)
import System.OsPath (osp)
import Test.Tasty (TestTree)

-- | Exercise the public renderer and compare complete documents.
commonMarkRenderTests :: TestTree
commonMarkRenderTests = goldenTestingGroup
  [osp|test/build/markdown/commonmark|]
  [osp|test/golden/markdown/commonmark|]
  "Drasil.Data.Formats.Markdown.CommonMark.Render"
  [ goldenTest "blocks" $ file [ps|blocks.md|] $ defaults blocksDocument,
    goldenTest "containers" $ file [ps|containers.md|] $
      defaults containersDocument,
    goldenTest "html" $ file [ps|html.md|] $ defaults htmlDocument,
    goldenTest "underscores and tildes" $ file [ps|markers.md|] $
      labelled markers blocksDocument,
    goldenTest "inline HTML layout" $ file [ps|html-inline.md|] $
      labelled inlineHTML htmlDocument
  ]
  where
    defaults = labelled defaultCommonMarkRO

-- | Internal: Show both non-default delimiters in the blocks document.
markers :: CommonMarkRenderOptions
markers = defaultCommonMarkRO
  { emphasisDelimiter = Underscore,
    strongDelimiter = Underscore,
    codeFenceStyle = TildeFence
  }

-- | Internal: Lay out the entire HTML fragment on one line.
inlineHTML :: CommonMarkRenderOptions
inlineHTML = defaultCommonMarkRO {htmlRenderOptions = html}
  where
    html = HTML.defaultHTMLRO {HTML.htmlLayout = HTML.InlineLayout}

-- | Internal: Derive the leading comment from the options used for the body.
labelled :: CommonMarkRenderOptions -> CommonMark -> Text
labelled options document =
  header <> layoutCommonMark (renderCommonMark options document)
  where
    html = htmlRenderOptions options
    tags = Map.toList (HTML.customElementTagTypes html)
    style = "emphasis = " <> T.pack (show (emphasisDelimiter options))
    bold = "strong = " <> T.pack (show (strongDelimiter options))
    fence = "fence = " <> T.pack (show (codeFenceStyle options))
    styles = T.intercalate ", " [style, bold, fence]
    layout = describeLayout (HTML.htmlLayout html)
    custom = "custom tags = " <> T.pack (show tags)
    settings = T.intercalate ", " [layout, custom]
    header = T.unlines
      [ "<!-- " <> styles,
        "     HTML = " <> settings <> " -->",
        ""
      ]

-- | Internal: Include the indentation width for vertical HTML.
describeLayout :: HTML.HTMLLayout -> Text
describeLayout HTML.InlineLayout = "InlineLayout"
describeLayout (HTML.VerticalLayout width _) =
  "VerticalLayout " <> T.pack (show width)

-- | Internal: Fail if a smart constructor rejects a fixture.
valid :: Either String a -> a
valid = either error id

-- | Internal: Nonempty fixture text.
plain :: Text -> Inline
plain = valid . mkPlain

-- | Internal: Build a heading fixture.
heading :: HeadingLevel -> [Inline] -> Block
heading level = valid . mkHeading level

-- | Internal: Build a paragraph fixture.
paragraph :: [Inline] -> Block
paragraph = valid . mkParagraph

-- | Internal: A paragraph of plain text.
p :: Text -> Block
p text = paragraph [plain text]

-- | Internal: A singleton list of items.
oneItem :: Text -> NonEmpty ListItem
oneItem text = ListItem (p text :| []) :| []

-- | Internal: Exercise both emphasis styles and a fence.
blocksDocument :: CommonMark
blocksDocument = mkCommonMark
  [ heading H1 [plain "Document"],
    paragraph
      [plain "Before ", emphasis [plain "small"],
       plain " and ", strong [plain "large"]],
    paragraph [plain "x", emphasis [plain "a"], plain "y"],
    paragraph [strong [plain "a"], emphasis [plain "a"]],
    paragraph [emphasis [plain "a ", strong [plain "b"], plain " c"]],
    paragraph [codeSpan "x", plain " and ", codeSpan "a`b"],
    heading H6 [plain "Details"],
    valid (mkCodeBlock (Just "haskell") "before\n```\nafter"),
    ThematicBreak,
    paragraph
      [valid (mkLink "/a b?x=1&y=%20" [plain "read[x]"]),
       plain " and ", valid (mkImage "image.png" "diagram [1]")],
    p "These characters should be escaped: *, _, [, ], \\, and #."
  ]
  where
    emphasis = valid . mkEmphasis
    strong = valid . mkStrong
    codeSpan = valid . mkCodeSpan

-- | Internal: Combine lists, a block quote and a thematic break.
containersDocument :: CommonMark
containersDocument = mkCommonMark
  [ UnorderedList
      (parent :| [ListItem (quote :| []), ListItem (ThematicBreak :| [])]),
    UnorderedList (oneItem "next list"),
    p "Outside"
  ]
  where
    parent = ListItem (p "parent" :| [children, p "tail"])
    children = OrderedList (oneItem "first child" <> oneItem "second child")
    quote = BlockQuote
      [ paragraph [plain "quoted first", SoftBreak, plain "quoted second"],
        p "quoted third\rquoted last"
      ]

-- | Internal: Use the same HTML tree for both layout options.
htmlDocument :: CommonMark
htmlDocument = mkCommonMark
  [ heading H1 [HTMLInline spanElement],
    HTMLBlock [section, table, title, figure],
    paragraph [valid (mkStrong [plain "After"]), plain " ", anchor]
  ]
  where
    spanElement = HTML.Custom (HTML.CT "span") [] [HTML.RawText "x"]
    section = HTML.Div [HTML.Attr "id" "main-section"]
      [HTML.Paragraph [] [HTML.RawText "A & B"]]
    table = HTML.Table [HTML.Attr "id" "table-id"] [headers, values]
    headers = HTML.Row []
      [HTML.THeader [] [HTML.RawText "Name"],
       HTML.THeader [] [HTML.RawText "Value"]]
    values = HTML.Row []
      [HTML.TData [] [HTML.RawText "alpha"],
       HTML.TData [] [HTML.RawText "1 < 2"]]
    title = HTML.Heading HTML.H2 [HTML.Attr "id" "main-title"]
      [HTML.RawText "Anchored heading"]
    figure = HTML.Img "source.png" "Alternative Text"
      [HTML.Attr "id" "figure-image"]
    anchor = valid (mkLink "#main-title" [plain "heading"])

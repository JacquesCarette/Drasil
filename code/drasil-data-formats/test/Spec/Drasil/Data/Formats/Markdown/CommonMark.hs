{-# LANGUAGE OverloadedStrings #-}

module Spec.Drasil.Data.Formats.Markdown.CommonMark (commonMarkTests) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark
  ( Block (..), HeadingLevel (..), Inline (..), ListItem (..),
    mkPlain, mkCodeSpan, mkCodeBlock, mkEmphasis, mkStrong,
    mkLink, mkImage, mkParagraph, mkCommonMark, mkHeading )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- These tests use the public CommonMark API.
commonMarkTests :: TestTree
commonMarkTests = testGroup "Drasil.Data.Formats.Markdown.CommonMark"
  [ testGroup "Plain text"
      [ testCase (show text) $ mkPlain text
          @?= Left ("Plain text cannot contain CR or LF; use SoftBreak, " <>
            "HardBreak or separate Paragraphs.")
      | text <- ["a\nb", "a\rb", "a\r\nb", "a\r", "\nb"] ],
    testCase "accept empty plain text" $
      assertBool "expected Right" $ isRight $ mkPlain "",
    testCase "keep the block quote around a paragraph" $
      let paragraph = valid (mkParagraph [plain "ab"])
      in assertBool "quote was lost" $
        mkCommonMark [BlockQuote [paragraph]] /= mkCommonMark [paragraph],
    listTests,
    codeSpanTests,
    codeBlockTests,
    emphasisTests,
    linkTests,
    imageTests,
    paragraphTests,
    paragraphSpaceTests,
    inlineSpaceTests,
    adjacencyTests,
    headingValidationTests
  ]

headingValidationTests :: TestTree
headingValidationTests = testGroup "Heading validation"
  [ testGroup "Reject line breaks before rendering"
      [ testCase name $
          mkHeading H1 contents
            @?= Left "Headings require inline content without line breaks."
      | (name, contents) <- invalidHeadingCases ],
    testGroup "Accept HTML in headings"
      [ testCase name $ assertBool "expected Right" $ isRight $
          mkHeading H1 [HTMLInline body]
      | (name, body) <-
          [("block HTML", HTML.Div [] [HTML.RawText "x"]),
           ("HTML break element", HTML.Custom (HTML.CT "br") [] []),
           ("HTML text with LF", HTML.RawText "a\nb")] ],
    testCase "accept nested single-line formatting" $
      assertBool "expected Right" $ isRight $ do
        title <- mkStrong [plain "Title"]
        code <- mkCodeSpan "x"
        link <- mkLink "/target" [code]
        mkHeading H2 [title, plain " ", link]
  ]

invalidHeadingCases :: [(String, [Inline])]
invalidHeadingCases =
  [ ("soft break", [plain "a", SoftBreak, plain "b"]),
    ("hard break", [plain "a", HardBreak, plain "b"]),
    ("leading soft break", [SoftBreak, plain "a"]),
    ("trailing hard break", [plain "a", HardBreak]),
    ("nested emphasis", [valid (mkEmphasis [strongWithBreak])]),
    ("link label", [valid (mkLink "/target" [labelWithBreak])])
  ]
  where
    strongWithBreak = valid (mkStrong [plain "a", SoftBreak, plain "b"])
    labelWithBreak = valid (mkEmphasis [plain "a", HardBreak, plain "b"])

listTests :: TestTree
listTests = testGroup "Nonempty lists"
  [ testCase "keep a one-item ordered list" $
      assertBool "list was lost" $ mkCommonMark [ordered] /= mkCommonMark [],
    testCase "keep the unordered list around a nested ordered list" $
      assertBool "outer list was lost" $
        mkCommonMark [unordered] /= mkCommonMark [ordered, ThematicBreak]
  ]
  where
    innerItem = ListItem (ThematicBreak :| [])
    ordered = OrderedList (innerItem :| [])
    outerItem = ListItem (ordered :| [ThematicBreak])
    unordered = UnorderedList (outerItem :| [])

valid :: Either String a -> a
valid = either error id

plain :: Text -> Inline
plain = valid . mkPlain

codeSpanTests :: TestTree
codeSpanTests = testGroup "Code spans"
  [ testCase "empty code" $
      mkCodeSpan "" @?= Left "Code spans require nonempty text.",
    testGroup "line endings"
      [ testCase (show text) $
          mkCodeSpan text @?= Left "Code spans cannot contain CR or LF."
      | text <- ["a\nb", "a\rb"] ],
    testCase "literal code with spaces" $
      assertBool "expected Right" $ isRight $ mkCodeSpan " x "
  ]

codeBlockTests :: TestTree
codeBlockTests = testGroup "Code blocks"
  [ testCase "backtick in info" $
      mkCodeBlock (Just "a`b") "x"
        @?= Left "Code block info strings cannot contain backticks.",
    testGroup "line endings in info"
      [ testCase (show info) $
          mkCodeBlock (Just info) "x"
            @?= Left "Code block info strings cannot contain CR or LF."
      | info <- ["a\nb", "a\rb"] ],
    testCase "empty code without info" $
      assertBool "expected Right" $ isRight $ mkCodeBlock Nothing "",
    testCase "multiline code with info" $
      assertBool "expected Right" $ isRight $
        mkCodeBlock (Just "haskell") "a\r\nb\nc",
    testCase "empty info" $
      assertBool "expected Right" $ isRight $ mkCodeBlock (Just "") "x"
  ]

emphasisTests :: TestTree
emphasisTests = testGroup "Emphasis boundaries"
  [ testGroup name
      [ testGroup "edge breaks"
          [ testCase (show contents) $ constructor contents @?= Left message
          | br <- [SoftBreak, HardBreak],
            contents <- [[br], [br, plain "x"], [plain "x", br]] ],
        testGroup "edge breaks beside empty nodes"
          [ testCase (show contents) $ constructor contents @?= Left message
          | br <- [SoftBreak, HardBreak],
            contents <- [[plain "", br, plain "x"],
                         [plain "x", br, plain ""]] ],
        testCase "interior break" $ assertBool "expected Right" $ isRight $
          constructor [plain "a", SoftBreak, plain "b"],
        testCase "empty contents" $
          assertBool "expected Right" $ isRight $ constructor []
      ]
  | (name, constructor, message) <-
      [("emphasis", mkEmphasis,
        "Emphasis cannot start or end with a line break."),
       ("strong", mkStrong,
        "Strong emphasis cannot start or end with a line break.")]
  ]

linkTests :: TestTree
linkTests = testGroup "Links"
  [ testGroup "line endings in destination"
      [ testCase (show url) $
          mkLink url [plain "x"]
            @?= Left "Link destinations cannot contain CR or LF."
      | url <- ["/a\nb", "/a\rb"] ],
    testGroup "nested links"
      [ testCase name $
          mkLink "/a" label @?= Left "Link labels cannot contain links."
      | (name, label) <-
          [("direct", [inner]),
           ("inside strong emphasis", [strongLink])] ],
    testCase "formatted label" $ assertBool "expected Right" $ isRight $
      mkLink "/a" [valid (mkEmphasis [plain "x"])],
    testCase "arbitrary HTML label" $ assertBool "expected Right" $ isRight $
      mkLink "/a" [HTMLInline (HTML.Anchor "/b" [] [HTML.RawText "x"])]
  ]
  where
    inner = valid (mkLink "/b" [plain "x"])
    emphasizedLink = valid (mkEmphasis [inner])
    strongLink = valid (mkStrong [emphasizedLink])

imageTests :: TestTree
imageTests = testGroup "Images"
  [ testGroup "line endings in source"
      [ testCase (show source) $
          mkImage source "plot"
            @?= Left "Image sources cannot contain CR or LF."
      | source <- ["a\nb.png", "a\rb.png"] ],
    testGroup "line endings in description"
      [ testCase (show description) $
          mkImage "image.png" description
            @?= Left "Image descriptions cannot contain CR or LF."
      | description <- ["a\nb", "a\rb"] ],
    testCase "plain description" $ assertBool "expected Right" $ isRight $
      mkImage "image.png" "plot",
    testCase "empty source and description" $
      assertBool "expected Right" $ isRight $ mkImage "" ""
  ]

paragraphTests :: TestTree
paragraphTests = testGroup "Paragraph contents"
  [ testGroup "only whitespace"
      [ testCase (show contents) $ mkParagraph contents
          @?= Left "Paragraphs cannot contain only whitespace."
      | contents <- [[], [plain ""], [plain " "], [plain "\t"],
                     [plain "\x00a0"]] ],
    testGroup "trailing breaks"
      [ testCase (show contents) $ mkParagraph contents
          @?= Left "Paragraphs cannot end with a line break."
      | br <- [SoftBreak, HardBreak],
        contents <- [[plain "x", br], [plain "x", br, plain ""]] ],
    testCase "HTML between emphases is not inspected" $
      let em = valid (mkEmphasis [plain "x"])
      in assertBool "expected Right" $ isRight $
        mkParagraph [em, HTMLInline (HTML.RawText ""), em],
    testCase "ordinary text" $
      assertBool "expected Right" $ isRight $ mkParagraph [plain "x"],
    testCase "reject a leading soft break" $
      mkParagraph [SoftBreak, plain "x"]
        @?= Left "Paragraphs cannot start with a soft break.",
    testCase "empty text cannot hide a leading soft break" $
      mkParagraph [plain "", SoftBreak, plain "x"]
        @?= Left "Paragraphs cannot start with a soft break.",
    testCase "accept a leading hard break" $
      assertBool "expected Right" $ isRight $
        mkParagraph [HardBreak, plain "x"],
    testCase "accept repeated hard breaks" $
      assertBool "expected Right" $ isRight $
        mkParagraph [plain "x", HardBreak, HardBreak, plain "y"]
  ]

paragraphSpaceTests :: TestTree
paragraphSpaceTests = testGroup "Paragraph whitespace"
  [ testGroup "leading whitespace"
      [ testCase (show text) $ mkParagraph [plain "", plain text]
          @?= Left "Paragraphs cannot start with whitespace."
      | text <- ["    x", "\tx", "\x00a0x"] ],
    testGroup "blank lines"
      [ testCase (show contents) $ mkParagraph contents
          @?= Left "Inline contents cannot contain blank lines."
      | br <- [SoftBreak, HardBreak],
        contents <- [[plain "a", br, SoftBreak, plain "b"],
                     [plain "a", br, plain "", SoftBreak, plain "b"]] ],
    testGroup "whitespace beside breaks"
      [ testCase (show contents) $ mkParagraph contents @?= Left
          "Inline contents cannot have whitespace next to a line break."
      | br <- [SoftBreak, HardBreak], space <- [" ", "\t", "\x00a0"],
        contents <- [[plain ("a" <> space), plain "", br, plain "b"],
                     [plain "a", br, plain "", plain (space <> "b")]] ],
    testCase "whitespace inside emphasis stays separate from outer break" $
      assertBool "expected Right" $ isRight $ mkParagraph
        [valid (mkEmphasis [plain "a "]), SoftBreak, plain "b"],
    testCase "interior and trailing whitespace" $
      assertBool "expected Right" $ isRight $ mkParagraph [plain "a b\tc "],
    testCase "code protects its own whitespace" $
      assertBool "expected Right" $ isRight $
        mkParagraph [valid (mkCodeSpan " x "), SoftBreak, plain "y"]
  ]

adjacencyTests :: TestTree
adjacencyTests = testGroup "Inline adjacency"
  [ check "heading" (mkHeading H1),
    check "paragraph" mkParagraph,
    check "emphasis" mkEmphasis,
    check "strong" mkStrong,
    check "link" (mkLink "/target")
  ]
  where
    emphasis text = valid (mkEmphasis [plain text])
    strong text = valid (mkStrong [plain text])
    spanTag = HTMLInline (HTML.TextFormat HTML.Span [] [])

    check name constructor = testGroup name
      [ sameKind "emphasis" emphasis,
        sameKind "strong" strong,
        sameKind "code" (valid . mkCodeSpan),
        accept "HTML separator" [emphasis "a", spanTag, emphasis "b"],
        accept "strong then emphasis" [strong "a", emphasis "b"],
        accept "emphasis then strong" [emphasis "a", strong "b"]
      ]
      where
        accept label contents = testCase label $
          assertBool "expected Right" $ isRight (constructor contents)
        reject label contents = testCase label $
          constructor contents @?= Left
            ("Adjacent emphasis or code spans of the same kind " <>
              "need a separator.")
        sameKind kind node = testGroup kind
          [ reject "identical" [x, x],
            reject "different" [x, y],
            reject "identical with empty text" [x, plain "", x],
            reject "different with empty text" [x, plain "", y],
            accept "space separator" [x, plain " ", x]
          ]
          where
            x = node "x"
            y = node "y"

inlineSpaceTests :: TestTree
inlineSpaceTests = testGroup "Inline whitespace beside breaks"
  [ testGroup name
      [ testGroup "reject whitespace beside breaks"
          [ testCase (show contents) $ constructor contents @?= Left
              "Inline contents cannot have whitespace next to a line break."
          | contents <- [[plain "a  ", SoftBreak, plain "b"],
                         [plain "a", HardBreak, plain "  b"]] ],
        testCase "reject a blank line" $
          constructor [plain "a", SoftBreak, SoftBreak, plain "b"]
            @?= Left "Inline contents cannot contain blank lines.",
        testCase "accept break without adjacent whitespace" $
          assertBool "expected Right" $ isRight $
            constructor [plain "a", SoftBreak, plain "b"]
      ]
  | (name, constructor) <-
      [("emphasis", mkEmphasis), ("strong", mkStrong), ("link", mkLink "/a")]
  ]

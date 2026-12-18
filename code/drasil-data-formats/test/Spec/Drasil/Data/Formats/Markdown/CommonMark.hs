{-# LANGUAGE OverloadedStrings #-}

module Spec.Drasil.Data.Formats.Markdown.CommonMark (commonMarkTests) where

import Data.Either (isRight)
import Data.Text (Text)
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark
  ( HeadingLevel (..), Inline (..),
    mkPlain, mkCodeSpan, mkCodeBlock, mkEmphasis, mkStrong,
    mkLink, mkImage, mkParagraph, mkHeading )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- These tests use the public CommonMark API.
commonMarkTests :: TestTree
commonMarkTests = testGroup "Drasil.Data.Formats.Markdown.CommonMark"
  [paragraphTests, inlineTests, adjacencyTests, codeTests, headingTests]

valid :: Either String a -> a
valid = either error id

plain :: Text -> Inline
plain = valid . mkPlain

paragraphTests :: TestTree
paragraphTests = testGroup "Paragraphs"
  [ testCase "reject leading whitespace" $
      mkParagraph [plain "    x"]
        @?= Left "Paragraphs cannot start with whitespace.",
    testCase "reject spaces before a soft break" $
      mkParagraph [plain "a  ", SoftBreak, plain "b"]
        @?= Left "Inline contents cannot have whitespace next to a line break.",
    testCase "reject a trailing hard break" $
      mkParagraph [plain "x", HardBreak]
        @?= Left "Paragraphs cannot end with a line break.",
    testCase "reject a whitespace-only paragraph" $
      mkParagraph [plain " "]
        @?= Left "Paragraphs cannot contain only whitespace.",
    testCase "reject a blank line" $
      mkParagraph [plain "a", SoftBreak, SoftBreak, plain "b"]
        @?= Left "Inline contents cannot contain blank lines.",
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

inlineTests :: TestTree
inlineTests = testGroup "Inline contents"
  [ testCase "reject multiline plain text" $
      mkPlain "a\rb" @?= Left ("Plain text cannot contain CR or LF; use " <>
        "SoftBreak, HardBreak or separate Paragraphs."),
    testCase "reject a leading break in emphasis" $
      mkEmphasis [SoftBreak, plain "x"]
        @?= Left "Emphasis cannot start or end with a line break.",
    testCase "reject a trailing break in strong emphasis" $
      mkStrong [plain "x", HardBreak]
        @?= Left "Strong emphasis cannot start or end with a line break.",
    testCase "reject a nested link inside emphasis" $
      mkLink "/a" [emphasizedLink]
        @?= Left "Link labels cannot contain links.",
    testCase "reject a multiline image description" $
      mkImage "image.png" "a\nb"
        @?= Left "Image descriptions cannot contain CR or LF."
  ]
  where
    inner = valid (mkLink "/b" [plain "x"])
    emphasizedLink = valid (mkEmphasis [inner])

adjacencyTests :: TestTree
adjacencyTests = testGroup "Inline adjacency"
  [ testCase "empty text cannot separate two emphases" $
      mkParagraph [em, plain "", em] @?= Left message,
    testCase "reject adjacent strong emphasis" $
      mkParagraph [strong, strong] @?= Left message,
    testCase "reject adjacent code spans" $
      mkParagraph [code, code] @?= Left message
  ]
  where
    em = valid (mkEmphasis [plain "x"])
    strong = valid (mkStrong [plain "x"])
    code = valid (mkCodeSpan "x")
    message =
      "Adjacent emphasis or code spans of the same kind need a separator."

codeTests :: TestTree
codeTests = testGroup "Code spans and blocks"
  [ testCase "reject an empty code span" $
      mkCodeSpan "" @?= Left "Code spans require nonempty text.",
    testCase "reject a line ending in a code span" $
      mkCodeSpan "a\nb" @?= Left "Code spans cannot contain CR or LF.",
    testCase "reject a backtick in the info string" $
      mkCodeBlock (Just "a`b") "x"
        @?= Left "Code block info strings cannot contain backticks.",
    testCase "accept an empty code block" $
      assertBool "expected Right" $ isRight $ mkCodeBlock Nothing ""
  ]

headingTests :: TestTree
headingTests = testGroup "Headings"
  [ testCase "reject a break inside emphasis" $
      mkHeading H1 [emphasizedText]
        @?= Left "Headings require inline content without line breaks.",
    testCase "accept block HTML" $
      acceptHTML (HTML.Div [] [HTML.RawText "x"]),
    testCase "accept an HTML break element" $
      acceptHTML (HTML.Custom (HTML.CT "br") [] []),
    testCase "accept HTML text with a line feed" $
      acceptHTML (HTML.RawText "a\nb")
  ]
  where
    emphasizedText = valid (mkEmphasis [plain "a", SoftBreak, plain "b"])
    acceptHTML body = assertBool "expected Right" $ isRight $
      mkHeading H1 [HTMLInline body]

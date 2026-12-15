{-# LANGUAGE OverloadedStrings #-}

module Spec.Drasil.Data.Formats.Markdown.CommonMark (commonMarkTests) where

import Data.Either (isRight)
import Data.Text (Text)
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark
  ( Block (..), HeadingLevel (..), Inline (..),
    mkPlain, mkCommonMark, mkHeading )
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
      let paragraph = Paragraph [plain "ab"]
      in assertBool "quote was lost" $
        mkCommonMark [BlockQuote [paragraph]] /= mkCommonMark [paragraph],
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
      assertBool "expected Right" $ isRight $
        mkHeading H2 [Strong [plain "Title"], plain " ",
          Link "/target" [CodeSpan "x"]]
  ]

invalidHeadingCases :: [(String, [Inline])]
invalidHeadingCases =
  [ ("soft break", [plain "a", SoftBreak, plain "b"]),
    ("hard break", [plain "a", HardBreak, plain "b"]),
    ("leading soft break", [SoftBreak, plain "a"]),
    ("trailing hard break", [plain "a", HardBreak]),
    ("nested emphasis", [Emphasis [Strong [plain "a", SoftBreak, plain "b"]]]),
    ("code span newline", [CodeSpan "a\nb"]),
    ("link destination", [Link "/a\nb" [plain "link"]]),
    ("image description", [Image "image.png" [SoftBreak]]),
    ("image source", [Image "a\rb.png" [plain "image"]]),
    ("link label", [Link "/target" [Emphasis [plain "a", HardBreak, plain "b"]]])
  ]

valid :: Either String a -> a
valid = either error id

plain :: Text -> Inline
plain = valid . mkPlain

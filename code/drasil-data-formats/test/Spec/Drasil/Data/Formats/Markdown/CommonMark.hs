{-# LANGUAGE OverloadedStrings #-}

module Spec.Drasil.Data.Formats.Markdown.CommonMark (commonMarkTests) where

import Data.Either (isRight)
import Drasil.Data.Formats.HTML qualified as HTML
import Drasil.Data.Formats.Markdown.CommonMark
  ( Block (..), HeadingLevel (..), Inline (..), mkCommonMark, mkHeading )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

-- These tests use the public CommonMark API.
commonMarkTests :: TestTree
commonMarkTests = testGroup "Drasil.Data.Formats.Markdown.CommonMark"
  [ testCase "split CRLF and empty nodes are rejected at document construction" $
      mkCommonMark [Paragraph
        [Plain "a\r", Plain "", HTMLInline (HTML.RawText ""), Plain "\nb"]]
        @?= Left "Plain text cannot contain CR or LF; use SoftBreak, HardBreak or separate Paragraphs.",
    headingValidationTests
  ]

headingValidationTests :: TestTree
headingValidationTests = testGroup "Heading validation"
  [ testGroup "Reject line breaks before rendering"
      [ testCase name $
          mkHeading H1 contents @?= Left "Headings require inline content without line breaks."
      | (name, contents) <- invalidHeadingCases ],
    testCase "accept nested single-line formatting" $
      assertBool "expected Right" $ isRight $
        mkHeading H2 [Strong [Plain "Title"], Plain " ", Link "/target" [CodeSpan "x"]]
  ]

invalidHeadingCases :: [(String, [Inline])]
invalidHeadingCases =
  [ ("LF in text", [Plain "a\nb"]),
    ("CR in text", [Plain "a\rb"]),
    ("CRLF in text", [Plain "a\r\nb"]),
    ("CRLF split across nodes", [Plain "a\r", Plain "\nb"]),
    ("soft break", [Plain "a", SoftBreak, Plain "b"]),
    ("hard break", [Plain "a", HardBreak, Plain "b"]),
    ("leading soft break", [SoftBreak, Plain "a"]),
    ("trailing hard break", [Plain "a", HardBreak]),
    ("nested emphasis", [Emphasis [Strong [Plain "a\nb"]]]),
    ("code span newline", [CodeSpan "a\nb"]),
    ("link label", [Link "/target" [Emphasis [HardBreak]]]),
    ("link destination", [Link "/a\nb" [Plain "link"]]),
    ("image description", [Image "image.png" [SoftBreak]]),
    ("image source", [Image "a\rb.png" [Plain "image"]]),
    ("HTML text", [HTMLInline (HTML.RawText "a\nb")]),
    ("nested HTML text", [HTMLInline (HTML.TextFormat HTML.Emphasis [] [HTML.RawText "a\rb"])]),
    ("HTML anchor", [HTMLInline (HTML.Anchor "/a\nb" [] [HTML.RawText "link"])]),
    ("HTML image description", [HTMLInline (HTML.Img "image.png" "a\nb" [])]),
    ("HTML attribute", [HTMLInline (HTML.TextFormat HTML.Span [HTML.Attr "title" "a\nb"] [])]),
    ("HTML comment", [HTMLInline (HTML.Comment "a\nb")]),
    ("custom HTML contents", [HTMLInline (HTML.Custom (HTML.CT "span") [] [HTML.RawText "a\nb"])]),
    ("HTML break element", [HTMLInline (HTML.Custom (HTML.CT "br") [] [])]),
    ("uppercase HTML break element", [HTMLInline (HTML.Custom (HTML.CT "BR") [] [])]),
    ("block HTML", [HTMLInline (HTML.Div [] [HTML.RawText "x"])])
  ]

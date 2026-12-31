-- | Lay out CommonMark documents with block quote markers.
module Drasil.Data.Formats.Markdown.CommonMark.Render.Layout
  ( CommonMarkAnnotation (..),
    layoutCommonMark,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as Builder
import Prettyprinter
  ( Doc, SimpleDocStream (..), defaultLayoutOptions, layoutPretty )

-- | Layout information used by 'layoutCommonMark'.
newtype CommonMarkAnnotation
  = -- | Mark the beginning of a block quote.
    QuoteAt Int -- ^ Column measured before inserting quote markers.

-- | Lay out a document at the default page width, including quote markers.
layoutCommonMark :: Doc CommonMarkAnnotation -- ^ Document to lay out.
                 -> Text
layoutCommonMark document = TL.toStrict text
  where
    stream = layoutPretty defaultLayoutOptions document
    output = writeStream [] stream
    text = Builder.toLazyText output

-- | Internal: Keep open quote columns innermost first. The first line gets
-- its marker when the quote opens. Subsequent lines use the same column.
writeStream :: [Int] -> SimpleDocStream CommonMarkAnnotation -> Builder.Builder
writeStream _ SFail = error "CommonMark layout failed"
writeStream _ SEmpty = mempty
writeStream open (SChar c rest) = Builder.singleton c <> writeStream open rest
writeStream open (SText _ text rest) =
  Builder.fromText text <> writeStream open rest
writeStream open (SLine indent rest) =
  let prefix = quoteIndent open indent
      start = "\n" <> lineStart prefix rest
  in Builder.fromText start <> writeStream open rest
writeStream open (SAnnPush (QuoteAt start) rest) =
  let marker = lineStart "> " rest
  in Builder.fromText marker <> writeStream (start : open) rest
writeStream open (SAnnPop rest) = writeStream (drop 1 open) rest

-- | Internal: An empty quote or a blank quoted line needs just @>@.
lineStart :: Text -> SimpleDocStream ann -> Text
lineStart prefix SAnnPop{} = T.stripEnd prefix
lineStart prefix SLine{} = T.stripEnd prefix
lineStart prefix _ = prefix

-- | Internal: Insert each marker at its original column. For @> - a@ the
-- list's two spaces come after the marker. For @- > a@ they come before.
-- On blank lines prettyprinter may report zero indentation. The marker
-- stays at its column and 'T.replicate' adds no spaces after it.
quoteIndent :: [Int] -> Int -> Text
quoteIndent [] indent = T.replicate indent " "
quoteIndent (start : outer) indent =
  let before = quoteIndent outer start
      after = T.replicate (indent - start) " "
      marked = before <> "> "
  in marked <> after

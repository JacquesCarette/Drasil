-- | Render CommonMark code spans and fenced code blocks.
module Drasil.Data.Formats.Markdown.CommonMark.Render.Code
  ( renderCodeSpan,
    renderCodeFence,
  )
where

import Control.Monad.Trans.Reader (asks)
import Data.Text (Text)
import Data.Text qualified as T
import Drasil.Data.Formats.Markdown.CommonMark.Render.Options
  ( CodeFenceStyle (..), CommonMarkDoc, codeFenceStyle )
import Prettyprinter (Doc, concatWith, enclose, hardline, pretty, surround)

-- | Internal: Use one backtick for @x@ and at least three for @a`b@.
renderCodeSpan :: Text -> CommonMarkDoc ann
renderCodeSpan contents = pure (enclose marker marker body)
  where
    marker
      | T.any (== '`') contents = pretty (fenceText '`' contents)
      | otherwise = "`"
    body
      | needsCodeSpanPadding contents = enclose " " " " (pretty contents)
      | otherwise = pretty contents

-- | Internal: Pad boundary backticks to separate them from the delimiters.
-- Also pad @" x "@ because CommonMark strips one space from each end
-- unless the entire span consists of spaces.
needsCodeSpanPadding :: Text -> Bool
needsCodeSpanPadding text =
  T.isPrefixOf "`" text ||
  T.isSuffixOf "`" text ||
  (T.isPrefixOf " " text &&
   T.isSuffixOf " " text &&
   T.any (/= ' ') text)

-- | Internal: Print the code one line at a time, so list indentation and
-- quote markers reach every line. 'T.lines' consumes the last newline if
-- present, so @x@ and @x\n@ have one line and @x\n\n@ has two.
renderCodeFence :: Maybe Text -> Text -> CommonMarkDoc ann
renderCodeFence info input = do
  style <- asks codeFenceStyle
  let marker = fenceChar style
      contents = normalizeLineEndings input
      fence = pretty (fenceText marker contents)
      suffix = foldMap (fenceInfo marker) info
      opening = fence <> suffix
      code = pretty <$> T.lines contents
      linesOfCode = opening : code <> [fence]
  pure (hardVcat linesOfCode)

-- | Internal: Use the caller's fence style for every block.
fenceChar :: CodeFenceStyle -> Char
fenceChar BacktickFence = '`'
fenceChar TildeFence = '~'

-- | Internal: A leading tilde would extend a tilde fence, so write @~~~ ~hs@.
-- Double backslashes and escape ampersands to keep @&copy;@ literal.
fenceInfo :: Char -> Text -> Doc ann
fenceInfo marker info
  | T.singleton marker `T.isPrefixOf` info = " " <> pretty escaped
  | otherwise = pretty escaped
  where
    literalSlashes = T.replace "\\" "\\\\" info
    escaped = T.replace "&" "&amp;" literalSlashes

-- | Internal: CRLF and a lone CR each count as one line ending.
normalizeLineEndings :: Text -> Text
normalizeLineEndings = T.replace "\r" "\n" . T.replace "\r\n" "\n"

-- | Internal: A code line cannot be flattened, even inside @group@.
hardVcat :: [Doc ann] -> Doc ann
hardVcat = concatWith (surround hardline)

-- | Internal: A fence must be longer than any run in the code. A line of
-- three backticks, for example, would close a three-backtick fence.
fenceText :: Char -> Text -> Text
fenceText marker contents = T.replicate fenceLength (T.singleton marker)
  where
    runs = T.split (/= marker) contents
    longestRun = maximum (0 : fmap T.length runs)
    fenceLength = max 3 (longestRun + 1)

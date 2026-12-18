{-# LANGUAGE OverloadedStrings #-}

-- | Prettyprinter helpers shared by the format renderers.
module Drasil.Data.Formats.Commons
  ( hardVcat,
    prettyContent,
  )
where

import Data.Text (Text)
import Data.Text qualified as T
import Prettyprinter (Doc, concatWith, hardline, pretty)

-- | Join with line breaks that 'group' never removes.
hardVcat :: [Doc ann] -> Doc ann
hardVcat = concatWith (\x y -> x <> hardline <> y)

-- | Split text so its newlines use hard breaks; 'pretty' alone
-- produces soft breaks that 'group' can replace with spaces.
prettyContent :: Text -> Doc ann
prettyContent = hardVcat . fmap pretty . T.splitOn "\n"

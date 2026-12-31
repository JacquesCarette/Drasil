-- | Folding-related functions and types.
module Language.Drasil.Sentence.Fold (
  -- * English-related Datatypes
  -- | For help working with listing information in English. Allows the below functions
  -- to make different kinds of lists based on the options defined here.
  EnumType(..), WrapType(..), SepType(..), FoldType(..),
  -- * Folding Functions
  -- ** Sentence-related
  foldlEnumList, foldlList, foldlSent, foldlSent_,
  foldlSentCol, foldOpts, foldNums
) where

import Data.String (fromString)

import Language.Drasil.Sentence (Sentence, sParen, (+:+), sC,
  (+:+.), (+:))
import qualified Language.Drasil.Sentence.Combinators as S (and_, or_)
import Data.List.Extras (foldle, foldle1)
import Data.String.Extras (numList)

-- | Partial function application of 'foldle' for sentences specifically.
-- Folds with spaces and adds a period (".") at the end.
foldlSent :: [Sentence] -> Sentence
foldlSent = foldle (+:+) (+:+.) mempty

-- | 'foldlSent' but does not add a period.
foldlSent_ :: [Sentence] -> Sentence
foldlSent_ = foldl' (+:+) mempty

-- | 'foldlSent' but ends with colon.
foldlSentCol :: [Sentence] -> Sentence
foldlSentCol = foldle (+:+) (+:) mempty

-- | Folds a list of elements separated forward slashes ("/").
foldOpts :: [Sentence] -> Sentence
foldOpts [] = mempty
foldOpts xs = foldl1 (\l r -> l <> "/" <> r) xs

-- | Type that helps determine enumeration method. Can use either numbers, uppercase letters, or lowercase letters.
data EnumType = Numb   | Upper   | Lower

-- | Type to help wrap a sentence with parenthesis or to add a period at the end.
data WrapType = Parens | Period

-- | Type to help separate words with commas or semicolons.
data SepType  = Comma  | SemiCol

-- | Type to help fold differently between listed items, or if there are options (ex. using "and" or "or" at the end of a list of words).
data FoldType = List   | Options

-- | Creates a list of elements separated by a "separator", ending with "and" or "or".
foldlList :: SepType -> FoldType -> [Sentence] -> Sentence
foldlList _ _ []     = mempty
foldlList _ f [a, b] = end f a b
foldlList s f lst    = foldle1 (sep s) (\a b -> end f (sep s a mempty) b) lst

-- | Creates a list of elements with "enumerators" in "wrappers" using foldlList.
foldlEnumList :: EnumType -> WrapType -> SepType -> FoldType -> [Sentence] -> Sentence
foldlEnumList e w s l lst = foldlList s l $ zipWith (+:+) (enumList e w $ length lst) lst
  where
    enumList enum wt len = wrap wt . fromString <$> take len (chList enum)
    chList Numb  = show <$> ([1..] :: [Integer])
    chList Upper = show <$> ['A'..'Z']
    chList Lower = show <$> ['a'..'z']
    wrap Parens x = sParen x
    wrap Period x = x <> "."

-- | Ending type helper functions to foldlList - not exported.
end :: FoldType -> (Sentence -> Sentence -> Sentence)
end List    = S.and_
end Options = S.or_

-- | Separator type helper function to foldlList - not exported.
sep :: SepType -> (Sentence -> Sentence -> Sentence)
sep Comma   = sC
sep SemiCol = \a b -> a <> ";" +:+ b

-- | Parses a list of integers into a nice sentence (ie. "1, 4-7, and 13").
foldNums :: String -> [Int] -> Sentence
foldNums s x = foldlList Comma List $ fromString <$> numList s x

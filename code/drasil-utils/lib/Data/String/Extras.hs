-- | Functions for working with strings.
module Data.String.Extras (checkValidStr, numList) where

-- | Uses an 'Either' type to check if a 'String' is valid -
-- 'Left' with error message if there is an invalid 'Char' in 'String', else 'Right' with 'String'.
checkValidStr :: String -> String -> Either String String
checkValidStr s [] = Right s
checkValidStr s (x:xs)
  | x `elem` s = Left $ "Invalid character: \'" <> [x] <> "\' in string \"" <> s <> ['\"']
  | otherwise  = checkValidStr s xs

-- | Parses a list of integers into a list of strings (ie. ["1", "4-7", "13"]).
numList :: String -> [Int] -> [String]
numList _ []  = error "Empty list used with foldNums"
numList _ [y] = [show y]
numList s [y, z]
  | z == y + 1 = [rangeSep y z s]
  | otherwise  = show <$> [y, z]
numList s (y:z:xs)
  | z == y + 1 = range y z xs
  | otherwise  = show y : numList s (z:xs)
  where
    range a b []   = [rangeSep a b s]
    range a b [n]
      | n == b + 1 = [rangeSep a n s]
      | otherwise  = [rangeSep a b s, show n]
    range a b l@(n:ns)
      | n == b + 1 = range a n ns
      | otherwise  = rangeSep a b s : numList s l

-- | Helper for numList that concatenates integers to strings.
rangeSep :: Int -> Int -> String -> String
rangeSep p q s = show p <> s <> show q

-- | Functions for working with strings.
module Data.String.Extras (checkValidStr, numList) where

-- | Uses an 'Either' type to check if a 'String' is valid -
-- 'Left' with error message if there is an invalid 'Char' in 'String', else 'Right' with 'String'.
checkValidStr :: String -> String -> Either String String
checkValidStr s [] = Right s
checkValidStr s (x:xs)
  | x `elem` s = Left $ "Invalid character: \'" <> [x] <> "\' in string \"" <> s <> ['\"']
  | otherwise  = checkValidStr s xs

-- | Parses a list of integers into a list of strings, collapsing runs of
-- consecutive integers into ranges joined by the given separator
-- (ie. @numList "-" [1, 4, 5, 6, 7, 13] == ["1", "4-7", "13"]@).
numList :: String -> [Int] -> [String]
numList _ [] = error "numList: empty list"
numList sep ns = render <$> foldr addTo [] ns
  where
    addTo n ((a, b) : rs) | n + 1 == a = (n, b) : rs
    addTo n rs = (n, n) : rs
    render (a, b)
      | a == b    = show a
      | otherwise = show a <> sep <> show b

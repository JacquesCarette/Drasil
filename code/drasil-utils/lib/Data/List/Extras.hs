-- | Functions for working with lists.
module Data.List.Extras (
  replaceAll,
  subsetOf, containsNoneOf, nubSort,
  weave,
  foldle, foldle1,
  toColumn, mkTable
) where

import Data.List (find, sort)

import Data.Containers.ListUtils (nubOrd)

-- | Replaces all elements of a target list that satisfy a predicate.
replaceAll :: (a -> Bool) -> a -> [a] -> [a]
replaceAll p repl (c:cs)
  | p c        = repl : replaceAll p repl cs
  | otherwise = c : replaceAll p repl cs
replaceAll _   _    it                    = it

-- | Checks if the first set is a subset of the second.
subsetOf :: Eq a => [a] -> [a] -> Bool
xs `subsetOf` ys = all (`elem` ys) xs

-- | Check that a list contains none of some given forbidden elements. Returns
-- with 'Left' with an error message naming the first forbidden element (in the
-- order of the second argument) that occurs in the list, else 'Right' with the
-- list.
containsNoneOf :: (Eq a, Show a) => [a] -> [a] -> Either String [a]
xs `containsNoneOf` forbidden = case find (`elem` xs) forbidden of
  Just x  -> Left $ "Invalid element " <> show x <> " in " <> show xs
  Nothing -> Right xs

-- | Sort a list, removing all duplicates
nubSort :: Ord a => [a] -> [a]
nubSort = nubOrd . sort

-- | Interweaves two lists together @[[a,b,c],[d,e,f]] -> [a,d,b,e,c,f]@.
weave :: [a] -> [a] -> [a]
weave [] ys = ys
weave (x:xs) ys = x : weave ys xs

-- | Fold that applies @f@ to all but the last element and @g@ to the last
-- element and the accumulator given an initial value, @z@.
foldle :: (a -> a -> a) -> (a -> a -> a) -> a -> [a] -> a
foldle _ _ z []     = z
foldle _ g z [x]    = g z x
foldle f g z [x,y]  = g (f z x) y
foldle f g z (x:xs) = foldle f g (f z x) xs

-- | Fold that applies @f@ to all but last element and @g@ to the last element
-- and accumulator, without a starting value. Does not work on empty lists.
foldle1 :: (a -> a -> a) -> (a -> a -> a) -> [a] -> a
foldle1 _ _ []       = error "foldle1 cannot be used with empty list"
foldle1 _ _ [x]      = x
foldle1 _ g [x,y]    = g x y
foldle1 f g (x:y:xs) = foldle f g (f x y) xs

-- | Convert "row" of elements into "column" of elements.
toColumn :: [a] -> [[a]]
toColumn = fmap (: [])

{- |
  Create a table body (not including header row) by applying the given
  functions to the column elements of the table rows (in order).
  The first argument is a list of functions to be applied (one per column).
  This essentially creates the rows.
  The second argument is a list of elements apply the functions to.

  For example, @mkTable [id, *5] [1,2,3]@ should produce a table:

  > | 1 |  5 |
  > | 2 | 10 |
  > | 3 | 15 |

-}
mkTable :: [a -> b] -> [a] -> [[b]]
mkTable fs = fmap (\x -> ($ x) <$> fs)

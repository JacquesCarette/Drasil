-- | Functor of 3 arguments.
-- There used to be some versions on Hackage, but they are gone (?). There are
-- generic versions, but those are not worth the complications.
module Data.Trifunctor (
  Trifunctor(trimap)
) where

class Trifunctor f where
  trimap :: (a -> a') -> (b -> b') -> (c -> c') -> f a b c -> f a' b' c'

{- |
Module: Trisagion.Utils.List

Some list utilities.
-}

module Trisagion.Utils.List (
    -- * Enumerations.
    enumDown,
    enumDownFoldable,

    -- * Functions.
    splitAtExact,
    matchPrefix,
) where

-- Imports.
-- Base.
import Data.Bifunctor (Bifunctor (..))

-- non-Hackage libraries.
import Data.MonoFoldable (MonoFoldable (..))


{- | Enumerate the elements of a list downwards from @n@ to @0@.

note(s):

  * The resulting list has at most @n + 1@ elements.

=== __Examples:__

>>> enumDown 2 "0123"
[(2,'0'),(1,'1'),(0,'2')]

>>> enumDown 5 "0123"
[(5,'0'),(4,'1'),(3,'2'),(2,'3')]
-}
{-# INLINE enumDown #-}
enumDown :: Int -> [a] -> [(Int, a)]
enumDown n
    | n >= 0    = zip [n, pred n .. 0]
    | otherwise = const []

{- | Enumerate the elements of a 'MonoFoldable' downwards.

=== __Examples:__

>>> enumDownFoldable ""
[]

>>> enumDownFoldable "0"
[(0,'0')]

>>> enumDownFoldable "0123"
[(3,'0'),(2,'1'),(1,'2'),(0,'3')]
-}
{-# INLINE enumDownFoldable #-}
enumDownFoldable :: MonoFoldable a t => t -> [(Int, a)]
enumDownFoldable xs = enumDown (pred $ monolength xs) (monotoList xs)


{- | Exact version of 'splitAt'.

=== __Examples:__

>>> splitAtExact 3 "01234"
Just ("012","34")

>>> splitAtExact 0 "01234"
Just ("","01234")

>>> splitAtExact 10 "01234"
Nothing
-}
{-# INLINEABLE splitAtExact #-}
splitAtExact :: Int -> [a] -> Maybe ([a], [a])
splitAtExact n xs
    | n <= 0    = Just ([], xs)
    | otherwise = case xs of
        []       -> Nothing
        (y : ys) -> fmap (first (y :)) $ splitAtExact (pred n) ys

{- | Match a prefix list, returning the tail.

=== __Examples:__

>>> matchPrefix "012" "01234"
Just "34"

>>> matchPrefix "012" "01"
Nothing
-}
{-# INLINEABLE matchPrefix #-}
matchPrefix :: Eq b => [b] -> [b] -> Maybe [b]
matchPrefix []       x        = Just x
matchPrefix (_ : _)  []       = Nothing
matchPrefix (y : ys) (z : zs) = if y == z then matchPrefix ys zs else Nothing

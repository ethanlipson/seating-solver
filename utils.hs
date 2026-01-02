module Utils where

import Data.List (inits, isInfixOf, permutations, tails)

isInfixPairOf :: (Eq a) => (a, a) -> [a] -> Bool
isInfixPairOf needle@(a, b) (x : y : rest)
  | a == x && b == y = True
  | otherwise = isInfixPairOf needle (y : rest)
isInfixPairOf _ _ = False

isCyclicInfixPairOf :: (Eq a) => (a, a) -> [a] -> Bool
isCyclicInfixPairOf needle@(a, b) haystack = isInfixPairOf needle haystack || (b == head haystack && a == last haystack)

pivots :: [a] -> [(a, [a])]
pivots list = [(pivot, left ++ right) | (left, pivot : right) <- zip (inits list) (tails list)]

adjacentPairs :: [a] -> [(a, a)]
adjacentPairs = zip <*> tail
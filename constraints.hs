module Constraints where

import Data.List (permutations)
import Utils (adjacentPairs, isCyclicInfixPairOf)

data Constraint a
  = Adjacent [a]
  | NotAdjacent [a]
  | And [Constraint a]
  | Or [Constraint a]
  deriving (Show, Eq)

data BinaryConstraint a
  = BinaryAdjacent (a, a)
  | BinaryNotAdjacent (a, a)
  | BinaryAnd (BinaryConstraint a) (BinaryConstraint a)
  | BinaryOr (BinaryConstraint a) (BinaryConstraint a)
  deriving (Show, Eq)

binarizeConstraint :: Constraint a -> BinaryConstraint a
binarizeConstraint constraint =
  case constraint of
    And cs -> foldr1 BinaryAnd $ binarizeConstraint <$> cs
    Or cs -> foldr1 BinaryOr $ binarizeConstraint <$> cs
    Adjacent friends -> foldr1 BinaryOr $ (foldr1 BinaryAnd . (BinaryAdjacent <$>)) . adjacentPairs <$> permutations friends
    NotAdjacent friends -> foldr1 BinaryAnd $ (foldr1 BinaryOr . (BinaryNotAdjacent <$>)) . adjacentPairs <$> permutations friends

meetsConstraint :: (Eq a) => [a] -> BinaryConstraint a -> Bool
meetsConstraint members constraint =
  case constraint of
    BinaryAnd c1 c2 -> meetsConstraint members c1 && meetsConstraint members c2
    BinaryOr c1 c2 -> meetsConstraint members c1 || meetsConstraint members c2
    BinaryAdjacent (guest1, guest2) -> guest1 `notElem` members || guest2 `notElem` members || (guest1, guest2) `isCyclicInfixPairOf` members
    BinaryNotAdjacent (guest1, guest2) -> guest1 `notElem` members || guest2 `notElem` members || not ((guest1, guest2) `isCyclicInfixPairOf` members)

module Solve where

import Constraints (BinaryConstraint, Constraint, binarizeConstraint, meetsConstraint)
import Data.List (find, permutations)
import Utils (pivots)

solveDfsPruned :: (Eq a) => [a] -> Constraint a -> [[a]]
solveDfsPruned members constraint = solveDfsPrunedInternal members (binarizeConstraint constraint) []

solveDfsPrunedInternal :: (Eq a) => [a] -> BinaryConstraint a -> [a] -> [[a]]
solveDfsPrunedInternal [] _ seatedMembers = [seatedMembers]
solveDfsPrunedInternal unseatedMembers constraint seatedMembers =
  concatMap
    ( filter (`meetsConstraint` constraint)
        . ( \(pivot, newUnseated) ->
              solveDfsPrunedInternal newUnseated constraint $
                pivot : seatedMembers
          )
    )
    $ pivots unseatedMembers
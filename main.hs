module Main where

import Constraints (Constraint (Adjacent, And, NotAdjacent))
import Data.Maybe (listToMaybe)
import Solve (solveDfsPruned)

data Guest = Aloysius | Bartholomew | Caesar | Daedalus | Ezekiel | Felix | Godfrey | Horatio | Ignatius | Jeremias | Kensington | Lysander | Mark
  deriving (Show, Eq, Enum, Bounded)

allGuests :: [Guest]
allGuests = [minBound .. maxBound]

main :: IO ()
main = do
  let adjacencies =
        Adjacent
          <$> [ [Aloysius, Bartholomew],
                [Aloysius, Felix],
                [Bartholomew, Caesar],
                [Jeremias, Kensington],
                [Jeremias, Mark],
                [Felix, Godfrey, Horatio],
                [Caesar, Lysander],
                [Lysander, Mark],
                [Daedalus, Ignatius]
              ]
  let nonAdjacencies =
        NotAdjacent
          <$> [ [Ezekiel, Jeremias],
                [Ezekiel, Godfrey]
              ]
  let constraints = adjacencies ++ nonAdjacencies

  let solved = solveDfsPruned allGuests $ And constraints
  print $ reverse <$> listToMaybe solved

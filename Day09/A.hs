module Day09.A where

import           Data.Map                     (Map)
import qualified Data.Map                     as Map
import           Text.ParserCombinators.ReadP


inputP :: ReadP [String]
inputP = sepBy1 (munch1 (`elem` "#.|-F7LJ")) newline

data Dir = N | E | S | W deriving (Eq, Show)

conns :: Char -> [Dir]
conns '|' = [N, S]
conns '-' = [E, W]
conns 'F' = [S, E]
conns '7' = [S, W]
conns 'L' = [N, E]
conns 'J' = [N, W]
conns _   = []

step :: Dir -> (Int, Int)
step N = (-1, 0)
step E = (0, 1)
step S = (1, 0)
step W = (0, -1)

opp :: Dir -> Dir
opp N = S
opp E = W
opp S = N
opp W = E

cost :: Char -> Int
cost '|' = 2
cost '-' = 3
cost 'F' = 5
cost '7' = 7
cost 'L' = 11
cost 'J' = 13
cost _   = 0

propagate :: Map (Int, Int) String -> Map (Int, Int) String
propagate g | g' == g   = g
            | otherwise = propagate g'
  where
    g' = Map.mapWithKey (\p d -> filter (consistent p) d) g
    consistent p s = all (edgeOk p s) [N, E, S, W]
    edgeOk p s d =
      case Map.lookup (p + step d) g of
        Nothing -> not uses
        Just ns -> any (\t -> (opp d `elem` conns t) == uses) ns
      where uses = d `elem` conns s

solve :: [String] -> IO ()
solve rows = print (sum [cost s * (1 + r + 1000 * c) | ((r, c), [s]) <- Map.toList (propagate g)])
  where
    g = Map.fromList [ ((r, c), dom x)
                     | (r, row) <- zip [0 ..] rows
                     , (c, x) <- zip [0 ..] row
                     ]
    dom '.' = "|-F7LJ"
    dom x   = [x]


main :: IO ()
main = app inputP solve  -- 8020142987

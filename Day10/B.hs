module Day10.B where

import           Data.Array
import qualified Data.Map                     as Map
import           Text.ParserCombinators.ReadP
import           Utils.Search


type Grid = Array (Int, Int) Char

gridP :: ReadP Grid
gridP = do
  g <- sepBy1 (munch1 (`elem` "#.@S")) newline
  let (m, n) = (length g, length (head g))
  return (listArray ((0, 0), (m - 1, n - 1)) (concat g))

inputP :: ReadP [Grid]
inputP = sepBy1 gridP (newline *> newline)

starts :: Grid -> [(Int, Int)]
starts g = [p | p <- indices g, g ! p == '@']

distToS :: Grid -> Map.Map (Int, Int) Int
distToS g = Map.unionsWith min [ Map.map (subtract 1 . length) (from s)
                               | s <- indices g, g ! s == 'S' ]
  where
    from s = let Result _ paths _ = bfs next exhaustive s in paths
    next = (\s -> [s + d | d <- dirs4]) `pruning` (\s -> g ! s == '#')

solve :: [Grid] -> IO ()
solve = print . product . map go
  where
    go g = len (astar h next done (starts g))
      where
        dist = distToS g
        h s = maximum [dist Map.! x | x <- s]
        next s = pure [[if g ! (x + d) == '#' then x else x + d | x <- s] | d <- dirs4]
        done s = pure (all (\x -> g ! x == 'S') s)
        len (Result (Just goal) paths _) = length (paths Map.! goal) - 1


main :: IO ()
main = app inputP solve  -- 951400800

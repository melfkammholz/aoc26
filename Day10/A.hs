module Day10.A where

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

solve :: [Grid] -> IO ()
solve = print . product . map go
  where
    go g = sum (map (len . bfs next done) (starts g))
      where
        next = (\s -> [s + d | d <- dirs4]) `pruning` (\s -> g ! s == '#')
        done s = pure (g ! s == 'S')
        len (Result (Just goal) paths _) = length (paths Map.! goal) - 1


main :: IO ()
main = app inputP solve  -- 46134067200

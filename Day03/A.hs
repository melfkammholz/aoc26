module Day03.A where

import qualified Data.Set                     as Set
import           Text.ParserCombinators.ReadP


data Cell = Ground | Tree
  deriving (Eq, Show)

type Forest = [[Cell]]

cellP :: ReadP Cell
cellP = (char '#' *> pure Tree) <|> (char '.' *> pure Ground)

forestP :: ReadP Forest
forestP = sepBy (many1 cellP) newline

solve :: Forest -> IO ()
solve f = print $ length
  [() | (y1, x1) <- trees, (y2, x2) <- trees
      , y1 == y2, x2 > x1
      , let d = x2 - x1
      , (y1 + d, x1) `Set.member` treeSet
      , (y1 + d, x2) `Set.member` treeSet
      ]
  where
    trees = [(i, j) | (i, r) <- zip [0 :: Int ..] f, (j, Tree) <- zip [0..] r]
    treeSet = Set.fromList trees


main :: IO ()
main = app forestP solve  -- 394


module Day03.B where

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
      , let (dy, dx) = (y2 - y1, x2 - x1)
      , dx > 0, dy >= 0
      , (y1 + dx, x1 - dy) `Set.member` treeSet
      , (y2 + dx, x2 - dy) `Set.member` treeSet
      ]
  where
    trees = [(i, j) | (i, r) <- zip [0 :: Int ..] f, (j, Tree) <- zip [0..] r]
    treeSet = Set.fromList trees


main :: IO ()
main = app forestP solve  -- 1968


module Day06.A where

import           Data.Map                     (Map)
import qualified Data.Map                     as Map
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
import           Text.ParserCombinators.ReadP
import qualified Utils.Graph                  as Graph
import           Utils.Graph                  (Graph)


graphP :: ReadP (Graph Int)
graphP = Graph.fromAdjList <$> (sepBy ((,) <$> numP <*> (char '-' *> sepBy numP (char ','))) newline)

distances :: Graph Int -> Int -> Map Int Int
distances g c = Map.map (subtract 1 . length) ps
  where Result _ ps _ = bfs (pure . flip Graph.neighbours g) exhaustive c

ball :: Graph Int -> Int -> Map Int (Set Int)
ball g c = Map.fromListWith Set.union [(d, Set.singleton v) | (v, d) <- Map.toList (distances g c)]

maxBall :: Graph Int -> Int -> Int
maxBall g c = lcp (1 : [4, 8..]) [Set.size (ball g c Map.! d) | d <- [0..]]

solve :: Graph Int -> IO ()
solve g = print (maximum [(maxBall g' c, c) | c <- Set.toList (Graph.vertices g')])
  where g' = Graph.union g (Graph.transpose g)


main :: IO ()
main = app graphP solve  -- 1327


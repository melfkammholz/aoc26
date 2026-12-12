module Day06.B where

import           Data.Map                     (Map)
import qualified Data.Map                     as Map
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
import           Text.ParserCombinators.ReadP
import qualified Utils.Graph                  as Graph
import           Utils.Graph                  (Graph, numVertices)


graphP :: ReadP (Graph Int)
graphP = Graph.fromAdjList <$> (sepBy ((,) <$> numP <*> (char '-' *> sepBy numP (char ','))) newline)

distances :: Graph Int -> Int -> Map Int Int
distances g c = Map.map (subtract 1 . length) ps
  where Result _ ps _ = bfs (pure . flip Graph.neighbours g) exhaustive c

solve :: Graph Int -> IO ()
solve g = print
  [frame c1 c2 2026 + t | c1 <- corners, c2 <- corners, dist c1 c2 == n
                        , let (t : ts) = [p - frame c1 c2 i | (i, p) <- anchors]
                        , all (== t) ts
                        ]
  where
    g' = Graph.union g (Graph.transpose g)
    n = round (sqrt (fromIntegral (numVertices g') :: Double)) - 1

    anchors = [(1, (47, 30)), (2, (29, 59)), (3, (56, 35))]
    corners = [v | (v, ns) <- Map.toList g', Set.size ns == 2]
    dists = Map.fromList [(c, distances g' c) | c <- corners]
    dist c v = dists Map.! c Map.! v
    frame c1 c2 v = let a = dist c1 v
                        u = (a - dist c2 v + n) `div` 2
                     in (u, a - u)


main :: IO ()
main = app graphP solve  -- 33,54


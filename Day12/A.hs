module Day12.A where

import           Data.Map.Strict              (Map)
import qualified Data.Map.Strict              as Map
import           Text.ParserCombinators.ReadP


type Room = (Char, [String], [String])

data Side = U | D | L | R
  deriving (Eq, Ord, Show)

type Port = (Side, Int)

type Comp = Map Port [(Port, Int)]

lineP :: ReadP String
lineP = munch1 (/= '\n')

roomP :: ReadP Room
roomP = do
  _ <- string "Room \""
  c <- get
  _ <- string "\":\n\n"
  g <- sepBy1 lineP newline
  _ <- string "\n\n"
  m <- sepBy1 lineP newline
  pure (c, g, m)

inputP :: ReadP [Room]
inputP = sepBy1 roomP (munch1 (== '\n'))

expand :: Int -> Map Char Comp -> [String] -> Comp
expand size sub g = Map.filter (not . null) $ Map.fromList
  [ (outer, [ (outer', d) | (n', outer') <- ports, n' /= n, Just d <- [Map.lookup n' ds] ])
  | (n, outer) <- ports
  , let Result _ _ ds = dijkstra (pure . next) exhaustive n
  ]
  where
    rooms = Map.fromList [ ((i, j), sub Map.! c) | (i, row) <- zip [0 ..] g, (j, c) <- zip [0 ..] row ]
    room ij = Map.findWithDefault Map.empty ij rooms

    across (i, j, (s, o)) = case s of
      U -> (i - 1, j, (D, o))
      D -> (i + 1, j, (U, o))
      L -> (i, j - 1, (R, o))
      R -> (i, j + 1, (L, o))

    next n@(i, j, p) =
      [ ((i, j, q), w) | (q, w) <- room (i, j) Map.! p ] ++
      [ (n', 1) | let n'@(i', j', p') = across n, Map.member p' (room (i', j')) ]

    ports =
      [ (n, (s, along * size + o))
      | ((i, j), r) <- Map.toList rooms
      , p@(s, o) <- Map.keys r
      , let n = (i, j, p)
            (i', j', _) = across n
      , not (Map.member (i', j') rooms)
      , let along = if s `elem` [U, D] then j else i
      ]

cells :: Map Char Comp
cells = Map.fromList [('.', open), ('#', Map.empty)]
  where
    sides = [U, D, L, R]
    open = Map.fromList [ ((s, 0), [ ((t, 0), 0) | t <- sides, t /= s ]) | s <- sides ]

solve :: [Room] -> IO ()
solve rooms = print $ minimum
  [ d | ((L, _), ns) <- Map.toList (final Map.! 'T'), ((R, _), d) <- ns ]
  where
    (_, g0, m0) = head rooms
    mundane = Map.fromList [ (c, expand 1 cells m) | (c, _, m) <- rooms ]
    grids = Map.fromList [ (c, g) | (c, g, _) <- rooms ]
    step (size, comps) = (size * length g0, Map.map (expand size comps) grids)
    final = snd (iterate step (length m0, mundane) !! (8 + 1))


main :: IO ()
main = app inputP solve  -- 902990780103374


module Day09.B where

import           Control.Monad                (foldM, guard)
import           Data.Map                     (Map)
import qualified Data.Map                     as Map
import           Data.Maybe                   (isJust)
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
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

type Grid = Map (Int, Int) String

data State = State
  { grid    :: Grid
  , used    :: Set ((Int, Int), (Int, Int))
  , partner :: Map (Int, Int) (Int, Int)
  , total   :: Int
  }

neighbours :: (Int, Int) -> [(Int, Int)]
neighbours p = [p + step d | d <- [N, E, S, W]]

propagate :: Set (Int, Int) -> State -> Maybe State
propagate todo st = case Set.minView todo of
  Nothing -> Just st
  Just (p, todo')
    | Map.notMember p (grid st) -> propagate todo' st
    | null d'   -> Nothing
    | otherwise -> do
        let sure = [ d | d <- [N, E, S, W], all ((d `elem`) . conns) d' ]
        st' <- foldM (link p) st { grid = Map.insert p d' (grid st) } sure
        propagate (if d' == d then todo' else foldr Set.insert todo' (neighbours p)) st'
    where
      d  = grid st Map.! p
      d' = filter (consistent p) d
  where
    consistent p s = all (edgeOk p s) [N, E, S, W]
    edgeOk p s d =
      case Map.lookup (p + step d) (grid st) of
        Nothing -> not uses
        Just ns -> any (\t -> (opp d `elem` conns t) == uses) ns
      where uses = d `elem` conns s

link :: (Int, Int) -> State -> Dir -> Maybe State
link p st d
  | Set.member e (used st) = Just st
  | a == q                 = st' <$ guard (Set.size (used st') == total st)
  | otherwise              = Just st' { partner = ps }
  where
    q   = p + step d
    e   = (min p q, max p q)
    st' = st { used = Set.insert e (used st) }
    a   = Map.findWithDefault p p (partner st)
    b   = Map.findWithDefault q q (partner st)
    ps  = Map.insert a b . Map.insert b a
            . interior p a . interior q b $ partner st
    interior x y | x /= y    = Map.delete x
                 | otherwise = id

probe :: State -> Maybe State
probe st = do
  (st', changed) <- foldM go (st, False) [p | (p, d) <- Map.toList (grid st), length d > 1]
  if changed then probe st' else Just st'
  where
    go (s, changed) p
      | null ok   = Nothing
      | ok == d   = Just (s, changed)
      | otherwise = (, True) <$> propagate (Set.singleton p) (fix ok)
      where
        d     = grid s Map.! p
        ok    = filter (isJust . propagate (Set.singleton p) . fix . pure) d
        fix o = s { grid = Map.insert p o (grid s) }

solve :: [String] -> IO ()
solve rows = print (sum [cost s * (1 + r + 1000 * c) | ((r, c), [s]) <- Map.toList sol])
  where
    g = Map.fromList [ ((r, c), dom x)
                     | (r, row) <- zip [0 ..] rows
                     , (c, x) <- zip [0 ..] row
                     ]
    dom '.' = "|-F7LJ"
    dom x   = [x]
    st = State g Set.empty Map.empty (Map.size (Map.filter (/= "#") g))
    Just sol = grid <$> (propagate (Map.keysSet g) st >>= probe)


main :: IO ()
main = app inputP solve  -- 8785514260

-- This module is heavily inspired by
-- https://github.com/devonhollowood/search-algorithms
--
-- In this implementation, depth is carried as part of the search state and
-- the set of visited states is exposed at the end.
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors      #-}
{-# LANGUAGE NoImplicitPrelude     #-}
{-# LANGUAGE OverloadedRecordDot   #-}
{-# LANGUAGE PackageImports        #-}
{-# LANGUAGE TypeFamilies          #-}
module Utils.Search
  ( searchM
  , dfsM
  , bfsM
  , astarM
  , dijkstraM
  , dfs
  , bfs
  , astar
  , dijkstra
  , pruning
  , exhaustive

  , path
  , depth
  , visited
  , Result(..)
  ) where

import           GHC.IsList            (IsList)
import qualified GHC.IsList            as L
import           GHC.Records           (HasField (..))

import           Control.Monad         (filterM)
import           Control.Monad.Reader
import           Data.Functor.Identity
import           Data.List             (foldl')
import           Data.Map.Strict       (Map)
import qualified Data.Map.Strict       as Map
import           Data.Sequence         (Seq, ViewL (..), (|>))
import qualified Data.Sequence         as Seq
import           Data.Set              (Set)
import qualified Data.Set              as Set
import           "base" Prelude
import           Utils.IfThenElse

class Applicative f => Test f r where
  test :: r -> f Bool

instance Applicative f => Test f Bool where
  test = pure

instance (Applicative f, f ~ g) => Test f (g Bool) where
  test = id

class Frontier f where
  type Item f
  empty :: f
  pop  :: f -> Maybe (Item f, f)
  push :: f -> Item f -> f

newtype Queue a = Queue (Seq a)
newtype Stack a = Stack [a]
newtype LIFOHeap k a = LIFOHeap (Map k [a])

instance Frontier (Queue a) where
  type Item (Queue a) = a
  empty = Queue Seq.empty
  pop (Queue q) = case Seq.viewl q of
    EmptyL  -> Nothing
    x :< q' -> Just (x, Queue q')
  push (Queue q) x = Queue (q |> x)

instance Frontier (Stack a) where
  type Item (Stack a) = a
  empty = Stack []
  pop (Stack [])     = Nothing
  pop (Stack (x:xs)) = Just (x, Stack xs)
  push (Stack xs) x = Stack (x : xs)

instance Ord k => Frontier (LIFOHeap k a) where
  type Item (LIFOHeap k a) = (k, a)
  empty = LIFOHeap Map.empty
  pop (LIFOHeap h) = case Map.lookupMin h of
    Nothing          -> Nothing
    Just (k, [x])    -> Just ((k, x), LIFOHeap (Map.deleteMin h))
    Just (k, x : _)  -> Just ((k, x), LIFOHeap (Map.updateMin (Just . drop 1) h))
    Just (_, [])     -> pop (LIFOHeap (Map.deleteMin h))
  push (LIFOHeap h) (k, x) = LIFOHeap (Map.insertWith (++) k [x] h)

data State f s = State
  { current  :: s
  , depth    :: Int
  , frontier :: f
  , paths    :: Map s [s]
  , depths   :: Map s Int
  , closed   :: Set s
  }

data Result s =
  Result { goal   :: Maybe s
         , paths  :: Map s [s]
         , depths :: Map s Int
         }
  deriving Show

type SearchT f s = ReaderT (State f s)

type Search f s = SearchT f s Identity

depth :: MonadReader (State f s) m => m Int
depth = asks (.depth)

path :: (Ord s, MonadReader (State f s) m) => m [s]
path = asks (\st -> reverse (st.paths Map.! st.current))

visited :: HasField "paths" r (Map s v) => r -> Set s
visited r = Map.keysSet r.paths

searchM
  :: forall f s m l. (Frontier f, Item f ~ s, Ord s, Monad m, IsList l, L.Item l ~ s)
  => (s -> SearchT f s m l)
  -> (s -> SearchT f s m Bool)
  -> s
  -> m (Result s)
searchM nextM = generalizedSearchM empty (const id) id (\_ _ -> False) (unitCost nextM)

-- Lift a successor function to one where every step costs 1.
unitCost :: (Functor f, IsList l) => (s -> f l) -> s -> f [(L.Item l, Int)]
unitCost nextM = fmap (map (, 1) . L.toList) . nextM

generalizedSearchM
  :: forall f s m l. (Frontier f, Ord s, Monad m, IsList l, L.Item l ~ (s, Int))
  => f
  -> (Int -> s -> Item f)
  -> (Item f -> s)
  -> (Int -> Int -> Bool)
  -> (s -> SearchT f s m l)
  -> (s -> SearchT f s m Bool)
  -> s
  -> m (Result s)
generalizedSearchM initial wrap unwrap better nextM foundM start =
  loop (State start 0 (push initial (wrap 0 start))
              (Map.singleton start [start]) (Map.singleton start 0) Set.empty)
  where
    loop st = case pop st.frontier of
      Nothing        -> pure (Result Nothing st.paths st.depths)
      Just (x, rest)
        | s `Set.member` st.closed -> loop st { frontier = rest }
        | otherwise -> do
            let st' = st { current  = s
                         , depth    = st.depths Map.! s
                         , frontier = rest
                         , closed   = Set.insert s st.closed }
            done <- runReaderT (foundM s) st'
            if done
              then pure (Result (Just s) st'.paths st'.depths)
              else do
                ns <- runReaderT (nextM s) st'
                loop (foldl' (discover wrap better s) st' (L.toList ns))
        where s = unwrap x

discover :: (Frontier f, Ord s)
         => (Int -> s -> Item f) -> (Int -> Int -> Bool) -> s -> State f s -> (s, Int) -> State f s
discover wrap better parent st (n, cost)
  | n `Set.member` st.closed = st
  | Just d' <- Map.lookup n st.depths, not (better d' d) = st
  | otherwise = st { frontier = push st.frontier (wrap d n)
                   , paths    = Map.insert n (n : st.paths Map.! parent) st.paths
                   , depths   = Map.insert n d st.depths
                   }
  where
    d = st.depth + cost

bfsM :: (Ord s, Monad m, IsList l, L.Item l ~ s)
     => (s -> SearchT (Queue s) s m l)
     -> (s -> SearchT (Queue s) s m Bool)
     -> s -> m (Result s)
bfsM = searchM @(Queue _)

dfsM :: (Ord s, Monad m, IsList l, L.Item l ~ s)
     => (s -> SearchT (Stack s) s m l)
     -> (s -> SearchT (Stack s) s m Bool)
     -> s -> m (Result s)
dfsM = searchM @(Stack _)

astarM :: (Ord s, Monad m, IsList l, L.Item l ~ s)
       => (s -> Int)
       -> (s -> SearchT (LIFOHeap Int s) s m l)
       -> (s -> SearchT (LIFOHeap Int s) s m Bool)
       -> s -> m (Result s)
astarM h nextM = generalizedSearchM empty (\d s -> (d + h s, s)) snd (\old new -> new < old) (unitCost nextM)

dijkstraM :: (Ord s, Monad m, IsList l, L.Item l ~ (s, Int))
          => (s -> SearchT (LIFOHeap Int s) s m l)
          -> (s -> SearchT (LIFOHeap Int s) s m Bool)
          -> s -> m (Result s)
dijkstraM = generalizedSearchM empty (,) snd (\old new -> new < old)

bfs :: (Ord s, IsList l, L.Item l ~ s)
    => (s -> Search (Queue s) s l) -> (s -> Search (Queue s) s Bool) -> s -> Result s
bfs next found = runIdentity . bfsM next found

dfs :: (Ord s, IsList l, L.Item l ~ s)
    => (s -> Search (Stack s) s l) -> (s -> Search (Stack s) s Bool) -> s -> Result s
dfs next found = runIdentity . dfsM next found

astar :: (Ord s, IsList l, L.Item l ~ s)
      => (s -> Int)
      -> (s -> Search (LIFOHeap Int s) s l) -> (s -> Search (LIFOHeap Int s) s Bool) -> s -> Result s
astar h next found = runIdentity . astarM h next found

dijkstra :: (Ord s, IsList l, L.Item l ~ (s, Int))
         => (s -> Search (LIFOHeap Int s) s l) -> (s -> Search (LIFOHeap Int s) s Bool) -> s -> Result s
dijkstra next found = runIdentity . dijkstraM next found

pruning :: Test m r => (s -> [s]) -> (s -> r) -> s -> m [s]
pruning next p s = filterM (fmap not . test . p) (next s)

exhaustive :: Applicative m => s -> m Bool
exhaustive _ = pure False

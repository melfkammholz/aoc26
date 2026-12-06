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
  , dfs
  , bfs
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
  push (Stack xs) x  = Stack (x : xs)

data State f s = State
  { current  :: s
  , depth    :: Int
  , frontier :: f
  , paths    :: Map s [s]
  }

data Result s =
  Result { goal  :: Maybe s
         , paths :: Map s [s]
         }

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
searchM nextM foundM start =
  loop (State start 0 (push empty start) (Map.singleton start [start]))
  where
    loop st = case pop st.frontier of
      Nothing        -> pure (Result Nothing st.paths)
      Just (s, rest) -> do
        let st' = st { current  = s
                     , depth    = length (st.paths Map.! s) - 1
                     , frontier = rest }
        done <- runReaderT (foundM s) st'
        if done
          then pure (Result (Just s) st'.paths)
          else do
            ns <- runReaderT (nextM s) st'
            loop (foldl' (discover s) st' (L.toList ns))

discover :: (Frontier f, Item f ~ s, Ord s) => s -> State f s -> s -> State f s
discover parent (State c d f p) n
  | n `Map.member` p = State c d f p
  | otherwise        = State c d (push f n) (Map.insert n (n : p Map.! parent) p)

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

bfs :: (Ord s, IsList l, L.Item l ~ s)
    => (s -> Search (Queue s) s l) -> (s -> Search (Queue s) s Bool) -> s -> Result s
bfs next found = runIdentity . bfsM next found

dfs :: (Ord s, IsList l, L.Item l ~ s)
    => (s -> Search (Stack s) s l) -> (s -> Search (Stack s) s Bool) -> s -> Result s
dfs next found = runIdentity . dfsM next found

pruning :: Test m r => (s -> [s]) -> (s -> r) -> s -> m [s]
pruning next p s = filterM (fmap not . test . p) (next s)

exhaustive :: Applicative m => s -> m Bool
exhaustive _ = pure False

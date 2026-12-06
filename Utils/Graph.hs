{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PackageImports    #-}
module Utils.Graph
  ( Graph
  , fromAdjList
  , neighbours
  , numVertices
  , vertices
  , transpose
  , union
  ) where

import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Set        (Set)
import qualified Data.Set        as Set
import           "base" Prelude

-- | Directed graph as adjacency sets.
type Graph a = Map a (Set a)

fromAdjList :: Ord a => [(a, [a])] -> Graph a
fromAdjList = Map.fromListWith Set.union . map (fmap Set.fromList)

-- | Successors of a vertex; empty if the vertex has no outgoing edges.
neighbours :: Ord a => a -> Graph a -> Set a
neighbours = Map.findWithDefault Set.empty

-- | All vertices, including those that only appear as edge targets.
vertices :: Ord a => Graph a -> Set a
vertices g = Map.keysSet g `Set.union` Set.unions (Map.elems g)

numVertices :: Graph a -> Int
numVertices = Map.size

-- | Reverse every edge. Every vertex of the input is a key of the result.
transpose :: Ord a => Graph a -> Graph a
transpose g =
  Map.unionWith Set.union
    (Map.fromSet (const Set.empty) (vertices g))
    (Map.fromListWith Set.union
       [ (w, Set.singleton v) | (v, ws) <- Map.toList g, w <- Set.toList ws ])

-- | Union of vertex and edge sets.
union :: Ord a => Graph a -> Graph a -> Graph a
union = Map.unionWith Set.union

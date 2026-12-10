{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PackageImports    #-}
module Prelude
  ( module Prelude
  , module Utils.IfThenElse
  , module Utils.Parser
  , module Utils.Search
  , app
  , empty
  , (<|>)
  , group
  , sort
  , sortOn
  , takeEnd
  , mapMaybe
  , digitP
  , dirs4
  ) where

import           Control.Applicative (empty, (<|>))
import           Control.Arrow       ((&&&))
import           Data.List           (group, sort, sortOn)
import           Data.List.Extra     (takeEnd)
import           Data.Maybe          (mapMaybe)
import           "base" Prelude

import           Utils.IfThenElse
import           Utils.Parser
import           Utils.Runner        (app)
import           Utils.Search


histogram :: Ord a => [a] -> [(a, Int)]
histogram = sortOn snd . map (head &&& length). group . sort

update :: Eq a => a -> b -> [(a, b)] -> [(a, b)]
update k v = map (\(m, w) -> if k == m then (m, v) else (m, w))

foldRadix :: Integral a => a -> (a -> r -> r) -> r -> a -> r
foldRadix b f e 0 = e
foldRadix b f e n = let (q, r) = n `quotRem` b in f r (foldRadix b f e q)

lcp :: Eq a => [a] -> [a] -> Int
lcp []       _                    = 0
lcp _        []                   = 0
lcp (x : xs) (y : ys) | x == y    = 1 + lcp xs ys
                      | otherwise = 0

instance (Num a, Num b) => Num (a, b) where
  (a, b) + (c, d) = (a + c, b + d)
  (a, b) - (c, d) = (a - c, b - d)
  (a, b) * (c, d) = (a * c, b * d)
  abs (a, b) = (abs a, abs b)
  signum (a, b) = (signum a, signum b)
  fromInteger n = (fromInteger n, fromInteger n)

instance (Fractional a, Fractional b) => Fractional (a, b) where
  (a, b) / (c, d) = (a / c, b / d)
  fromRational r = (fromRational r, fromRational r)

dirs4 :: [(Int, Int)]
dirs4 = [(1, 0), (0, 1), (-1, 0), (0, -1)]


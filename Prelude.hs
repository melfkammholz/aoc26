{-# LANGUAGE PackageImports #-}
module Prelude
  ( module Prelude
  , module Utils.IfThenElse
  , module Utils.Search
  , (<|>)
  , Down(..)
  , group
  , sort
  , sortOn
  , takeEnd
  , mapMaybe
  , digitP
  ) where

import "base" Prelude
import Control.Arrow ((&&&))
import Control.Applicative ((<|>))
import Data.Char (isDigit)
import Data.List (group, sort, sortOn)
import Data.List.Extra (takeEnd)
import Data.Maybe (mapMaybe, maybe)
import Data.Ord (Down(..))
import System.CPUTime
import Text.ParserCombinators.ReadP (char, eof, many1, ReadP, readP_to_S, satisfy, skipSpaces)
import Text.Printf
import Utils.IfThenElse
import Utils.Search


app :: ReadP a -> (a -> IO ()) -> IO ()
app p f = do
  !inp <- parse p <$> getContents
  maybe (print "error while parsing") (time . f) inp

time :: IO a -> IO a
time act = do
  t1 <- getCPUTime
  !x <- act
  t2 <- getCPUTime
  printf "%s\n" (niceTime (fromInteger (t2 - t1) :: Double))
  return x

niceTime :: Double -> String
niceTime = go ["ps", "ns", "μs", "ms", "s"]
  where
    go (u:us) x | x > 1000  = go us (x / 1000)
                | otherwise = show x ++ u


parse :: ReadP a -> String -> Maybe a
parse p s =
  case [x | (x, "") <- readP_to_S (p <* skipSpaces <* eof) s] of
    [x] -> Just x
    _   -> Nothing

newline :: ReadP Char
newline = char '\n'

digitP :: ReadP Int
digitP = read <$> many1 (satisfy isDigit)


histogram :: Ord a => [a] -> [(a, Int)]
histogram = sortOn snd . map (head &&& length). group . sort

update :: Eq a => a -> b -> [(a, b)] -> [(a, b)]
update k v = map (\(m, w) -> if k == m then (m, v) else (m, w))

foldRadix :: Integral a => a -> (a -> r -> r) -> r -> a -> r
foldRadix b f e 0 = e
foldRadix b f e n = let (q, r) = n `quotRem` b in f r (foldRadix b f e q)

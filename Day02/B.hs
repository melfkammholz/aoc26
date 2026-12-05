{-# LANGUAGE ViewPatterns #-}
module Day02.B where

import           Data.Char                    (isLetter)
import           Text.ParserCombinators.ReadP


data Color = Red | Violet | Blue | Green | Yellow | Orange
  deriving (Enum, Eq, Ord)

progP :: ReadP [Color]
progP = mapMaybe (`lookup` zip "rvbgyo" [Red ..]) <$> munch isLetter

travel :: [Color] -> [Color] -> Int
travel _        []       = 0
travel (_ : ws) (x : xs) = d + 1 + travel ws' xs
  where (length -> d, ws') = span (/= x) ws

solve :: [Color] -> IO ()
solve = print . travel (Red : cycle [Orange, Yellow ..]) . sort


main :: IO ()
main = app progP solve  -- 6247


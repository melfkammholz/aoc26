{-# LANGUAGE ViewPatterns #-}
module Day02.A where

import           Data.Char                    (isLetter)
import           Text.ParserCombinators.ReadP


travel :: String -> String -> Int
travel _        []       = 0
travel (_ : ws) (x : xs) = d + 1 + travel ws' xs
  where (length -> d, ws') = span (/= x) ws

solve :: String -> IO ()
solve = print . travel (cycle "roygbv")


main :: IO ()
main = app (munch isLetter) solve  -- 3756


module Day04.B where

import           Data.Char                    (isLetter)
import           Data.List                    (find, inits, singleton)
import           Text.ParserCombinators.ReadP


solve :: [String] -> IO ()
solve = print . sum . mapMaybe barcodes . singleton . concat
  where
    barcodes code = length <$> find (try code) (tail (inits code))

    try code p = go code (cycle (zip [0..] p))
      where
        go []         ys                       = True
        go (x   : xs) ((_, y) : ys)   | x == y = go xs ys
        go ('?' : xs) (_ : ys)                 = go xs ys
        go (x   : xs) ((k, '?') : ys)          = go xs (update k x ys)
        go _          ys                       = False


main :: IO ()
main = app (sepBy (munch1 (/= '\n')) newline) solve  -- 1932

module Day08.B where

import           Text.ParserCombinators.ReadP


inputP :: ReadP (String, Int, Int)
inputP = (,,) <$> (string "Seed: " *> munch1 (/= '\n') <* newline)
              <*> (string "Password start: " *> numP <* newline)
              <*> (string "Password length: " *> numP)

solve :: (String, Int, Int) -> IO ()
solve (t, s, l) = putStrLn (map at [s + 100000000000000 - 1 .. s + 100000000000000 + l - 2])
  where
    n = length t

    at i | i < n     = t !! i
         | otherwise = let o = i - n
                           k = block o
                           j = o - gauss (k - 1)
                        in at (2 * k - 2 - j)

    gauss k = k * (k + 1) `div` 2

    block o = fix (floor (sqrt (2 * fromIntegral o :: Double)) + 1)
      where
        fix k | gauss (k - 1) > o = fix (k - 1)
              | gauss k <= o      = fix (k + 1)
              | otherwise         = k


main :: IO ()
main = app inputP solve  -- vmmjdpsjqvpkmjds


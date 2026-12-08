module Day08.A where

import           Text.ParserCombinators.ReadP


inputP :: ReadP (String, Int, Int)
inputP = (,,) <$> (string "Seed: " *> munch1 (/= '\n') <* newline)
              <*> (string "Password start: " *> numP <* newline)
              <*> (string "Password length: " *> numP)

solve :: (String, Int, Int) -> IO ()
solve (t, s, l) = putStrLn (take l (drop (s - 1) z))
  where
    z = t ++ apply z 1
    apply b k = reverse (take k b) ++ apply (drop 1 b) (k + 1)


main :: IO ()
main = app inputP solve  -- kpsjpdjmkpdqvmkp


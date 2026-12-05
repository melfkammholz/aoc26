module Day01.B where

import           Data.List.Extra              (productOn')
import           Text.ParserCombinators.ReadP


idsP :: ReadP [Int]
idsP = sepBy digitP newline

solve :: [Int] -> IO ()
solve ids = print (productOn' fst (take 3 (histogram ids)))


main :: IO ()
main = app idsP solve  -- 104035328


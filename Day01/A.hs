module Day01.A where

import           Data.List.Extra              (productOn')
import           Text.ParserCombinators.ReadP


idsP :: ReadP [Int]
idsP = sepBy digitP newline

solve :: [Int] -> IO ()
solve ids = print (productOn' fst (takeEnd 3 (histogram ids)))


main :: IO ()
main = app idsP solve  -- 485695285


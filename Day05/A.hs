module Day05.A where

import Data.Set (Set)
import Text.ParserCombinators.ReadP


data Button = App Int | Mult Int | Div Int | Subst Int Int | Oct | Bksp
  deriving Show

buttonP :: ReadP Button
buttonP = between (char '[') (char ']') $
  choice [ App <$> digitP
         , Mult <$> (char '*' *> digitP)
         , Div <$> (char '/' *> digitP)
         , Subst <$> digitP <*> (string "->" *> digitP)
         , string "oct" *> pure Oct
         , string "bksp" *> pure Bksp
         ]

buttonsP :: ReadP [Button]
buttonsP = sepBy buttonP (char ' ')

apply :: Int -> Button -> Int
apply x (App y)     = x * 10 + y
apply x (Mult y)    = x * y
apply x (Div y)     = x `div` y
apply 0 (Subst 0 z) = z
apply x (Subst y z) = go x
  where go 0 = 0
        go x = let (q, r) = quotRem x 10 in go q * 10 + if r == y then z else r
apply x Oct         = go x
  where go 0 = 0
        go y = let (q, r) = quotRem y 8 in go q * 10 + r
apply x Bksp        = x `div` 10

solve :: [Button] -> IO ()
solve bs = print (sum reachable)
  where reachable = visited (bfs ((\s -> apply s <$> bs) `pruning` (\_ -> (>= 3) <$> depth)) exhaustive 0)


main :: IO ()
main = app buttonsP solve  -- 18798


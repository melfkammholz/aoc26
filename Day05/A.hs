module Day05.A where

import           Text.ParserCombinators.ReadP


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
apply x (App y)     = 10 * x + y
apply x (Mult y)    = x * y
apply x (Div y)     = x `div` y
apply 0 (Subst 0 z) = z
apply x (Subst y z) = foldRadix 10 (\d s -> 10 * s + if d == y then z else d) 0 x
apply x Oct         = foldRadix 8 (\d s -> 10 * s + d) 0 x
apply x Bksp        = x `div` 10

solve :: [Button] -> IO ()
solve bs = print (sum reachable)
  where reachable = visited (bfs ((\s -> apply s <$> bs) `pruning` (\_ -> (>= 3) <$> depth)) exhaustive 0)


main :: IO ()
main = app buttonsP solve  -- 18798


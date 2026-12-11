module Day11.A where

import           Text.ParserCombinators.ReadP


data Expr a where
  Accum :: Expr Int
  (:+:) :: Expr Int -> Expr Int -> Expr Int
  (:-:) :: Expr Int -> Expr Int -> Expr Int
  (:<:) :: Expr Int -> Expr Int -> Expr Bool
  (:>:) :: Expr Int -> Expr Int -> Expr Bool
  Cond :: Expr Int -> Expr Bool -> Expr Int
  Number :: Int -> Expr Int
  Assign :: Expr a -> Expr a

instance Show (Expr a) where
  show Accum        = "acc"
  show (l :+: r)    = show l ++ " + " ++ show r
  show (l :-: r)    = show l ++ " - " ++ show r
  show (l :<: r)    = show l ++ " < " ++ show r
  show (l :>: r)    = show l ++ " > " ++ show r
  show (Cond e1 e2) = show e1 ++ " if " ++ show e2
  show (Number x)   = show x
  show (Assign e)   = "acc = " ++ show e

atomP :: ReadP (Expr Int)
atomP = (string "acc" *> pure Accum) +++ (Number <$> numP)

arithP :: ReadP (Expr Int)
arithP = do
  l <- atomP
  option l $ choice
    [ (l :+:) <$> (string " + " *> atomP)
    , (l :-:) <$> (string " - " *> atomP)
    ]

condP :: ReadP (Expr Bool)
condP = do
  l <- arithP
  choice
    [ (l :<:) <$> (string " < " *> arithP)
    , (l :>:) <$> (string " > " *> arithP)
    ]

stmtP :: ReadP (Expr Int)
stmtP = do
  _ <- string "acc = "
  e <- arithP
  Assign <$> option e (Cond e <$> (string " if " *> condP))

programP :: ReadP [Expr Int]
programP = sepBy1 stmtP newline

eval :: Expr a -> Int -> a
eval Accum        acc = acc
eval (l :+: r)    acc = eval l acc + eval r acc
eval (l :-: r)    acc = eval l acc - eval r acc
eval (l :<: r)    acc = eval l acc < eval r acc
eval (l :>: r)    acc = eval l acc > eval r acc
eval (Cond e1 e2) acc = if eval e2 acc then eval e1 acc else acc
eval (Number x)   acc = x
eval (Assign e)   acc = eval e acc

solve :: [Expr Int] -> IO ()
solve = print . foldl (flip eval) 2026

main :: IO ()
main = app programP solve  -- 2202994580

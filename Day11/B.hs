module Day11.B where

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

type Range = (Int, Int)

linear :: Expr Int -> Range
linear Accum     = (1, 0)
linear (Number x) = (0, x)
linear (l :+: r) = linear l + linear r
linear (l :-: r) = linear l - linear r

invLinear :: Range -> Range -> Range
invLinear (1, b)  (lo, hi) = (lo - b, hi - b)
invLinear (-1, b) (lo, hi) = (b - hi, b - lo)

lessThanZero :: (Int, Int) -> (Range, Range)
lessThanZero (1, m)  = ((minBound, -m - 1), (-m, maxBound))
lessThanZero (-1, m) = ((m + 1, maxBound), (minBound, m))

split :: Expr Bool -> (Range, Range)
split (l :<: r) = lessThanZero (linear l - linear r)
split (l :>: r) = lessThanZero (linear r - linear l)

intersect :: Range -> Range -> [Range]
intersect (a, b) (c, d) = [(max a c, min b d) | max a c <= min b d]

merge :: [Range] -> [Range]
merge = go . sort
  where
    go ((a, b) : (c, d) : rs)
      | c <= b + 1 = go ((a, max b d) : rs)
      | otherwise  = (a, b) : go ((c, d) : rs)
    go rs = rs

derive :: Expr Int -> Range -> [Range]
derive (Assign e) = derive e
derive (Cond e c) = let inv       = invLinear (linear e)
                        (yes, no) = split c
                    in \r -> intersect (inv r) yes ++ intersect r no
derive e          = pure . invLinear (linear e)

solve :: [Expr Int] -> IO ()
solve prog = do
  let starts = foldr (\s rs -> merge (rs >>= derive s)) [(2026, 2026)] prog
  print (sum [hi - lo + 1 | (lo, hi) <- starts])


main :: IO ()
main = app programP solve  -- 192020677947256

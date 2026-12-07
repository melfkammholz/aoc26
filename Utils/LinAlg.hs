module Utils.LinAlg
  ( Expr
  , Equation
  , System
  , var
  , lit
  , (.=)
  , empty
  , insert
  , fromList
  , value
  ) where

import           Prelude       hiding (empty)
import           Control.Monad (foldM)
import           Data.Map      (Map)
import qualified Data.Map      as Map


data Expr k a = Expr (Map k a) a
  deriving Show

var :: Num a => k -> Expr k a
var x = Expr (Map.singleton x 1) 0

lit :: a -> Expr k a
lit = Expr Map.empty

scale :: (Eq a, Num a) => a -> Expr k a -> Expr k a
scale s (Expr c b) = Expr (Map.filter (/= 0) (Map.map (s *) c)) (s * b)

constant :: String -> Expr k a -> a
constant _  (Expr c b) | Map.null c = b
constant op _                       = error ("Utils.LinAlg: " ++ op ++ " of a non-constant")

instance (Ord k, Eq a, Num a) => Num (Expr k a) where
  Expr c1 b1 + Expr c2 b2 = Expr (Map.filter (/= 0) (Map.unionWith (+) c1 c2)) (b1 + b2)
  negate = scale (-1)
  e1@(Expr c1 _) * e2
    | Map.null c1 = scale (constant "*" e1) e2
    | otherwise   = scale (constant "*" e2) e1
  abs = lit . abs . constant "abs"
  signum = lit . signum . constant "signum"
  fromInteger = lit . fromInteger

instance (Ord k, Eq a, Fractional a) => Fractional (Expr k a) where
  e / d = scale (recip (constant "/" d)) e
  fromRational = lit . fromRational


type Equation k a = (Map k a, a)

infix 4 .=
(.=) :: (Ord k, Eq a, Num a) => Expr k a -> Expr k a -> Equation k a
l .= r = let Expr c b = l - r in (c, negate b)


newtype System k a = System (Map k (Equation k a))
  deriving Show

empty :: System k a
empty = System Map.empty

sub :: (Ord k, Eq a, Num a) => a -> Equation k a -> Equation k a -> Equation k a
sub c (pc, pb) (rc, rb) =
  ( Map.filter (/= 0) (Map.unionWith (+) rc (Map.map (negate . (c *)) pc))
  , rb - c * pb
  )

insert :: (Ord k, Eq a, Fractional a) => Equation k a -> System k a -> Maybe (System k a)
insert row (System piv) =
  case Map.lookupMin rc of
    Nothing | rb == 0   -> Just (System piv)
            | otherwise -> Nothing
    Just (k, a) ->
      let p = (Map.map (/ a) rc, rb / a)
          clear q = maybe q (\c -> sub c p q) (Map.lookup k (fst q))
       in Just (System (Map.insert k p (Map.map clear piv)))
  where
    (rc, rb) = foldl eliminate row (Map.keys (fst row))
    eliminate acc@(c, _) k = case (Map.lookup k piv, Map.lookup k c) of
      (Just p, Just a) -> sub a p acc
      _                -> acc

fromList :: (Ord k, Eq a, Fractional a) => [Equation k a] -> Maybe (System k a)
fromList = foldM (flip insert) empty

value :: (Ord k, Eq a) => k -> System k a -> Maybe a
value x (System piv) =
  case Map.lookup x piv of
    Just (c, b) | Map.keys c == [x] -> Just b
    _                               -> Nothing

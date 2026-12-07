module Day07.B where

import           Control.Monad                (guard)
import           Data.Char                    (isUpper)
import           Data.Ratio                   (denominator, numerator)
import           Text.ParserCombinators.ReadP
import           Utils.LinAlg                 (Equation, Expr, lit, var, (.=))
import qualified Utils.LinAlg                 as LinAlg


data Instruction = Position String (Int, Int)
                 | Relative String (Int, Int) String
                 | Between String String String
  deriving Show

pointP :: ReadP (Int, Int)
pointP = (,) <$> numP <*> (char ',' *> numP)

instructionP :: ReadP Instruction
instructionP =
  choice [ Position <$> locP <*> (string " is at " *> pointP)
         , Relative <$> locP <*> (string " is " *> pointP) <*> (string " from " *> locP)
         , Between <$> locP <*> (string " is between " *> locP) <*> (string " and " *> locP)
         ]
  where locP = munch1 isUpper

equation :: Instruction -> Equation String (Rational, Rational)
equation (Position x p)   = var x .= point p
equation (Relative x d y) = var x .= var y + point d
equation (Between x y z)  = var x .= (var y + var z) / 2

point :: (Int, Int) -> Expr String (Rational, Rational)
point (u, v) = lit (fromIntegral u, fromIntegral v)

solve :: [Instruction] -> IO ()
solve instructions = print (LinAlg.value "X" <$> LinAlg.fromList (map equation instructions))


main :: IO ()
main = app (sepBy instructionP newline) solve  -- Just (Just (15654 % 1,19830 % 1))

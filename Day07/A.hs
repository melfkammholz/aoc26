module Day07.A where

import           Data.Char                    (isUpper)
import           Data.Map                     (Map)
import qualified Data.Map                     as Map
import           Text.ParserCombinators.ReadP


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

solve :: [Instruction] -> IO ()
solve instructions =
  let m = Map.fromList (flip map instructions $ \case
            Position x p -> (x, p)
            Relative x d y -> (x, m Map.! y + d)
            Between x y z -> let (u, v) = m Map.! y + m Map.! z
                              in (x, (u `div` 2, v `div` 2)))
   in print (m Map.! "SHOVEL")


main :: IO ()
main = app (sepBy instructionP newline) solve  -- (14478,11722)


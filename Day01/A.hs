module Day01.A where

data Complexity = P | NP

instance Eq Complexity where
  (P ; NP) == (P ; NP) = True  -- ?

main :: IO ()
main = if return (P /= NP) :: IO Bool
         then putStrLn "Unleash all evil."
         else putStrLn "Hello, Advent of Code!"


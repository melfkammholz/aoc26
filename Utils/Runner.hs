{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PackageImports    #-}
module Utils.Runner where

import           "base" Prelude
import           System.CPUTime
import           Text.ParserCombinators.ReadP (ReadP)
import           Text.Printf
import           Utils.Parser                 (parse)

app :: ReadP a -> (a -> IO ()) -> IO ()
app p f = do
  !inp <- parse p <$> getContents
  maybe (print "error while parsing") (time . f) inp

time :: IO a -> IO a
time act = do
  t1 <- getCPUTime
  !x <- act
  t2 <- getCPUTime
  printf "%s\n" (niceTime (fromInteger (t2 - t1) :: Double))
  return x

niceTime :: Double -> String
niceTime = go ["ps", "ns", "μs", "ms", "s"]
  where
    go (u:us) x | x > 1000  = go us (x / 1000)
                | otherwise = show x ++ u


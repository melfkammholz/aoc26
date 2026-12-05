{-# LANGUAGE NoImplicitPrelude, PackageImports #-}
module Utils.Parser where

import "base" Prelude
import Data.Char (isDigit)
import Text.ParserCombinators.ReadP

parse :: ReadP a -> String -> Maybe a
parse p s =
  case [x | (x, "") <- readP_to_S (p <* skipSpaces <* eof) s] of
    [x] -> Just x
    _   -> Nothing

newline :: ReadP Char
newline = char '\n'

digitP :: ReadP Int
digitP = read <$> many1 (satisfy isDigit)


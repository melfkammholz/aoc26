{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PackageImports    #-}
module Utils.Parser where

import           Control.Applicative ((<|>))
import           Data.Char                    (isDigit)
import           "base" Prelude
import           Text.ParserCombinators.ReadP

parse :: ReadP a -> String -> Maybe a
parse p s =
  case [x | (x, "") <- readP_to_S (p <* skipSpaces <* eof) s] of
    [x] -> Just x
    _   -> Nothing

newline :: ReadP Char
newline = char '\n'

-- TODO fix
digitP :: ReadP Int
digitP = read <$> many1 (satisfy isDigit)

numP :: ReadP Int
numP = (char '+' *> pure id <|> char '-' *> pure negate <|> pure id) <*> (read <$> many1 (satisfy isDigit))

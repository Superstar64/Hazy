module Text.Read
  ( Read (..),
    ReadS,
    reads,
    read,
    readParen,
    lex,
    module Text.ParserCombinators.ReadPrec,
    Lexeme (..),
    lexP,
    parens,
    readListDefault,
    readListPrecDefault,
    readEither,
    readMaybe,
  )
where

import Hazy.Prelude (placeholder)
import Prelude

readListDefault :: (Read a) => ReadS [a]
readListDefault = placeholder

readEither :: (Read a) => String -> Either String a
readEither = placeholder

readMaybe :: (Read a) => String -> Maybe a
readMaybe = placeholder

module Lexer.Rules where

import Lexer.Monad
import Lexer.Token

import qualified Data.Char as C
import Control.Applicative

satisfy :: (Char -> Bool) -> Lexer Char
satisfy p = do
  pc <- peek
  case pc of
    Nothing -> lexError lexEndOfInput
    Just c -> if p c then return c <* next
              else lexError lexUnexpectedChar

char :: Char -> Lexer Char
char = satisfy . (==)

skipWs :: Lexer ()
skipWs = many (satisfy C.isSpace) >> return ()

digit :: Lexer Char
digit = satisfy C.isDigit

alpha :: Lexer Char
alpha = satisfy C.isAlpha

ident :: Lexer Token
ident = do
  skipWs
  (l, s) <- loc $ (:) <$> alpha <*> (many (alpha <|> digit))
  pure $ Token (TKName s) l

-- op :: Lexer Token
-- op = do

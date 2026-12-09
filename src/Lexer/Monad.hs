{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE RankNTypes #-}

module Lexer.Monad where

import Common

import Control.Monad
import Control.Monad.State
import Lens.Micro.TH
import Lens.Micro.Mtl
import Control.Monad.Except
import Lens.Micro (Traversal')

data LexerState = LexerState
  { _lexSource   :: !String
  , _lexPosition :: !Position
  } deriving (Show)

makeLenses ''LexerState
  
data LexerError = LexerError
  { _errText     :: !String
  , _errPosition :: !Position
  }

makeLenses ''LexerError

lexEndOfInput :: Position -> LexerError
lexEndOfInput = LexerError "Unexpected end of input"

lexUnexpectedChar :: Position -> LexerError
lexUnexpectedChar = LexerError "Unexpected char"

instance Show LexerError where
  show (LexerError text position) = text ++ " at " ++ (show position)

type Lexer = StateT LexerState (Except LexerError)

instance Semigroup LexerError where
  e <> _ = e

instance Monoid LexerError where
  mempty = LexerError "" (Position 1 1)

lexError :: (Position -> LexerError) -> Lexer a
lexError err = do
  pos <- use lexPosition
  throwError $ err pos

-- return current char
peek :: Lexer (Maybe Char)
peek = do
  st <- use lexSource
  return $ case st of
    [] -> Nothing
    (c:_) -> Just c

-- ([a] -> f [a]) -> ([a] -> f [a])

-- peek n chars from
peekN :: Int -> Lexer (Maybe String)
peekN n = do
  source <- take n <$> use lexSource
  -- return $ Just "123"

-- eat current char and go to next
next :: Lexer ()
next = do
  st <- use lexSource
  pos <- use lexPosition
  case st of
    [] -> throwError (lexEndOfInput pos)
    (c:_) -> if c == '\n' then do
               lexPosition.posRow %= (+1)
               lexPosition.posCol .= 1
             else lexPosition.posRow %= (+1)

nextN :: Int -> Lexer ()
nextN n = replicateM_ n next

loc :: Lexer a -> Lexer (Location, a)
loc parser = do
  start <- use lexPosition
  p     <- parser
  end   <- use lexPosition
  return (Location start end, p)

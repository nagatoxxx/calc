module Lexer.Token where

import Common

data TokenKind
  = TKNum !Double  -- 1.0, 2, 4e10, -100
  | TKBool !Bool   -- True, False
  | TKName !String -- f, x, y, operators
  | TKLParen      -- (
  | TKDefine      -- :=
  | TKColon       -- :
  | TKInfixL      -- infixl
  | TKInfixR      -- infixr
  | TKInfix       -- infix
  | TKRParen      -- )
  | TKLBrace      -- {
  | TKRBrace      -- }
  | TKComma       -- ,
  | TKEquals      -- =
  | TKEof
  deriving (Show, Eq)

data Token = Token
  { _tokKind :: !TokenKind
  , _tokLocation :: !Location
  }

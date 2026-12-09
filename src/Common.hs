{-# LANGUAGE TemplateHaskell #-}

module Common where

import Lens.Micro.TH

data Position = Position
  { _posRow :: !Int
  , _posCol :: !Int
  }

makeLenses ''Position

instance Show Position where
  show (Position row col) = "(" ++ (show row) ++ ", " ++ (show col) ++ ")"

data Location = Location
  { _locFrom :: !Position
  , _locTo   :: !Position
  }

makeLenses ''Location

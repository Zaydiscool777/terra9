{-# LANGUAGE TemplateHaskell, FlexibleInstances, TypeFamilies, MultiParamTypeClasses, TypeOperators #-}
module Types where

import Control.Lens
import Control.Monad.Except
import Control.Monad.State
import Control.Monad.Reader

type Buffer = [Line]
data Line = Line {
  _line :: String,
  _mark :: Maybe Char
} deriving Show
makeLenses ''Line

-- data ZList = Zlist [a] a [a]
type Addr = Int
type Range = (Addr, Maybe Addr)

data EdState = EdState {
  _curbuff :: Buffer,
  _curaddr :: Addr,
  _cutbuff :: Buffer,
  _filename :: FilePath,
  _err :: String,
  _buffmod :: Bool,
  _quit :: Bool
} deriving Show
makeLenses ''EdState

data EdInput = EdInput {
  _addrr :: Range,
  _name :: Char,
  _arg :: String
} deriving Show
makeLenses ''EdInput

type EdComm a = ReaderT EdInput (ExceptT String (StateT EdState IO)) a
-- asks -> view, gets -> use

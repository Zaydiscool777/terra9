{-# LANGUAGE MultiWayIf, BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
module Lib where

-- import Zepto
import Zepto2
import Types
import Utils
import Zepto

import Control.Applicative
import Control.Monad
import Data.Char
import Control.Lens
import Data.List (findIndex)
import Text.Regex.TDFA ((=~))
import Text.Read (readMaybe)
import Data.Maybe
import Control.Monad.RWS

-- splits command into parts; Int is index
findComm :: Parser String (String, Char)
findComm = ParserT \s -> 
  runParserT go' ("", s) <&> \case
    No (_, t) -> No t
    Ok a (s, t) -> Ok (s, a) t
  where
  go = next *> go'
  go' :: Walker Char
  go' = do
    c <- look next
    if
      | elem c ".$+-," -> go
      | c == '\0' -> empty
      | isDigit c -> go
      -- | isSpace c -> go -- ' ' is a command
      | c == '\'' -> do
        next -- unlook
        d <- next
        guard (isLower d)
        go
      | c == '/' -> next *> eat -- unlook
      | otherwise -> return c
  eat = do
    d <- next
    if d == '/' then go' else eat

parseAddr :: EdState -> Parser String Addr
parseAddr edst = ParserT \s ->
  runParserT go (edst^.curaddr, s) <&> \case
    No (_, t) -> No t
    Ok _ (a, t) -> Ok a t
  where
  go = item2 *> go'
  go' :: Parser (Addr, String) ()
  go' = do
    c <- look item2
    if
      | c == '\0' -> return ()
      | c == '.' -> do
        put1 (edst^.curaddr)
        go
      | c == '$' -> do
        put1 (length (edst^.curbuff))
        go
      | isSpace c -> go
      | isDigit c -> do
        a <- some (sat2 isDigit)
        b <- liftMaybe $ readMaybe a
        put1 b
        go
      | c == '\'' -> do
        a <- item2
        let b' = edst^.curbuff
        b <- liftMaybe $ findIndex (\(Line _ x) -> a `elem` x) b'
        put1 b
        go
      | c == '/' -> do
        a' <- item2
        a <- some (sat2 (/= '/'))
        let b' = edst^.curbuff
        b <- liftMaybe $ findIndex (\(Line x _) -> (x =~ (a':a)) :: Bool) b'
        put1 b
        go
      | c == '+' -> do
        a <- many (sat2 isDigit)
        let d = fromMaybe 1 (readMaybe a :: Maybe Int)
        (b, _) <- get
        put1 (b + d)
        go
      | c == '-' -> do
        a <- many (sat2 isDigit)
        let d = fromMaybe 1 (readMaybe a)
        (b, _) <- get
        put1 (b + d)
        go
      | c == ',' -> return ()
      | otherwise -> return ()

parse2Addr :: EdState -> Parser String Range
parse2Addr edst = (<|> return (edst^.curaddr, Nothing)) do
  a <- parseAddr edst
  (<|> return (a, Nothing)) do
    eq ','
    b <- parseAddr edst
    return (a, Just b)

parseLoad :: EdState -> Parser String EdInput
parseLoad edst = do
  (addrr', name_) <- findComm
  arg_ <- get
  put addrr'
  addrr_ <- parse2Addr edst
  return EdInput {
    _addrr = addrr_,
    _name = name_,
    _arg = arg_
  }

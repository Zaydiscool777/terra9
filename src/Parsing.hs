{-# LANGUAGE BlockArguments, LambdaCase, MultiWayIf #-}
module Parsing where

import Zepto
import Types
import Utils (liftMaybe)

import Control.Applicative
import Control.Monad (guard)
import Control.Monad.Fail ()
import Control.Monad.State
import Control.Monad.Identity ()
import Control.Lens

import Data.Char (isDigit, isLower, isSpace)
import Data.List (findIndex, (!?))
import Text.Regex.TDFA ((=~))
import Text.Read (readMaybe)
import Data.Maybe (fromMaybe)
import Data.Foldable (for_)

-- utils
type Walker a = Parser (String, String) a

next :: Walker Char
next = puresr \case
  (c, []) -> No (c, [])
  (c, x:xs) -> Ok x (x:c, xs)
rest :: Walker String
rest = fst <$> cont

type Parser t a = ParserT t Identity a

put1 :: Monad c => t -> ParserT (t, u) c ()
put1 = assign _1
item2 :: Applicative c => ParserT (t, [a]) c a
item2 = puresr \case
  (t, []) -> No (t, [])
  (t, x:xs) -> Ok x (t, xs)
sat2 :: Monad c => (a -> Bool) -> ParserT (t, [a]) c a
sat2 p = do
  a <- item2
  if p a then pure a else empty
-- end utils

-- splits command into parts; Int is index
findComm :: Parser String (String, Char)
findComm = ParserT \s -> 
  runParserT go' ("", s) <&> \case
    No (_, t) -> No t
    Ok a (t, u) -> Ok (reverse t, a) u
  where
  go = next *> go'
  go' :: Walker Char
  go' = do
    c <- look next <|> return ' '
    if
      | elem c ".$+-," -> go
      | c == '\0' -> empty
      | isDigit c -> go
      -- | isSpace c -> go -- ' ' is a command
      | c == '\'' -> do
        _ <- next -- unlook
        d <- next
        guard (isLower d)
        go'
      | c == '/' -> next *> eat -- unlook
      | otherwise -> c <$ item2 -- changed
  eat = do
    d <- next
    if d == '/' then go' else eat

parseAddr :: EdState -> Parser String Addr
parseAddr edst = ParserT \s ->
  runParserT go (edst^.curaddr, s) <&> \case
    No (_, t) -> No t
    Ok _ (a, t) -> Ok a t
  where
  go :: Parser (Addr, String) ()
  go = do
    c' <- optional (look item2)
    -- Applicative f => Maybe t -> (t -> f a) -> f ()
    for_ c' \c -> if -- return () on stream end
      | c == '.' -> do
        _ <- item2
        put1 (edst^.curaddr)
        go
      | c == '$' -> do
        _ <- item2
        put1 (length (edst^.curbuff))
        go
      | isSpace c -> item2 *> go
      | isDigit c -> do
        a <- some (sat2 isDigit)
        b <- liftMaybe $ readMaybe a
        put1 b
        go
      | c == '\'' -> do
        _ <- item2
        a <- item2
        let b' = edst^.curbuff
        b <- liftMaybe $ succ <$> flip findIndex b'
          \(Line _ x) -> a `elem` x
        put1 b
        go
      | c == '/' -> do
        _ <- item2
        a' <- item2
        a <- many (sat2 (/= '/'))
        _ <- item2
        let b' = edst^.curbuff
        b <- liftMaybe $ succ <$> flip findIndex b'
          \(Line x _) -> x =~ (a':a)
        put1 b
        go
      | c == '+' -> do
        _ <- item2
        a <- many (sat2 isDigit)
        let d = fromMaybe 1 (readMaybe a :: Maybe Int)
        (b, _) <- get
        put1 (b + d)
        go
      | c == '-' -> do
        _ <- item2
        a <- many (sat2 isDigit)
        let d = fromMaybe 1 (readMaybe a)
        (b, _) <- get
        put1 (b - d)
        go
      | c == ',' -> return ()
      | otherwise -> return ()

parse2Addr :: EdState -> Parser String Range
parse2Addr edst = (do
  a <- parseAddr edst
  (do
    _ <- eq ','
    b <- parseAddr edst
    eof
    return (a, Just b))
    <|> (a, Nothing) <$ eof)
    <|> ((edst^.curaddr, Nothing) <$ eof)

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

parseSub :: Parser String (String, String)
parseSub = do
  _ <- eq '/'
  x <- somch (/= '/')
  _ <- eq '/'
  (,) x <$> cont

replCaptures :: [String] -> String -> String
replCaptures capt = go
  where
    go "" = ""
    go ('\\':d:r) | isDigit d =
      fromMaybe ['\\',d] (capt !? (fromEnum d - fromEnum '0')) ++ go r
    go (c:r) = c:go r

parseArgs'g :: Parser String String
parseArgs'g = do
  _ <- eq '/'
  x <- somch (/= '/')
  _ <- eq '/'
  return x

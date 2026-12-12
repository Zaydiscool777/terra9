{-# LANGUAGE BlockArguments, ApplicativeDo, LambdaCase #-}
module Zepto2 where

import Zepto
-- import Types

import Control.Applicative
-- import Control.Monad
import Control.Monad.Fail ()
import Control.Monad.State.Lazy
-- import Data.Functor
import Control.Monad.Identity
import Control.Lens
import Data.Bifunctor

type Walker a = ParserT (String, String) Identity a

next :: Walker Char
next = puresr \case
  (c, []) -> No (c, [])
  (c, x:xs) -> Ok x (x:c, xs)
rest :: Walker String
rest = fst <$> cont

type Parser t a = ParserT t Identity a

put1 :: Monad c => t -> ParserT (t, u) c ()
put1 = modify . first . const
item2 :: Applicative c => ParserT (t, [a]) c a
item2 = puresr \case
  (t, []) -> No (t, [])
  (t, x:xs) -> Ok x (t, xs)
sat2 :: Monad c => (a -> Bool) -> ParserT (t, [a]) c a
sat2 p = do
  a <- item2
  if p a then pure a else empty

look :: Functor c => ParserT t c a -> ParserT t c a
look (ParserT p) = ParserT \s -> p s <&> \case
  Ok a _ -> Ok a s
  No _ -> No s

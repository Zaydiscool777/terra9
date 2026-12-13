module Main (main) where

import Types
import Utils
import Parsing
import Comm
import Zepto

import Control.Lens
import Control.Monad.Except
import Control.Monad.State
import Control.Monad.Reader
import Control.Monad (unless)

import Data.Maybe (fromMaybe)
import Text.Regex.TDFA ((=~))
import Data.Foldable (for_)

main :: IO ()
main = evalStateT go init' where
  go = do
    s <- liftIO getContLine
    tick s
    done <- use quit
    unless done go

tick :: String -> StateT EdState IO ()
tick s = do
  c' <- runExceptT $ do
    edst <- get
    a <- reqJust "bad command parse" $ runParserT (parseLoad edst) s^._Wrapped._Res._1
    b <- reqJust "command not found" $ lookup (a^.name) commMap
    runReaderT b a -- a
  case c' of
    Left e -> do
      err .= e
      liftIO $ putStrLn "?"
    Right _ -> return ()

init' :: EdState
init' = EdState {
  _curbuff = [], 
  _curaddr = 0, 
  _cutbuff = [], 
  _filename = "", 
  _err = "try: hh", 
  _buffmod = False, 
  _quit = False 
}

commMap :: [(Char, EdComm ())]
commMap = [
  ('a', comm'a),
  ('c', comm'c),
  ('d', comm'd),
  ('e', comm'e),
  ('E', comm'E),
  ('f', comm'f),
  ('g', comm'g),
  ('h', comm'h),
  ('j', comm'j),
  ('k', comm'k),
  ('m', comm'm),
  ('p', comm'p),
  ('q', comm'q),
  ('Q', comm'Q),
  ('r', comm'r),
  ('s', comm's),
  ('t', comm't),
  ('w', comm'w),
  ('W', comm'W),
  ('x', comm'x),
  ('y', comm'y),
  ('z', comm'z),
  ('!', comm'ex),
  ('=', comm'eq),
  (' ', comm'sp),
  ('T', test)]

comm'g :: EdComm ()
comm'g = do
  arg_ <- view arg
  (patt, actions) <- reqJust "bad arg parse" $
    case runParserT parseArgs'g arg_^._Wrapped of
      No _ -> Nothing
      Ok x y -> Just (x, y)
  (here, there') <- view addrr
  (_, this, _) <- spliceBuffer
  let
    there = fromMaybe here there'
    matches = [i | (i, Line text _) <- zip [here..there] this, text =~ patt :: Bool]
  liftIO $ print (matches, actions)
  size <- uses curbuff length
  for_ matches $ \i -> do
    size' <- uses curbuff length
    curaddr .= i + (size' - size)
    for_ (lines actions) $ lift . lift . tick
  curaddr .= here

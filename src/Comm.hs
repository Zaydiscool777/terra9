{-# LANGUAGE BlockArguments #-}
module Comm where

import Types
import Utils
import Parsing (parseLoad, parseSub, replCaptures)
import Zepto

import Control.Lens
import Control.Monad.Reader
import Control.Monad.State (get)
import Data.List (intercalate)
-- import Control.Monad.State
import Text.Read (readMaybe)
import Control.Monad.Except (throwError)
import Data.Foldable (for_, asum)
import Text.Regex.TDFA ((=~~), (=~))
import Data.Traversable (for)
import System.Process (
  waitForProcess,
  spawnCommand,
  readCreateProcess,
  shell,
  )
import Control.Monad.Identity
import Data.Maybe (fromMaybe)

-- big note: comm'g is still undefined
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
  (' ', comm'sp)]

comm'a :: EdComm ()
comm'a = do
  (before, after) <- splitBuffer
  user <- liftIO getUserBuffer
  curbuff .= before ++ user ++ after
  (here, _) <- view addrr
  curaddr .= here + length user
  buffmod .= True

comm'c :: EdComm ()
comm'c = do
  (before, this, after) <- spliceBuffer
  cutbuff .= this
  user <- liftIO getUserBuffer
  curbuff .= before ++ user ++ after
  (here, _) <- view addrr
  curaddr .= here
  buffmod .= True

comm'd :: EdComm ()
comm'd = do
  (before, this, after) <- spliceBuffer
  cutbuff .= this
  curbuff .= before ++ after
  (here, _) <- view addrr
  curaddr .= here
  buffmod .= True

comm'e :: EdComm ()
comm'e = do
  buffmod_ <- use buffmod
  if buffmod_
    then do
      buffmod .= False
      throwError "buffer modified?"
    else comm'E

comm'E :: EdComm ()
comm'E = do
  file' <- view arg
  file <- liftIO case file' of
    -- note: does not read input, nor tees output
    '!':cmd -> readCreateProcess (shell cmd) "" <* putStrLn "!"
    _ -> readFile file'
  curbuff .= ((`Line` Nothing) <$> lines file)
  curaddr .= 0
  buffmod .= True

comm'f :: EdComm ()
comm'f = do
  arg_ <- view arg
  filename .= arg_

parseGlobalArg :: String -> Maybe (String, String)
parseGlobalArg ('/':rest) =
  case break (== '/') rest of
    (_, []) -> Nothing
    (patt, _:action) -> Just (patt, action)
parseGlobalArg _ = Nothing

comm'g :: EdComm ()
comm'g = do
  arg_ <- view arg
  (patt, action) <- reqJust "bad arg parse" $ parseGlobalArg arg_
  edst <- get
  (here, there') <- view addrr
  (_, this, _) <- spliceBuffer
  let
    there = fromMaybe here there'
    matches = [i | (i, Line text _) <- zip [here..there] this, text =~ patt :: Bool]
  input <- reqJust "bad command parse" $ runParserT (parseLoad edst) action^._Wrapped._Res._1
  command <- reqJust "command not found" $ lookup (input^.name) commMap
  for_ matches \i -> local (const (input & addrr .~ (i, Just i))) command
  curaddr .= here

comm'h :: EdComm ()
comm'h = do
  about <- view arg
  err_ <- use err
  liftIO $ putStrLn case about of
    "a" -> "appends. mod"
    "c" -> "changes. cutbuffer mod"
    "d" -> "deletes. cutbuffer mod"
    "E" -> "edit (forced)."
    "e" -> "edit."
    "f" -> "filename."
    "g" -> "global."
    "h" -> "help: acdfghjkmpqrstwxy z!= or nothing"
    "j" -> "join. cutbuffer mod"
    "k" -> "mark."
    "m" -> "move. mod"
    "p" -> "print."
    "q" -> "quit."
    "Q" -> "quit (forced)."
    "r" -> "read. mod"
    "s" -> "substitute. cutbuffer mod"
    "t" -> "transfer (copy). mod"
    "w" -> "write (over)."
    "W" -> "write (append)."
    "x" -> "copy (put). mod"
    "y" -> "copy (yank). cutbuffer"
    "z" -> "scroll (22)."
    "!" -> "shell escape."
    "=" -> "line number."
    " " -> "next line."

    "" -> err_
    _ -> "try: hh"

comm'j :: EdComm ()
comm'j = do
  sep <- view arg
  (before, this, after) <- spliceBuffer
  cutbuff .= this
  let new = Line (intercalate sep (view line <$> this)) (asum (view mark <$> this))
  curbuff .= before ++ new : after
  curaddr .= length before
  (here, _) <- view addrr
  curaddr .= here
  buffmod .= True

comm'k :: EdComm ()
comm'k = do
  arg_ <- view arg
  here <- use curaddr
  (blot, _) <- reqJust "no mark provided" $ uncons arg_
  curbuff.ix here.mark ?= blot

comm'm :: EdComm ()
comm'm = do
  there' <- view arg
  there <- reqJust "bad arg parse" (readMaybe there' :: Maybe Int)
  (before, this, after) <- spliceBuffer
  let rembuff = before ++ after
  (before', after') <- reqJust "bad dest" $ splitAtM there rembuff
  curbuff .= before' ++ this ++ after'
  curaddr .= there
  buffmod .= True

comm'p :: EdComm ()
comm'p = do
  (_, this, _) <- spliceBuffer
  for_ this \(Line s _) -> liftIO $ putStrLn s
  (here, _) <- view addrr
  curaddr .= here

comm'q :: EdComm ()
comm'q = do
  buffmod_ <- use buffmod
  if buffmod_
    then do
      buffmod .= False
      throwError "buffer modified?"
    else comm'Q

comm'Q :: EdComm ()
comm'Q = quit .= True

comm'r :: EdComm ()
comm'r = do
  file' <- view arg
  file <- liftIO case file' of
    -- note: does not read input, nor tees output
    '!':cmd -> readCreateProcess (shell cmd) "" <* putStrLn "!"
    _ -> readFile file'
  let this = (`Line` Nothing) <$> lines file
  (before, after) <- splitBuffer
  curbuff .= before ++ this ++ after
  (here, _) <- view addrr
  curaddr .= here
  buffmod .= True

comm's :: EdComm ()
comm's = do
  arg_ <- view arg
  (here, _) <- view addrr -- ?
  let q = runIdentity (runParserT parseSub arg_)
  (search, replace) <- reqJust "bad arg parse" $ q^._Res._1
  (before, this, after) <- spliceBuffer
  let
    res = flip map this \(Line a m) -> Line (
      case a =~~ search :: Maybe (String, String, String, [String]) of
        Nothing -> a
        Just (before, _, after, groups) ->
          before ++ replCaptures groups replace ++ after
        ) m
  curbuff .= before ++ res ++ after
  curaddr .= here
  buffmod .= True

comm't :: EdComm ()
comm't = do
  there' <- view arg
  there <- reqJust "bad arg parse" (readMaybe there' :: Maybe Int)
  (_, this, _) <- spliceBuffer
  buff <- use curbuff
  (before, after) <- reqJust "bad dest" $ splitAtM there buff
  curbuff .= before ++ this ++ after
  curaddr .= there
  buffmod .= True

comm'w :: EdComm ()
comm'w = do
  (_, this, _) <- spliceBuffer
  let file = unlines (view line <$> this)
  file' <- use filename
  liftIO $ writeFile file' file
  buffmod .= False

comm'W :: EdComm ()
comm'W = do
  (_, this, _) <- spliceBuffer
  let file = unlines (view line <$> this)
  file' <- use filename
  liftIO $ appendFile file' file
  buffmod .= False

comm'x :: EdComm ()
comm'x = do
  (before, after) <- splitBuffer
  this <- use cutbuff
  curbuff .= before ++ this ++ after
  (here, _) <- view addrr
  curaddr .= here
  buffmod .= True

comm'y :: EdComm ()
comm'y = do
  (_, this, _) <- spliceBuffer
  cutbuff .= this

comm'z :: EdComm ()
comm'z = do
  (here, _) <- view addrr
  local (addrr._2 ?~ here + 22) comm'p
  curaddr += 22

comm'ex :: EdComm ()
comm'ex = do
  arg_ <- view arg
  liftIO do
    p <- spawnCommand arg_
    waitForProcess p 
    putStrLn "!"

comm'eq :: EdComm ()
comm'eq = do
  addrr_ <- view addrr
  liftIO $ print addrr_

comm'sp :: EdComm ()
comm'sp = do
  (here, _) <- view addrr
  curaddr .= here

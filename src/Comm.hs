{-# LANGUAGE BlockArguments #-}
module Comm where

import Types
import Control.Lens
import Utils
import Control.Monad.RWS

comm'a :: EdComm ()
comm'a = do
  (before, after) <- splitBuffer
  user <- liftIO getUserBuffer
  curbuff .= before ++ user ++ after

comm'd :: EdComm ()
comm'd = do
  (before, this, after) <- spliceBuffer
  cutbuff .= this
  curbuff .= before ++ after

comm'f :: EdComm ()
comm'f = asks arg >>= assign filename

-- comm'g

comm'h :: EdComm ()
comm'h = do
  about <- asks arg
  err_ <- gets err
  liftIO $ putStrLn case about of
    "a" -> "appends."
    "c" -> "changes. cut buffer"
    "d" -> "deletes. cut buffer"
    "f" -> "filename."
    "g" -> "global."
    "h" -> "help. acdfghjkmpqrstwxy z!= or nothing"
    "j" -> "join. cutbuffer"
    "k" -> "mark."
    "m" -> "move."
    "p" -> "print."
    "q" -> "quit."
    "r" -> "read."
    "s" -> "substitute. cutbuffer"
    "t" -> "transfer (copy)."
    "w" -> "write (whole file)."
    "x" -> "copy (put)."
    "y" -> "copy (yank). cutbuffer"
    "z" -> "scroll (22)."
    "!" -> "shell escape."
    "=" -> "line number."
    " " -> "next line."

    "" -> err_
    _ -> "try: hh"

comm'j :: EdComm ()
comm'j = do
  sep <- asks arg
  (before, this, after) <- spliceBuffer
  cutbuff .= this
  curbuff .= before ++ intercalate sep this ++ after

comm'k :: EdComm ()
comm'k = do
  mark:_ <- asks arg


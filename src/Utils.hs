{-# LANGUAGE ViewPatterns #-}
module Utils where

import Types

import Control.Applicative ( Alternative(empty) )
import Data.List (intercalate)
import Control.Monad.Except ( MonadError(throwError) )
-- import Control.Monad.Reader
-- import Control.Monad.State
import Control.Lens
import Data.Maybe ( fromMaybe )

liftMaybe :: Alternative c => Maybe a -> c a
liftMaybe = maybe empty pure

reqJust :: MonadError e m => e -> Maybe a -> m a
reqJust _ (Just x) = return x
reqJust e Nothing = throwError e

-- both seem like Builder
getContLine :: IO String
getContLine = intercalate "\n" . reverse <$> go where
  go = do
    s <- getLine
    case unsnoc s of
      Just (x, '\\') -> (x:) <$> go
      _ -> return [s]

getUserBuffer :: IO Buffer
getUserBuffer = reverse <$> go where
  go = do
    s <- getLine
    case s of
      "." -> return []
      _ -> (Line s Nothing:) <$> go

-- toLine :: String -> Line
-- toLine = flip Line Nothing

splitAtM :: Int -> [a] -> Maybe ([a], [a])
splitAtM n'
  | n' < 0 = const Nothing
  | otherwise = go n' []
  where
    go 0 l r = Just (reverse l, r)
    go n l (r:rs) = go (pred n) (r:l) rs
    go _ _ [] = Nothing

splitBuffer :: EdComm ([Line], [Line])
splitBuffer = do
  here <- view (addrr._1)
  buff <- use curbuff
  reqJust "bad start" $ splitAtM here buff

spliceBuffer :: EdComm ([Line], [Line], [Line])
spliceBuffer = do
  buff <- use curbuff
  (here, fromMaybe here -> there) <- view addrr
  (before, after') <- reqJust "bad start" $ splitAtM here buff
  (this, after) <- reqJust "bad end" $ splitAtM (there - here) after'
  return (before, this, after)

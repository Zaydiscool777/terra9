module Utils where

import Control.Applicative
import Data.List (intercalate, unsnoc)
import Types
import Control.Monad.Error.Class
import Control.Monad.RWS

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
      Just (x, '\\') -> (x :) <$> go
      _ -> return [s]

getUserBuffer :: IO Buffer
getUserBuffer = reverse <$> go where
  go = do
    s <- getLine
    case s of
      "." -> return []
      _ -> (Line s [] :) <$> go

toLine :: String -> Line
toLine = flip Line []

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
  inp <- ask
  edst <- get
  reqJust "bad start" $ splitAtM (inp^.addrr._1) (edst^.curbuff)

spliceBuffer :: EdComm ([Line], [Line], [Line])
spliceBuffer = do
  inp <- ask
  edst <- get
  let
    (here, there') = inp^.addrr
    there = fromMaybe here there'
  (before, after') <- reqJust "bad start" $ splitAtM here (edst^.curbuff)
  (this, after) <- reqJust "bad end" $ splitAtM (there - here) after'
  return (before, this, after)

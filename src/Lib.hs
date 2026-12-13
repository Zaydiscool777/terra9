module Lib (tick, init', tilClose) where

import Types
import Utils
import Parsing
import Comm (commMap)
import Zepto

import Control.Lens
import Control.Monad.Except
import Control.Monad.State
import Control.Monad.Reader
import Control.Monad (unless, void)

tilClose :: EdState -> IO ()
tilClose = void . runStateT go where
  go = do
    s <- liftIO getLine
    tick s
    done <- use quit
    unless done go

tick :: String -> StateT EdState IO ()
tick s = do
  c' <- runExceptT $ do
    edst <- lift get
    a <- reqJust "bad command parse" $ runParserT (parseLoad edst) s^._Wrapped._Res._1
    b <- reqJust "command not found" $ lookup (a^.name) commMap
    runReaderT b a
  case c' of
    Left e -> do
      err .= e
      liftIO $ putStrLn "?"
    Right _ -> return ()

init' :: EdState
init' = EdState [] 0 [] "" "" False False

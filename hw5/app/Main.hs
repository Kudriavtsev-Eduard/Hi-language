{-# LANGUAGE LambdaCase #-}

module Main (main) where

import Data.Set (fromList)
import HW5.Action
import HW5.Evaluator
import HW5.Parser
import HW5.Pretty
import System.IO
import Text.Megaparsec.Error

main :: IO ()
main = runHIO runApplication (fromList [AllowRead, AllowWrite, AllowTime])

runApplication :: HIO ()
runApplication = do
  input <- liftIO (putStr "hi> " >> hFlush stdout >> getLine)
  case input of
    "" -> runApplication
    ":quit" -> return ()
    line -> case parse line of
      Left err -> liftIO (putStr (errorBundlePretty err)) >> runApplication
      Right expr ->
        eval expr >>= \case
          Left err -> liftIO (print err) >> runApplication
          Right val -> liftIO (print (prettyValue val)) >> runApplication
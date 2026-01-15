{-# LANGUAGE LambdaCase #-}

module Main (main) where

import HW5.Evaluator
import HW5.Parser
import HW5.Pretty
import System.IO
import Text.Megaparsec.Error

main :: IO ()
main =
  putStr "hi> " >> hFlush stdout >> getLine >>= \case
    "" -> main
    ":quit" -> return ()
    line -> case parse line of
      Left err -> putStr (errorBundlePretty err) >> main
      Right expr ->
        eval expr >>= \case
          Left err -> print err >> main
          Right val -> print (prettyValue val) >> main

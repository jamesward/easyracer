{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad (forM_)
import Data.ByteString.Lazy.Char8 qualified as L8
import EasyRacerClient
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

-- With no arguments, runs all scenarios against http://localhost:8080.
-- With `<scenario number> <base url>`, runs that one scenario against `<base url>/<scenario number>`.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      let runs = zipWith (\f n -> f $ "http://localhost:8080/" ++ show n) allScenarios [(1 :: Int) ..]
      forM_ runs $ \r -> r >>= L8.putStrLn
    [n, baseUrl]
      | Just num <- readMaybe n,
        num >= 1,
        num <= length allScenarios ->
          -- returning from main exits, even if threads of the scenario are still running
          (allScenarios !! (num - 1)) (baseUrl ++ "/" ++ show num) >>= L8.putStrLn
    _ -> do
      hPutStrLn stderr "Usage: haskell-async [<scenario 1-15> <base url>]"
      exitFailure

module Main (main) where

import System.Environment (getArgs)

import Interface (demo, menu)

main :: IO ()
main = do
  args <- getArgs
  if "--demo" `elem` args then demo else menu
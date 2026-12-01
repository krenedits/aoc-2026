module AoC (runDay) where

import System.Environment (getArgs)

runDay :: (Show b, Show c) => (String -> a) -> (a -> b) -> (a -> c) -> IO ()
runDay parse part1 part2 = do
  [path] <- getArgs
  input <- readFile path
  let parsed = parse input
  print (part1 parsed)
  print (part2 parsed)
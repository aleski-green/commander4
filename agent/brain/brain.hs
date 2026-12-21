module Main where
import Stem
import Control.Concurrent (threadDelay)
import System.Environment (getArgs)

main = do
  args <- getArgs
  case args of
    [root, bpm] -> do
      brain <- openBrain root
      start brain (read bpm)
      wait
    _ -> fail "Usage: brain AGENT_ROOT BPM"
  where
    wait = do
      threadDelay 60000000
      wait

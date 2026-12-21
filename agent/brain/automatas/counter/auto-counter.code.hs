{-# LANGUAGE DeriveGeneric, DeriveAnyClass, TypeApplications #-}
module Main where

import Automaton hiding (event, timestamp)
import qualified Data.Aeson as A
import Data.Text (Text)
import GHC.Generics (Generic)

data Event = Event { timestamp :: UnixMillis, event :: String }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

data Memory = Memory { count :: Integer }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

type State = AgentState Memory

extractor :: Text -> Maybe Event
extractor json = do
  decoded <- extract @Event json
  case event decoded of
    "counter" -> Just decoded
    _ -> Nothing

effector :: State -> [Event] -> [Effect]
effector _ _ = [Idle]

mutator :: State -> Outcome Event -> State
mutator state outcome =
  let old = memory state
      next = Memory (count old + fromIntegral (length (events outcome)))
  in (transition state outcome) { memory = next }

main :: IO ()
main = runAutomaton Automaton
  { name = "counter"
  , initial = Memory 0
  , extractEvent = extractor
  , decideEffects = effector
  , updateState = mutator
  }

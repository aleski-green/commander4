{-# LANGUAGE DeriveGeneric, DeriveAnyClass, TypeApplications #-}
module Main where

import Automaton hiding (event, timestamp)
import qualified Data.Aeson as A
import Data.Text (Text)
import GHC.Generics (Generic)
import qualified Data.Map.Strict as M

data Event = Event { timestamp :: UnixMillis, event :: String, path :: String }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

data Memory = Memory { countsByDay :: M.Map String Integer, attentionReplies :: Integer }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

type State = AgentState Memory

extractor :: Text -> Maybe Event
extractor json = do
  decoded <- extract @Event json
  case event decoded of
    "visit" -> Just decoded
    _ -> Nothing

effector :: State -> [Event] -> [Effect]
effector state events = case isAwaiting state of
  True -> [Await]
  False -> case events of
    [] -> [Idle]
    _ -> [AttentionCall ("Review visits to " ++ show (map path events))
                       (Just "Recent visit events from stream")]

mutator :: State -> Outcome Event -> State
mutator state outcome =
  let old = memory state
      totals = foldl addDay (countsByDay old) (events outcome)
      replies = attentionReplies old + fromIntegral (length (completed outcome))
  in (transition state outcome) { memory = Memory totals replies }
  where
    addDay totals event =
      let day = show (div (timestamp event) 86400000 * 86400000)
      in M.insertWith (+) day 1 totals

main :: IO ()
main = runAutomaton Automaton
  { name = "daily-counter"
  , initial = Memory M.empty 0
  , extractEvent = extractor
  , decideEffects = effector
  , updateState = mutator
  }

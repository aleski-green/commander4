{-# LANGUAGE DeriveGeneric, DeriveAnyClass, TypeApplications #-}
module Main where

import Automaton hiding (event, timestamp)
import qualified Data.Aeson as A
import GHC.Generics (Generic)
import qualified Data.Map.Strict as M

data Event = Event { timestamp :: UnixMillis, event :: String, path :: String }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

data Memory = Memory { countsByDay :: M.Map String Integer, attentionReplies :: Integer }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

type State = AgentState Memory

extractVisit :: JSON -> Maybe Event
extractVisit json = do
  decoded <- extract @Event json
  case event decoded of
    "visit" -> Just decoded
    _ -> Nothing

extractPageview :: JSON -> Maybe Event
extractPageview json = do
  decoded <- extract @Event json
  case event decoded of
    "pageview" -> Just decoded
    _ -> Nothing

requestAttention :: State -> [Event] -> [Effect]
requestAttention state events = case isAwaiting state of
  True -> []
  False -> case events of
    [] -> []
    _ -> [AttentionCall ("Review visits to " ++ show (map path events))
                       (Just "Recent visit events from stream")]

waitingOrIdle :: State -> [Event] -> [Effect]
waitingOrIdle state events = case isAwaiting state of
  True -> [Await]
  False -> case events of
    [] -> [Idle]
    _ -> []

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
  , autoExtractors = [extractVisit, extractPageview]
  , autoEffectors = [requestAttention, waitingOrIdle]
  , autoMutator = mutator
  }

{-# LANGUAGE DeriveGeneric, DeriveAnyClass, TypeApplications #-}
module Main where

import Automaton hiding (event, timestamp)
import qualified Data.Aeson as A
import GHC.Generics (Generic)
import qualified Data.Set as S

data Event = Event { timestamp :: UnixMillis, event :: String, userid :: String }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

data Memory = Memory { uniqueCount :: Integer, seenUsers :: [String], botReplies :: Integer }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

type State = AgentState Memory

extractSignup :: JSON -> Maybe Event
extractSignup json = do
  decoded <- extract @Event json
  case event decoded of
    "signup" -> Just decoded
    _ -> Nothing

extractUserCreated :: JSON -> Maybe Event
extractUserCreated json = do
  decoded <- extract @Event json
  case event decoded of
    "user.created" -> Just decoded
    _ -> Nothing

requestBot :: State -> [Event] -> [Effect]
requestBot state events = case isAwaiting state of
  True -> []
  False -> case events of
    [] -> []
    _ -> [BotCall "welcome-users" (Just ("User data for " ++ show (map userid events)))]

waitingOrIdle :: State -> [Event] -> [Effect]
waitingOrIdle state events = case isAwaiting state of
  True -> [Await]
  False -> case events of
    [] -> [Idle]
    _ -> []

mutator :: State -> Outcome Event -> State
mutator state outcome =
  let old = memory state
      seen = S.fromList (seenUsers old)
      incoming = S.fromList (map userid (events outcome))
      combined = S.union seen incoming
      replies = botReplies old + fromIntegral (length (completed outcome))
      next = Memory (fromIntegral (S.size combined)) (S.toAscList combined) replies
  in (transition state outcome) { memory = next }

main :: IO ()
main = runAutomaton Automaton
  { name = "unique-counter"
  , initial = Memory 0 [] 0
  , autoExtractors = [extractSignup, extractUserCreated]
  , autoEffectors = [requestBot, waitingOrIdle]
  , autoMutator = mutator
  }

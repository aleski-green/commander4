{-# LANGUAGE DeriveGeneric, DeriveAnyClass, TypeApplications #-}
module Main where

import Automaton hiding (event, timestamp)
import qualified Data.Aeson as A
import Data.Text (Text)
import GHC.Generics (Generic)
import qualified Data.Set as S

data Event = Event { timestamp :: UnixMillis, event :: String, userid :: String }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

data Memory = Memory { uniqueCount :: Integer, seenUsers :: [String], botReplies :: Integer }
  deriving (Show, Generic, A.FromJSON, A.ToJSON)

type State = AgentState Memory

extractor :: Text -> Maybe Event
extractor json = do
  decoded <- extract @Event json
  case event decoded of
    "signup" -> Just decoded
    _ -> Nothing

effector :: State -> [Event] -> [Effect]
effector state events = case isAwaiting state of
  True -> [Await]
  False -> case events of
    [] -> [Idle]
    _ -> [BotCall "welcome-users" (Just ("User data for " ++ show (map userid events)))]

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
  , extractEvent = extractor
  , decideEffects = effector
  , updateState = mutator
  }

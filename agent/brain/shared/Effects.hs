{-# LANGUAGE DeriveGeneric, DeriveAnyClass #-}
module Effects where

import qualified Data.Aeson as A
import GHC.Generics (Generic)
import Spool (UnixMillis)

type Prompt = String
data ContextRetrievalQuery = ContextRetrievalQuery String
  deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)
type CallCommand = String
data BotCallDataQuery = BotCallDataQuery String
  deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)
type RequestId = String

data Effect
  = AttentionCall Prompt (Maybe ContextRetrievalQuery)
  | BotCall CallCommand (Maybe BotCallDataQuery)
  | Await
  | Idle
  deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

data Pending = Pending
  { requestId :: RequestId
  , expectedEvent :: String
  } deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

data DispatchResult
  = Accepted Pending
  | Failed Effect String
  | Waiting
  | Idling
  deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

-- Common response envelope, matched by recipient, request ID and event name.
data Response = Response
  { timestamp :: UnixMillis
  , event :: String
  , recipient :: String
  , responseTo :: RequestId
  , result :: A.Value
  } deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

data Status = IdleStatus | AwaitStatus
  deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

data Activity = Activity
  { status :: Status
  , idlePulses :: Integer
  , awaitPulses :: Integer
  , pending :: [Pending]
  , lastErrors :: [String]
  } deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

data AgentState memory = AgentState
  { memory :: memory
  , activity :: Activity
  } deriving (Show, Generic, A.FromJSON, A.ToJSON)

-- The mutator receives inputs, immediate dispatch results and later replies.
data Outcome event = Outcome
  { events :: [event]
  , dispatched :: [DispatchResult]
  , completed :: [Response]
  } deriving (Show, Generic, A.FromJSON, A.ToJSON)

initialState :: memory -> AgentState memory
initialState value = AgentState value (Activity IdleStatus 0 0 [] [])

isAwaiting :: AgentState memory -> Bool
isAwaiting state = not (null (pending (activity state)))

-- Remove completed requests before deciding whether to dispatch more work.
resolve :: AgentState memory -> [Response] -> AgentState memory
resolve state replies =
  let old = activity state
      remaining = filter unfinished (pending old)
      unfinished item = not (any (matches item) replies)
      matches item reply = requestId item == responseTo reply && expectedEvent item == event reply
  in state { activity = old { pending = remaining } }

-- A newly accepted call enters Await at zero. Later waiting pulses increment it.
transition :: AgentState memory -> Outcome event -> AgentState memory
transition state outcome =
  let old = activity state
      resolved = resolve state (completed outcome)
      accepted = [item | Accepted item <- dispatched outcome]
      remaining = pending (activity resolved) ++ accepted
      errors = [message | Failed _ message <- dispatched outcome]
      next = case remaining of
        [] -> Activity IdleStatus (idlePulses old + 1) 0 [] errors
        _ -> case null accepted && status old == AwaitStatus of
          True -> Activity AwaitStatus 0 (awaitPulses old + 1) remaining errors
          False -> Activity AwaitStatus 0 0 remaining errors
  in state { activity = next }

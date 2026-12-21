{-# LANGUAGE DeriveGeneric, DeriveAnyClass #-}
module Automaton (Automaton(..), runAutomaton, extract, JSON, UnixMillis, module Effects) where

import Spool
import Effects
import qualified AttentionTrigger
import qualified BotService
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as B
import Data.Text (Text)
import Data.Maybe (mapMaybe)
import Data.List (nubBy)
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.FilePath
import Control.Exception (try, IOException)

-- Raw JSON text, decoded by each extractor.
type JSON = Text

data Automaton event memory = Automaton
  { name :: String
  , initial :: AgentState memory
  , autoExtractors :: [JSON -> Maybe event]
  , autoEffectors :: [AgentState memory -> [event] -> [Effect]]
  , autoMutator :: AgentState memory -> Outcome event -> AgentState memory
  }

data Saved memory = Saved
  { state :: AgentState memory
  } deriving (Generic, A.FromJSON, A.ToJSON)

runAutomaton :: (A.FromJSON event, A.ToJSON event, A.FromJSON memory, A.ToJSON memory)
             => Automaton event memory -> IO ()
runAutomaton automaton = do
  args <- getArgs
  case args of
    [root, batch] -> do
      input <- B.getContents
      case A.eitherDecode input of
        Left problem -> fail problem
        Right rows -> proceed automaton root batch rows
    _ -> fail ("Usage: auto-" ++ name automaton ++ " AGENT_ROOT PULSE_ID (JSON rows on stdin)")

proceed :: (A.FromJSON event, A.ToJSON event, A.FromJSON memory, A.ToJSON memory)
        => Automaton event memory -> FilePath -> String -> [Row] -> IO ()
proceed automaton root batchId rows = do
  let label = name automaton
  let statePath = automatonStatePath root label
  exists <- doesFileExist statePath
  saved <- case exists of
    True -> readJSON statePath
    False -> pure (Saved (initial automaton))
  let chosen = mapMaybe select rows
  let responses = mapMaybe (receive (state saved)) rows
  let selected = [position row | row <- rows, selectedRow row chosen responses]
  let completed = nubBy sameRequest (map snd responses)
  let current = resolve (state saved) completed
  let decisions = concat [effector current (map snd chosen) | effector <- autoEffectors automaton]
  results <- execute root label batchId decisions
  let outcome = Outcome (map snd chosen) results completed
  let next = autoMutator automaton (state saved) outcome
  writeJSON statePath (Saved next)
  B.putStrLn (A.encode selected)
  where
    select row = do
      event <- firstMatch (autoExtractors automaton) (json row)
      pure (position row, event)
    receive current row = do
      response <- extract (json row)
      let wanted item = requestId item == responseTo response && expectedEvent item == event response
      case recipient response == name automaton && any wanted (pending (activity current)) of
        True -> Just (position row, response)
        False -> Nothing
    selectedRow row chosen responses = elem (position row) (map fst chosen ++ map fst responses)
    sameRequest first second = responseTo first == responseTo second

-- Try filters in order; one input line contributes at most one typed event.
firstMatch :: [JSON -> Maybe event] -> JSON -> Maybe event
firstMatch [] _ = Nothing
firstMatch (extractor : rest) json =
  case extractor json of
    Just event -> Just event
    Nothing -> firstMatch rest json

execute :: FilePath -> String -> String -> [Effect] -> IO [DispatchResult]
execute root owner batch effects = dispatch 0 effects
  where
    dispatch _ [] = pure []
    dispatch index (effect : rest) = do
      let request = owner ++ "-" ++ batch ++ "-" ++ show index
      result <- perform request effect
      remaining <- dispatch (index + 1) rest
      pure (result : remaining)
    perform request effect = case effect of
      Idle -> pure Idling
      Await -> pure Waiting
      AttentionCall prompt query -> accepted effect (AttentionTrigger.callWithReason root owner request prompt query)
      BotCall command query -> accepted effect (BotService.call root owner request command query)
    accepted effect action = do
      result <- try action :: IO (Either IOException Pending)
      case result of
        Left problem -> pure (Failed effect (show problem))
        Right item -> pure (Accepted item)

{-# LANGUAGE OverloadedStrings #-}
module Stem (Brain, Automata, init, run, readState, openBrain, pulse, start, stop, status) where

import Prelude hiding (init)

import Spool
import qualified MockServices
import Control.Concurrent
import Control.Exception
import Control.Monad (when, filterM)
import Data.Char (isAlphaNum)
import Data.List (isSuffixOf, isInfixOf, sort, nub)
import Data.Time
import System.Directory
import System.Exit
import System.FilePath
import System.Process
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as ATypes
import Data.Maybe (mapMaybe)

-- One Brain handle owns the pulse gate. Run one brain per agent folder.
data Brain = Brain FilePath (MVar ())

openBrain :: FilePath -> IO Brain
openBrain root = do
  absolute <- makeAbsolute root
  let folders = ["inbox", "stream", "archive", "brain/pending", "brain/finished"]
  mapM_ (createDirectoryIfMissing True) (map (absolute </>) folders)
  gate <- newMVar ()
  pure (Brain absolute gate)

-- A handle to one compiled automaton within an agent folder.
data Automata = Automata Brain String

init :: FilePath -> IO Automata
init folder = do
  absolute <- canonicalizePath folder
  let label = takeFileName absolute
  let registry = takeDirectory absolute
  let brainFolder = takeDirectory registry
  let root = takeDirectory brainFolder
  exists <- doesDirectoryExist absolute
  binary <- doesFileExist (root </> "brain/bin" </> ("auto-" ++ label))
  case exists && binary && takeFileName registry == "automatas" && takeFileName brainFolder == "brain" of
    False -> fail "Expected a compiled automaton in agent/brain/automatas/NAME"
    True -> do
      brain <- openBrain root
      pure (Automata brain label)

run :: Automata -> IO ()
run (Automata brain label) = pulseUsing (Just [label]) brain

readState :: Automata -> IO A.Value
readState (Automata (Brain root _) label) = do
  saved <- readJSON (root </> "brain/automatas" </> label </> ("auto-" ++ label ++ ".state.json"))
  case ATypes.parseEither (A.withObject "saved state" payload) saved of
    Left problem -> fail problem
    Right value -> pure value
  where
    payload object = object A..: "state"

status :: Brain -> IO [(String, A.Value)]
status (Brain root _) = do
  names <- active (root </> "brain/automatas/automatas.json")
  mapM readState names
  where
    readState name = do
      value <- readJSON (root </> "brain/automatas" </> name </> ("auto-" ++ name ++ ".state.json"))
      pure (name, value)

active :: FilePath -> IO [String]
active path = do
  names <- readJSON path
  let valid name = not (null name) && all allowed name
      allowed character = isAlphaNum character || character == '-'
  case all valid names && length names == length (nub names) of
    True -> pure names
    False -> fail "Automaton names must be unique and contain only letters, digits or hyphens"

claim :: FilePath -> [String] -> IO FilePath
claim root automatas = do
  names <- listDirectory (root </> "inbox")
  let ready = sort (filter (isSuffixOf ".dump.jsonl") names)
  batchId <- freshBatchId root
  let batch = root </> "brain/pending" </> batchId
  let staging = root </> "brain" </> ("claiming-" ++ batchId)
  createDirectory staging
  createDirectory (staging </> "input")
  writeJSON (staging </> "automatas.json") automatas
  renameDirectory staging batch
  move ready batch
  pure batch
  where
    move [] _ = pure ()
    move (name : rest) batch = do
      renameFile (root </> "inbox" </> name) (batch </> "input" </> name)
      move rest batch


-- Millisecond timestamps can repeat during rapid manual pulses.
freshBatchId :: FilePath -> IO String
freshBatchId root = do
  now <- getCurrentTime
  let candidate = stamp now
  pending <- doesDirectoryExist (root </> "brain/pending" </> candidate)
  staging <- doesDirectoryExist (root </> "brain" </> ("claiming-" ++ candidate))
  outputs <- listDirectory (root </> "archive")
  let used = any (isInfixOf ("." ++ candidate ++ ".")) outputs
  case pending || staging || used of
    False -> pure candidate
    True -> do
      threadDelay 1000
      freshBatchId root

-- Start every active binary before waiting: independent OS processes.
dispatch :: FilePath -> FilePath -> [String] -> IO ()
dispatch root batch names = launch names []
  where
    launch [] children = do
      results <- mapM waitForProcess children
      case all (== ExitSuccess) results of
        True -> pure ()
        False -> fail "Automaton failed; batch remains pending for retry"
    launch (name : rest) children = do
      let binary = root </> "brain/bin" </> ("auto-" ++ name)
      withCreateProcess (proc binary [root, batch]) (continue rest children)
    continue rest children _ _ _ child = launch rest (child : children)

-- Partition by source position so identical lines remain separate events.
route :: FilePath -> FilePath -> [String] -> IO ()
route root batch names = do
  selections <- mapM readSelections names
  rows <- readRows batch
  let selected = concat selections
  let accepted row = elem (position row) selected
  let rejected row = not (accepted row)
  writeBatch "stream" (filter accepted rows)
  writeBatch "archive" (filter rejected rows)
  where
    readSelections name = readJSON (batch </> (name ++ ".selected.json"))
    writeBatch folder rows = do
      let batchId = takeFileName batch
      let times = mapMaybe rowTimestamp rows
      let range = case times of
            [] -> batchId ++ "-" ++ batchId
            _ -> show (minimum times) ++ "-" ++ show (maximum times)
      let filename = range ++ "." ++ batchId ++ "." ++ folder ++ ".jsonl"
      writeLines (root </> folder </> filename) (map json rows)

rowTimestamp :: Row -> Maybe UnixMillis
rowTimestamp row = do
  value <- extract (json row)
  ATypes.parseMaybe (A.withObject "event" readTimestamp) value
  where
    readTimestamp object = object A..: "timestamp"

proceed :: FilePath -> FilePath -> IO ()
proceed root batch = do
  names <- active (batch </> "automatas.json")
  dispatch root batch names
  route root batch names
  -- Atomically retire the whole batch before deleting its original inputs.
  let finished = root </> "brain/finished" </> takeFileName batch
  renameDirectory batch finished
  removeDirectoryRecursive finished

pulse :: Brain -> IO ()
pulse = pulseUsing Nothing

pulseUsing :: Maybe [String] -> Brain -> IO ()
pulseUsing selected (Brain root gate) = withMVar gate execute
  where
    execute _ = do
      pending <- listDirectory (root </> "brain/pending")
      let paths = map ((root </> "brain/pending") </>) (sort pending)
      matching <- filterM matches paths
      case matching of
        [] -> do
          names <- case selected of
            Nothing -> active (root </> "brain/automatas/automatas.json")
            Just labels -> pure labels
          MockServices.advance root names
          batch <- claim root names
          proceed root batch
        _ -> mapM_ (proceed root) matching
    matches path = case selected of
      Nothing -> pure True
      Just names -> do
        saved <- active (path </> "automatas.json")
        pure (saved == names)

start :: Brain -> Double -> IO ThreadId
start brain bpm = do
  when (isNaN bpm || isInfinite bpm || bpm <= 0 || bpm > 60000) (fail "BPM must be in (0, 60000]")
  let interval = 60 / bpm
  forkIO (loop interval)
  where
    loop interval = do
      before <- getCurrentTime
      catch (pulse brain) report
      after <- getCurrentTime
      let elapsed = realToFrac (diffUTCTime after before)
      let delay = max 0 (interval - elapsed)
      threadDelay (floor (delay * 1000000))
      loop interval
    report :: IOException -> IO ()
    report problem = putStrLn ("Pulse: " ++ show problem)

stop :: ThreadId -> IO ()
stop = killThread

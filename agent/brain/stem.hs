{-# LANGUAGE OverloadedStrings #-}
module Stem (Brain, Automata, init, run, readState, openBrain, pulse, start, stop, status) where

import Prelude hiding (init)

import Spool
import qualified MockServices
import Control.Concurrent
import Control.Exception
import Control.Monad (when)
import Data.Char (isAlphaNum)
import Data.List (isSuffixOf, isInfixOf, sort, nub)
import Data.Time
import System.Directory
import System.Exit
import System.FilePath
import System.Process
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Aeson.Types as ATypes
import Data.Maybe (mapMaybe)

-- One Brain handle owns the pulse gate. Run one brain per agent folder.
data Brain = Brain FilePath (MVar ())

openBrain :: FilePath -> IO Brain
openBrain root = do
  absolute <- makeAbsolute root
  let folders = ["data/inbox", "data/stream", "data/archive"]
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
  binary <- doesFileExist (automatonBinaryPath root label)
  case exists && binary && takeFileName registry == "automatas" && takeFileName brainFolder == "brain" of
    False -> fail "Expected a compiled automaton in agent/brain/automatas/NAME"
    True -> do
      brain <- openBrain root
      pure (Automata brain label)

run :: Automata -> IO ()
run (Automata brain label) = pulseUsing (Just [label]) brain

readState :: Automata -> IO A.Value
readState (Automata (Brain root _) label) = do
  saved <- readJSON (automatonStatePath root label)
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
      value <- readJSON (automatonStatePath root name)
      pure (name, value)

active :: FilePath -> IO [String]
active path = do
  names <- readJSON path
  let valid name = not (null name) && all allowed name
      allowed character = isAlphaNum character || character == '-'
  case all valid names && length names == length (nub names) of
    True -> pure names
    False -> fail "Automaton names must be unique and contain only letters, digits or hyphens"

-- Snapshot completed files once; new arrivals wait for the next pulse.
freshBatchId :: FilePath -> IO String
freshBatchId root = do
  now <- getCurrentTime
  let candidate = stamp now
  outputs <- listDirectory (root </> "data/archive")
  case any (isInfixOf ("." ++ candidate ++ ".")) outputs of
    False -> pure candidate
    True -> do
      threadDelay 1000
      freshBatchId root

-- Each binary receives rows through stdin and returns selections through stdout.
dispatch :: FilePath -> String -> [Row] -> [String] -> IO [Selection]
dispatch root batch rows names = bracket (mapM launch names) stopJobs collect
  where
    launch name = do
      result <- newEmptyMVar
      let command = proc (automatonBinaryPath root name) [root, batch]
      let input = T.unpack (T.decodeUtf8 (B.toStrict (A.encode rows)))
      worker <- forkFinally (readCreateProcessWithExitCode command input) (putMVar result)
      pure (worker, result)
    stopJobs jobs = do
      mapM_ (killThread . fst) jobs
      mapM_ (readMVar . snd) jobs
    collect jobs = do
      results <- mapM (readMVar . snd) jobs
      selections <- mapM check results
      pure (concat selections)
    check (Left problem) = throwIO problem
    check (Right (ExitFailure code, _, errors)) = fail ("Automaton failed (" ++ show code ++ "): " ++ errors)
    check (Right (ExitSuccess, output, _)) =
      case A.eitherDecodeStrictText (T.pack output) of
        Left problem -> fail problem
        Right selected -> pure selected

route :: FilePath -> String -> [Row] -> [Selection] -> IO ()
route root batchId rows selected = do
  let accepted row = elem (position row) selected
  writeBatch "stream" (filter accepted rows)
  writeBatch "archive" (filter (not . accepted) rows)
  where
    writeBatch folder items = do
      let times = mapMaybe rowTimestamp items
      let range = case times of
            [] -> batchId ++ "-" ++ batchId
            _ -> show (minimum times) ++ "-" ++ show (maximum times)
      let filename = range ++ "." ++ batchId ++ "." ++ folder ++ ".jsonl"
      writeLines (root </> "data" </> folder </> filename) (map json items)

rowTimestamp :: Row -> Maybe UnixMillis
rowTimestamp row = do
  value <- extract (json row)
  ATypes.parseMaybe (A.withObject "event" readTimestamp) value
  where
    readTimestamp object = object A..: "timestamp"

pulse :: Brain -> IO ()
pulse = pulseUsing Nothing

pulseUsing :: Maybe [String] -> Brain -> IO ()
pulseUsing selected (Brain root gate) = withMVar gate execute
  where
    execute _ = do
      names <- case selected of
        Nothing -> active (root </> "brain/automatas/automatas.json")
        Just labels -> pure labels
      MockServices.advance root names
      let inbox = root </> "data/inbox"
      files <- listDirectory inbox
      let ready = sort (filter (isSuffixOf ".dump.jsonl") files)
      rows <- readRows inbox ready
      batch <- freshBatchId root
      chosen <- dispatch root batch rows names
      route root batch rows chosen
      mapM_ (removeFile . (inbox </>)) ready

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

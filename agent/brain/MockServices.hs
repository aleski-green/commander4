{-# LANGUAGE DeriveGeneric, DeriveAnyClass, OverloadedStrings #-}
module MockServices (Request(..), enqueue, advance, requests) where

import Prelude hiding (id)
import Effects
import Spool (readJSON, writeJSON, unixMillis, writeLines)
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as B
import qualified Data.Text.Encoding as T
import GHC.Generics (Generic)
import Data.List (sort)
import Data.Time (getCurrentTime)
import Control.Monad (when)
import System.Directory
import System.FilePath

data Request = Request
  { id :: RequestId
  , automaton :: String
  , service :: String
  , payload :: String
  , query :: Maybe String
  , replyEvent :: String
  } deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

-- Acceptance is a durable mock queue write, not the upstream result.
-- The request ID is supplied by the runner and is stable across batch retries.
enqueue :: FilePath -> Request -> IO Pending
enqueue root request = do
  let path = root </> "brain/mock-services/requests" </> (id request ++ ".json")
  exists <- doesFileExist path
  case exists of
    False -> writeJSON path request
    True -> do
      previous <- readJSON path
      when (previous /= request) (fail "Request ID reused with different contents")
  pure (Pending (id request) (replyEvent request))

requests :: FilePath -> IO [Request]
requests root = do
  let folder = root </> "brain/mock-services/requests"
  createDirectoryIfMissing True folder
  files <- listDirectory folder
  mapM readJSON [folder </> file | file <- sort files, takeExtension file == ".json"]

-- First later pulse starts the job. The next publishes its mock response.
-- Queries are recorded for inspection; no retrieval, LLM or bot is invoked.
advance :: FilePath -> [String] -> IO ()
advance root names = do
  jobs <- requests root
  mapM_ advanceOne (filter active jobs)
  where
    active request = elem (automaton request) names
    advanceOne request = do
      let base = root </> "brain/mock-services"
      let filename = id request ++ ".json"
      let startedPath = base </> "started" </> filename
      let responsePath = base </> "responses" </> filename
      let deliveredPath = base </> "delivered" </> filename
      delivered <- doesFileExist deliveredPath
      case delivered of
        True -> pure ()
        False -> do
          started <- doesFileExist startedPath
          case started of
            False -> writeJSON startedPath True
            True -> do
              exists <- doesFileExist responsePath
              response <- case exists of
                True -> readJSON responsePath
                False -> do
                  now <- getCurrentTime
                  let value = A.object ["mock" A..= True, "service" A..= service request,
                                        "payload" A..= payload request, "query" A..= query request]
                  let reply = Response (unixMillis now) (replyEvent request) (automaton request) (id request) value
                  writeJSON responsePath reply
                  pure reply
              let time = show (timestamp response)
              let destination = root </> "inbox" </> (time ++ "-" ++ time ++ ".mock-" ++ id request ++ ".dump.jsonl")
              let writing = destination ++ ".dump_.jsonl"
              let row = T.decodeUtf8 (B.toStrict (A.encode response))
              writeLines writing [row]
              renameFile writing destination
              writeJSON deliveredPath True

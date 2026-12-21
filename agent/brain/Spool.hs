{-# LANGUAGE DeriveGeneric, DeriveAnyClass, ScopedTypeVariables #-}
module Spool where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as B
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Text.Encoding
import Data.Time
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.List (sort)
import GHC.Generics (Generic)
import System.Directory
import System.FilePath
import Control.Exception

-- A selection identifies a source line, not its JSON value.
-- Two identical events on different lines are still two events.
data Selection = Selection { source :: FilePath, line :: Int }
  deriving (Show, Eq, Generic, A.FromJSON, A.ToJSON)

data Row = Row { position :: Selection, json :: T.Text }

extract :: A.FromJSON a => T.Text -> Maybe a
extract = A.decodeStrictText

readJSON :: A.FromJSON a => FilePath -> IO a
readJSON path = do
  bytes <- B.readFile path
  case A.eitherDecode bytes of
    Left problem -> fail (path ++ ": " ++ problem)
    Right value -> pure value

writeJSON :: A.ToJSON a => FilePath -> a -> IO ()
writeJSON path value = atomicWrite path (B.toStrict (A.encode value))

-- Write beside the destination, then publish by rename.
atomicWrite path bytes = do
  createDirectoryIfMissing True (takeDirectory path)
  let temporary = path ++ ".tmp"
  B.writeFile temporary (B.fromStrict bytes)
  renameFile temporary path

writeLines path rows = atomicWrite path (Data.Text.Encoding.encodeUtf8 (T.unlines rows))

readRows :: FilePath -> IO [Row]
readRows batch = do
  names <- listDirectory (batch </> "input")
  groups <- mapM readFileRows (sort names)
  pure (concat groups)
  where
    readFileRows name = do
      contents <- T.readFile (batch </> "input" </> name)
      let rows = zipWith (makeRow name) [1..] (T.lines contents)
      pure rows
    makeRow name number value = Row (Selection name number) value

-- JSON events carry integer milliseconds since the Unix epoch.
type UnixMillis = Integer

unixMillis :: UTCTime -> UnixMillis
unixMillis time = floor (utcTimeToPOSIXSeconds time * 1000)

stamp :: UTCTime -> String
stamp time = show (unixMillis time)

automatonStatePath :: FilePath -> String -> FilePath
automatonStatePath root name =
  root </> "brain/automatas" </> name </> (name ++ ".state.json")

automatonBinaryPath :: FilePath -> String -> FilePath
automatonBinaryPath root name =
  root </> "brain/automatas" </> name </> "compiled" </> ("auto-" ++ name)

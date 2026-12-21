module Demo (publishMock) where
import qualified Data.Text.IO as T
import Data.Time
import Spool (stamp)
import System.IO (openTempFile, hClose)
import System.Directory
import System.FilePath
import qualified TOML as Toml
import qualified TOML.Parser as Toml
import qualified Data.Map.Strict as M
import qualified Data.Text as Text

-- Producers write .dump_.jsonl, close it, then rename to .dump.jsonl.
publishMock :: FilePath -> IO ()
publishMock root = do
  contents <- T.readFile (root </> "dump.mocks.toml")
  case Toml.parseTOML "dump.mocks.toml" contents of
    Right (Toml.Table fields) -> publish fields ["mixed_batch", "archive_only"]
    _ -> fail "Invalid dump.mocks.toml"
  where
    publish _ [] = pure ()
    publish fields (name : rest) = do
      case M.lookup (Text.pack name) fields of
        Just (Toml.String rows) -> do
          now <- getCurrentTime
          let origin = name ++ "-" ++ stamp now
          let filename = "1797724800000-1797724802000." ++ origin
          (temporary, handle) <- openTempFile (root </> "inbox") (filename ++ "-")
          let writing = temporary ++ ".dump_.jsonl"
          let ready = temporary ++ ".dump.jsonl"
          renameFile temporary writing
          T.hPutStr handle rows
          hClose handle
          renameFile writing ready
        _ -> fail ("Missing mock: " ++ name)
      publish fields rest

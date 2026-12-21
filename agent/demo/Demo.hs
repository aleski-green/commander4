module Demo (publishMock, printJSON) where
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as Text
import Data.Foldable (toList)
import Data.List (intercalate)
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
  contents <- T.readFile (root </> "demo/dump.mocks.toml")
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
          (temporary, handle) <- openTempFile (root </> "data/inbox") (filename ++ "-")
          let writing = temporary ++ ".dump_.jsonl"
          let ready = temporary ++ ".dump.jsonl"
          renameFile temporary writing
          T.hPutStr handle rows
          hClose handle
          renameFile writing ready
        _ -> fail ("Missing mock: " ++ name)
      publish fields rest

-- Presentation only: Aeson still handles JSON strings, numbers and escaping.
printJSON :: A.ToJSON a => a -> IO ()
printJSON value = putStrLn (pretty 0 (A.toJSON value))
  where
    pretty level (A.Object fields) = block level "{" "}" (map (field level) (KeyMap.toList fields))
    pretty level (A.Array items) = block level "[" "]" (map (pretty (level + 1)) (toList items))
    pretty _ scalar = Text.unpack (Text.decodeUtf8 (BL.toStrict (A.encode scalar)))
    field level (key, item) = pretty level (A.String (Key.toText key)) ++ ": " ++ pretty (level + 1) item
    block _ opening closing [] = opening ++ closing
    block level opening closing items =
      let indent = replicate (2 * (level + 1)) ' '
          ending = replicate (2 * level) ' '
      in opening ++ "\n" ++ indent ++ intercalate (",\n" ++ indent) items ++ "\n" ++ ending ++ closing

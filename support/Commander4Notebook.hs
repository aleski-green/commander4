{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Optional IHaskell adapter; Commander4 itself has no notebook dependency.
module Commander4Notebook (module Commander4, enableNotebookOutput, notebookPrompt) where

import Commander4
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified TOML as Toml
import qualified TOML.Parser as Toml
import IHaskell.Display (IHaskellDisplay(..), markdown)

instance IHaskellDisplay Result where
  display = display . markdown . resultMarkdown

instance IHaskellDisplay (Output a) where
  display = display . markdown . resultMarkdown

-- | Render the final cell value once. Bound values retain their typed payload.
enableNotebookOutput :: IO Config
enableNotebookOutput = quiet <$> loadConfig "config.toml"

-- Read on every call so edited prompts need no kernel restart.
notebookPrompt :: String -> IO String
notebookPrompt key = do
  raw <- T.readFile "notebook.toml"
  table <- either (fail . show) pure (Toml.parseTOML "notebook.toml" raw)
  case table of
    Toml.Table fields -> case M.lookup (T.pack key) fields of
      Just (Toml.String value) -> pure (T.unpack value)
      Just _ -> fail ("notebook.toml: expected text for " ++ key)
      Nothing -> fail ("notebook.toml: missing prompt " ++ key)
    _ -> fail "notebook.toml: expected named prompts"

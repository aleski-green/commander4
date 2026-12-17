{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Optional IHaskell adapter; Commander4 itself has no notebook dependency.
module Commander4Notebook (module Commander4, enableNotebookOutput) where

import Commander4
import IHaskell.Display (IHaskellDisplay(..), markdown)

instance IHaskellDisplay Result where
  display = display . markdown . resultMarkdown

instance IHaskellDisplay (Output a) where
  display = display . markdown . resultMarkdown

-- | Render the final cell value once. Bound values retain their typed payload.
enableNotebookOutput :: IO Config
enableNotebookOutput = quiet <$> loadConfig "prompts.toml"

module Main where
import Commander4
main :: IO ()
main = do
  cfg <- loadConfig "prompts.toml"
  let runcmd command input = run cfg command input
  let brief = call <+> trim 100 <+> format "markdown"
  result <- runcmd brief "Explain Haskell types."
  _ <- runcmd (export "results/example.md") result
  pure ()

module Main where
import Commander4
main :: IO ()
main = do
  cfg <- loadConfig "prompts.toml"
  let brief = call <+> trim 100 <+> format "markdown"
  result <- run cfg brief "Explain Haskell types."
  _ <- run cfg (export "results/example.md") result
  pure ()

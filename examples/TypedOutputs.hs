module Main where

import Commander4
import Control.Exception (try)

newtype Project = Project { projectName :: String } deriving (Eq, Show)

decodeProject :: Json -> Either String Project
decodeProject (JObject fields) = case lookup "name" fields of
  Just (JString name) | not (null name) -> Right (Project name)
  _ -> Left "Expected a nonempty project name"
decodeProject _ = Left "Expected a JSON object"

schema :: String
schema = "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}},\"required\":[\"name\"],\"additionalProperties\":false}"

main :: IO ()
main = do
  outcome <- try workflow :: IO (Either CommanderError ())
  either (putStrLn . ("Commander4 failed: " ++) . show) pure outcome

workflow :: IO ()
workflow = do
  decision <- answer "Is 2 + 2 equal to 4?"
  case value decision of
    Just True -> putStrLn "yes"
    Just False -> putStrLn "no"
    Nothing -> putStrLn "uncertain"
  rub <- rubric 3 "A local reading tracker that adds books and records completion."
  review <- judge rub <+> trim 200 <+> format "markdown"
  assessment <- review (toResult "Adding books works and is tested. Completion is not implemented.")
  print (totalScore (value assessment))
  mapM_ (print . verdict) (judgments (judgment (value assessment)))
  raw <- jeff schema "Project name: Reading Tracker"
  case decodeOutput decodeProject raw of
    Left err -> putStrLn ("Invalid project: " ++ err)
    Right project -> print (projectName (value project))
  receipt <- export "results/typed-assessment.json" assessment
  print (writtenPath (value receipt), writtenBytes (value receipt))

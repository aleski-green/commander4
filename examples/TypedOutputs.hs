{-# LANGUAGE DeriveGeneric, DeriveAnyClass, TypeApplications #-}
module Main where

import Commander4
import Control.Exception (try)
import Data.Scientific (scientific)
import qualified Data.Aeson as A
import GHC.Generics (Generic)

data Project = Project { projectName :: String, homepage :: Maybe String, features :: [String] }
  deriving (Eq, Show, Generic, A.FromJSON, ToJSONSchema)

main :: IO ()
main = do
  outcome <- try workflow :: IO (Either CommanderError ())
  either (putStrLn . ("Commander4 failed: " ++) . show) pure outcome

workflow :: IO ()
workflow = do
  let transaction = JObject
        [ ("amount", JNumber (scientific 123456789012345678901 (-4)))
        , ("transactionId", JString "900021124124121213")
        ]
  putStrLn (encodeJSON transaction)
  print (parseJSON (encodeJSON transaction) == Right transaction)
  cfg <- loadConfig "config.toml"
  let runcmd command input = run cfg command input
  decision <- runcmd answer "Is 2 + 2 equal to 4?"
  case value decision of
    Just True -> putStrLn "yes"
    Just False -> putStrLn "no"
    Nothing -> putStrLn "uncertain"
  rub <- runcmd (rubric 3) "A local reading tracker that adds books and records completion."
  let review = judge rub <+> trim 200 <+> format "markdown"
  assessment <- runcmd review (toResult "Adding books works and is tested. Completion is not implemented.")
  let rating :: Scientific
      rating = totalScore (value assessment)
  print rating
  mapM_ (print . verdict) (judgments (judgment (value assessment)))
  projectSchema <- either fail pure (schemaFor @Project)
  putStrLn (encodeJSON projectSchema)
  project <- runcmd (jeffAs @Project) "Project name: Reading Tracker. Homepage unknown; no features specified."
  print (projectName (value project), homepage (value project), features (value project))
  receipt <- runcmd (export "results/typed-assessment.json") assessment
  print (writtenPath (value receipt), writtenBytes (value receipt))

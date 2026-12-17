{-# LANGUAGE ScopedTypeVariables #-}
import Commander4
import Control.Exception (try)
import Control.Monad (unless, forM_, void)
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Data.Scientific (scientific)
import System.Directory hiding (executable)
import System.Environment

check label ok = unless ok (error label) >> putStrLn ("PASS: " ++ label)
valid s x = isRight (validate (jeff s) (toResult x))

main = do
  let object = "{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"}},\"required\":[\"name\"],\"additionalProperties\":false}"
      nested = "{\"type\":\"object\",\"properties\":{\"users\":{\"type\":\"array\",\"items\":" ++ object ++ "}},\"required\":[\"users\"]}"
      cases =
        [ ("required string",object,"{\"name\":\"Ada\"}",True)
        , ("missing property",object,"{}",False)
        , ("wrong property type",object,"{\"name\":false}",False)
        , ("additional property",object,"{\"name\":\"Ada\",\"extra\":1}",False)
        , ("wrong root type",object,"[]",False)
        , ("nested array",nested,"{\"users\":[{\"name\":\"Ada\"}]}",True)
        , ("nested violation",nested,"{\"users\":[{\"name\":false}]}",False)
        , ("nullable", "{\"type\":[\"string\",\"null\"]}","null",True)
        , ("nullable wrong type", "{\"type\":[\"string\",\"null\"]}","1",False)
        , ("enum", "{\"enum\":[\"low\",\"high\"]}","\"medium\"",False)
        , ("const", "{\"const\":3}","4",False)
        , ("integer", "{\"type\":\"integer\"}","1.5",False)
        , ("integer decimal", "{\"type\":\"integer\"}","1.0",True)
        , ("number bounds", "{\"minimum\":1,\"exclusiveMaximum\":3}","3",False)
        , ("decimal multiple", "{\"multipleOf\":0.1}","0.3",True)
        , ("wrong multiple", "{\"multipleOf\":0.1}","0.31",False)
        , ("exact number comparison", "{\"const\":9007199254740993}","9007199254740992",False)
        , ("string length", "{\"minLength\":2,\"maxLength\":3}","\"x\"",False)
        , ("Unicode length", "{\"minLength\":1,\"maxLength\":1}","\"🌍\"",True)
        , ("array bounds", "{\"minItems\":1,\"maxItems\":2}","[]",False)
        , ("unique items", "{\"uniqueItems\":true}","[1,1.0]",False)
        , ("tuple items", "{\"prefixItems\":[{\"type\":\"string\"}],\"items\":false}","[\"x\",2]",False)
        , ("contains count", "{\"contains\":{\"type\":\"integer\"},\"minContains\":2}","[1,\"x\"]",False)
        , ("object bounds", "{\"maxProperties\":1}","{\"a\":1,\"b\":2}",False)
        , ("schema for extra properties", "{\"additionalProperties\":{\"type\":\"integer\"}}","{\"x\":false}",False)
        , ("property names", "{\"propertyNames\":{\"maxLength\":2}}","{\"long\":1}",False)
        , ("dependent required", "{\"dependentRequired\":{\"a\":[\"b\"]}}","{\"a\":1}",False)
        , ("dependent schema", "{\"dependentSchemas\":{\"a\":{\"required\":[\"b\"]}}}","{\"a\":1}",False)
        , ("anyOf", "{\"anyOf\":[{\"type\":\"string\"},{\"type\":\"null\"}]}","false",False)
        , ("oneOf ambiguity", "{\"oneOf\":[{\"type\":\"number\"},{\"type\":\"integer\"}]}","1",False)
        , ("allOf", "{\"allOf\":[{\"minimum\":2},{\"maximum\":4}]}","1",False)
        , ("not", "{\"not\":{\"const\":1}}","1",False)
        , ("conditional", "{\"if\":{\"type\":\"string\"},\"then\":{\"minLength\":2},\"else\":false}","1",False)
        , ("true schema", "true","false",True)
        , ("false schema", "false","null",False)
        , ("duplicate response keys",object,"{\"name\":\"x\",\"name\":\"y\"}",False)
        , ("local reference", "{\"$defs\":{\"name\":{\"type\":\"string\"}},\"$ref\":\"#/$defs/name\"}","1",False)
        , ("escaped reference", "{\"$defs\":{\"a/b~c\":{\"type\":\"string\"}},\"$ref\":\"#/$defs/a~1b~0c\"}","\"x\"",True)
        , ("recursive reference", "{\"type\":[\"object\",\"null\"],\"properties\":{\"next\":{\"$ref\":\"#\"}}}","{\"next\":{\"next\":null}}",True)
        , ("reference through allOf", "{\"$defs\":{\"n\":{\"type\":\"integer\"}},\"allOf\":[{\"$ref\":\"#/$defs/n\"},{\"minimum\":2}]}","1",False)
        ]
  forM_ cases $ \(label,s,x,expected) -> check ("schema " ++ label) (valid s x == expected)
  let invalidSchemas =
        [ "null", "[]", "{\"type\":\"strng\"}", "{\"type\":[]}", "{\"required\":\"name\"}"
        , "{\"required\":[\"x\",\"x\"]}", "{\"properties\":[]}", "{\"properties\":{\"x\":3}}"
        , "{\"enum\":[]}", "{\"enum\":[1,1.0]}", "{\"minLength\":-1}", "{\"minItems\":1.5}"
        , "{\"minItems\":1e100}", "{\"minItems\":1.00000000000000001}", "{\"multipleOf\":0}"
        , "{\"allOf\":[]}", "{\"items\":[]}", "{\"additionalProperties\":3}", "{\"required\":[1]}"
        , "{\"pattern\":\"[\"}", "{\"format\":\"email\"}", "{\"unevaluatedProperties\":false}"
        , "{\"$ref\":\"https://example.test/schema\"}", "{\"$ref\":\"#/missing\"}"
        , "{\"$ref\":\"#\",\"type\":\"string\"}", "{\"$schema\":\"http://json-schema.org/draft-07/schema#\"}"
        , "{\"default\":{},\"minLenght\":3}", "{\"type\":\"string\",\"type\":\"number\"}"
        ]
  forM_ invalidSchemas $ \s -> check ("schema preflight rejects " ++ s) (isLeft (schema (jeff s)))
  check "nested error includes instance path" $ case validate (jeff nested) (toResult "{\"users\":[{\"name\":false}]}") of
    Left e -> "#/users/0/name" `isInfixOf` e
    _ -> False
  check "composed Jeff validates even on the right" (isLeft (validate (call <+> jeff object) (toResult "{}")))
  check "composed Jeff keeps JSON type" (isRight (validate (jeff object <+> format "markdown") (toResult "{\"name\":\"Ada\"}")))
  root <- getCurrentDirectory
  let dir = root ++ "/.build/tests/schema"
      logs = readFile (dir ++ "/calls.jsonl") >>= \s -> length s `seq` pure (lines s)
  createDirectoryIfMissing True dir
  writeFile (dir ++ "/calls.jsonl") ""
  setEnv "SIMPLE_TEST_DIR" dir
  setEnv "SIMPLE_MODE" "schema"
  setEnv "SCHEMA_RESPONSE" "{}"
  cfg <- quiet . configure defaults {executable=Just (root ++ "/tests/fake_codex.py")} <$> loadConfig "prompts.toml"
  before <- logs
  badSchema <- try (run cfg (jeff "{\"pattern\":\"x\"}") "x") :: IO (Either CommanderError (Output Json))
  after <- logs
  check "bad schema fails before subprocess" (before == after && case badSchema of Left (ConfigurationError _) -> True; _ -> False)
  chat <- session
  badOutput <- try (run cfg (inSession chat (jeff object)) "x") :: IO (Either CommanderError (Output Json))
  sid <- sessionId chat
  check "bad output raises InvalidResult and retains session" (sid /= Nothing && case badOutput of Left (InvalidResult e) -> "name" `isInfixOf` e; _ -> False)
  setEnv "SCHEMA_RESPONSE" "{\"name\":\"Ada\"}"
  good <- run cfg (inSession chat (jeff object <+> trim 20)) "try again"
  sid2 <- sessionId chat
  check "valid retry uses same session and keeps history" (sid == sid2 && "resume" `isInfixOf` show (origin good))
  let numericSchema = "{\"type\":\"object\",\"properties\":{\"transactionId\":{\"const\":900021124124121213},\"amount\":{\"type\":\"number\"}},\"required\":[\"transactionId\",\"amount\"],\"additionalProperties\":false}"
      numericResponse = "{\"transactionId\":900021124124121213,\"amount\":0.12345678901234567890123456789}"
      exactPayload = JObject [("transactionId", JNumber 900021124124121213), ("amount", JNumber (scientific 12345678901234567890123456789 (-29)))]
  setEnv "SCHEMA_RESPONSE" numericResponse
  forM_ [jeff numericSchema, jsonify] $ \command -> do
    result <- run cfg command "Return the transaction"
    check "JSON command returns exact numeric payload" (value result == exactPayload)
    check "returned JSON payload re-encodes without rounding" (parseJSON (encodeJSON (value result)) == parseJSON (encodeJSON exactPayload))
  check "Jeff rejects adjacent large transaction ID" (not (valid numericSchema "{\"transactionId\":900021124124121212,\"amount\":1}"))
  let path = dir ++ "/protected.txt"
  writeFile path "unchanged"
  setEnv "SCHEMA_RESPONSE" "{}"
  blocked <- try (void (run cfg (jeff object <+> update path) "change")) :: IO (Either CommanderError ())
  contents <- readFile path
  check "invalid Jeff cannot commit file edits" (isLeft blocked && contents == "unchanged")
  setEnv "SIMPLE_MODE" "schema-trim"
  corrected <- try (run cfg (jeff object <+> trim 3) "shorten") :: IO (Either CommanderError (Output Json))
  check "trim correction is schema validated" (case corrected of Left (InvalidResult _) -> True; _ -> False)
  putStrLn "ALL_SCHEMA_CHECKS_OK"

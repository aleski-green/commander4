{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE TypeApplications #-}
import Commander4
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.ByteString.Lazy.Char8 as B
import GHC.Generics (Generic)
import Control.Exception (try)
import Control.Monad (unless, forM_, void)
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Data.Scientific (scientific)
import System.Directory hiding (executable)
import System.Environment

check label ok = unless ok (error label) >> putStrLn ("PASS: " ++ label)
valid s x = isRight (validate (jeff s) (toResult x))

data Link = Link { title :: String, enabled :: Bool }
  deriving (Eq, Show, Generic, A.ToJSON, A.FromJSON, ToJSONSchema)
data Brief = Brief { primary :: Maybe Link, links :: [Link], count :: Integer, amount :: Scientific }
  deriving (Eq, Show, Generic, A.ToJSON, A.FromJSON, ToJSONSchema)
data Positive = Positive { positive :: Integer }
  deriving (Eq, Show, Generic, ToJSONSchema)
instance A.FromJSON Positive where
  parseJSON = A.withObject "Positive" $ \o -> do
    n <- o A..: K.fromString "positive"
    if n > 0 then pure (Positive n) else fail "Must be positive"
data Scoped = Scoped deriving (Show, Generic, A.FromJSON)
instance ToJSONSchema Scoped where
  toJSONSchema _ = schemaValue "{\"type\":\"object\",\"properties\":{\"a\":{\"$defs\":{\"Item\":{\"type\":\"string\"}},\"$ref\":\"#/$defs/Item\"},\"b\":{\"$defs\":{\"Item\":{\"type\":\"boolean\"}},\"$ref\":\"#/$defs/Item\"}},\"default\":{\"$ref\":\"literal data\"}}"
data Broken = Broken deriving (Show, Generic, A.FromJSON)
instance ToJSONSchema Broken where
  toJSONSchema _ = schemaValue "{\"type\":\"object\",\"properties\":{\"x\":{\"$ref\":\"#/missing\"}}}"
data Cycle = Cycle
instance ToJSONSchema Cycle where
  toJSONSchema _ = schemaValue "{\"type\":\"object\",\"properties\":{\"next\":{\"$ref\":\"#\"}}}"
schemaValue = either error id . A.eitherDecode . B.pack
jsonText = B.unpack . A.encode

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
  cfg <- quiet . configure defaults {executable=Just (root ++ "/tests/fake_codex.py")} <$> loadConfig "config.toml"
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
  typeSchemas cfg logs dir
  putStrLn "ALL_SCHEMA_CHECKS_OK"

typeSchemas cfg logs dir = do
  spec <- either fail pure (schemaFor @Brief)
  let absent = Brief Nothing [] 900021124124121213 (scientific 123456789012345678901 (-21))
      present = Brief (Just (Link "Demo" True)) [Link "Pricing" False] 2 0.75
      accepts = valid spec
  check "type schema resolves nested refs" (not ("\"$ref\"" `isInfixOf` encodeJSON spec))
  check "type schema handles Nothing and empty list" (validate (jeffAs @Brief) (toResult (jsonText absent)) == Right absent)
  check "type schema handles Just and populated list" (validate (jeffAs @Brief) (toResult (jsonText present)) == Right present)
  forM_ [ ("missing nullable field", "{\"links\":[],\"count\":1,\"amount\":1}")
        , ("wrong nested bool", "{\"primary\":{\"title\":\"Demo\",\"enabled\":1},\"links\":[],\"count\":1,\"amount\":1}")
        , ("wrong list item", "{\"primary\":null,\"links\":[false],\"count\":1,\"amount\":1}")
        , ("fractional integer", "{\"primary\":null,\"links\":[],\"count\":1.5,\"amount\":1}")
        , ("additional field", "{\"primary\":null,\"links\":[],\"count\":1,\"amount\":1,\"extra\":1}")
        ] $ \(label,raw) -> check ("type schema rejects " ++ label) (not (accepts (raw :: String)))
  scoped <- either fail pure (schemaFor @Scoped)
  check "nested definition names stay scoped" (valid scoped ("{\"a\":\"x\",\"b\":true}" :: String) && not (valid scoped ("{\"a\":true,\"b\":\"x\"}" :: String)))
  check "schema annotation data is preserved" ("literal data" `isInfixOf` encodeJSON scoped)
  check "scalar root rejected" (isLeft (schemaFor @String))
  check "unresolved reference rejected" (isLeft (schemaFor @Broken))
  check "finite recursive reference rejected" (isLeft (schemaFor @Cycle))
  check "typed decoder adds domain validation" (isLeft (validate (jeffAs @Positive) (toResult ("{\"positive\":0}" :: String))))
  check "typed decoder validates right component" (isLeft (validate (call <+> jeffAs @Positive) (toResult ("{\"positive\":0}" :: String))))
  check "info reports concrete output type" ("Output Brief" `isInfixOf` text (info cfg (jeffAs @Brief)))
  setEnv "SIMPLE_MODE" "schema"
  before <- logs
  invalid <- try (run cfg (jeffAs @Broken) ("x" :: String)) :: IO (Either CommanderError (Output Broken))
  after <- logs
  check "derived schema fails before subprocess" (isLeft invalid && before == after)
  setEnv "SCHEMA_RESPONSE" (jsonText absent)
  chat <- session
  result <- run cfg (inSession chat (jeffAs @Brief <+> trim 100 <+> format "markdown")) ("extract" :: String)
  afterTyped <- logs
  check "typed composed call returns exact Haskell payload" (value result == absent && length afterTyped == length after + 1)
  result2 <- run cfg (inSession chat (jeffAs @Brief)) result
  check "typed call resumes with history" (value result2 == absent && "resume" `isInfixOf` show (origin result2))
  setEnv "SIMPLE_MODE" "typed-trim"
  trimChat <- session
  beforeTrim <- logs
  shortened <- run cfg (inSession trimChat (jeffAs @Link <+> trim 3)) ("extract" :: String)
  afterTrim <- logs
  check "typed trim retries in same session and decodes final value" (value shortened == Link "Demo" True && length afterTrim == length beforeTrim + 2 && "resume" `isInfixOf` last afterTrim)
  setEnv "SIMPLE_MODE" "schema"
  setEnv "SCHEMA_RESPONSE" "{\"positive\":0}"
  let path = dir ++ "/typed-protected.txt"
  writeFile path "unchanged"
  rejected <- try (void (run cfg (inSession chat (jeffAs @Positive <+> update path)) ("change" :: String))) :: IO (Either CommanderError ())
  contents <- readFile path
  sid <- sessionId chat
  check "typed decoding failure keeps session and prevents edits" (sid /= Nothing && contents == "unchanged" && case rejected of Left (InvalidResult _) -> True; _ -> False)

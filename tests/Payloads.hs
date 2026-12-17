{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
import Commander4
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson as A
import GHC.Generics (Generic)
import Control.Exception
import Control.Monad
import Data.List (isInfixOf)
import Data.Scientific (scientific)
import qualified Data.ByteString as BS
import System.Environment
import System.Directory hiding (executable)

check label good = unless good (error label) >> putStrLn ("PASS: " ++ label)
reject label action = do
  result <- try (void action) :: IO (Either CommanderError ())
  check label (either (const True) (const False) result)

newtype Project = Project { projectName :: String } deriving (Eq, Show)
decodeProject (JObject fields) = case lookup "name" fields of
  Just (JString name) | not (null name) -> Right (Project name)
  _ -> Left "Expected project name"
decodeProject _ = Left "Expected project object"

data SampleAction = SampleAction { label :: String, isDemo :: Bool }
  deriving (Show, Generic, A.ToJSON)
data SampleWebsite = SampleWebsite { url :: String, primaryAction :: SampleAction, tags :: [String] }
  deriving (Show, Generic, A.ToJSON)

main = do
  root <- getCurrentDirectory
  let dir=root++"/.build/tests/payloads"
      opts=defaults {executable=Just(root++"/tests/fake_codex.py")}
      mode=setEnv "SIMPLE_MODE"
      schema="{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"active\":{\"type\":\"boolean\"}},\"required\":[\"name\",\"active\"],\"additionalProperties\":false}"
  createDirectoryIfMissing True dir
  setEnv "SIMPLE_TEST_DIR" dir
  cfg <- quiet . configure opts <$> loadConfig "config.toml"
  do
    mode "normal"
    reply <- run cfg call "hello"
    check "reply payload and provenance" (replyText(value reply)==text reply && not(null(origin reply)))
    rendered <- run cfg (format "markdown") "hello"
    check "format payload" (formatName(value rendered)=="markdown")
    let context="Start here\nFinish  books\n"
    mode "selection"
    selected <- run cfg (cherrypicker context) "finishing"
    check "selection is source-verified" (map excerptText (excerpts(value selected))==["Finish  books"] && map (rowNumber . start) (excerpts(value selected))==[2])
    let combined = cherrypicker context <+> format "markdown"
    selected2 <- run cfg combined (toResult "finishing")
    check "composition preserves Selection" (value selected2==value selected)
    mode "bad-selection"; reject "reject fabricated excerpt" (run cfg (cherrypicker context) "x")
    mode "bad-coordinates"; reject "reject invalid coordinates" (run cfg (cherrypicker context) "x")
    mode "json"
    j <- run cfg jsonify "project"
    j2 <- run cfg (jeff schema) "project"
    check "JSON commands return ASTs" (value j==value j2 && value j==JObject [("name",JString "Reading Tracker"),("active",JBool True)])
    inferred <- either fail pure (schemaFromExample (A.object [(AK.fromString "name", A.toJSON ("Example" :: String)), (AK.fromString "active", A.Bool False)]))
    inferredResult <- run cfg (jeff inferred) "project"
    check "inferred schema works through codex output-schema" (value inferredResult == value j)
    nested <- either fail pure (schemaFromExample (SampleWebsite "https://example.test/" (SampleAction "Book a demo" True) ["marketing"]))
    let accepts source = either (const False) (const True) (validate (jeff nested) (toResult source))
    check "inferred nested record accepts different values and empty result arrays" (accepts "{\"url\":\"https://other.test/\",\"primaryAction\":{\"label\":\"Download\",\"isDemo\":false},\"tags\":[]}")
    check "inferred schema enforces nested boolean" (not (accepts "{\"url\":\"x\",\"primaryAction\":{\"label\":\"Demo\",\"isDemo\":\"yes\"},\"tags\":[\"x\"]}"))
    check "inferred schema requires observed fields" (not (accepts "{\"url\":\"x\",\"primaryAction\":{\"label\":\"Demo\"},\"tags\":[]}"))
    check "inferred schema rejects extra nested fields" (not (accepts "{\"url\":\"x\",\"primaryAction\":{\"label\":\"Demo\",\"isDemo\":true,\"extra\":1},\"tags\":[]}"))
    check "inferred schema enforces array items" (not (accepts "{\"url\":\"x\",\"primaryAction\":{\"label\":\"Demo\",\"isDemo\":true},\"tags\":[1]}"))
    let fromJSON source = case A.eitherDecodeStrict' (BS.pack (map (fromIntegral . fromEnum) source)) :: Either String A.Value of
          Left err -> Left err
          Right value -> schemaFromExample value
    forM_ [("null", "{\"x\":null}"), ("empty array", "{\"x\":[]}"), ("mixed array", "{\"x\":[true,\"yes\"]}"), ("different object shapes", "{\"x\":[{\"a\":true},{\"b\":true}]}"), ("non-object root", "42")] $ \(label,source) ->
      check ("schema inference rejects ambiguous " ++ label) (either (const True) (const False) (fromJSON source))
    numeric <- either fail pure (fromJSON "{\"numbers\":[900021124124121213,0.25]}")
    check "inferred numbers stay general and exact" (either (const False) (const True) (validate (jeff numeric) (toResult "{\"numbers\":[0.1234567890123456789,1e400]}")))
    case decodeOutput decodeProject j of
      Left err -> error err
      Right typed -> check "domain ADT decoding keeps provenance" (value typed==Project "Reading Tracker" && origin typed==origin j)
    check "domain decoder rejects wrong shape" (either (const True) (const False) (decodeOutput decodeProject ("[]"::String)))
    mode "normal"
    reject "jsonify rejects non-JSON" (run cfg jsonify "bad")
    reject "jeff rejects non-JSON" (run cfg (jeff schema) "bad")
    let badJson = jsonify <+> format "markdown"
    reject "combined JSON validation" (run cfg badJson (toResult "bad"))
    mode "act"
    action <- run cfg act "list files"
    check "action status/check ADTs" (actionStatus(value action)==Done && map checkOutcome (actionChecks(value action))==[Passed])
    check "action markdown" ("| Check | Outcome | Evidence |" `isInfixOf` resultMarkdown action)
    let c = act <+> trim 100 <+> format "markdown"
    report <- run cfg c (toResult "list")
    check "composition preserves ActionReport" (actionStatus(value report)==Done)
    mode "bad-report"; reject "reject unknown action status" (run cfg act "bad")
    mode "make"
    program <- run cfg make "hello"
    check "program artifacts/run/checks" (programStatus(value program)==Partial && map artifactPath (artifacts(value program))==["Hello.hs"] && map checkOutcome(programChecks(value program))==[NotRun])
    check "program markdown" ("Hello.hs (haskell)" `isInfixOf` resultMarkdown program)
    let path=dir++"/file.txt"
    writeFile path "héllo"
    loaded <- run cfg (load path) ""
    check "loaded file has path/content" (loadedPath(value loaded)==path && loadedContent(value loaded)=="héllo")
    saved <- run cfg (export (dir++"/copy.txt")) loaded
    count <- BS.length <$> BS.readFile (writtenPath(value saved))
    check "export receipt counts UTF8 bytes" (writeMode(value saved)==Exported Plain && writtenBytes(value saved)==count && count==6)
    html <- run cfg (export (dir++"/page.html")) loaded
    count <- BS.length <$> BS.readFile (writtenPath(value html))
    check "HTML receipt counts actual saved bytes" (writtenBytes(value html)==count && count>6)
    mode "normal"
    updated <- run cfg (update path) "replace"
    appended <- run cfg (append path) "append"
    check "file write receipts" (writeMode(value updated)==Replaced && writeMode(value appended)==Appended && writtenBytes(value appended)==35)
    let edit = update path <+> trim 20
    edited <- run cfg edit (toResult "replace")
    check "combined edit retains receipt" (writeMode(value edited)==Replaced && writtenPath(value edited)==path)
    saveOrigin (dir++"/json.origin") j
    restored <- loadOrigin (dir++"/json.origin")
    check "typed origin roundtrip" (origin restored==origin j && either (const False) ((==Project "Reading Tracker") . value) (decodeOutput decodeProject restored))
    let description = info cfg make
    check "info has typed formatted output" ("Output ProgramReport" `isInfixOf` text description)
    writeFile path "Old text with many words exceeding a three word limit."
    mode "normal"
    appendedAgain <- run cfg (append path <+> trim 3) "append"
    check "append validates new text before commit; receipt describes whole file" (writtenBytes (value appendedAgain) > 30)
    beforeBad <- readFile path
    mode "bad-answer"
    reject "invalid typed edit cannot write" (run cfg (answer <+> update path) "replace")
    afterBad <- readFile path
    check "failed validation preserves file" (beforeBad == afterBad)
    check "pure validation cannot forge a write receipt" (either (const True) (const False) (validate (export "never-written.txt") (toResult "fake")))
    check "smart count rejects zero" (either (const True) (const False) (mkCount 0))
    check "smart word limit rejects negative" (either (const True) (const False) (mkWordLimit (-1)))
    check "nested JSON duplicate rejected" (either (const True) (const False) (parseJSON "{\"x\":{\"k\":1,\"k\":2}}"))
    check "JSON Unicode roundtrip" (parseJSON (encodeJSON (JString "héllo 🌍\n")) == Right (JString "héllo 🌍\n"))
    let numericCases =
          [ ("large positive integer", "900021124124121213", 900021124124121213)
          , ("large negative integer", "-900021124124121213", -900021124124121213)
          , ("precise decimal", "0.12345678901234567890123456789", scientific 12345678901234567890123456789 (-29))
          , ("large exponent", "1e4000", scientific 1 4000)
          , ("small exponent", "1e-4000", scientific 1 (-4000))
          ]
    forM_ numericCases $ \(label,source,expected) -> do
      check ("exact JSON number: " ++ label) (parseJSON source == Right (JNumber expected))
      check ("exact JSON roundtrip: " ++ label) (parseJSON (encodeJSON (JNumber expected)) == Right (JNumber expected))
    check "Scientific decimal addition" (JNumber (0.1 + 0.2) == JNumber 0.3)
    check "quoted IDs retain leading zeros" (parseJSON "{\"transactionId\":\"00900021124124121213\"}" == Right (JObject [("transactionId",JString "00900021124124121213")]))
    forM_ ["NaN", "Infinity", "-Infinity"] $ \invalid ->
      check ("non-JSON number rejected: " ++ invalid) (either (const True) (const False) (parseJSON invalid))
    let fractionalCoordinate = "{\"excerpts\":[{\"start\":{\"row\":1.00000000000000001,\"word\":1},\"end\":{\"row\":1,\"word\":1},\"text\":\"hello\"}]}"
    check "coordinate cannot round a fractional value into an integer" (either (const True) (const False) (validate (cherrypicker "hello") (toResult fractionalCoordinate)))
    check "JSON trailing content rejected" (either (const True) (const False) (parseJSON "true false"))
    beforeInspect <- readFile (dir++"/calls.jsonl") >>= \x -> length x `seq` pure x
    let direct = format "markdown" <+> trim 100
    check "pure prompt preserves user placeholders" (either (const False) (isInfixOf "{{input}}") (prompt cfg direct "literal {{input}}"))
    check "pure inspection includes validator implementation" ("validate ::" `isInfixOf` text (info cfg direct))
    afterInspect <- readFile (dir++"/calls.jsonl")
    check "inspection and prompt generation make no calls" (beforeInspect == afterInspect)
  putStrLn "ALL_PAYLOADS_OK"

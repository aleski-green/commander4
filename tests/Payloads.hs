{-# LANGUAGE ScopedTypeVariables #-}
import Commander4
import Control.Exception
import Control.Monad
import Data.List (isInfixOf)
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

main = do
  root <- getCurrentDirectory
  let dir=root++"/.build/tests/payloads"
      opts=defaults {configFile=Just(root++"/prompts.toml"), executable=Just(root++"/tests/fake_codex.py")}
      mode=setEnv "SIMPLE_MODE"
      schema="{\"type\":\"object\",\"properties\":{\"name\":{\"type\":\"string\"},\"active\":{\"type\":\"boolean\"}},\"required\":[\"name\",\"active\"],\"additionalProperties\":false}"
  createDirectoryIfMissing True dir
  setEnv "SIMPLE_TEST_DIR" dir
  withOptions opts $ quiet $ do
    mode "normal"
    reply <- call "hello"
    check "reply payload and provenance" (replyText(value reply)==text reply && not(null(origin reply)))
    rendered <- format "markdown" "hello"
    check "format payload" (formatName(value rendered)=="markdown")
    let context="Start here\nFinish  books\n"
    mode "selection"
    selected <- cherrypicker context "finishing"
    check "selection is source-verified" (excerpts(value selected)==[Excerpt (Position 2 1) (Position 2 2) "Finish  books"])
    combined <- cherrypicker context <+> format "markdown"
    selected2 <- combined (toResult "finishing")
    check "composition preserves Selection" (value selected2==value selected)
    mode "bad-selection"; reject "reject fabricated excerpt" (cherrypicker context "x")
    mode "bad-coordinates"; reject "reject invalid coordinates" (cherrypicker context "x")
    mode "json"
    j <- jsonify "project"
    j2 <- jeff schema "project"
    check "JSON commands return ASTs" (value j==value j2 && value j==JObject [("name",JString "Reading Tracker"),("active",JBool True)])
    case decodeOutput decodeProject j of
      Left err -> error err
      Right typed -> check "domain ADT decoding keeps provenance" (value typed==Project "Reading Tracker" && origin typed==origin j)
    check "domain decoder rejects wrong shape" (either (const True) (const False) (decodeOutput decodeProject ("[]"::String)))
    mode "normal"
    reject "jsonify rejects non-JSON" (jsonify "bad")
    reject "jeff rejects non-JSON" (jeff schema "bad")
    badJson <- jsonify <+> format "markdown"
    reject "combined JSON validation" (badJson (toResult "bad"))
    mode "act"
    action <- act "list files"
    check "action status/check ADTs" (actionStatus(value action)==Done && map checkOutcome (actionChecks(value action))==[Passed])
    check "action markdown" ("| Check | Outcome | Evidence |" `isInfixOf` resultMarkdown action)
    c <- act <+> trim 100 <+> format "markdown"
    report <- c (toResult "list")
    check "composition preserves ActionReport" (actionStatus(value report)==Done)
    mode "bad-report"; reject "reject unknown action status" (act "bad")
    mode "make"
    program <- make "hello"
    check "program artifacts/run/checks" (programStatus(value program)==Partial && map artifactPath (artifacts(value program))==["Hello.hs"] && map checkOutcome(programChecks(value program))==[NotRun])
    check "program markdown" ("Hello.hs (haskell)" `isInfixOf` resultMarkdown program)
    let path=dir++"/file.txt"
    writeFile path "héllo"
    loaded <- load path
    check "loaded file has path/content" (loadedPath(value loaded)==path && loadedContent(value loaded)=="héllo")
    saved <- export (dir++"/copy.txt") loaded
    count <- BS.length <$> BS.readFile (writtenPath(value saved))
    check "export receipt counts UTF8 bytes" (writeMode(value saved)==Exported Plain && writtenBytes(value saved)==count && count==6)
    html <- export (dir++"/page.html") loaded
    count <- BS.length <$> BS.readFile (writtenPath(value html))
    check "HTML receipt counts actual saved bytes" (writtenBytes(value html)==count && count>6)
    mode "normal"
    updated <- update path "replace"
    appended <- append path "append"
    check "file write receipts" (writeMode(value updated)==Replaced && writeMode(value appended)==Appended && writtenBytes(value appended)==35)
    edit <- update path <+> trim 20
    edited <- edit (toResult "replace")
    check "combined edit retains receipt" (writeMode(value edited)==Replaced && writtenPath(value edited)==path)
    saveOrigin (dir++"/json.origin") j
    restored <- loadOrigin (dir++"/json.origin")
    check "typed origin roundtrip" (origin restored==origin j && either (const False) ((==Project "Reading Tracker") . value) (decodeOutput decodeProject restored))
    description <- info make
    check "info has typed formatted output" (formatName(value description)=="markdown" && "Output ProgramReport" `isInfixOf` text description)
  putStrLn "ALL_PAYLOADS_OK"

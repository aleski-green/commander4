{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TypeApplications #-}

-- | A prompt DSL over @codex exec@. Load with @ghci Commander4.hs@.
-- Uses aeson, toml-reader and typed-process. See README.md for setup.
module Commander4
  ( Command(Call, Answer, Trim, Rubric, Judge, Pick, FormatAs, Jeff, Jsonify, Act, Make, Resume)
  , Config, loadConfig, configure, run, prompt, schema, validate
  , WordLimit, Count, mkWordLimit, mkCount
  , Result, Output, value, text, origin, Origin(..), Prompt(..), decorate, (<+>), joinText, instruction, inSession, history
  , Reply, replyText, Shortened, shortenedText, wordLimit, wordCount, Formatted, formattedText, formatName, Assessment, judgment, totalScore
  , Selection, excerpts, Excerpt, start, end, excerptText, Position, rowNumber, wordNumber, LoadedFile, loadedPath, loadedContent, FileWrite, writtenPath, writeMode, writtenBytes, WriteMode(..)
  , Completion(..), CheckOutcome(..), Check, checkName, checkOutcome, checkEvidence, ActionReport, actionStatus, actionSummary, actionChanges, actionChecks, actionBlockers, ProgramReport, programStatus, programSummary, artifacts, runInstructions, programChecks, programBlockers, Artifact, artifactPath, artifactLanguage
  , Json(..), Scientific, parseJSON, encodeJSON, decodeOutput, schemaFromExample, schemaFor, ToJSONSchema(..)
  , call, answer, trim, rubric, judge, cherrypicker, format, jeff, jeffAs, jsonify
  , session, resume, Session, sessionId
  , Rubric, criteria, Criterion, criterion, question, importance, Importance(..), Confidence(..)
  , Judgment, judgments, JudgedCriterion, judgedCriterion, verdict, confidence, score, resultMarkdown, rescore
  , act, make, yolo, export, exportAs, Format(..), load, update, append
  , saveOrigin, loadOrigin, info
  , Options(..), defaults, quiet, CommanderError(..)
  ) where

import Prelude hiding (readFile, writeFile, appendFile)
import Control.Concurrent.STM (atomically)
import Control.Concurrent.MVar
import Control.Exception hiding (handle)
import Control.Monad (unless, when, void, foldM)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.List (intercalate, isInfixOf, isPrefixOf, stripPrefix, nub, group)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable, typeRep)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import System.Directory hiding (executable)
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.Process
import qualified System.Process.Typed as Process
import qualified TOML as Toml
import qualified TOML.Parser as Toml
import Text.Read (readMaybe)

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import qualified Data.JSON.JSONSchema as JS
import Data.JSON.JSONSchema (ToJSONSchema(..))
import Data.Scientific (Scientific, scientific, toBoundedInteger)
import Data.Aeson.Decoding.Text (textToTokens)
import Data.Aeson.Decoding.Tokens
import qualified Data.ByteString.Lazy as BL

-- pure code. Commands and domain payloads have no hidden effects.

-- | Every node preserves its input, output, invocation and parent histories.
-- Histories stay in memory unless explicitly saved. They may contain private text.
data Origin = Origin
  { operation :: String
  , inputText :: String
  , outputText :: String
  , arguments :: [String]
  , workingDirectory :: Maybe FilePath
  , createdAt :: Maybe String
  , parents :: [Origin]
  } deriving (Eq, Read, Show)

data Result = Result { resultText :: String, resultOrigin :: [Origin] } deriving Eq

-- | Validated command payload plus its textual representation and provenance.
data Output a = Output a Result deriving Eq
pattern ReadOutput :: a -> Result -> Output a
pattern ReadOutput {value, outputResult} <- Output value outputResult
instance Show (Output a) where show = resultMarkdown . toResult
instance Prompt (Output a) where toResult = outputResult

text :: Prompt a => a -> String
text = resultText . toResult
origin :: Prompt a => a -> [Origin]
origin = resultOrigin . toResult

newtype Reply = Reply { replyText :: String } deriving (Eq, Show)
data Shortened = Shortened String Int deriving (Eq, Show)
pattern ReadShortened :: String -> Int -> Shortened
pattern ReadShortened {shortenedText, wordLimit} <- Shortened shortenedText wordLimit
wordCount :: Shortened -> Int
wordCount = length . words . shortenedText
data Formatted = Formatted String String deriving (Eq, Show)
pattern ReadFormatted :: String -> String -> Formatted
pattern ReadFormatted {formattedText, formatName} <- Formatted formattedText formatName
data Assessment = Assessment Judgment deriving (Eq, Show)
pattern ReadAssessment :: Judgment -> Assessment
pattern ReadAssessment {judgment} <- Assessment judgment
totalScore :: Assessment -> Scientific
totalScore = judgmentTotal . judgments . judgment
data Position = Position Int Int deriving (Eq, Show)
pattern ReadPosition :: Int -> Int -> Position
pattern ReadPosition {rowNumber, wordNumber} <- Position rowNumber wordNumber
data Excerpt = Excerpt Position Position String deriving (Eq, Show)
pattern ReadExcerpt :: Position -> Position -> String -> Excerpt
pattern ReadExcerpt {start, end, excerptText} <- Excerpt start end excerptText
data Selection = Selection [Excerpt] deriving (Eq, Show)
pattern ReadSelection :: [Excerpt] -> Selection
pattern ReadSelection {excerpts} <- Selection excerpts
data LoadedFile = LoadedFile FilePath String deriving (Eq, Show)
pattern ReadLoadedFile :: FilePath -> String -> LoadedFile
pattern ReadLoadedFile {loadedPath, loadedContent} <- LoadedFile loadedPath loadedContent
data WriteMode = Exported Format | Replaced | Appended deriving (Eq, Show)
data FileWrite = FileWrite FilePath WriteMode Int deriving (Eq, Show)
pattern ReadFileWrite :: FilePath -> WriteMode -> Int -> FileWrite
pattern ReadFileWrite {writtenPath, writeMode, writtenBytes} <- FileWrite writtenPath writeMode writtenBytes
data Completion = Done | Partial | Blocked deriving (Eq, Read, Show)
data CheckOutcome = Passed | Failed | NotRun deriving (Eq, Read, Show)
data Check = Check String CheckOutcome String deriving (Eq, Show)
pattern ReadCheck :: String -> CheckOutcome -> String -> Check
pattern ReadCheck {checkName, checkOutcome, checkEvidence} <- Check checkName checkOutcome checkEvidence
data ActionReport = ActionReport Completion String [String] [Check] [String] deriving (Eq, Show)
pattern ReadActionReport :: Completion -> String -> [String] -> [Check] -> [String] -> ActionReport
pattern ReadActionReport {actionStatus, actionSummary, actionChanges, actionChecks, actionBlockers} <- ActionReport actionStatus actionSummary actionChanges actionChecks actionBlockers
data Artifact = Artifact FilePath String deriving (Eq, Show)
pattern ReadArtifact :: FilePath -> String -> Artifact
pattern ReadArtifact {artifactPath, artifactLanguage} <- Artifact artifactPath artifactLanguage
data ProgramReport = ProgramReport Completion String [Artifact] [String] [Check] [String] deriving (Eq, Show)
pattern ReadProgramReport :: Completion -> String -> [Artifact] -> [String] -> [Check] -> [String] -> ProgramReport
pattern ReadProgramReport {programStatus, programSummary, artifacts, runInstructions, programChecks, programBlockers} <- ProgramReport programStatus programSummary artifacts runInstructions programChecks programBlockers


-- | Validate application-specific JSON into a domain ADT, preserving history.
decodeOutput :: Prompt p => (Json -> Either String a) -> p -> Either String (Output a)
decodeOutput decode original = (\payload -> Output payload (toResult original)) <$> (parseJSON (text original) >>= decode)

-- Commands already print their response. GHCi shows only this small receipt.
instance Show Result where
  show r = "<Result: " ++ show (length (text r)) ++ " characters; history retained>"

class Prompt a where
  toResult :: a -> Result

instance Prompt Result where toResult = id
instance Prompt String where
  toResult s = Result s [Origin "input" s s [] Nothing Nothing []]

-- | Apply any ordinary String function without losing the parent history.
decorate :: Prompt a => (String -> String) -> a -> Result
decorate f a = let r = toResult a; s = f (text r)
  in Result s [Origin "decorate" (text r) s [] Nothing Nothing (origin r)]


newtype WordLimit = WordLimit Int deriving (Eq, Show)
newtype Count = Count Int deriving (Eq, Show)
mkWordLimit :: Int -> Either String WordLimit
mkWordLimit n = if n > 0 then Right (WordLimit n) else Left "trim requires a positive word limit"
mkCount :: Int -> Either String Count
mkCount n = if n > 0 then Right (Count n) else Left "rubric requires a positive criterion count"

-- A command is only data. Combining, inspecting or rendering it cannot run IO.
data Command a where
  Call :: Command Reply
  Answer :: Command (Maybe Bool)
  Trim :: WordLimit -> Command Shortened
  Rubric :: Count -> Command Rubric
  Judge :: Output Rubric -> Command Assessment
  Pick :: Result -> Command Selection
  FormatAs :: String -> Command Formatted
  Jeff :: Result -> Command Json
  JeffAs :: (A.FromJSON a, Typeable a) => Result -> Command a
  Jsonify :: Command Json
  Act :: Command ActionReport
  Make :: Command ProgramReport
  Resume :: Session -> Command Reply
  Edit :: Bool -> FilePath -> Command FileWrite
  Editing :: Bool -> FilePath -> Bool -> String -> Command FileWrite
  Load :: FilePath -> Command LoadedFile
  Export :: Format -> FilePath -> Command FileWrite
  Together :: Command a -> Command b -> Command a
  InSession :: Session -> Command a -> Command a
  Instruction :: Result -> Command Result
  Yolo :: Command a -> Command a
  Invalid :: String -> Command a

infixl 5 <+>
-- Composition keeps the left payload; all component validators still run.
(<+>) :: Command a -> Command b -> Command a
(<+>) = Together
instruction :: Prompt p => p -> Command Result
instruction = Instruction . toResult
inSession :: Session -> Command a -> Command a
inSession = InSession

call :: Command Reply
call = Call
answer :: Command (Maybe Bool)
answer = Answer
trim :: Int -> Command Shortened
trim = either Invalid Trim . mkWordLimit
rubric :: Int -> Command Rubric
rubric = either Invalid Rubric . mkCount
judge :: Output Rubric -> Command Assessment
judge = Judge
cherrypicker :: Prompt a => a -> Command Selection
cherrypicker = Pick . toResult
format :: String -> Command Formatted
format = FormatAs
jeff :: Prompt a => a -> Command Json
jeff = Jeff . toResult
jeffAs :: forall a. (ToJSONSchema a, A.FromJSON a, Typeable a) => Command a
jeffAs = either Invalid (JeffAs . toResult) (schemaFor @a)
jsonify :: Command Json
jsonify = Jsonify
act :: Command ActionReport
act = Act
make :: Command ProgramReport
make = Make
resume :: Session -> Command Reply
resume = Resume
load :: FilePath -> Command LoadedFile
load = Load
update, append :: FilePath -> Command FileWrite
update = Edit False
append = Edit True
yolo :: Command a -> Command a
yolo = Yolo
exportAs :: Format -> FilePath -> Command FileWrite
exportAs = Export
export :: FilePath -> Command FileWrite
export path = Export fmt destination
  where
    ext = map toLower (takeExtension path)
    destination = if null ext then path <.> "html" else path
    fmt = fromMaybe HTML (lookup ext [(".txt",Plain),(".md",Markdown),(".json",JSON),(".hs",Haskell),(".py",Python),(".js",JavaScript),(".lean",Lean4)])
data Format = HTML | Plain | Markdown | JSON | Haskell | Python | JavaScript | Lean4 deriving (Eq, Read, Show)

data SomeCommand where SomeCommand :: Command a -> SomeCommand
leaves :: Command a -> [SomeCommand]
leaves (Together a b) = leaves a ++ leaves b
leaves (Yolo c) = leaves c
leaves (InSession chat c) = SomeCommand (Resume chat) : leaves c
leaves c = [SomeCommand c]
name :: Command a -> String
name c = case c of
  Call -> "call"; Answer -> "answer"; Trim _ -> "trim"; Rubric _ -> "rubric"
  Judge _ -> "judge"; Pick _ -> "cherrypicker"; FormatAs _ -> "format"; Jeff _ -> "jeff"; JeffAs _ -> "jeff"
  Jsonify -> "jsonify"; Act -> "act"; Make -> "make"; Resume _ -> "resume"
  Edit a _ -> if a then "append" else "update"
  Editing a _ _ _ -> if a then "append" else "update"
  Load _ -> "load"; Export _ _ -> "export"; Instruction _ -> "instruction"
  Together {} -> "combine"; Yolo a -> name a; InSession _ a -> name a; Invalid _ -> "invalid"

parameters :: Command a -> Result -> [(String,String)]
parameters c input = ("input",text input) : case c of
  Trim (WordLimit k) -> [("words",show k)]
  Rubric (Count n) -> [("count",show n)]
  Judge r -> [("rubric",text r),("content",text input)]
  Pick context -> [("context",text context),("filter",text input),("indexed_context",indexed (text context))]
  FormatAs target -> [("format",target)]
  Jeff s -> [("schema",text s),("content",text input)]
  JeffAs s -> [("schema",text s),("content",text input)]
  Editing _ path _ old -> [("path",path),("existing",old),("instruction",text input)]
  _ -> []
  where indexed s = unlines [show row ++ ": " ++ unwords ["[" ++ show col ++ "]" ++ word | (col,word) <- zip [1::Int ..] (words line)] | (row,line) <- zip [1::Int ..] (lines s)]

schema :: Command a -> Either String (Maybe String)
schema c = case c of
  Answer -> pure (Just (encodeJSON (objectSchema [("answer",maybeBoolSchema)])))
  Rubric (Count n) -> pure (Just (criteriaSchema n False))
  Judge r -> pure (Just (criteriaSchema (length (criteria (value r))) True))
  Pick _ -> pure (Just selectionSchema)
  Jeff s -> checkedSchema (text s) >> pure (Just (text s))
  JeffAs s -> schema (Jeff s)
  Act -> pure (Just (encodeJSON (objectSchema (reportFields ++ [("changes",arraySchema stringSchema)]))))
  Make -> pure (Just (encodeJSON (objectSchema (reportFields ++ [("artifacts",arraySchema (objectSchema [("path",stringSchema),("language",stringSchema)])),("run",arraySchema stringSchema)]))))
  Together a b -> mergeSchemas <$> schema a <*> schema b >>= id
  Yolo a -> schema a
  InSession _ a -> schema a
  Invalid e -> Left e
  _ -> pure Nothing

validate :: Command a -> Result -> Either String a
validate c r = case c of
  Call -> Right (Reply (text r))
  Resume _ -> Right (Reply (text r))
  Answer -> parseJSON (text r) >>= field "answer" >>= boolValue
  Trim (WordLimit k) -> let n = length (words (text r)) in if n <= k then Right (Shortened (text r) k) else Left "Word limit exceeded"
  Rubric (Count n) -> readRubric n r
  Judge rub -> readAssessment (criteria (value rub)) r
  Pick context -> readSelection (text context) r
  FormatAs target -> if all isSpace target then Left "format requires a target format" else Right (Formatted (text r) target)
  Jeff s -> validateSchemaValue (text s) (text r)
  JeffAs s -> validate (Jeff s) r >> A.eitherDecodeStrict' (TE.encodeUtf8 (T.pack (text r)))
  Jsonify -> parseJSON (text r)
  Act -> readAction r
  Make -> readProgram r
  Editing adding path _ _ -> Right (fileReceipt path (if adding then Appended else Replaced) r)
  Load _ -> Left "Local file results are constructed by run"
  Export {} -> Left "Local file receipts are constructed by run"
  Together a b -> validate a r <* validate b r
  Instruction _ -> Right r
  Yolo a -> validate a r
  InSession _ a -> validate a r
  Edit {} -> Left "File edit requires preparation through run"
  Invalid e -> Left e

-- Schema checks and instance validation are pure; no reference fetching.
checkedSchema :: String -> Either String A.Value
checkedSchema source = do
  _ <- parseJSON source
  document <- A.eitherDecodeStrict' (TE.encodeUtf8 (T.pack source))
  schemaNode document [] "#" document
  pure document

validateSchemaValue :: String -> String -> Either String Json
validateSchemaValue source raw = do
  spec <- checkedSchema source
  payload <- parseJSON raw
  instanceValue <- A.eitherDecodeStrict' (TE.encodeUtf8 (T.pack raw))
  let errors = JS.validateWithErrors spec instanceValue
      describe e = pointer (JS.error_path e) ++ ": " ++ T.unpack (JS.error_message e)
  payload <$ require (null errors) ("JSON Schema validation failed: " ++ intercalate "; " (map describe errors))

pointer :: [T.Text] -> String
pointer = ("#" ++) . concatMap (("/" ++) . concatMap escape . T.unpack)
  where escape '~' = "~0"; escape '/' = "~1"; escape c = [c]

-- Fail closed: reject unsupported keywords and malformed subschemas before Codex.
-- The library ignores $ref siblings, so only definitions/annotations may accompany $ref.
schemaNode :: A.Value -> [String] -> String -> A.Value -> Either String ()
schemaNode _ _ _ (A.Bool _) = Right ()
schemaNode root refs path (A.Object fields) = do
  let entries = [(K.toString k,v) | (k,v) <- KM.toList fields]
      at key = path ++ drop 1 (pointer [T.pack key])
      child key = schemaNode root refs (at key)
      bad key = Left (at key ++ ": invalid or unsupported schema keyword/value")
      string (A.String _) = True; string _ = False
      boolean (A.Bool _) = True; boolean _ = False
      nonnegative v = case A.fromJSON v :: A.Result Int of A.Success n -> n >= 0; _ -> False
      typed (A.String t) = T.unpack t `elem` words "object array string number integer boolean null"
      typed _ = False
      strings v = case v of A.Array xs -> all string xs && length (nub (toList xs)) == length xs; _ -> False
      annotation k = k `elem` words "title description $comment default examples deprecated readOnly writeOnly"
      check (key,v) = case key of
        "$schema" -> require (v == A.String (T.pack "https://json-schema.org/draft/2020-12/schema")) (at key ++ ": only draft 2020-12 is supported")
        "$ref" -> case v of
          A.String ref -> do
            let target = T.unpack ref
            resolved <- schemaReference root target
            when (target `notElem` refs) (schemaNode root (target:refs) target resolved)
          _ -> bad key
        "type" -> require (typed v || case v of A.Array xs -> not (null xs) && all typed xs && length (nub (toList xs)) == length xs; _ -> False) (at key ++ ": invalid type")
        "enum" -> case v of A.Array xs -> require (not (null xs) && length (nub (toList xs)) == length xs) (at key ++ ": enum must be nonempty and unique"); _ -> bad key
        "const" -> Right ()
        "required" -> require (strings v) (at key ++ ": expected unique property names")
        "uniqueItems" -> require (boolean v) (at key ++ ": expected boolean")
        _ | key `elem` words "properties $defs definitions dependentSchemas" -> case v of
              A.Object children -> mapM_ (\(k,s) -> schemaNode root refs (at key ++ drop 1 (pointer [K.toText k])) s) (KM.toList children)
              _ -> bad key
          | key == "dependentRequired" -> case v of
              A.Object children -> require (all strings children) (at key ++ ": expected arrays of unique property names")
              _ -> bad key
          | key `elem` words "items additionalProperties propertyNames contains not if then else" -> child key v
          | key `elem` words "allOf anyOf oneOf prefixItems" -> case v of
              A.Array xs | not (null xs) -> mapM_ (\(i,s) -> schemaNode root refs (at key ++ "/" ++ show i) s) (zip [0::Int ..] (toList xs))
              _ -> bad key
          | key `elem` words "minLength maxLength minItems maxItems minProperties maxProperties minContains maxContains" -> require (nonnegative v) (at key ++ ": expected a nonnegative machine-sized integer")
          | key `elem` words "minimum maximum exclusiveMinimum exclusiveMaximum multipleOf" -> case v of
              A.Number n -> require (key /= "multipleOf" || n > 0) (at key ++ ": multipleOf must be positive")
              _ -> bad key
          | key `elem` words "title description $comment" -> require (string v) (at key ++ ": expected string")
          | key `elem` words "deprecated readOnly writeOnly" -> require (boolean v) (at key ++ ": expected boolean")
          | key == "default" -> Right ()
          | key == "examples" -> case v of A.Array _ -> Right (); _ -> bad key
          | otherwise -> bad key
  when (KM.member (K.fromString "$ref") fields) $
    require (all (\(k,_) -> k `elem` ["$ref","$defs","definitions","$schema"] || annotation k) entries)
      (path ++ ": put constraints beside a $ref in allOf instead")
  mapM_ check entries
schemaNode _ _ path _ = Left (path ++ ": schema must be an object or boolean")

schemaReference :: A.Value -> String -> Either String A.Value
schemaReference root "#" = Right root
schemaReference root ref@('#':'/':rest) = foldM descend root (split rest)
  where
    split s = case break (=='/') s of (a,[]) -> [a]; (a,_:b) -> a : split b
    unescape [] = Right []
    unescape ('~':'0':xs) = ('~':) <$> unescape xs
    unescape ('~':'1':xs) = ('/':) <$> unescape xs
    unescape ('~':_) = Left ("Invalid JSON Pointer: " ++ ref)
    unescape ('%':_) = Left ("Percent-encoded references are unsupported: " ++ ref)
    unescape (x:xs) = (x:) <$> unescape xs
    descend (A.Object fields) segment = do
      key <- K.fromString <$> unescape segment
      maybe (Left ("Unresolved reference: " ++ ref)) Right (KM.lookup key fields)
    descend _ _ = Left ("Reference must point through object keys: " ++ ref)
schemaReference _ ref = Left ("Only local JSON Pointer references are supported: " ++ ref)

readAssessment :: [Criterion] -> Result -> Either String Assessment
readAssessment rows r = Assessment <$> readJudgment rows r

-- Configuration is a value loaded explicitly; info and prompt are pure.
data Config = Config Settings Options String
configure :: Options -> Config -> Config
configure opts (Config settings previous source) = Config settings (overlay previous opts) source
quiet :: Config -> Config
quiet = configure defaults {streamOutput = Just False}
localSettings :: Config -> String -> M.Map String Toml.Value
localSettings (Config settings _ _) key = M.findWithDefault M.empty ("commands." ++ key) settings
resolve :: Config -> String -> Options
resolve cfg@(Config settings runtime _) key =
  let layers = [settingsOptions (M.findWithDefault M.empty "defaults" settings), settingsOptions (localSettings cfg key), runtime]
      opts = foldl overlay defaults layers
  in opts {model=Nothing,reasoningEffort=Nothing,directory=Nothing,sandbox=Nothing,outputSchema=Nothing,extraArgs=concatMap optionArgs layers}

template :: Config -> String -> String -> Either String String
template cfg key fieldName = case M.lookup fieldName (localSettings cfg key) of
  Just (Toml.String s) -> Right (T.unpack s)
  _ -> Left ("Missing " ++ fieldName ++ " in [commands." ++ key ++ "]")
prompt :: Prompt p => Config -> Command a -> p -> Either String String
prompt cfg command input = renderPrompt cfg False command (toResult input)
renderPrompt :: Config -> Bool -> Command a -> Result -> Either String String
renderPrompt cfg combined command input = case command of
  Call -> Right (text input)
  Resume _ -> Right ("Continue this conversation: " ++ text input)
  Instruction extra -> Right (text extra)
  Yolo nested -> renderPrompt cfg combined nested input
  InSession _ nested -> renderPrompt cfg combined nested input
  Invalid message -> Left message
  Together {} ->
    let instructions = intercalate "\n\n" <$> traverse (sharedInstruction cfg) (leaves command)
        fields = (\content -> [("instructions",content),("input",text input)]) <$> instructions
    in renderTemplate <$> fields <*> template cfg "combine" "prompt" >>= id
  FormatAs target | all isSpace target -> Left "format requires a target format"
  Load _ -> Left "load is a local operation"
  Export {} -> Left "export is a local operation"
  Edit {} -> Left "File edit requires preparation through run"
  _ ->
    let key = if combined && M.member "combine_prompt" (localSettings cfg (name command)) then "combine_prompt" else "prompt"
    in template cfg (name command) key >>= renderTemplate (parameters command input)
sharedInstruction :: Config -> SomeCommand -> Either String String
sharedInstruction cfg (SomeCommand command) = (("[" ++ name command ++ "]\n") ++) <$> renderPrompt cfg True command (toResult "(the SHARED INPUT below)")

-- Includes current templates and real source, without evaluating any command.
info :: Config -> Command a -> Output Formatted
info cfg@(Config _ _ source) command = Output (Formatted body "markdown") (toResult body)
  where
    body = "# Commander4 command info\n\nPure inspection; no model call.\n\n" ++ concatMap describe (leaves command) ++
      either (const "") (fenced "text") (prompt cfg command "{{input}}") ++
      concat ["### " ++ key ++ " implementation\n\n" ++ fenced "haskell" (sourceDefinition key source) | key <- ["prompt","schema","validate","run"]]
    describe (SomeCommand c) = "## " ++ publicName c ++ "\n\n" ++ fenced "haskell" (commandType c) ++
      concat ["### " ++ key ++ "\n\n" ++ fenced "text" t | key <- ["prompt","combine_prompt","retry_prompt"], Right t <- [template cfg (name c) key]] ++
      "### Code\n\n" ++ fenced "haskell" (sourceDefinition (publicName c) source)
    publicName :: Command b -> String
    publicName (JeffAs _) = "jeffAs"
    publicName c = name c
    commandType :: forall b. Command b -> String
    commandType c = "run cfg command input :: IO (Output " ++ case c of
      Call -> "Reply)"; Resume _ -> "Reply)"; Answer -> "(Maybe Bool))"; Trim _ -> "Shortened)"
      Rubric _ -> "Rubric)"; Judge _ -> "Assessment)"; Pick _ -> "Selection)"; FormatAs _ -> "Formatted)"
      Jeff _ -> "Json)"; Jsonify -> "Json)"; Act -> "ActionReport)"; Make -> "ProgramReport)"
      JeffAs _ -> show (typeRep (Proxy @b)) ++ ")"
      Load _ -> "LoadedFile)"; Instruction _ -> "Result)"; Invalid _ -> "a)"; _ -> "FileWrite)"

joinText :: (Prompt a, Prompt b) => a -> b -> Result
joinText a b = let x = toResult a; y = toResult b; s = text x ++ "\n" ++ text y
  in Result s [Origin "join" s s [] Nothing Nothing (origin x ++ origin y)]

-- | Explicitly turn the full provenance tree into context for another call.
history :: Prompt a => a -> Result
history a = decorate (const (unlines (concatMap render (origin r)))) r
  where
    r = toResult a
    render o = concatMap render (parents o) ++
      ["--- " ++ operation o ++ " ---", "INPUT:", inputText o,
       "OUTPUT:", outputText o]

data CommanderError
  = ConfigurationError String
  | ExecutionError FilePath [String] Int String
  | FileChanged FilePath
  | InvalidResult String
  | TrimLimitExceeded Int Int Result
  | TrimRetryUnavailable String Result
  deriving (Show)
instance Exception CommanderError

-- | Nothing inherits a setting. Extra argv entries append; ordinary singleton
-- CLI options are resolved last-wins. Repeated -c keys also resolve last-wins.
data Options = Options
  { executable :: Maybe FilePath
  , model :: Maybe String
  , reasoningEffort :: Maybe String
  , directory :: Maybe FilePath
  , sandbox :: Maybe String
  , outputSchema :: Maybe FilePath
  , streamOutput :: Maybe Bool
  , bypassPermissions :: Maybe Bool
  , extraArgs :: [String]
  } deriving (Eq, Show)

defaults :: Options
defaults = Options Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing []

overlay :: Options -> Options -> Options
overlay a b = Options
  (pick executable) (pick model) (pick reasoningEffort)
  (pick directory) (pick sandbox) (pick outputSchema) (pick streamOutput)
  (pick bypassPermissions) (extraArgs a ++ extraArgs b)
  where
    pick :: (Options -> Maybe v) -> Maybe v
    pick f = case f b of Just x -> Just x; Nothing -> f a


-- TOML handles grammar and duplicate keys; the domain checks allowed settings.
type Settings = M.Map String (M.Map String Toml.Value)
parseSettings :: String -> Either String Settings
parseSettings raw = either (Left . show) (fmap M.fromList . settingsSections "") (Toml.parseTOML "config.toml" (T.pack raw))
settingsSections :: String -> Toml.Value -> Either String [(String, M.Map String Toml.Value)]
settingsSections section (Toml.Table fields)
  | section `elem` ["", "commands"] = concat <$> traverse (settingsSection section) (M.toList fields)
  | section == "defaults" || section `elem` map ("commands." ++) commandNames =
      let entries = [(T.unpack key, entry) | (key,entry) <- M.toList fields]
          checked = traverse validSetting entries
      in [(section,M.fromList entries)] <$ checked
  | otherwise = Left ("Unknown section: " ++ section)
settingsSections section _ = Left ("Expected table: " ++ section)
settingsSection :: String -> (T.Text, Toml.Value) -> Either String [(String, M.Map String Toml.Value)]
settingsSection parent (key,entry) = settingsSections (if null parent then T.unpack key else parent ++ "." ++ T.unpack key) entry
validSetting :: (String, Toml.Value) -> Either String ()
validSetting (key,entry) = case entry of
  Toml.String _ | key `elem` words "prompt combine_prompt retry_prompt executable model reasoning_effort directory sandbox output_schema" -> Right ()
  Toml.Boolean _ | key `elem` ["stream","yolo"] -> Right ()
  Toml.Array xs | key == "args", all isTomlString xs -> Right ()
  _ -> Left ("Unknown setting or wrong type: " ++ key)
isTomlString :: Toml.Value -> Bool
isTomlString (Toml.String _) = True
isTomlString _ = False

commandNames :: [String]
commandNames = ["call", "answer", "trim", "rubric", "judge", "cherrypicker",
  "format", "jeff", "jsonify", "act", "make", "combine", "update", "append"]

settingsOptions :: M.Map String Toml.Value -> Options
settingsOptions m = defaults
  { executable = str "executable", model = str "model", reasoningEffort = str "reasoning_effort"
  , directory = str "directory", sandbox = str "sandbox", outputSchema = str "output_schema"
  , streamOutput = boolean "stream", bypassPermissions = boolean "yolo"
  , extraArgs = case M.lookup "args" m of Just (Toml.Array xs) -> [T.unpack x | Toml.String x <- xs]; _ -> [] }
  where
    str k = case M.lookup k m of Just (Toml.String s) -> Just (T.unpack s); _ -> Nothing
    boolean k = case M.lookup k m of Just (Toml.Boolean b) -> Just b; _ -> Nothing


optionArgs :: Options -> [String]
optionArgs opts = opt "--model" (model opts) ++ opt "--sandbox" (sandbox opts) ++
  opt "--cd" (directory opts) ++
  opt "-c" ((\v -> "model_reasoning_effort=" ++ show v) <$> reasoningEffort opts) ++
  extraArgs opts ++ opt "--output-schema" (outputSchema opts)
  where opt flag = maybe [] (\v -> [flag, v])

-- Substitution is one-pass: {{...}} inside supplied text is never expanded.
renderTemplate :: [(String, String)] -> String -> Either String String
renderTemplate fields = go
  where
    go [] = Right []
    go ('{':'{':rest) = case breakEnd rest of
      Nothing -> Left "Unclosed template placeholder"
      Just (key, tailText) -> case lookup key fields of
        Nothing -> Left ("Unknown template placeholder: " ++ key)
        Just value -> (value ++) <$> go tailText
    go (c:rest) = (c:) <$> go rest
    breakEnd [] = Nothing
    breakEnd ('}':'}':rest) = Just ("", rest)
    breakEnd (c:rest) = (\(key,tailText) -> (c:key,tailText)) <$> breakEnd rest


data Importance = Low | Med | High | Crucial deriving (Eq, Read, Show)
data Confidence = LowConfidence | MedConfidence | HighConfidence deriving (Eq, Read, Show)
data Criterion = Criterion String String Importance deriving (Eq, Show)
pattern ReadCriterion :: String -> String -> Importance -> Criterion
pattern ReadCriterion {criterion, question, importance} <- Criterion criterion question importance
data Rubric = MkRubric [Criterion] deriving (Eq, Show)
pattern ReadRubric :: [Criterion] -> Rubric
pattern ReadRubric {criteria} <- MkRubric criteria
instance Prompt Rubric where
  toResult = toResult . encodeJSON . JObject . (:[]) . (,) "criteria" . JArray . map (JObject . criterionFields) . criteria

data JudgedCriterion = JudgedCriterion Criterion (Maybe Bool) Confidence deriving (Eq, Show)
pattern ReadJudgedCriterion :: Criterion -> (Maybe Bool) -> Confidence -> JudgedCriterion
pattern ReadJudgedCriterion {judgedCriterion, verdict, confidence} <- JudgedCriterion judgedCriterion verdict confidence
score :: JudgedCriterion -> Scientific
score row = scoreRow (importance (judgedCriterion row)) (confidence row) (verdict row)
data Judgment = Judgment [JudgedCriterion] deriving (Eq, Show)
pattern ReadJudgment :: [JudgedCriterion] -> Judgment
pattern ReadJudgment {judgments} <- Judgment judgments
instance Prompt Judgment where toResult = toResult . encodeJSON . judgmentJSON . judgments
instance Prompt Assessment where toResult = toResult . judgment
instance Prompt Json where toResult = toResult . encodeJSON
instance Prompt (Maybe Bool) where
  toResult value = toResult (encodeJSON (JObject [("answer", maybe JNull JBool value)]))

field :: String -> Json -> Either String Json
field key (JObject fields) = maybe (Left ("Missing field: " ++ key)) Right (lookup key fields)
field _ _ = Left "Expected a JSON object"

stringValue :: Json -> Either String String
stringValue (JString s) | any (not . isSpace) s = Right s
stringValue _ = Left "Expected nonempty text"

arrayValue :: Json -> Either String [Json]
arrayValue (JArray xs) = Right xs
arrayValue _ = Left "Expected a JSON array"

boolValue :: Json -> Either String (Maybe Bool)
boolValue (JBool b) = Right (Just b)
boolValue JNull = Right Nothing
boolValue _ = Left "Expected true, false, or null"

importanceName :: Importance -> String
importanceName x = case x of Low -> "low"; Med -> "med"; High -> "high"; Crucial -> "crucial"

confidenceName :: Confidence -> String
confidenceName x = case x of LowConfidence -> "low"; MedConfidence -> "med"; HighConfidence -> "high"

readCriterion :: Json -> Either String Criterion
readCriterion row = Criterion <$> nonemptyField "criteria" row <*> nonemptyField "question" row <*> enumField importanceLevels "importance" row
nonemptyField :: String -> Json -> Either String String
nonemptyField key row = field key row >>= stringValue
enumField :: [(String,a)] -> String -> Json -> Either String a
enumField choices key row = nonemptyField key row >>= (\label -> maybe (Left ("Invalid " ++ key)) Right (lookup label choices))
importanceLevels :: [(String, Importance)]
importanceLevels = [("low",Low),("med",Med),("high",High),("hight",High),("crucial",Crucial)]
confidenceLevels :: [(String, Confidence)]
confidenceLevels = [("low",LowConfidence),("med",MedConfidence),("high",HighConfidence),("hight",HighConfidence)]
require :: Bool -> String -> Either String ()
require condition message = if condition then Right () else Left message

criterionFields :: Criterion -> [(String, Json)]
criterionFields (Criterion c q level) = [("criteria",JString c),("question",JString q),("importance",JString (importanceName level))]

readRubric :: Int -> Result -> Either String Rubric
readRubric count raw = parseJSON (text raw) >>= listField "criteria" readCriterion >>= checkedRubric count
checkedRubric :: Int -> [Criterion] -> Either String Rubric
checkedRubric count rows =
  let expectedCount = length rows == count && count > 0
      distinct = length (nub (map criterion rows)) == count
  in MkRubric rows <$ require expectedCount "Wrong rubric row count" <* require distinct "Criteria must be distinct"

scoreRow :: Importance -> Confidence -> Maybe Bool -> Scientific
scoreRow imp conf value = scientific (iw * cw * aw * 5) (-5)
  where
    iw = case imp of Low -> 30; Med -> 50; High -> 80; Crucial -> 100 :: Integer
    cw = case conf of LowConfidence -> 33; MedConfidence -> 66; HighConfidence -> 99 :: Integer
    aw = case value of Just True -> 2; Nothing -> 1; Just False -> 0 :: Integer

judgmentTotal :: [JudgedCriterion] -> Scientific
judgmentTotal [] = 0
judgmentTotal rows = scientific (round (average * 1000000000000)) (-12)
  where average = sum (map (toRational . score) rows) / fromIntegral (length rows)

readJudgment :: [Criterion] -> Result -> Either String Judgment
readJudgment expected raw = parseJSON (text raw) >>= field "criteria" >>= arrayValue >>= checkedJudgment expected
checkedJudgment :: [Criterion] -> [Json] -> Either String Judgment
checkedJudgment expected rows =
  let countMatches = length rows == length expected && not (null expected)
      validated = traverse (uncurry readJudgedCriterion) (zip expected rows)
  in Judgment <$> (require countMatches "Judgment must preserve all rubric rows" *> validated)
readJudgedCriterion :: Criterion -> Json -> Either String JudgedCriterion
readJudgedCriterion expected row =
  let identity = readCriterion row >>= (\actual -> require (actual == expected) "Judgment changed rubric identity/order")
      verdictValue = field "answer" row >>= boolValue
      certainty = enumField confidenceLevels "confidence" row
  in identity *> (JudgedCriterion expected <$> verdictValue <*> certainty)

judgmentJSON :: [JudgedCriterion] -> Json
judgmentJSON rows = JObject [("criteria", JArray [JObject (criterionFields c ++
  [("answer",maybe JNull JBool a),("confidence",JString (confidenceName conf)),("score",JNumber (score row))]) |
  row@(JudgedCriterion c a conf) <- rows]), ("total",JNumber (judgmentTotal rows))]

objectSchema :: [(String,Json)] -> Json
objectSchema properties = JObject [("type",JString "object"),("properties",JObject properties),
  ("required",JArray (map (JString . fst) properties)),("additionalProperties",JBool False)]

stringSchema :: Json
stringSchema = JObject [("type",JString "string")]

-- The pinned jsonschema library has no Scientific instance.
instance ToJSONSchema Scientific where
  toJSONSchema _ = A.object [(K.fromString "type",A.String (T.pack "number"))]

-- | Derive from a type, repair the library's nested definition scopes, and
-- preflight the resulting object schema before constructing a model command.
-- Default Aeson record encoding is supported; custom encodings need matching
-- ToJSONSchema instances. Recursive generic derivation is not supported.
schemaFor :: forall a. ToJSONSchema a => Either String Json
schemaFor = do
  normalized <- normalizeDerivedSchema (toJSONSchema (Proxy @a))
  require (case normalized of A.Object fields -> KM.lookup (K.fromString "type") fields == Just (A.String (T.pack "object")); _ -> False)
    "schemaFor requires an object at the root; wrap scalar or sum types in a record"
  let source = T.unpack (TE.decodeUtf8 (BL.toStrict (A.encode normalized)))
  _ <- checkedSchema source
  parseJSON source

-- Inline references in their defining scope, not in a shared name registry:
-- nested records (including names repeated in different scopes) stay distinct.
-- Only schema positions are traversed; examples/defaults/enum values are data.
normalizeDerivedSchema :: A.Value -> Either String A.Value
normalizeDerivedSchema document = node (0::Int) [document] document
  where
    node depth scopes value = do
      require (depth < 64) "Derived schema is recursive or exceeds 64 levels; supply an explicit schema to jeff"
      case value of
        A.Object original -> do
          let fields = repairRecord original
              entries = [(K.toString k,v) | (k,v) <- KM.toList fields]
              definitions k = k `elem` ["$defs","definitions"]
              local = if any (definitions . fst) entries then value:scopes else scopes
              annotations k = k `elem` words "$schema title description $comment default examples deprecated readOnly writeOnly"
              descend = node (depth+1) local
              entry (k,v)
                | k `elem` words "properties dependentSchemas" = case v of
                    A.Object children -> (,) (K.fromString k) . A.Object <$> traverse descend children
                    _ -> Left ("Derived " ++ k ++ " must be a table of schemas")
                | k `elem` words "allOf anyOf oneOf prefixItems" = case v of
                    A.Array children -> (,) (K.fromString k) . A.Array <$> traverse descend children
                    _ -> Left ("Derived " ++ k ++ " must be an array of schemas")
                | k `elem` words "items additionalProperties propertyNames contains not if then else" = (,) (K.fromString k) <$> descend v
                | otherwise = Right (K.fromString k,v)
          mapM_ (\(_,v) -> require (case v of A.Object _ -> True; _ -> False) "Derived definitions must be an object")
            (filter (definitions . fst) entries)
          case KM.lookup (K.fromString "$ref") fields of
            Just (A.String ref) -> do
              require (all (\(k,_) -> k == "$ref" || definitions k || annotations k) entries)
                "Put constraints beside a derived $ref in allOf instead"
              (scope,target) <- resolveReference local (T.unpack ref)
              resolved <- node (depth+1) scope target
              let notes = KM.fromList [(K.fromString k,v) | (k,v) <- entries, annotations k]
              pure (case resolved of A.Object body -> A.Object (KM.union notes body); _ -> resolved)
            Just _ -> Left "Derived $ref must be a string"
            Nothing -> A.Object . KM.fromList <$> traverse entry (filter (not . definitions . fst) entries)
        _ -> Right value
    resolveReference [] ref = Left ("Unresolved derived reference: " ++ ref)
    resolveReference scopes@(root:rest) ref = case schemaReference root ref of
      Right target -> Right (scopes,target)
      Left _ -> resolveReference rest ref
    -- jsonschema-0.3.0.1 only flattens the right side of Generic products.
    -- Recognize its malformed record-properties tree, preserving real arrays.
    repairRecord fields = fromMaybe fields $ do
      A.Object product <- KM.lookup (K.fromString "properties") fields
      A.String kind <- KM.lookup (K.fromString "type") product
      if kind /= T.pack "array" then Nothing else do
        properties <- recordFields product
        pure (KM.insert (K.fromString "properties") (A.Object properties)
          (KM.insert (K.fromString "required") (A.toJSON (map K.toString (KM.keys properties))) fields))
    recordFields fields = case (KM.lookup (K.fromString "type") fields, KM.size fields) of
      (Just (A.String kind),2) | kind == T.pack "object" -> do
        A.Object properties <- KM.lookup (K.fromString "properties") fields
        pure properties
      (Just (A.String kind),3) | kind == T.pack "array" -> do
        A.Bool False <- KM.lookup (K.fromString "items") fields
        A.Array children <- KM.lookup (K.fromString "prefixItems") fields
        parts <- traverse (\v -> case v of A.Object child -> recordFields child; _ -> Nothing) children
        pure (foldr KM.union KM.empty parts)
      _ -> Nothing

-- | Infer an object schema from its JSON representation, without a model call.
-- All observed fields are required. This does not derive a Haskell type's schema:
-- optionality, integer restrictions and unseen constructors need an explicit schema.
schemaFromExample :: A.ToJSON a => a -> Either String Json
schemaFromExample example = case A.toJSON example of
  value@(A.Object _) -> infer value
  _ -> Left "schemaFromExample: Codex requires an object at the root"
  where
    infer (A.Object fields) = objectSchema <$> traverse property (KM.toList fields)
    infer (A.String _) = Right stringSchema
    infer (A.Bool _) = Right (JObject [("type",JString "boolean")])
    infer (A.Number _) = Right (JObject [("type",JString "number")])
    infer A.Null = Left "schemaFromExample: null needs an explicit schema"
    infer (A.Array values) = do
      items <- nub <$> traverse infer (toList values)
      case items of
        [item] -> Right (arraySchema item)
        [] -> Left "schemaFromExample: empty array needs an explicit item schema"
        _ -> Left "schemaFromExample: differing array item shapes need an explicit schema"
    property (key,value) = case infer value of
      Left err -> Left (K.toString key ++ ": " ++ err)
      Right item -> Right (K.toString key,item)

enumSchema :: [String] -> Json
enumSchema xs = JObject [("type",JString "string"),("enum",JArray (map JString xs))]

maybeBoolSchema :: Json
maybeBoolSchema = JObject [("type",JArray [JString "boolean",JString "null"])]

criteriaSchema :: Int -> Bool -> String
criteriaSchema n judged = encodeJSON (objectSchema [("criteria",JObject
  [("type",JString "array"),("minItems",JNumber (fromIntegral n)),("maxItems",JNumber (fromIntegral n)),
   ("items",objectSchema ([("criteria",stringSchema),("question",stringSchema),
     ("importance",enumSchema ["low","med","high","crucial"])] ++
     if judged then [("answer",maybeBoolSchema),("confidence",enumSchema ["low","med","high"])] else []))])])


-- Aeson's tokenizer handles JSON grammar, Unicode and escapes. We reject
-- duplicate keys while building the public AST (Aeson Value loses duplicates).
data Json = JObject [(String,Json)] | JArray [Json] | JString String
          | JNumber Scientific | JBool Bool | JNull deriving (Eq, Show)
parseJSON :: String -> Either String Json
parseJSON source = decodeTokens (textToTokens (T.pack source)) >>= completeJSON
completeJSON :: (Json,T.Text) -> Either String Json
completeJSON (value,remaining) = value <$ require (T.all (`elem` " \n\r\t") remaining) "Trailing JSON content"
decodeTokens :: Tokens k String -> Either String (Json,k)
decodeTokens token = case token of
  TkText content rest -> Right (JString (T.unpack content),rest)
  TkLit literal rest -> Right (case literal of LitNull -> JNull; LitTrue -> JBool True; LitFalse -> JBool False,rest)
  TkNumber number rest ->
    let value = case number of NumInteger n -> fromInteger n; NumDecimal n -> n; NumScientific n -> n
    in Right (JNumber value,rest)
  TkArrayOpen items -> (\(values,rest) -> (JArray values,rest)) <$> decodeArray items
  TkRecordOpen fields -> (\(values,rest) -> (JObject values,rest)) <$> decodeObject [] fields
  TkErr message -> Left message
decodeArray :: TkArray k String -> Either String ([Json],k)
decodeArray (TkArrayEnd rest) = Right ([],rest)
decodeArray (TkArrayErr message) = Left message
decodeArray (TkItem token) = decodeTokens token >>= (\(value,remaining) -> (\(values,rest) -> (value:values,rest)) <$> decodeArray remaining)
decodeObject :: [K.Key] -> TkRecord k String -> Either String ([(String,Json)],k)
decodeObject _ (TkRecordEnd rest) = Right ([],rest)
decodeObject _ (TkRecordErr message) = Left message
decodeObject keys (TkPair key token) =
  let distinct = require (key `notElem` keys) "Duplicate JSON key"
      remaining (value,rest) = (\(fields,end) -> ((K.toString key,value):fields,end)) <$> decodeObject (key:keys) rest
  in distinct *> (decodeTokens token >>= remaining)
encodeJSON :: Json -> String
encodeJSON = T.unpack . TE.decodeUtf8 . BL.toStrict . A.encode . jsonValue
jsonValue :: Json -> A.Value
jsonValue (JObject fields) = A.object [(K.fromString key,jsonValue value) | (key,value) <- fields]
jsonValue (JArray items) = A.toJSON (map jsonValue items)
jsonValue (JString content) = A.toJSON content
jsonValue (JNumber number) = A.Number number
jsonValue (JBool boolean) = A.Bool boolean
jsonValue JNull = A.Null
-- Presentation only; text, toResult and exports retain the original JSON.
resultMarkdown :: Prompt a => a -> String
resultMarkdown input =
  let raw = toResult input
      rendered = case origin raw of
        node:_ -> case operation node of
          "rubric-data" -> rubricMarkdown False raw
          "judge-data" -> rubricMarkdown True raw
          "answer-data" -> show <$> (parseJSON (text raw) >>= field "answer" >>= boolValue)
          "cherrypicker-data" -> selectionMarkdown raw
          "act-data" -> actionMarkdown <$> readAction raw
          "make-data" -> programMarkdown <$> readProgram raw
          op | op `elem` ["export","append-file","update-file"] -> Right ("Saved " ++ escapeHtml (inputText node))
          _ -> Right (text raw)
        [] -> Right (text raw)
  in either (const (text raw)) id rendered

markdownTable :: [String] -> [[String]] -> String
markdownTable headers rows = concatMap markdownRow (headers : map (const "---") headers : rows)
markdownRow :: [String] -> String
markdownRow cells = "| " ++ intercalate " | " cells ++ " |\n"
markdownCell :: String -> String
markdownCell = replaceText "\n" "<br>" . replaceText "|" "&#124;" . escapeHtml
jsonCell :: Json -> String
jsonCell (JString content) = markdownCell content
jsonCell JNull = "maybe"
jsonCell other = encodeJSON other
rubricMarkdown :: Bool -> Result -> Either String String
rubricMarkdown judged raw = parseJSON (text raw) >>= rubricTable judged
rubricTable :: Bool -> Json -> Either String String
rubricTable judged document =
  let keys = ["criteria","question","importance"] ++ if judged then ["answer","confidence","score"] else []
      rows = listField "criteria" (\row -> traverse (fmap jsonCell . (`field` row)) keys) document
      total = if judged then (\n -> "\n**Total:** " ++ jsonCell n ++ "\n") <$> field "total" document else Right ""
  in (++) <$> (markdownTable keys <$> rows) <*> total

actionMarkdown :: ActionReport -> String
actionMarkdown report = reportMarkdown (actionStatus report) (actionSummary report) (actionChanges report) (actionChecks report) (actionBlockers report)
programMarkdown :: ProgramReport -> String
programMarkdown report =
  let files = [artifactPath file ++ " (" ++ artifactLanguage file ++ ")" | file <- artifacts report]
  in reportMarkdown (programStatus report) (programSummary report) (files ++ runInstructions report) (programChecks report) (programBlockers report)
reportMarkdown :: Completion -> String -> [String] -> [Check] -> [String] -> String
reportMarkdown status summary details checks blockers =
  let heading = "**" ++ show status ++ ":** " ++ escapeHtml summary ++ "\n\n"
      checkRows = [[markdownCell label,show outcome,markdownCell evidence] | Check label outcome evidence <- checks]
      checkTable = if null checks then "" else "\n" ++ markdownTable ["Check","Outcome","Evidence"] checkRows
      blocked = if null blockers then "" else "\n**Blockers**\n" ++ markdownList blockers
  in heading ++ markdownList details ++ checkTable ++ blocked
markdownList :: [String] -> String
markdownList = concatMap (\item -> "- " ++ escapeHtml item ++ "\n")
selectionMarkdown :: Result -> Either String String
selectionMarkdown raw =
  let rows = parseJSON (text raw) >>= listField "excerpts" selectionRow
      table selected = if null selected then "No matches." else markdownTable ["Start (row, word)","End (row, word)","Exact excerpt"] selected
  in table <$> rows
selectionRow :: Json -> Either String [String]
selectionRow row = sequence [positionCell "start" row, positionCell "end" row, markdownCell <$> textField "text" row]
positionCell :: String -> Json -> Either String String
positionCell key row = (\(Position r w) -> show r ++ ", " ++ show w) <$> (field key row >>= readPosition)

arraySchema :: Json -> Json
arraySchema item = JObject [("type",JString "array"),("items",item)]
textField :: String -> Json -> Either String String
textField key object = field key object >>= \v -> case v of
  JString s -> Right s
  _ -> Left ("Expected text: " ++ key)
listField :: String -> (Json -> Either String a) -> Json -> Either String [a]
listField key decode object = field key object >>= arrayValue >>= mapM decode
stringsField :: String -> Json -> Either String [String]
stringsField key = listField key (\v -> case v of JString s -> Right s; _ -> Left "Expected text array")
positiveInt :: Json -> Either String Int
positiveInt (JNumber n)
  | Just value <- toBoundedInteger n, value > 0 = Right value
positiveInt _ = Left "Expected positive integer coordinate"

selectionSchema :: String
selectionSchema = encodeJSON (objectSchema [("excerpts",arraySchema (objectSchema
  [("start",position),("end",position),("text",stringSchema)]))])
  where
    position = objectSchema [("row",integer),("word",integer)]
    integer = JObject [("type",JString "integer"),("minimum",JNumber 1)]

readSelection :: String -> Result -> Either String Selection
readSelection context raw =
  let spans = snd (foldl lineSpans (0,[]) (zip [1..] (lines context)))
  in Selection <$> (parseJSON (text raw) >>= listField "excerpts" (readExcerpt context spans))
readPosition :: Json -> Either String Position
readPosition raw = Position <$> (field "row" raw >>= positiveInt) <*> (field "word" raw >>= positiveInt)
type WordSpans = [(Position,(Int,Int))]
readExcerpt :: String -> WordSpans -> Json -> Either String Excerpt
readExcerpt context spans raw =
  let first = field "start" raw >>= readPosition
      lastPosition = field "end" raw >>= readPosition
      quoted = textField "text" raw
  in Excerpt <$> first <*> lastPosition <*> quoted >>= checkedExcerpt context spans
checkedExcerpt :: String -> WordSpans -> Excerpt -> Either String Excerpt
checkedExcerpt context spans selected =
  let first = maybe (Left "Selection start is outside context") (Right . fst) (lookup (start selected) spans)
      lastPosition = maybe (Left "Selection end is outside context") Right (lookup (end selected) spans)
  in checkedRange context selected <$> first <*> lastPosition >>= id
checkedRange :: String -> Excerpt -> Int -> (Int,Int) -> Either String Excerpt
checkedRange context selected begin (lastBegin,finish) =
  let exact = take (finish - begin) (drop begin context)
  in selected <$ require (begin <= lastBegin) "Selection coordinates are reversed" <* require (excerptText selected == exact) "Selection text does not match its source coordinates"
lineSpans :: (Int,WordSpans) -> (Int,String) -> (Int,WordSpans)
lineSpans (offset,acc) (row,contents) = (offset + length contents + 1, acc ++ wordSpans row 1 offset contents)
wordSpans :: Int -> Int -> Int -> String -> WordSpans
wordSpans row column offset source =
  let (spaces,rest) = span isSpace source
      (word,remaining) = span (not . isSpace) rest
      begin = offset + length spaces
      finish = begin + length word
  in if null rest then [] else (Position row column,(begin,finish)) : wordSpans row (column+1) finish remaining

readCompletion :: Json -> Either String Completion
readCompletion = enumField [("done",Done),("partial",Partial),("blocked",Blocked)] "status"
readCheck :: Json -> Either String Check
readCheck raw =
  let label = nonemptyField "name" raw
      outcome = enumField [("passed",Passed),("failed",Failed),("not_run",NotRun)] "outcome" raw
      evidence = textField "evidence" raw
  in Check <$> label <*> outcome <*> evidence >>= checkedEvidence
checkedEvidence :: Check -> Either String Check
checkedEvidence result = result <$ require (checkOutcome result == NotRun || any (not . isSpace) (checkEvidence result)) "A reported check needs evidence"
checkSchema :: Json
checkSchema = objectSchema [("name",stringSchema),("outcome",enumSchema ["passed","failed","not_run"]),("evidence",stringSchema)]
reportFields :: [(String,Json)]
reportFields = [("status",enumSchema ["done","partial","blocked"]),("summary",stringSchema),
  ("checks",arraySchema checkSchema),("blockers",arraySchema stringSchema)]
readAction :: Result -> Either String ActionReport
readAction raw = parseJSON (text raw) >>= readActionFields
readActionFields :: Json -> Either String ActionReport
readActionFields row = ActionReport <$> readCompletion row <*> nonemptyField "summary" row <*> stringsField "changes" row <*> listField "checks" readCheck row <*> stringsField "blockers" row
readProgram :: Result -> Either String ProgramReport
readProgram raw = parseJSON (text raw) >>= readProgramFields
readProgramFields :: Json -> Either String ProgramReport
readProgramFields row = ProgramReport <$> readCompletion row <*> nonemptyField "summary" row <*> listField "artifacts" readArtifact row <*> stringsField "run" row <*> listField "checks" readCheck row <*> stringsField "blockers" row
readArtifact :: Json -> Either String Artifact
readArtifact row = Artifact <$> nonemptyField "path" row <*> nonemptyField "language" row

contextOrigins :: Command a -> [Origin]
contextOrigins c = case c of
  Judge r -> origin r; Pick r -> origin r; Jeff r -> origin r; JeffAs r -> origin r; Instruction r -> origin r
  Editing _ path exists old -> [Origin (if exists then "load" else "load-missing") path old [] Nothing Nothing []]
  _ -> []

canonical :: Command a -> a -> Result -> Result
canonical command payload raw = case command of
  Together a _ -> canonical a payload raw
  Yolo a -> canonical a payload raw
  InSession _ a -> canonical a payload raw
  Judge _ -> dataResult "judge" (encodeJSON (judgmentJSON (judgments (judgment payload)))) raw
  _ | name command `elem` ["answer","rubric","cherrypicker","jeff","jsonify","act","make"] -> dataResult (name command) (text raw) raw
    | otherwise -> raw
dataResult :: String -> String -> Result -> Result
dataResult command content raw =
  let timestamp = case origin raw of parent:_ -> createdAt parent; _ -> Nothing
  in Result content [Origin (command ++ "-data") (text raw) content [] Nothing timestamp (origin raw)]
finish :: Command a -> a -> Result -> Result -> Output a
finish command payload rendered committed = case command of
  Together a _ -> finish a payload rendered committed
  Yolo a -> finish a payload rendered committed
  InSession _ a -> finish a payload rendered committed
  Editing adding path _ _ -> Output (fileReceipt path (if adding then Appended else Replaced) committed) committed
  _ -> Output payload rendered {resultOrigin = origin committed}

rescore :: Prompt p => p -> Either String (Output Assessment)
rescore input =
  let original = toResult input
      expected = parseJSON (text original) >>= listField "criteria" readCriterion
      assessment = expected >>= (\rows -> readAssessment rows original)
      output payload = Output payload (dataResult "judge" (encodeJSON (judgmentJSON (judgments (judgment payload)))) original)
  in output <$> assessment

fileReceipt :: FilePath -> WriteMode -> Result -> FileWrite
fileReceipt path mode r = FileWrite path mode (BS.length (TE.encodeUtf8 (T.pack (text r))))

resultSession :: Result -> Maybe String
resultSession result = case origin result of
  current:_ -> findSession (parents current)
  [] -> Nothing
  where
    findSession [] = Nothing
    findSession (o:rest)
      | operation o == "codex-session" = Just (outputText o)
      | otherwise = findSession rest

-- Normalize singleton CLI options without invoking a shell. Unknown options
-- pass through unchanged. The caller must not supply positional subcommands.
normalizeArgs :: Bool -> [String] -> Either String [String]
normalizeArgs bypass args = concat . selectArgs bypass <$> argumentChunks args
argumentAliases :: [(String,String)]
argumentAliases = [("-m","--model"),("-s","--sandbox"),("-C","--cd"),("-p","--profile"),("-c","--config"),("--yolo","--dangerously-bypass-approvals-and-sandbox")]
valuedArgs, managedArgs, bypassConflicts, repeatedArgs, singletonArgs :: [String]
valuedArgs = ["--model","--sandbox","--cd","--profile","--config","--color","--output-schema","--local-provider","--image","-i","--add-dir","--enable","--disable","--env","--remote","--remote-auth-token-env","--thread-source","--cyber-access-program"]
managedArgs = ["--json","--experimental-json","--output-last-message","-o","--help","-h","--version","-V","--color"]
bypassConflicts = ["--sandbox","--full-auto","--approve-for-me","--not-so-yolo"]
repeatedArgs = ["--image","-i","--add-dir","--enable","--disable"]
singletonArgs = valuedArgs ++ ["--skip-git-repo-check","--ephemeral","--oss","--cloud","--strict-config","--trust","--ignore-user-config","--ignore-rules","--worktree","--dangerously-bypass-approvals-and-sandbox","--dangerously-bypass-hook-trust"]
type ArgumentChunk = (String,String,[String])
argumentChunks :: [String] -> Either String [ArgumentChunk]
argumentChunks [] = Right []
argumentChunks (arg:rest) =
  let (raw,suffix) = break (=='=') arg
      key = fromMaybe raw (lookup raw argumentAliases)
      transport = require (key `notElem` managedArgs) ("Commander4 manages the final-output transport; unsupported argument: " ++ arg)
      separator = require (arg `notElem` ["--","-"]) ("Unexpected positional separator: " ++ arg)
      next = if key `elem` valuedArgs && null suffix then case rest of
        [] -> Left ("Missing value for " ++ arg)
        value:remaining -> Right (Just value,remaining)
        else Right (if null suffix then Nothing else Just (drop 1 suffix),rest)
  in transport *> separator *> (next >>= appendArgument key)
appendArgument :: String -> (Maybe String,[String]) -> Either String [ArgumentChunk]
appendArgument key (value,remaining) =
  let identity = if key == "--config" then key ++ ":" ++ takeWhile (/='=') (fromMaybe "" value) else key
      tokens = key : maybe [] (:[]) value
  in ((identity,key,tokens):) <$> argumentChunks remaining
selectArgs :: Bool -> [ArgumentChunk] -> [[String]]
selectArgs _ [] = []
selectArgs bypass ((identity,key,tokens):rest) =
  let conflict = bypass && key `elem` bypassConflicts
      superseded = key `elem` singletonArgs && key `notElem` repeatedArgs && identity `elem` [other | (other,_,_) <- rest]
      remaining = selectArgs bypass rest
  in if conflict || superseded then remaining else tokens:remaining

escapeHtml :: String -> String
escapeHtml = concatMap escape
  where
    escape '&' = "&amp;"; escape '<' = "&lt;"; escape '>' = "&gt;"
    escape '"' = "&quot;"; escape '\'' = "&#39;"; escape c = [c]

-- Offline lexical highlighting: no CDN, scripts, or executable user markup.
highlight :: String -> String
highlight [] = ""
highlight s@(c:rest)
  | "--" `isPrefixOf` s || "//" `isPrefixOf` s || c == '#' =
      let (comment, tailText) = break (=='\n') s in token "comment" comment ++ highlight tailText
  | c == '"' = let (quoted, tailText) = quotedString rest in token "string" ('"':quoted) ++ highlight tailText
  | isAlphaNum c || c == '_' =
      let (word, tailText) = span (\x -> isAlphaNum x || x `elem` "_'") s
          style | word `elem` keywords = "keyword"
                | all (\x -> x >= '0' && x <= '9') word = "number"
                | otherwise = ""
      in (if null style then escapeHtml word else token style word) ++ highlight tailText
  | otherwise = escapeHtml [c] ++ highlight rest
  where
    token name content = "<span class=\"" ++ name ++ "\">" ++ escapeHtml content ++ "</span>"
    quotedString [] = ([],[])
    quotedString ('\\':x:xs) = let (a,b) = quotedString xs in ('\\':x:a,b)
    quotedString ('"':xs) = ("\"",xs)
    quotedString (x:xs) = let (a,b) = quotedString xs in (x:a,b)
    keywords = words "module import qualified as hiding where let in do data type newtype deriving class instance case of if then else forall exists theorem lemma def structure inductive Prop Type by sorry fun match with end namespace variable axiom opaque example return const function async await export default var for while true false null None True False def class from pass lambda yield try except"

htmlDocument :: String -> String -> String
htmlDocument title contents = "<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">\n" ++
  "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">" ++
  "<title>" ++ escapeHtml title ++ "</title><style>" ++
  "body{margin:0;background:#10151d;color:#e5eaf1;font:16px/1.65 system-ui,sans-serif}" ++
  "main{max-width:960px;margin:48px auto;padding:0 24px}h1{font-size:24px;font-weight:600}" ++
  "pre{white-space:pre-wrap;overflow-wrap:anywhere;background:#192230;padding:24px;border-radius:12px}" ++
  "code{font:14px/1.7 ui-monospace,SFMono-Regular,Consolas,monospace}" ++
  ".keyword{color:#c6a0f6}.string{color:#a6da95}.number{color:#f5a97f}.comment{color:#91a1b5}" ++
  ".label{color:#91a1b5;font-size:12px;text-transform:uppercase;letter-spacing:.08em}" ++
  "</style></head><body><main><h1>" ++ escapeHtml title ++ "</h1>" ++
  blocks (lines contents) ++ "</main></body></html>\n"
  where
    blocks [] = ""
    blocks (line:rest) | Just lang <- stripPrefix "```" line =
      let (codeLines, tailLines) = break (isPrefixOf "```") rest
      in "<div class=\"label\">" ++ escapeHtml lang ++ "</div><pre><code>" ++
         highlight (unlines codeLines) ++ "</code></pre>" ++ blocks (drop 1 tailLines)
    blocks ls = let (paragraph, rest) = break (isPrefixOf "```") ls
      in "<pre><code>" ++ highlight (unlines paragraph) ++ "</code></pre>" ++ blocks rest
fenced :: String -> String -> String
fenced language body = fence ++ language ++ "\n" ++ body ++
  (if null body || last body /= '\n' then "\n" else "") ++ fence ++ "\n\n"
  where fence = replicate (maximum (3 : [length xs + 1 | xs@('`':_) <- group body])) '`'

-- Read declarations from the supplied source; inspection never opens files.
sourceDefinition :: String -> String -> String
sourceDefinition key source = unlines (takeWhile (not . null) (dropWhile (not . signature) (lines source)))
  where signature line = "::" `isInfixOf` line && key `elem` words (map (\c -> if c == ',' then ' ' else c) (takeWhile (/=':') line))

replaceText :: String -> String -> String -> String
replaceText needle replacement = T.unpack . T.replace (T.pack needle) (T.pack replacement) . T.pack

splitSchemas :: [String] -> ([FilePath], [String])
splitSchemas [] = ([], [])
splitSchemas ("--output-schema":path:rest) =
  let (paths, args) = splitSchemas rest in (path:paths, args)
splitSchemas (arg:rest)
  | Just path <- stripPrefix "--output-schema=" arg =
      let (paths, args) = splitSchemas rest in (path:paths, args)
  | otherwise = let (paths, args) = splitSchemas rest in (paths, arg:args)

-- Parse JSONL once. Session metadata comes only from top-level events.
processEvents :: BL.ByteString -> Either String (Maybe String, String)
processEvents bytes = foldM processEvent (Nothing, "") (T.lines (TE.decodeUtf8With (\_ _ -> Just '\xfffd') (BL.toStrict bytes)))
processEvent :: (Maybe String, String) -> T.Text -> Either String (Maybe String, String)
processEvent (previous, errors) line = case parseJSON (T.unpack line) of
  Right event ->
    let kind = field "type" event
        reported = case (kind, field "thread_id" event) of
          (Right (JString "thread.started"), Right (JString sid)) | not (null sid), all (\c -> isAlphaNum c || c == '-') sid -> Just sid
          _ -> Nothing
        conflict = case (previous,reported) of (Just a,Just b) -> a /= b; _ -> False
        saved = if kind `elem` map (Right . JString) ["error","turn.failed"] then take diagnosticLimit (errors ++ T.unpack line ++ "\n") else errors
    in if conflict then Left "Codex reported conflicting session IDs" else Right (case reported of Just _ -> reported; _ -> previous, saved)
  Left _ -> Right (previous,errors)

mergeSchemas :: Maybe String -> Maybe String -> Either String (Maybe String)
mergeSchemas (Just left) (Just right) | left /= right = Left "Combined commands specify different output schemas"
mergeSchemas left right = Right (case right of Just _ -> right; _ -> left)

trimRetryLimit, diagnosticLimit :: Int
trimRetryLimit = 3
diagnosticLimit = 65536

data Session = Session (MVar ()) (IORef (Maybe (FilePath,String,[Origin])))
instance Eq Session where Session a _ == Session b _ = a == b
instance Show Session where show _ = "<Session; use sessionId to inspect>"

-- io. Explicit configuration, per-session state, subprocesses and files only.
loadConfig :: FilePath -> IO Config
loadConfig path = do
  settings <- readUtf8 path >>= either (throwIO . ConfigurationError) pure . parseSettings
  let sourcePath = takeDirectory path </> "Commander4.hs"
  exists <- doesFileExist sourcePath
  source <- if exists then readUtf8 sourcePath else pure ""
  pure (Config settings defaults source)

session :: IO Session
session = Session <$> newMVar () <*> newIORef Nothing
sessionId :: Session -> IO (Maybe String)
sessionId (Session _ state) = fmap (\(_,sid,_) -> sid) <$> readIORef state

-- Resolve file inputs once; later commit checks they have not changed.
prepare :: Command a -> IO (Command a)
prepare c = case c of
  Together a b -> Together <$> prepare a <*> prepare b
  Yolo a -> Yolo <$> prepare a
  InSession chat a -> InSession chat <$> prepare a
  Edit adding path -> do
    absolute <- makeAbsolute path
    exists <- doesFileExist absolute
    unless (adding || exists) $ throwIO (ConfigurationError ("update requires an existing file: " ++ absolute))
    old <- if exists then readUtf8 absolute else pure ""
    pure (Editing adding absolute exists old)
  Load path -> Load <$> makeAbsolute path
  Export fmt path -> Export fmt <$> makeAbsolute path
  _ -> pure c

run :: Prompt p => Config -> Command a -> p -> IO (Output a)
run cfg original input = do
  command <- prepare original
  output <- case command of
    Load path -> do
      contents <- readUtf8 path
      result <- record "load" path contents [] Nothing []
      pure (Output (LoadedFile path contents) result)
    Export fmt path -> do
      let contents = if fmt == HTML then htmlDocument (takeFileName path) (text input) else text input
      atomicWrite path contents
      result <- record "export" path (text input) [] Nothing (origin input)
      pure (Output (fileReceipt path (Exported fmt) (toResult contents)) result)
    _ -> modelRun cfg command (toResult input)
  when (fromMaybe True (streamOutput (resolve cfg (name command)))) (putStrLn (resultMarkdown output) >> hFlush stdout)
  pure output

modelRun :: Config -> Command a -> Result -> IO (Output a)
modelRun cfg command input = do
  requestedSchema <- either (throwIO . ConfigurationError) pure (schema command)
  message <- either (throwIO . ConfigurationError) pure (prompt cfg command input)
  let items = leaves command
      chats = nub [chat | SomeCommand (Resume chat) <- items]
      opts = foldl overlay (resolve cfg (name command)) [resolve cfg (name c) | SomeCommand c <- items]
      bypass :: Command b -> Bool
      bypass c = case c of Yolo _ -> True; Together a b -> bypass a || bypass b; InSession _ a -> bypass a; _ -> False
      chosen = if bypass command then opts {bypassPermissions=Just True} else opts
      histories = origin input ++ concat [contextOrigins c | SomeCommand c <- items]
      limits = [k | SomeCommand (Trim (WordLimit k)) <- items]
      edits = [(adding,path,exists,old) | SomeCommand (Editing adding path exists old) <- items]
  when (length chats > 1) $ throwIO (ConfigurationError "A combined prompt cannot target different sessions")
  -- External schemas are resolved at execution, never during composition.
  suppliedSchemas <- mapM (\(SomeCommand c) -> case schema c of
    Right (Just s) -> pure (Just s)
    _ -> case fst (splitSchemas (extraArgs (resolve cfg (name c)))) of
      [] -> pure Nothing
      paths -> Just <$> readUtf8 (last paths)) items
  let schemas = nub ([s | Just s <- suppliedSchemas] ++ maybe [] (:[]) requestedSchema)
  when (length schemas > 1) $ throwIO (ConfigurationError "Combined commands specify different output schemas")
  let effectiveSchema = case schemas of [] -> Nothing; s:_ -> Just s
      perform settings sid previous observe = withSchema settings effectiveSchema $ \selected -> do
        response <- executeInSession sid selected message
        raw <- recordModel (name command) message response (previous ++ histories)
        observe raw
        limited <- case limits of [] -> pure raw; _ -> shorten cfg observe selected (minimum limits) 0 raw
        -- Validate before any writes, even when a text modifier determines display.
        payload <- either (throwIO . InvalidResult) pure (validate command limited)
        let rendered = canonical command payload limited
        committed <- foldM (\r (adding,path,exists,old) -> commitEdit adding path exists old r) rendered edits
        pure (finish command payload rendered committed)
  case chats of
    [] -> perform chosen Nothing [] (const (pure ()))
    [Session lock state] -> withMVar lock $ \_ -> do
      saved <- readIORef state
      let selected = chosen {directory = case saved of Nothing -> directory chosen; Just (cwd,_,_) -> Just cwd}
          sid = fmap (\(_,s,_) -> s) saved
          ps = maybe [] (\(_,_,p) -> p) saved
          observe r = do
            actual <- maybe (throwIO (InvalidResult "Codex returned no session ID")) pure (resultSession r)
            let cwd = case origin r of o:_ -> fromMaybe "." (workingDirectory o); _ -> "."
            writeIORef state (Just (cwd,actual,origin r))
      when (any (`elem` ["--ephemeral","--ephemeral=true"]) (extraArgs selected)) $
        throwIO (ConfigurationError "A reusable session cannot use --ephemeral")
      perform selected sid ps observe
    _ -> throwIO (ConfigurationError "Conflicting sessions")

withSchema :: Options -> Maybe String -> (Options -> IO a) -> IO a
withSchema opts Nothing action = action opts
withSchema opts (Just s) action = withTemp "commander4-schema.json" $ \path -> do
  writeUtf8 path s
  action opts {outputSchema=Just path}

shorten :: Config -> (Result -> IO ()) -> Options -> Int -> Int -> Result -> IO Result
shorten cfg observe opts limit retries previous
  | actual <= limit = pure previous
  | retries >= trimRetryLimit = throwIO (TrimLimitExceeded limit (retries+1) previous)
  | otherwise = do
      when (any (`elem` ["--ephemeral","--ephemeral=true"]) (extraArgs opts)) $
        throwIO (TrimRetryUnavailable "Cannot resume an ephemeral session" previous)
      sid <- maybe (throwIO (TrimRetryUnavailable "Codex did not return a session ID" previous)) pure (resultSession previous)
      message <- either (throwIO . ConfigurationError) pure $ template cfg "trim" "retry_prompt" >>= renderTemplate
        [("words",show limit),("actual_words",show actual),("attempt",show (retries+1)),("input",text previous)]
      response <- executeInSession (Just sid) opts message
      corrected <- recordModel "trim-retry" message response (origin previous)
      observe corrected
      shorten cfg observe opts limit (retries+1) corrected
  where actual = length (words (text previous))

record :: String -> String -> String -> [String] -> Maybe FilePath -> [Origin] -> IO Result
record name input output argv cwd ps = do
  now <- show <$> getCurrentTime
  pure (Result output [Origin name input output argv cwd (Just now) ps])

-- Session metadata lives in the existing origin tree, preserving compatibility
-- with saved version-1 origins and retaining the exact session across retries.
recordModel :: String -> String -> (String, [String], FilePath, Maybe String) -> [Origin] -> IO Result
recordModel name prompt (output, argv, cwd, sidValue) ps =
  record name prompt output argv (Just cwd)
    (maybe [] (\sid -> [Origin "codex-session" "" sid [] (Just cwd) Nothing []]) sidValue ++ ps)

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  bytes <- BS.readFile path
  either (throwIO . InvalidResult . (("Invalid UTF-8 in " ++ path ++ ": ") ++) . show)
    (pure . T.unpack) (TE.decodeUtf8' bytes)

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path = BS.writeFile path . TE.encodeUtf8 . T.pack

commitEdit :: Bool -> FilePath -> Bool -> String -> Result -> IO Result
commitEdit adding absolute existed old generated = do
  existsNow <- doesFileExist absolute
  now <- if existsNow then readUtf8 absolute else pure ""
  when (existsNow /= existed || now /= old) $ throwIO (FileChanged absolute)
  let separator = if null now || last now == '\n' || null (text generated) then "" else "\n"
      resultText = if adding then now ++ separator ++ text generated else text generated
  atomicWrite absolute resultText
  record (if adding then "append-file" else "update-file") absolute resultText [] Nothing
    (origin generated)

-- | A compact, versioned Haskell data representation, not executable Haskell.
saveOrigin :: Prompt a => FilePath -> a -> IO ()
saveOrigin path r = atomicWrite path (show (1::Int, text r, origin r) ++ "\n")

loadOrigin :: FilePath -> IO Result
loadOrigin path = do
  contents <- readUtf8 path
  case readMaybe contents :: Maybe (Int, String, [Origin]) of
    Just (1, contentsText, origins) -> pure (Result contentsText origins)
    _ -> throwIO (InvalidResult "Invalid or unsupported Commander4 origin file")

atomicWrite :: FilePath -> String -> IO ()
atomicWrite path contents = do
  createDirectoryIfMissing True (takeDirectory path)
  bracket (openTempFile (takeDirectory path) ".commander4-write") cleanup $ \(tmp, handle) -> do
    hClose handle
    writeUtf8 tmp contents
    exists <- doesFileExist path
    when exists (getPermissions path >>= setPermissions tmp)
    renameFile tmp path
  where cleanup (tmp, handle) = ignoreIO (hClose handle) >> ignoreIO (removeFile tmp)

ignoreIO :: IO () -> IO ()
ignoreIO action = action `catch` (\(_ :: IOException) -> pure ())

withTemp :: String -> (FilePath -> IO a) -> IO a
withTemp name action = do
  tmp <- getTemporaryDirectory
  bracket (openTempFile tmp name) (\(p,h) -> ignoreIO (hClose h) >> ignoreIO (removeFile p)) $
    \(p,h) -> hClose h >> action p


executeInSession :: Maybe String -> Options -> String -> IO (String, [String], FilePath, Maybe String)
executeInSession requestedSession opts prompt = withTemp "commander4-final.txt" $ \finalPath -> do
  -- Resolve explicit relative executable/schema paths before changing cwd.
  bin <- let p = fromMaybe "codex" (executable opts)
         in if any isPathSeparator p then makeAbsolute p else pure p
  schemaPath <- traverse makeAbsolute (outputSchema opts)
  let bypass = fromMaybe (any (`elem` ["--yolo", "--dangerously-bypass-approvals-and-sandbox"])
                     (extraArgs opts)) (bypassPermissions opts)
      settings = optionArgs opts {directory=Nothing, outputSchema=schemaPath}
  normalizedRaw <- either (throwIO . ConfigurationError) pure (normalizeArgs bypass settings)
  normalized <- absolutePaths normalizedRaw
  cwd <- case findFlag "--cd" normalized of
    Just path -> pure path
    Nothing -> maybe getCurrentDirectory makeAbsolute (directory opts)
  let invocationOptions = case requestedSession of Nothing -> normalized; Just _ -> resumeOptions normalized
      args = ["exec"] ++ invocationOptions ++
        ["--dangerously-bypass-approvals-and-sandbox" | bypass &&
          "--dangerously-bypass-approvals-and-sandbox" `notElem` normalized] ++
        ["--color", "never", "--json", "--output-last-message", finalPath] ++
        maybe [] (\sid -> ["resume", sid]) requestedSession ++ ["-"]
      process = Process.setWorkingDir cwd . Process.setCreateGroup True .
        Process.setStdin (Process.byteStringInput (BL.fromStrict (TE.encodeUtf8 (T.pack prompt)))) .
        Process.setStdout Process.byteStringOutput . Process.setStderr Process.byteStringOutput $ Process.proc bin args
  (status, events, errors) <- Process.withProcessTerm process $ \child ->
    atomically ((,,) <$> Process.waitExitCodeSTM child <*> Process.getStdout child <*> Process.getStderr child)
      `onException` ignoreIO (interruptProcessGroupOf (Process.unsafeProcessHandle child))
  (reportedSession, eventErrors) <- either (throwIO . InvalidResult) pure (processEvents events)
  let diagnostic = BL.toStrict errors <> TE.encodeUtf8 (T.pack eventErrors)
  case status of
    ExitFailure code -> throwIO (ExecutionError bin args code (decode diagnostic))
    ExitSuccess -> do
      case (requestedSession, reportedSession) of
        (Just expected, Just actual) | expected /= actual ->
          throwIO (InvalidResult "Codex resumed a different session than requested")
        _ -> pure ()
      final <- readUtf8 finalPath
      -- A successful CLI run must honor --output-last-message. Do not silently
      -- pass a progress log or an empty failed run into the next DSL command.
      when (null final) $ throwIO (InvalidResult "Codex exited successfully but produced no final message")
      -- Store the actual invocation, with the ephemeral output path labeled.
      let recorded = replaceFinal args
      pure (final, recorded, cwd, case reportedSession of Just sid -> Just sid; Nothing -> requestedSession)
  where
    -- Keep original model, permissions, schema and cwd, but do not recreate a
    -- worktree, re-trust a project, or reattach initial images on each retry.
    resumeOptions ("--image":_:rest) = resumeOptions rest
    resumeOptions ("-i":_:rest) = resumeOptions rest
    resumeOptions (arg:rest)
      | arg `elem` ["--worktree", "--trust"] = resumeOptions rest
      | otherwise = arg : resumeOptions rest
    resumeOptions [] = []
    absolutePaths (flag:path:rest) | flag `elem` ["--cd", "--output-schema", "--add-dir"] = do
      absolute <- makeAbsolute path
      remaining <- absolutePaths rest
      pure (flag:absolute:remaining)
    absolutePaths (a:rest) = (a:) <$> absolutePaths rest
    absolutePaths [] = pure []
    findFlag flag (a:b:rest) | flag == a = Just b
                           | otherwise = findFlag flag (b:rest)
    findFlag _ _ = Nothing
    decode = T.unpack . TE.decodeUtf8With (\_ _ -> Just '\xfffd')
    replaceFinal ("--output-last-message":_:rest) = "--output-last-message":"<temporary>":replaceFinal rest
    replaceFinal (a:rest) = a:replaceFinal rest
    replaceFinal [] = []

{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE CPP #-}

-- | A prompt DSL over @codex exec@. Load with @ghci Commander4.hs@.
-- Only packages shipped with GHC are required. See README.md for examples.
module Commander4
  ( Result, Output, value, text, origin, Origin(..), Prompt(..), decorate, (<+>), history
  , Reply(..), Shortened(..), Formatted(..), Assessment(..)
  , Selection(..), Excerpt(..), Position(..), LoadedFile(..), FileWrite(..), WriteMode(..)
  , Completion(..), CheckOutcome(..), Check(..), ActionReport(..), ProgramReport(..), Artifact(..)
  , Json(..), parseJSON, encodeJSON, decodeOutput
  , call, answer, trim, rubric, judge, cherrypicker, format, jeff, jsonify
  , session, resume, Session, sessionId
  , Rubric(..), Criterion(..), Importance(..), Confidence(..)
  , Judgment(..), JudgedCriterion(..), resultMarkdown, rescore
  , act, make, yolo, export, exportAs, Format(..), load, update, append
  , saveOrigin, loadOrigin, info, InfoTarget
  , Options(..), defaults, withOptions, using, quiet, refined, setResultPrinter, CommanderError(..)
  ) where

import Prelude hiding (readFile, writeFile, appendFile)
import Control.Concurrent (ThreadId, myThreadId, forkFinally, killThread)
import Control.Concurrent.MVar
import Control.Exception hiding (handle)
import Control.Monad (unless, when, void, foldM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (chr, isAlphaNum, isSpace, toLower)
import Data.List (intercalate, isPrefixOf, stripPrefix, nub, group)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy(..))
import Data.IORef
import Data.Unique (newUnique, hashUnique)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Numeric (readHex)
import System.Directory hiding (executable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import System.Process
import Text.Parsec hiding (try, space, token, tokens, Reply)
import qualified Text.Parsec as P
import Text.Parsec.String (Parser)
import Text.Read (readMaybe)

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
-- The private decoder lets <+> retain the payload type without a second call.
data Output a = Output
  { value :: a, outputResult :: Result
  , outputDecoder :: Result -> Either String a
  }
instance Eq a => Eq (Output a) where
  a == b = value a == value b && outputResult a == outputResult b
instance Show (Output a) where show = resultMarkdown . toResult
instance Prompt (Output a) where toResult = outputResult

text :: Prompt a => a -> String
text = resultText . toResult
origin :: Prompt a => a -> [Origin]
origin = resultOrigin . toResult

newtype Reply = Reply { replyText :: String } deriving (Eq, Show)
data Shortened = Shortened
  { shortenedText :: String, wordLimit :: Int, wordCount :: Int } deriving (Eq, Show)
data Formatted = Formatted
  { formattedText :: String, formatName :: String } deriving (Eq, Show)
data Assessment = Assessment
  { judgment :: Judgment, totalScore :: Double } deriving (Eq, Show)
data Position = Position { rowNumber :: Int, wordNumber :: Int } deriving (Eq, Read, Show)
data Excerpt = Excerpt
  { start :: Position, end :: Position, excerptText :: String } deriving (Eq, Show)
newtype Selection = Selection { excerpts :: [Excerpt] } deriving (Eq, Show)
data LoadedFile = LoadedFile
  { loadedPath :: FilePath, loadedContent :: String } deriving (Eq, Show)
data WriteMode = Exported Format | Replaced | Appended deriving (Eq, Show)
data FileWrite = FileWrite
  { writtenPath :: FilePath, writeMode :: WriteMode, writtenBytes :: Int } deriving (Eq, Show)
data Completion = Done | Partial | Blocked deriving (Eq, Read, Show)
data CheckOutcome = Passed | Failed | NotRun deriving (Eq, Read, Show)
data Check = Check
  { checkName :: String, checkOutcome :: CheckOutcome, checkEvidence :: String } deriving (Eq, Show)
data ActionReport = ActionReport
  { actionStatus :: Completion, actionSummary :: String, actionChanges :: [String]
  , actionChecks :: [Check], actionBlockers :: [String] } deriving (Eq, Show)
data Artifact = Artifact
  { artifactPath :: FilePath, artifactLanguage :: String } deriving (Eq, Show)
data ProgramReport = ProgramReport
  { programStatus :: Completion, programSummary :: String, artifacts :: [Artifact]
  , runInstructions :: [String], programChecks :: [Check], programBlockers :: [String] } deriving (Eq, Show)

-- Captured commands use an inert payload while building instructions. That
-- placeholder never escapes <+>; real invocations always decode before returning.
output :: a -> (Result -> Either String a) -> IO Result -> IO (Output a)
output placeholder decode action = do
  r <- action
  capturing <- currentCapture
  v <- case capturing of
    Just _ -> pure placeholder
    Nothing -> either (throwIO . InvalidResult) pure (decode r)
  pure (Output v r decode)

-- | Validate application-specific JSON into a domain ADT, preserving history.
decodeOutput :: Prompt p => (Json -> Either String a) -> p -> Either String (Output a)
decodeOutput decode original = do
  v <- parseJSON (text original) >>= decode
  pure (Output v (toResult original) (\r -> parseJSON (text r) >>= decode))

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

infixr 5 <+>
-- | Text joins retain their old behavior. Command operands build a reusable
-- one-call prompt; partial arguments (such as trim's word count) are preserved.
type family CommandLike a where
  CommandLike (a -> IO b) = 'True
  CommandLike (IO (a -> IO b)) = 'True
  CommandLike a = 'False

type family EitherCommand a b where
  EitherCommand 'True b = 'True
  EitherCommand a 'True = 'True
  EitherCommand a b = 'False

-- A text modifier cannot erase a structured payload. Otherwise the rightmost
-- command determines the payload. Incompatible JSON schemas still fail before IO.
type family TextPayload a where
  TextPayload Reply = 'True
  TextPayload Shortened = 'True
  TextPayload Formatted = 'True
  TextPayload Result = 'True
  TextPayload a = 'False

type family SelectLeft a b where
  SelectLeft 'False 'True = 'True
  SelectLeft a b = 'False

type family Pick side a b where
  Pick 'True a b = a
  Pick 'False a b = b

type family PreferLeft a b where
  PreferLeft a Result = 'True
  PreferLeft Result b = 'False
  PreferLeft a b = SelectLeft (TextPayload a) (TextPayload b)

type Selected a b = Pick (PreferLeft a b) a b

class SelectOutput side a b where
  selectOutput :: Proxy side -> Output a -> Output b -> Output (Pick side a b)
instance SelectOutput 'True a b where selectOutput _ a _ = a
instance SelectOutput 'False a b where selectOutput _ _ b = b

type family Joined flag a b where
  Joined 'True a b = IO (Result -> IO (Output (Selected (Operand a) (Operand b))))
  Joined 'False a b = Result

class JoinValues flag a b where
  joinValues :: Proxy flag -> a -> b -> Joined flag a b

instance (Prompt a, Prompt b) => JoinValues 'False a b where
  joinValues _ = joinText

instance (PromptOperand a, PromptOperand b,
          SelectOutput (PreferLeft (Operand a) (Operand b)) (Operand a) (Operand b))
      => JoinValues 'True a b where
  joinValues _ a b = do
    (left, leftOutput) <- prepareOperand a
    (right, rightOutput) <- prepareOperand b
    let selected = selectOutput (Proxy :: Proxy (PreferLeft (Operand a) (Operand b))) leftOutput rightOutput
    pure (\input -> output (value selected) (outputDecoder selected) (runCombined (left ++ right) input))

(<+>) :: forall a b. JoinValues (EitherCommand (CommandLike a) (CommandLike b)) a b
      => a -> b -> Joined (EitherCommand (CommandLike a) (CommandLike b)) a b
a <+> b = joinValues (Proxy :: Proxy (EitherCommand (CommandLike a) (CommandLike b))) a b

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
  { configFile :: Maybe FilePath
  , executable :: Maybe FilePath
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
defaults = Options Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing []

overlay :: Options -> Options -> Options
overlay a b = Options
  (pick configFile) (pick executable) (pick model) (pick reasoningEffort)
  (pick directory) (pick sandbox) (pick outputSchema) (pick streamOutput)
  (pick bypassPermissions) (extraArgs a ++ extraArgs b)
  where
    pick :: (Options -> Maybe v) -> Maybe v
    pick f = case f b of Just x -> Just x; Nothing -> f a

-- Scoped options are isolated by Haskell thread, restored even on exceptions.
-- They intentionally do not propagate to forkIO children.
{-# NOINLINE scopes #-}
scopes :: MVar (M.Map ThreadId [Options])
scopes = unsafePerformIO (newMVar M.empty)

withOptions :: Options -> IO a -> IO a
withOptions opts action = inspectCommand "withOptions" >> bracket acquire release (const action)
  where
    acquire = do
      tid <- myThreadId
      modifyMVar_ scopes (pure . M.insertWith (++) tid [opts])
      pure tid
    release tid = modifyMVar_ scopes $ \m -> pure $ case M.lookup tid m of
      Just (_:rest) | not (null rest) -> M.insert tid rest m
      _ -> M.delete tid m

optionLayers :: IO [Options]
optionLayers = do
  tid <- myThreadId
  layers <- withMVar scopes (pure . M.findWithDefault [] tid)
  pure (reverse layers)

currentOptions :: IO Options
currentOptions = foldl overlay defaults <$> optionLayers

using :: FilePath -> IO a -> IO a
using path action = inspectCommand "using" >> withOptions defaults { configFile = Just path } action

quiet :: IO a -> IO a
quiet action = inspectCommand "quiet" >> withOptions defaults { streamOutput = Just False } action

-- | Run a workflow silently, then print and return only its final result.
refined :: Prompt a => IO a -> IO a
refined action = do
  inspectCommand "refined"
  r <- quiet action
  _ <- printResult (toResult r)
  pure r

-- | Install a process-local presentation hook. Notebook integration defers
-- presentation to IHaskell's rich display of the cell's returned Result.
{-# NOINLINE resultPrinter #-}
resultPrinter :: MVar (String -> IO ())
resultPrinter = unsafePerformIO (newMVar (\s -> putStrLn s >> hFlush stdout))

setResultPrinter :: (String -> IO ()) -> IO ()
setResultPrinter printer = inspectCommand "setResultPrinter" >> modifyMVar_ resultPrinter (const (pure printer))

emitResultText :: String -> IO ()
emitResultText s = readMVar resultPrinter >>= ($ s)

-- | An explicit per-scope modifier, not a global permission change.
yolo :: IO a -> IO a
yolo action = inspectCommand "yolo" >> withOptions defaults { bypassPermissions = Just True } action

-- The configuration schema uses strings, booleans, and arrays of strings.
-- This parser accepts the corresponding TOML basic/literal/multiline strings,
-- Unicode escapes, comments, multiline arrays and dotted section headings.
data Value = VString String | VBool Bool | VArray [String] deriving Show
data Entry = Section String | Binding String Value deriving Show
type Settings = M.Map String (M.Map String Value)

tomlSpace :: Parser ()
tomlSpace = skipMany (void (oneOf " \t\r\n") <|> comment)
  where comment = char '#' >> void (many (noneOf "\n"))

horizontal :: Parser ()
horizontal = skipMany (oneOf " \t")

tomlString :: Parser String
tomlString = P.try multiBasic <|> P.try multiLiteral <|> basic <|> literal
  where
    initialNewline = optional (P.try (string "\r\n") <|> string "\n")
    multiBasic = string "\"\"\"" >> initialNewline >>
      fmap concat (manyTill piece (P.try (string "\"\"\"")))
    piece = P.try continuation <|> ((:[]) <$> escaped) <|> ((:[]) <$> noneOf "\\")
    continuation = char '\\' >> horizontal >> (P.try (string "\r\n") <|> string "\n") >>
      skipMany (oneOf " \t\r\n") >> pure ""
    multiLiteral = string "'''" >> initialNewline >> manyTill anyChar (P.try (string "'''"))
    basic = char '"' *> many (escaped <|> noneOf "\"\\\r\n") <* char '"'
    literal = char '\'' *> many (noneOf "'\r\n") <* char '\''
    escaped = char '\\' >> choice
      [ char 'b' >> pure '\b', char 't' >> pure '\t', char 'n' >> pure '\n'
      , char 'f' >> pure '\f', char 'r' >> pure '\r', char '"' >> pure '"'
      , char '\\' >> pure '\\', char 'u' >> unicode 4, char 'U' >> unicode 8 ]
    unicode n = do
      digits <- count n hexDigit
      value <- case readHex digits :: [(Integer, String)] of
        [(v, "")] -> pure v
        _ -> fail "invalid Unicode escape"
      if value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff)
        then fail "invalid Unicode scalar" else pure (chr (fromInteger value))

tomlDocument :: Parser [Entry]
tomlDocument = tomlSpace *> many (entry <* tomlSpace) <* eof
  where
    key = many1 (satisfy (\c -> isAlphaNum c || c `elem` "_-"))
    entry = do
      e <- section <|> binding
      horizontal
      optional (char '#' >> many (noneOf "\r\n"))
      void (P.try (string "\r\n") <|> string "\n") <|> eof
      pure e
    section = Section . intercalate "." <$> (char '[' *> horizontal *>
      sepBy1 key (P.try (horizontal *> char '.' <* horizontal)) <* horizontal <* char ']')
    binding = do
      k <- key <* horizontal <* char '=' <* horizontal
      v <- (VString <$> tomlString) <|> (string "true" >> pure (VBool True)) <|>
        (string "false" >> pure (VBool False)) <|> array
      pure (Binding k v)
    array = VArray <$> (char '[' *> tomlSpace *>
      sepEndBy (tomlString <* tomlSpace) (char ',' *> tomlSpace) <* char ']')

readSettings :: FilePath -> IO Settings
readSettings path = do
  raw <- readUtf8 path
  es <- either (throwIO . ConfigurationError . show) pure (parse tomlDocument path raw)
  snd <$> foldEntries ("", M.empty) es
  where
    foldEntries state [] = pure state
    foldEntries (section, m) (entry:rest) = case entry of
      Section s -> do
        unless (s == "defaults" || s `elem` map ("commands." ++) commandNames) $
          throwIO (ConfigurationError ("Unknown section: " ++ s))
        when (M.member s m) $ throwIO (ConfigurationError ("Duplicate section: " ++ s))
        foldEntries (s, M.insert s M.empty m) rest
      Binding k v -> do
        when (null section) $ throwIO (ConfigurationError "Put settings in [defaults] or [commands.name]")
        unless (k `elem` ["prompt", "combine_prompt", "retry_prompt", "executable", "model", "reasoning_effort", "directory",
                          "sandbox", "output_schema", "stream", "yolo", "args"]) $
          throwIO (ConfigurationError ("Unknown setting: " ++ section ++ "." ++ k))
        unless (validType k v) $ throwIO (ConfigurationError ("Wrong type: " ++ section ++ "." ++ k))
        let fields = M.findWithDefault M.empty section m
        when (M.member k fields) $ throwIO (ConfigurationError ("Duplicate setting: " ++ section ++ "." ++ k))
        foldEntries (section, M.insert section (M.insert k v fields) m) rest
    validType "args" (VArray _) = True
    validType k (VBool _) = k `elem` ["stream", "yolo"]
    validType k (VString _) = k `notElem` ["args", "stream", "yolo"]
    validType _ _ = False

commandNames :: [String]
commandNames = ["call", "answer", "trim", "rubric", "judge", "cherrypicker",
  "format", "jeff", "jsonify", "act", "make", "combine", "update", "append"]

settingsOptions :: M.Map String Value -> Options
settingsOptions m = defaults
  { executable = str "executable", model = str "model", reasoningEffort = str "reasoning_effort"
  , directory = str "directory", sandbox = str "sandbox", outputSchema = str "output_schema"
  , streamOutput = boolean "stream", bypassPermissions = boolean "yolo"
  , extraArgs = case M.lookup "args" m of Just (VArray xs) -> xs; _ -> [] }
  where
    str k = case M.lookup k m of Just (VString s) -> Just s; _ -> Nothing
    boolean k = case M.lookup k m of Just (VBool b) -> Just b; _ -> Nothing

resolve :: String -> IO (Options, M.Map String Value)
resolve name = do
  runtimeLayers <- optionLayers
  path <- configurationPath
  config <- readSettings path
  let global = M.findWithDefault M.empty "defaults" config
      local = M.findWithDefault M.empty ("commands." ++ name) config
      layers = [settingsOptions global, settingsOptions local] ++ runtimeLayers
      opts = foldl overlay defaults layers
      -- Materialize each layer's argv before merging so per-call fields beat
      -- even raw flags set by a global or command-specific args array.
      layeredArgs = concatMap optionArgs layers
  pure (opts { model = Nothing, reasoningEffort = Nothing, sandbox = Nothing, directory = Nothing,
               outputSchema = Nothing, extraArgs = layeredArgs }, local)

configurationPath :: IO FilePath
configurationPath = do
  runtime <- currentOptions
  envPath <- lookupEnv "COMMANDER4_PROMPTS"
  pure (fromMaybe (fromMaybe "prompts.toml" envPath) (configFile runtime))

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
    breakEnd (c:rest) = do (k, tailText) <- breakEnd rest; pure (c:k, tailText)

-- Prompt construction is scoped to the current Haskell thread. Built-in model
-- commands record their requests here without starting Codex. File edits are
-- deferred until the combined result exists; schema contents outlive temp files.
data Prepared = Prepared
  { preparedName :: String, preparedPrompt :: String, preparedMarker :: String
  , preparedOptions :: Options, preparedOrigins :: [Origin]
  , preparedLimit :: Maybe Int, preparedSchema :: Maybe String
  , preparedEdit :: Maybe (Bool, FilePath, Bool, String)
  , preparedCheck :: Maybe (Result -> IO Result)
  , preparedSession :: Maybe Session
  }

data CaptureFrame = CaptureFrame String [Prepared]

-- Inspection identifies a built-in at its entry point, before it resolves
-- prompts, opens user files, changes settings, or starts a model process.
data Inspection = Inspection [String] (Maybe [Prepared])
instance Show Inspection where show _ = "Commander4 command inspection"
instance Exception Inspection

{-# NOINLINE inspections #-}
inspections :: MVar (M.Map ThreadId Int)
inspections = unsafePerformIO (newMVar M.empty)

isInspecting :: IO Bool
isInspecting = do
  tid <- myThreadId
  withMVar inspections (pure . M.member tid)

inspectCommand :: String -> IO ()
inspectCommand name = do
  active <- isInspecting
  when active $ throwIO (Inspection [name] Nothing)

class InspectionArgument a where
  inspectionArgument :: a

-- Only inspection defaults an otherwise polymorphic Prompt argument to Result.
-- Concrete argument types keep their own probes; command APIs are unchanged.
instance {-# INCOHERENT #-} (a ~ Result) => InspectionArgument a where
  inspectionArgument = toResult "<input>"
instance InspectionArgument String where inspectionArgument = "<parameter>"
instance InspectionArgument Int where inspectionArgument = 100
instance InspectionArgument (Output Rubric) where inspectionArgument = Output (Rubric []) (toResult "<rubric>") (readRubric 1)
instance InspectionArgument Session where inspectionArgument = error "Inspection must not evaluate session"
instance InspectionArgument Options where inspectionArgument = defaults
instance InspectionArgument Format where inspectionArgument = HTML
instance (a ~ Result) => InspectionArgument (IO a) where inspectionArgument = pure (toResult "<input>")
instance InspectionArgument (a -> b) where
  inspectionArgument _ = error "Inspection must not evaluate a callback"

class InspectionCallable a where
  inspectApply :: a -> IO ()
instance InspectionCallable (IO a) where inspectApply = void
instance (InspectionArgument a, InspectionCallable b) => InspectionCallable (a -> b) where
  inspectApply f = inspectApply (f inspectionArgument)

class InfoTarget a where
  identifyInfo :: a -> IO Inspection
instance InfoTarget String where
  identifyInfo name = pure (Inspection [name] Nothing)
instance (InspectionArgument a, InspectionCallable b) => InfoTarget (a -> b) where
  identifyInfo f = inspectAction (inspectApply (f inspectionArgument))
instance InfoTarget (IO a) where
  identifyInfo = inspectAction

inspectAction :: IO a -> IO Inspection
inspectAction action = bracket enter leave $ \_ -> do
  found <- try (void action) :: IO (Either Inspection ())
  case found of
    Left description -> pure description
    Right _ -> throwIO (ConfigurationError "Expected a Commander4 command; use info \"name\" for pure helpers")
  where
    enter = do
      tid <- myThreadId
      modifyMVar_ inspections (pure . M.insertWith (+) tid 1)
      pure tid
    leave tid = modifyMVar_ inspections $ \m -> pure $ case M.lookup tid m of
      Just n | n > 1 -> M.insert tid (n-1) m
      _ -> M.delete tid m

-- | Local, live documentation: type, prompt templates, implementation, and
-- shared runner code. No Codex call. Name lookup also covers pure helpers.
info :: InfoTarget a => a -> IO (Output Formatted)
info target = output (Formatted "" "markdown") (\r -> Right (Formatted (text r) "markdown")) $ do
  description <- identifyInfo target
  document <- renderInfo description
  record "info" "Local command inspection" document [] Nothing [] >>= printResult

renderInfo :: Inspection -> IO String
renderInfo (Inspection names prepared) = do
  (sourcePath, source) <- infoSource
  configPath <- configurationPath >>= makeAbsolute
  configExists <- doesFileExist configPath
  settings <- if configExists then readSettings configPath else pure M.empty
  let blocks = sourceBlocks source
      requested = nub names
      renderName name = do
        let symbol = if name == "combine" then "runCombined" else name
            signature = sourceSignature symbol blocks
            implementation = sourceDefinition symbol blocks
            promptName = name
            local = M.findWithDefault M.empty ("commands." ++ promptName) settings
            template key = case M.lookup key local of Just (VString s) -> Just s; _ -> Nothing
        when (null implementation && null signature && name /= "instruction") $
          throwIO (ConfigurationError ("Unknown command or helper: " ++ name))
        let promptSection = case template "prompt" of
              Just p -> "### Prompt (`commands." ++ promptName ++ "`)\n\n" ++ fenced "text" p
              Nothing | name == "call" -> "### Prompt\n\nNo predefined prompt: supplied text is sent directly to Codex.\n\n"
                      | name == "instruction" -> "Additional instruction text in the combined prompt.\n\n"
                      | otherwise -> "### Prompt\n\nNo standalone model prompt; this is a local helper or execution modifier.\n\n"
            combinedSection = case template "combine_prompt" of
              Just p -> "### Instruction when combined with `<+>`\n\n" ++ fenced "text" p
              Nothing -> ""
            retrySection = case template "retry_prompt" of
              Just p -> "### Same-session shortening retry\n\n" ++ fenced "text" p
              Nothing -> ""
            deps = nub (infoDependencies name)
            shared = concat ["#### `" ++ dependency ++ "`\n\n" ++
                     fenced "haskell" (sourceSignature dependency blocks ++ sourceDefinition dependency blocks)
                     | dependency <- deps, not (null (sourceDefinition dependency blocks))]
            internals = if null shared then "" else
              "<details>\n<summary>Shared implementation: " ++ intercalate ", " deps ++ "</summary>\n\n" ++ shared ++ "</details>\n\n"
        pure ("## `" ++ name ++ "`\n\n" ++
          (if null signature then "" else "### Type\n\n" ++ fenced "haskell" signature) ++
          promptSection ++ combinedSection ++ retrySection ++
          (if null implementation then "" else "### Code\n\n" ++ fenced "haskell" implementation) ++ internals)
  sections <- mapM renderName requested
  let compiled = case prepared of
        Nothing -> ""
        Just steps -> "## Combined command\n\n" ++ fenced "haskell" "Result -> IO Result" ++
          "Applying this function makes one initial model call (trim may resume it). These are its captured instructions; " ++
          "the individual sections below show the current source and templates.\n\n" ++
          concat ["### Captured `" ++ preparedName s ++ "`\n\n" ++ fenced "text"
            (replaceText (preparedMarker s) "{{input}}" (preparedPrompt s)) | s <- steps]
  pure ("# Commander4 command info\n\nLocal inspection — no model call.\n\n" ++
    "Source: `" ++ sourcePath ++ "`  \nPrompts: `" ++ configPath ++ "`\n\n" ++ compiled ++ concat sections)

infoSource :: IO (FilePath, String)
infoSource = do
  explicit <- lookupEnv "COMMANDER4_SOURCE"
  config <- configurationPath
  let candidates = maybe [] (:[]) explicit ++ [__FILE__, takeDirectory config </> "Commander4.hs", "Commander4.hs", "outputs/Commander4.hs"]
      findSource [] = throwIO (ConfigurationError "Cannot find Commander4.hs; set COMMANDER4_SOURCE to its path")
      findSource (path:rest) = do
        exists <- doesFileExist path
        if exists then do absolute <- makeAbsolute path; contents <- readUtf8 absolute; pure (absolute, contents)
        else findSource rest
  findSource (nub candidates)

fenced :: String -> String -> String
fenced language body = fence ++ language ++ "\n" ++ body ++
  (if null body || last body /= '\n' then "\n" else "") ++ fence ++ "\n\n"
  where fence = replicate (maximum (3 : [length xs + 1 | xs@('`':_) <- group body])) '`'

-- Read top-level declarations from the live source, including grouped and
-- multiline signatures. Do not maintain a second copy of command code/types.
sourceBlocks :: String -> [String]
sourceBlocks = map (unlines . reverse . dropWhile trailing . reverse) . foldr collect [] . lines
  where
    start [] = False
    start line@(c:_) = not (isSpace c) &&
      not (any (`isPrefixOf` line) ["--", "{-#", "import ", "module "])
    trailing line = all isSpace line || "--" `isPrefixOf` dropWhile isSpace line
    collect line [] = [[line]]
    collect line (block@(first:_):rest)
      | start first = [line]:block:rest
      | otherwise = (line:block):rest
    collect line ([]:rest) = [line]:rest

splitToken :: String -> String -> Maybe (String, String)
splitToken token = go ""
  where
    go _ [] = Nothing
    go acc source | Just rest <- stripPrefix token source = Just (reverse acc, rest)
    go acc (c:rest) = go (c:acc) rest

sourceSignature :: String -> [String] -> String
sourceSignature name blocks
  | not (null ordinary) = ordinary
  | name `elem` ["text", "origin"] = concat [name ++ " :: Result -> " ++
      dropWhile isSpace (takeWhile (`notElem` ",}") rhs) ++ "\n" |
      block <- blocks, "data Result " `isPrefixOf` block,
      Just (_,rhs) <- [splitToken (name ++ " ::") block]]
  | name == "toResult" = concat ["toResult :: Prompt a =>" ++ rhs ++ "\n" |
      block <- blocks, "class Prompt " `isPrefixOf` block, line <- lines block,
      Just rhs <- [stripPrefix "toResult ::" (dropWhile isSpace line)]]
  | otherwise = ""
  where
    shownName = if name == "<+>" then "(<+>)" else name
    ordinary = concat [shownName ++ " ::" ++ rhs | block <- blocks,
      Just (lhs, rhs) <- [splitToken "::" block], not ('=' `elem` lhs),
      let tokens = words (map (\c -> if c == ',' then ' ' else c) lhs),
      name `elem` tokens || ("(" ++ name ++ ")") `elem` tokens]

sourceDefinition :: String -> [String] -> String
sourceDefinition name blocks
  | name `elem` ["text", "origin"] = concat (filter ("data Result " `isPrefixOf`) blocks)
  | name == "toResult" = concat (filter (\b -> "class Prompt " `isPrefixOf` b || "instance Prompt " `isPrefixOf` b) blocks)
  | otherwise = concat (filter matches blocks)
  where
    matches block = case lines block of
      first:_ -> null (sourceSignature name [block]) &&
        (any (`isPrefixOf` first) [name ++ " ", name ++ "=", "data " ++ name ++ " ", "type " ++ name ++ " "] ||
         (name == "<+>" && "a <+> b =" `isPrefixOf` first))
      _ -> False

infoDependencies :: String -> [String]
infoDependencies name
  | name == "trim" = ["trimRun", "ensureWordLimit", "ensureWordLimitObserved", "executeInSession"]
  | name `elem` ["answer", "rubric", "judge"] = ["structured", "parseJSON", "scoreRow", "executeInSession"]
  | name `elem` ["session", "resume"] = ["Session", "SessionState", "withSessionTurn", "executeInSession"]
  | name `elem` ["update", "append"] = ["editFile", "commitEdit", "runNamed", "executeInSession"]
  | name `elem` ["export", "exportAs"] = ["exportAs", "htmlDocument", "atomicWrite"]
  | name == "load" = ["loadSilent", "readUtf8"]
  | name == "<+>" || name == "combine" = ["joinText", "captureCommand", "runCombined"]
  | name `elem` commandNames = ["runNamed", "resolve", "executeInSession"]
  | otherwise = []

{-# NOINLINE captures #-}
captures :: MVar (M.Map ThreadId [CaptureFrame])
captures = unsafePerformIO (newMVar M.empty)

currentCapture :: IO (Maybe CaptureFrame)
currentCapture = do
  tid <- myThreadId
  withMVar captures $ \m -> pure $ case M.lookup tid m of
    Just (frame:_) -> Just frame
    _ -> Nothing

addPrepared :: [Prepared] -> IO ()
addPrepared steps = do
  tid <- myThreadId
  modifyMVar_ captures $ \m -> case M.lookup tid m of
    Just (CaptureFrame marker previous:rest) ->
      pure (M.insert tid (CaptureFrame marker (previous ++ steps):rest) m)
    _ -> throwIO (InvalidResult "No prompt construction scope")

rejectCapture :: String -> IO ()
rejectCapture name = do
  capturing <- currentCapture
  case capturing of
    Just _ -> throwIO (ConfigurationError (name ++ " is not a prompt instruction"))
    Nothing -> pure ()

class PromptOperand a where
  type Operand a
  prepareOperand :: a -> IO ([Prepared], Output (Operand a))

instance (a ~ Result) => PromptOperand (a -> IO (Output b)) where
  type Operand (a -> IO (Output b)) = b
  prepareOperand = captureCommand
instance (a ~ Result) => PromptOperand (IO (a -> IO (Output b))) where
  type Operand (IO (a -> IO (Output b))) = b
  prepareOperand action = action >>= captureCommand
instance PromptOperand String where
  type Operand String = Result
  prepareOperand = prepareText . toResult
instance PromptOperand Result where
  type Operand Result = Result
  prepareOperand = prepareText
instance PromptOperand (Output a) where
  type Operand (Output a) = Result
  prepareOperand = prepareText . toResult

prepareText :: Result -> IO ([Prepared], Output Result)
prepareText r = pure ([Prepared "instruction" (text r) "" defaults
                         (origin r) Nothing Nothing Nothing Nothing Nothing], Output r r Right)

captureCommand :: (Result -> IO (Output b)) -> IO ([Prepared], Output b)
captureCommand command = do
  unique <- hashUnique <$> newUnique
  let marker = "<COMMANDER4_SHARED_INPUT_" ++ show unique ++ ">"
  bracket (push marker) pop $ \_ -> do
    captured <- quiet (command (toResult marker))
    frame <- currentCapture
    case frame of
      Just (CaptureFrame _ steps) | not (null steps) -> pure (steps, captured)
      _ -> throwIO (ConfigurationError "Expected a Commander4 prompt command")
  where
    push marker = do
      tid <- myThreadId
      modifyMVar_ captures (pure . M.insertWith (++) tid [CaptureFrame marker []])
      pure tid
    pop tid = modifyMVar_ captures $ \m -> pure $ case M.lookup tid m of
      Just (_:rest) | not (null rest) -> M.insert tid rest m
      _ -> M.delete tid m

replaceText :: String -> String -> String -> String
replaceText "" _ source = source
replaceText needle replacement source = go source
  where
    go [] = []
    go source | Just rest <- stripPrefix needle source = replacement ++ go rest
    go (c:rest) = c : go rest

hydrateOrigins :: String -> Result -> [Origin] -> [Origin]
hydrateOrigins marker input = concatMap hydrate
  where
    subst = replaceText marker (text input)
    hydrate o
      | not (null marker) && operation o == "input" && inputText o == marker = origin input
      | otherwise = [o {inputText = subst (inputText o), outputText = subst (outputText o),
                         parents = hydrateOrigins marker input (parents o)}]

splitSchemas :: [String] -> ([FilePath], [String])
splitSchemas [] = ([], [])
splitSchemas ("--output-schema":path:rest) =
  let (paths, args) = splitSchemas rest in (path:paths, args)
splitSchemas (arg:rest)
  | Just path <- stripPrefix "--output-schema=" arg =
      let (paths, args) = splitSchemas rest in (path:paths, args)
  | otherwise = let (paths, args) = splitSchemas rest in (paths, arg:args)

runCombined :: [Prepared] -> Result -> IO Result
runCombined steps input = do
  inspecting <- isInspecting
  when inspecting $ throwIO (Inspection (map preparedName steps) (Just steps))
  capturing <- currentCapture
  case capturing of
    Just (CaptureFrame marker _) -> do
      addPrepared [s {preparedPrompt = replaceText (preparedMarker s) (text input) (preparedPrompt s),
                      preparedMarker = marker,
                      preparedOrigins = hydrateOrigins (preparedMarker s) input (preparedOrigins s)} | s <- steps]
      pure (Result marker [])
    Nothing -> do
      (base, local) <- resolve "combine"
      template <- case M.lookup "prompt" local of
        Just (VString s) -> pure s
        _ -> throwIO (ConfigurationError "Missing prompt in [commands.combine]")
      let instructions = intercalate "\n\n" ["[" ++ preparedName s ++ "]\n" ++
            replaceText (preparedMarker s) "(the SHARED INPUT below)" (preparedPrompt s) | s <- steps]
      prompt <- either (throwIO . ConfigurationError) pure $
        renderTemplate [("instructions", instructions), ("input", text input)] template
      runtimeLayers <- optionLayers
      let merged = foldl overlay base (map preparedOptions steps)
          runtime = foldl overlay defaults runtimeLayers
          opts = (overlay merged runtime)
            {model = Nothing, reasoningEffort = Nothing, sandbox = Nothing, directory = Nothing,
             extraArgs = extraArgs merged ++ concatMap optionArgs runtimeLayers}
          schemas = nub [s | Just s <- map preparedSchema steps]
          chats = nub [chat | Just chat <- map preparedSession steps]
      when (length chats > 1) $
        throwIO (ConfigurationError "A combined prompt cannot target different sessions")
      when (length schemas > 1) $
        throwIO (ConfigurationError "Combined commands specify different output schemas")
      let promptOrigins = [Origin ("prompt:" ++ preparedName s)
            (replaceText (preparedMarker s) (text input) (preparedPrompt s)) "" [] Nothing Nothing
            (hydrateOrigins (preparedMarker s) input (preparedOrigins s)) | s <- steps]
          limits = [k | Just k <- map preparedLimit steps]
          perform selected sid previous observe = do
            response <- executeInSession sid selected {streamOutput = Just False} prompt
            result <- recordModel "combine" prompt response (previous ++ origin input ++ promptOrigins)
            observe result
            limited <- case limits of
              [] -> pure result
              _ -> ensureWordLimitObserved observe selected (minimum limits) result
            checked <- foldM (\r step -> maybe (pure r) ($ r) (preparedCheck step)) limited steps
            final <- foldM applyEdit checked steps
            pure final
          complete selected = do
            final <- case chats of
              [] -> perform selected Nothing [] (const (pure ()))
              [chat] -> withSessionTurn chat selected (perform)
              _ -> throwIO (ConfigurationError "Conflicting sessions")
            withOptions defaults {streamOutput = streamOutput opts} (printResult final)
      -- Keep a captured schema file available through all correction turns.
      case schemas of
        [] -> complete opts
        [schema] -> withTemp "commander4-combined-schema.json" $ \path -> do
          writeUtf8 path schema
          complete opts {outputSchema = Just path}
        _ -> throwIO (ConfigurationError "Conflicting output schemas")
  where
    applyEdit r step = case preparedEdit step of
      Just (adding, path, existed, old) -> commitEdit adding path existed old r
      Nothing -> pure r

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

resultSession :: Result -> Maybe String
resultSession result = case origin result of
  current:_ -> findSession (parents current)
  [] -> Nothing
  where
    findSession [] = Nothing
    findSession (o:rest)
      | operation o == "codex-session" = Just (outputText o)
      | otherwise = findSession rest

runNamed :: String -> [(String, String)] -> Result -> IO Result
runNamed name fields input = do
  inspectCommand name
  (opts, local) <- resolve name
  capturing <- currentCapture
  let templateKey = case capturing of
        Just _ | M.member "combine_prompt" local -> "combine_prompt"
        _ -> "prompt"
  prompt <- if name == "call" then pure (text input) else do
    template <- case M.lookup templateKey local of
      Just (VString s) -> pure s
      _ -> throwIO (ConfigurationError ("Missing prompt in [commands." ++ name ++ "]"))
    either (throwIO . ConfigurationError) pure $
      renderTemplate (("input", text input):fields) template
  case capturing of
    Just (CaptureFrame marker _) -> do
      let (schemaPaths, args) = splitSchemas (extraArgs opts)
          schemaPath = case schemaPaths of [] -> outputSchema opts; _ -> Just (last schemaPaths)
      schemaText <- traverse readUtf8 schemaPath
      let limit = if name == "trim" then lookup "words" fields >>= readMaybe else Nothing
          edit = if name `elem` ["update", "append"] then do
            path <- lookup "path" fields
            old <- lookup "existing" fields
            pure (name == "append", path, not (hasMissing (origin input)), old)
            else Nothing
          step = Prepared name prompt marker
            opts {extraArgs = args, outputSchema = Nothing, streamOutput = Nothing}
            (origin input) limit schemaText edit Nothing Nothing
      addPrepared [step]
      pure (Result marker [])
    Nothing -> do
      response <- execute opts prompt
      recordModel name prompt response (origin input)
  where
    hasMissing = any (\o -> operation o == "load-missing" || hasMissing (parents o))

unary :: Prompt a => String -> a -> IO Result
unary name = runNamed name [] . toResult

call :: Prompt a => a -> IO (Output Reply)
call input = output (Reply "") (Right . Reply . text) (unary "call" input)

jsonify :: Prompt a => a -> IO (Output Json)
jsonify input = jsonOutput "jsonify" (unary "jsonify" input)

-- | A lazy local handle. The first resume starts a session; later calls resume
-- its exact ID. Serialize calls on each handle so conversation order is stable.
data Session = Session (MVar ()) (IORef SessionState)
data SessionState = SessionState Options (Maybe String) [Origin]
instance Eq Session where Session a _ == Session b _ = a == b
instance Show Session where show _ = "<Session; use sessionId to inspect>"

session :: IO Session
session = do
  inspectCommand "session"
  rejectCapture "session"
  (opts, _) <- resolve "call"
  cwd <- getCurrentDirectory
  let pinned = opts {extraArgs = ["--cd", cwd] ++ extraArgs opts}
  checkPersistent pinned
  Session <$> newMVar () <*> newIORef (SessionState pinned Nothing [])

sessionId :: Session -> IO (Maybe String)
sessionId (Session _ state) = do
  SessionState _ sid _ <- readIORef state
  pure sid

-- Hold the session lock for the complete combined call, including trim retries.
-- Checkpoint each completed model turn so a later validation/retry failure does
-- not forget a newly created session or discard its completed conversation.
withSessionTurn :: Session -> Options
                -> (Options -> Maybe String -> [Origin] -> (Result -> IO ()) -> IO Result)
                -> IO Result
withSessionTurn (Session lock state) supplied action = withMVar lock $ \_ -> do
  SessionState saved sid ps <- readIORef state
  layers <- optionLayers
  let base = overlay supplied saved
      merged = foldl overlay base layers
      opts = merged {model = Nothing, reasoningEffort = Nothing, sandbox = Nothing,
        directory = Nothing, outputSchema = outputSchema supplied,
        extraArgs = optionArgs supplied ++ optionArgs saved ++ concatMap optionArgs layers}
      observe r = do
        actualId <- maybe (throwIO (InvalidResult "Codex returned no session ID; cannot retain this conversation")) pure (resultSession r)
        let cwd = case origin r of o:_ -> workingDirectory o; _ -> Nothing
            pinned = saved {extraArgs = extraArgs saved ++ maybe [] (\p -> ["--cd",p]) cwd}
        writeIORef state (SessionState pinned (Just actualId) (origin r))
  checkPersistent opts
  action opts sid ps observe

resume :: Prompt a => Session -> a -> IO (Output Reply)
resume chat input = output (Reply "") (Right . Reply . text) (resumeRaw chat input)

resumeRaw :: Prompt a => Session -> a -> IO Result
resumeRaw chat input = do
  inspectCommand "resume"
  capturing <- currentCapture
  let supplied = toResult input
  case capturing of
    Just (CaptureFrame marker _) -> do
      -- Capture a transport target, not an eager message or a frozen session ID.
      -- Thus this also works before the handle has sent its first message.
      addPrepared [Prepared "resume"
        ("Continue this conversation and respond to: " ++ text supplied)
        marker defaults (origin supplied) Nothing Nothing Nothing Nothing (Just chat)]
      pure (Result marker [])
    Nothing -> do
      result <- withSessionTurn chat defaults $ \opts sid ps observe -> do
        response <- executeInSession sid opts {streamOutput = Just False} (text supplied)
        r <- recordModel "resume" (text supplied) response (ps ++ origin supplied)
        observe r
        pure r
      printResult result

checkPersistent :: Options -> IO ()
checkPersistent opts = when (any (`elem` ["--ephemeral", "--ephemeral=true"]) (extraArgs opts)) $
  throwIO (ConfigurationError "A reusable session cannot use --ephemeral")

-- Structured commands keep JSON as their prompt/export representation and
-- render tables locally. Importance/confidence weights are not model estimates.
data Importance = Low | Med | High | Crucial deriving (Eq, Read, Show)
data Confidence = LowConfidence | MedConfidence | HighConfidence deriving (Eq, Read, Show)
data Criterion = Criterion
  { criterion :: String, question :: String, importance :: Importance
  } deriving (Eq, Read, Show)
newtype Rubric = Rubric { criteria :: [Criterion] } deriving (Eq, Show)
instance Prompt Rubric where
  toResult = toResult . encodeJSON . JObject . (:[]) . (,) "criteria" . JArray . map (JObject . criterionFields) . criteria

data JudgedCriterion = JudgedCriterion
  { judgedCriterion :: Criterion, verdict :: Maybe Bool, confidence :: Confidence, score :: Double
  } deriving (Eq, Read, Show)
newtype Judgment = Judgment { judgments :: [JudgedCriterion] } deriving (Eq, Show)
instance Prompt Judgment where toResult = toResult . encodeJSON . judgmentJSON . judgments
instance Prompt Assessment where toResult = toResult . judgment
instance Prompt Json where toResult = toResult . encodeJSON
instance Prompt (Maybe Bool) where
  toResult value = toResult (encodeJSON (JObject [("answer", maybe JNull JBool value)]))

-- Minimal strict JSON reader/writer keeps runghc dependency-free. No eval, no
-- Markdown-fence stripping, duplicate keys or malformed JSON accepted.
data Json = JObject [(String,Json)] | JArray [Json] | JString String
          | JNumber Double | JBool Bool | JNull deriving (Eq, Show)

parseJSON :: String -> Either String Json
parseJSON source = either (Left . show) Right (parse (spaces *> value <* eof) "JSON response" source)
  where
    lexeme p = p <* spaces
    quoted = lexeme (char '"' *> (concat <$> many piece) <* char '"')
    piece = ((:[]) <$> satisfy (\c -> c >= ' ' && c /= '"' && c /= '\\')) <|>
      (char '\\' *> (choice [string "\"" >> pure "\"", string "\\" >> pure "\\",
        string "/" >> pure "/", string "b" >> pure "\b", string "f" >> pure "\f",
        string "n" >> pure "\n", string "r" >> pure "\r", string "t" >> pure "\t", unicode]))
    unicode = do
      void (char 'u')
      digits <- count 4 hexDigit
      let n = case readHex digits of ((v,_):_) -> v; _ -> 0
      if n >= 0xD800 && n <= 0xDBFF then do
        void (string "\\u")
        low <- count 4 hexDigit
        let m = case readHex low of ((v,_):_) -> v; _ -> 0
        unless (m >= 0xDC00 && m <= 0xDFFF) (fail "Invalid Unicode surrogate")
        pure [chr (0x10000 + (n-0xD800)*1024 + m-0xDC00)]
      else if n >= 0xDC00 && n <= 0xDFFF then fail "Unpaired Unicode surrogate"
      else pure [chr n]
    object = do
      fields <- between (lexeme (char '{')) (lexeme (char '}'))
        ((do k <- quoted; void (lexeme (char ':')); v <- value; pure (k,v)) `sepBy` lexeme (char ','))
      unless (length fields == length (nub (map fst fields))) (fail "Duplicate JSON key")
      pure (JObject fields)
    number = do
      sign <- option "" (string "-")
      whole <- string "0" <|> ((:) <$> oneOf ['1'..'9'] <*> many digit)
      fraction <- option "" ((:) <$> char '.' <*> many1 digit)
      exponentPart <- option "" (do e <- oneOf "eE"; s <- option "" ((:[]) <$> oneOf "+-"); ds <- many1 digit; pure (e:s++ds))
      case readMaybe (sign++whole++fraction++exponentPart) of
        Just n | not (isInfinite n || isNaN n) -> pure (JNumber n)
        _ -> fail "Invalid JSON number"
    value = lexeme (object <|> (JArray <$> between (lexeme (char '[')) (lexeme (char ']'))
      (value `sepBy` lexeme (char ','))) <|> (JString <$> quoted) <|>
      (string "true" >> pure (JBool True)) <|> (string "false" >> pure (JBool False)) <|>
      (string "null" >> pure JNull) <|> number)

encodeJSON :: Json -> String
encodeJSON (JObject fields) = "{" ++ intercalate "," [encodeJSON (JString k) ++ ":" ++ encodeJSON v | (k,v) <- fields] ++ "}"
encodeJSON (JArray xs) = "[" ++ intercalate "," (map encodeJSON xs) ++ "]"
encodeJSON (JString s) = '"' : concatMap escape s ++ "\""
  where
    escape '"' = "\\\""; escape '\\' = "\\\\"; escape '\n' = "\\n"; escape '\r' = "\\r"; escape '\t' = "\\t"
    escape c | c < ' ' = "\\u00" ++ ["0123456789abcdef" !! (fromEnum c `div` 16), "0123456789abcdef" !! (fromEnum c `mod` 16)]
             | otherwise = [c]
encodeJSON (JNumber n)
  | n == fromInteger (round n) = show (round n :: Integer)
  | otherwise = show n
encodeJSON (JBool b) = if b then "true" else "false"
encodeJSON JNull = "null"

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
readCriterion row = do
  c <- field "criteria" row >>= stringValue
  q <- field "question" row >>= stringValue
  name <- field "importance" row >>= stringValue
  level <- case name of "low" -> Right Low; "med" -> Right Med; "high" -> Right High; "hight" -> Right High; "crucial" -> Right Crucial; _ -> Left "Invalid importance"
  pure (Criterion c q level)

criterionFields :: Criterion -> [(String, Json)]
criterionFields (Criterion c q level) = [("criteria",JString c),("question",JString q),("importance",JString (importanceName level))]

readRubric :: Int -> Result -> Either String Rubric
readRubric n result = do
  rows <- parseJSON (text result) >>= field "criteria" >>= arrayValue
  unless (length rows == n && n > 0) (Left ("Expected exactly " ++ show n ++ " criteria"))
  entries <- mapM readCriterion rows
  unless (length (nub (map criterion entries)) == n) (Left "Criteria must be distinct")
  pure (Rubric entries)

scoreRow :: Importance -> Confidence -> Maybe Bool -> Double
scoreRow imp conf value = fromIntegral (iw * cw * aw) / 20000
  where
    iw = case imp of Low -> 30; Med -> 50; High -> 80; Crucial -> 100 :: Int
    cw = case conf of LowConfidence -> 33; MedConfidence -> 66; HighConfidence -> 99 :: Int
    aw = case value of Just True -> 2; Nothing -> 1; Just False -> 0 :: Int

judgmentTotal :: [JudgedCriterion] -> Double
judgmentTotal rows = if null rows then 0 else sum (map score rows) / fromIntegral (length rows)

readJudgment :: [Criterion] -> Result -> Either String Judgment
readJudgment expected result = do
  rows <- parseJSON (text result) >>= field "criteria" >>= arrayValue
  unless (length rows == length expected && not (null expected)) (Left "Judgment must preserve all rubric rows")
  entries <- sequence [decode c row | (c,row) <- zip expected rows]
  pure (Judgment entries)
  where
    decode c row = do
      returned <- readCriterion row
      unless (returned == c) (Left "Judgment changed the rubric or row order")
      value <- field "answer" row >>= boolValue
      name <- field "confidence" row >>= stringValue
      conf <- case name of "low" -> Right LowConfidence; "med" -> Right MedConfidence; "high" -> Right HighConfidence; "hight" -> Right HighConfidence; _ -> Left "Invalid confidence"
      pure (JudgedCriterion c value conf (scoreRow (importance c) conf value))

judgmentJSON :: [JudgedCriterion] -> Json
judgmentJSON rows = JObject [("criteria", JArray [JObject (criterionFields c ++
  [("answer",maybe JNull JBool a),("confidence",JString (confidenceName conf)),("score",JNumber s)]) |
  JudgedCriterion c a conf s <- rows]), ("total",JNumber (judgmentTotal rows))]

objectSchema :: [(String,Json)] -> Json
objectSchema properties = JObject [("type",JString "object"),("properties",JObject properties),
  ("required",JArray (map (JString . fst) properties)),("additionalProperties",JBool False)]

stringSchema :: Json
stringSchema = JObject [("type",JString "string")]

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

-- During composition, capture the schema and validator without parsing the
-- sentinel or running a model. At execution, validation precedes any file write.
structured :: String -> [(String,String)] -> Result -> String -> (Result -> IO Result) -> IO Result
structured name fields input schema validate = do
  capturing <- currentCapture
  raw <- withTemp "commander4-typed-schema.json" $ \path -> do
    writeUtf8 path schema
    withOptions defaults {outputSchema = Just path, streamOutput = Just False} (runNamed name fields input)
  case capturing of
    Nothing -> validate raw >>= printResult
    Just _ -> do
      tid <- myThreadId
      modifyMVar_ captures $ \m -> case M.lookup tid m of
        Just (CaptureFrame marker steps:rest) | not (null steps) ->
          pure (M.insert tid (CaptureFrame marker (init steps ++ [(last steps) {preparedCheck = Just validate}]):rest) m)
        _ -> throwIO (InvalidResult "Missing structured prompt capture")
      pure raw

validateJSON :: String -> (Result -> Either String Json) -> Result -> IO Result
validateJSON name decode r = do
  value <- either (throwIO . InvalidResult) pure (decode r)
  record (name ++ "-data") (text r) (encodeJSON value) [] Nothing (origin r)

answer :: Prompt a => a -> IO (Output (Maybe Bool))
answer input = do
  inspectCommand "answer"
  let decode r = parseJSON (text r) >>= field "answer" >>= boolValue
      validate = validateJSON "answer" (\r -> JObject . (:[]) . (,) "answer" . maybe JNull JBool <$> decode r)
  output Nothing decode $
    structured "answer" [] (toResult input) (encodeJSON (objectSchema [("answer",maybeBoolSchema)])) validate

rubric :: Prompt a => Int -> a -> IO (Output Rubric)
rubric n input = do
  inspectCommand "rubric"
  when (n < 1) $ throwIO (ConfigurationError "rubric requires a positive criterion count")
  let validate = validateJSON "rubric" (\r -> do
        rows <- criteria <$> readRubric n r
        pure (JObject [("criteria",JArray (map (JObject . criterionFields) rows))]))
  output (Rubric []) (readRubric n) $
    structured "rubric" [("count",show n)] (toResult input) (criteriaSchema n False) validate

judge :: Prompt a => Output Rubric -> a -> IO (Output Assessment)
judge rub input = do
  inspectCommand "judge"
  let rows = criteria (value rub)
      validate = validateJSON "judge" (fmap (judgmentJSON . judgments) . readJudgment rows)
  when (null rows) $ throwIO (ConfigurationError "judge requires a nonempty rubric")
  output (Assessment (Judgment []) 0) (readAssessment rows) $
    structured "judge" [("rubric",text rub),("content",text input)]
      (joinText rub input) (criteriaSchema (length rows) True) validate

readAssessment :: [Criterion] -> Result -> Either String Assessment
readAssessment rows r = do
  checked <- readJudgment rows r
  pure (Assessment checked (judgmentTotal (judgments checked)))

-- | Recompute a saved judgment locally. Verdicts and provenance are retained.
rescore :: Prompt a => a -> IO (Output Assessment)
rescore input = do
  inspectCommand "rescore"
  rejectCapture "rescore"
  let previous = toResult input
  expected <- either (throwIO . InvalidResult) pure $
    parseJSON (text previous) >>= field "criteria" >>= arrayValue >>= mapM readCriterion
  output (Assessment (Judgment []) 0) (readAssessment expected) $
    validateJSON "judge" (fmap (judgmentJSON . judgments) . readJudgment expected) previous >>= printResult

-- | Notebook/terminal presentation only; text/toResult/export keep valid JSON.
resultMarkdown :: Prompt a => a -> String
resultMarkdown input = case origin r of
  o:_ | operation o `elem` ["rubric-data","judge-data"] ->
    case parseJSON (text r) >>= field "criteria" >>= arrayValue of
      Right rows -> let judged = operation o == "judge-data"
                        in renderTable judged rows
      Left _ -> text r
  o:_ | operation o == "answer-data" ->
    either (const (text r)) show (parseJSON (text r) >>= field "answer" >>= boolValue)
  o:_ | operation o == "cherrypicker-data" -> selectionMarkdown r
  o:_ | operation o == "act-data" -> either (const (text r))
    (\a -> reportMarkdown (actionStatus a) (actionSummary a) (actionChanges a) (actionChecks a) (actionBlockers a)) (readAction r)
  o:_ | operation o == "make-data" -> either (const (text r))
    (\a -> reportMarkdown (programStatus a) (programSummary a)
      (map (\f -> artifactPath f ++ " (" ++ artifactLanguage f ++ ")") (artifacts a) ++ runInstructions a)
      (programChecks a) (programBlockers a)) (readProgram r)
  o:_ | operation o == "export" -> "Saved " ++ escapeHtml (inputText o)
  o:_ | operation o `elem` ["append-file","update-file"] -> "Saved " ++ escapeHtml (inputText o)
  _ -> text r
  where
    r = toResult input
    renderTable judged rows =
      let keys = ["criteria","question","importance"] ++ if judged then ["answer","confidence","score"] else []
          row values = "| " ++ intercalate " | " values ++ " |\n"
          body = concatMap (\r' -> row [either (const "") cell (field k r') | k <- keys]) rows
          total = if judged then case parseJSON (text r) >>= field "total" of
            Right value -> "\n**Total:** " ++ cell value ++ "\n"
            Left _ -> ""
            else ""
      in row keys ++ row (map (const "---") keys) ++ body ++ total
    cell (JString s) = replaceText "\n" "<br>" (replaceText "|" "&#124;" (escapeHtml s))
    cell JNull = "maybe"
    cell (JBool True) = "true"
    cell (JBool False) = "false"
    cell value = encodeJSON value

reportMarkdown :: Completion -> String -> [String] -> [Check] -> [String] -> String
reportMarkdown status summary details checks blockers =
  "**" ++ show status ++ ":** " ++ escapeHtml summary ++ "\n\n" ++
  concatMap (\s -> "- " ++ escapeHtml s ++ "\n") details ++
  (if null checks then "" else "\n| Check | Outcome | Evidence |\n| --- | --- | --- |\n" ++
    concatMap (\(Check name outcome evidence) -> "| " ++ cell name ++ " | " ++ show outcome ++ " | " ++ cell evidence ++ " |\n") checks) ++
  (if null blockers then "" else "\n**Blockers**\n" ++ concatMap (\s -> "- " ++ escapeHtml s ++ "\n") blockers)
  where cell = replaceText "\n" "<br>" . replaceText "|" "&#124;" . escapeHtml

selectionMarkdown :: Result -> String
selectionMarkdown r = case parseJSON (text r) >>= field "excerpts" >>= arrayValue of
  Right [] -> "No matches."
  Right rows -> "| Start (row, word) | End (row, word) | Exact excerpt |\n| --- | --- | --- |\n" ++ concatMap row rows
  Left _ -> text r
  where
    pos key item = either (const "?") id $ do
      p <- field key item
      a <- field "row" p >>= positiveInt
      b <- field "word" p >>= positiveInt
      pure (show a ++ ", " ++ show b)
    row item = "| " ++ pos "start" item ++ " | " ++ pos "end" item ++ " | " ++
      either (const "") (replaceText "\n" "<br>" . replaceText "|" "&#124;" . escapeHtml) (textField "text" item) ++ " |\n"

-- | Beautify supplied content without asking for a new answer or critique.
format :: Prompt a => String -> a -> IO (Output Formatted)
format target input = inspectCommand "format" >> output (Formatted "" target)
  (\r -> Right (Formatted (text r) target)) (formatRun target input)

formatRun :: Prompt a => String -> a -> IO Result
formatRun target input
  | all isSpace target = throwIO (ConfigurationError "format requires a target format")
  | otherwise = runNamed "format" [("format", target)] (toResult input)

trim :: Prompt a => Int -> a -> IO (Output Shortened)
trim k input = inspectCommand "trim" >> output (Shortened "" k 0)
  (\r -> let n = length (words (text r)) in
    if n <= k then Right (Shortened (text r) k n) else Left "Word limit exceeded") (trimRun k input)

trimRun :: Prompt a => Int -> a -> IO Result
trimRun k input
  | k < 1 = throwIO (ConfigurationError "trim requires a positive word limit")
  | otherwise = do
      capturing <- currentCapture
      (opts, _) <- resolve "trim"
      let visible = fromMaybe True (streamOutput opts)
          emit = withOptions defaults { streamOutput = Just visible } . printResult
      result <- quiet (runNamed "trim" [("words", show k)] (toResult input))
      if maybe False (const True) capturing then pure result
      else ensureWordLimit opts k result >>= emit

-- Ask the same session to rewrite an overlong answer. Never slice the text.
-- Bound correction attempts so an impossible limit cannot loop indefinitely;
-- exceptions retain the complete last result and its full history.
ensureWordLimit :: Options -> Int -> Result -> IO Result
ensureWordLimit = ensureWordLimitObserved (const (pure ()))

ensureWordLimitObserved :: (Result -> IO ()) -> Options -> Int -> Result -> IO Result
ensureWordLimitObserved observe opts limit = shorten 0
  where
    shorten retries previous
      | actual <= limit = pure previous
      | retries >= 3 = throwIO (TrimLimitExceeded limit (retries + 1) previous)
      | otherwise = do
          when (any (`elem` ["--ephemeral", "--ephemeral=true"]) (extraArgs opts)) $
            throwIO (TrimRetryUnavailable "Cannot resume an ephemeral session" previous)
          sid <- maybe (throwIO (TrimRetryUnavailable "Codex did not return a session ID" previous)) pure
            (resultSession previous)
          (_, local) <- resolve "trim"
          template <- case M.lookup "retry_prompt" local of
            Just (VString s) -> pure s
            _ -> throwIO (ConfigurationError "Missing retry_prompt in [commands.trim]")
          prompt <- either (throwIO . ConfigurationError) pure $ renderTemplate
            [("words", show limit), ("actual_words", show actual),
             ("attempt", show (retries + 1)), ("input", text previous)] template
          response <- executeInSession (Just sid) opts {streamOutput = Just False} prompt
          corrected <- recordModel "trim-retry" prompt response (origin previous)
          observe corrected
          shorten (retries + 1) corrected
      where actual = length (words (text previous))

-- JSON decoding runs locally even if a custom CLI ignores --output-schema.
jsonOutput :: String -> IO Result -> IO (Output Json)
jsonOutput name action = output JNull (parseJSON . text) $ do
  raw <- quiet action
  let validate = validateJSON name (parseJSON . text)
  capturing <- currentCapture
  case capturing of
    Nothing -> validate raw >>= printResult
    Just _ -> do
      tid <- myThreadId
      modifyMVar_ captures $ \m -> case M.lookup tid m of
        Just (CaptureFrame marker steps:rest) | not (null steps) ->
          pure (M.insert tid (CaptureFrame marker (init steps ++ [(last steps) {preparedCheck = Just validate}]):rest) m)
        _ -> throwIO (InvalidResult "Missing JSON prompt capture")
      pure raw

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
  | n >= 1 && n < fromIntegral (maxBound :: Int) && n == fromInteger (round n) = Right (round n)
positiveInt _ = Left "Expected positive integer coordinate"

selectionSchema :: String
selectionSchema = encodeJSON (objectSchema [("excerpts",arraySchema (objectSchema
  [("start",position),("end",position),("text",stringSchema)]))])
  where
    position = objectSchema [("row",integer),("word",integer)]
    integer = JObject [("type",JString "integer"),("minimum",JNumber 1)]

readSelection :: String -> Result -> Either String Selection
readSelection context r = Selection <$> (parseJSON (text r) >>= listField "excerpts" decode)
  where
    decode item = do
      a <- field "start" item >>= position
      b <- field "end" item >>= position
      quoted <- textField "text" item
      first <- maybe (Left "Selection start is outside context") Right (lookup a spans)
      last' <- maybe (Left "Selection end is outside context") Right (lookup b spans)
      unless (fst first <= fst last') (Left "Selection coordinates are reversed")
      let exact = take (snd last' - fst first) (drop (fst first) context)
      unless (quoted == exact) (Left "Selection text does not match its source coordinates")
      pure (Excerpt a b exact)
    position j = Position <$> (field "row" j >>= positiveInt) <*> (field "word" j >>= positiveInt)
    spans = concat (snd (foldl line (0,[]) (zip [1..] (lines context))))
    line (offset,acc) (row,contents) = (offset + length contents + 1, acc ++ [scan row 1 offset contents])
    scan row col offset source = case span isSpace source of
      (spaces,rest) | null rest -> []
      (spaces,rest) -> let { (word,tail') = span (not . isSpace) rest
                           ; begin = offset + length spaces
                           ; finish = begin + length word }
                      in (Position row col,(begin,finish)) : scan row (col+1) finish tail'

cherrypicker :: (Prompt a, Prompt b) => a -> b -> IO (Output Selection)
cherrypicker context selection = do
  inspectCommand "cherrypicker"
  let source = text context
      decode = readSelection source
      validate r = either (throwIO . InvalidResult) (const (record "cherrypicker-data" (text r) (text r) [] Nothing (origin r))) (decode r)
      indexed = unlines [show row ++ ": " ++ unwords
        ["[" ++ show col ++ "]" ++ word | (col,word) <- zip [1::Int ..] (words line)]
        | (row,line) <- zip [1::Int ..] (lines source)]
  output (Selection []) decode $ structured "cherrypicker"
    [("context",source),("filter",text selection),("indexed_context",indexed)]
    (joinText context selection) selectionSchema validate

readCompletion :: Json -> Either String Completion
readCompletion j = field "status" j >>= stringValue >>= \s -> case s of
  "done" -> Right Done; "partial" -> Right Partial; "blocked" -> Right Blocked
  _ -> Left "Invalid completion status"
readCheck :: Json -> Either String Check
readCheck j = do
  name <- field "name" j >>= stringValue
  status <- field "outcome" j >>= stringValue >>= \s -> case s of
    "passed" -> Right Passed; "failed" -> Right Failed; "not_run" -> Right NotRun
    _ -> Left "Invalid check outcome"
  evidence <- textField "evidence" j
  when (status /= NotRun && all isSpace evidence) (Left "A reported check needs evidence")
  pure (Check name status evidence)
checkSchema :: Json
checkSchema = objectSchema [("name",stringSchema),("outcome",enumSchema ["passed","failed","not_run"]),("evidence",stringSchema)]
reportFields :: [(String,Json)]
reportFields = [("status",enumSchema ["done","partial","blocked"]),("summary",stringSchema),
  ("checks",arraySchema checkSchema),("blockers",arraySchema stringSchema)]
readAction :: Result -> Either String ActionReport
readAction r = do
  j <- parseJSON (text r)
  ActionReport <$> readCompletion j <*> (field "summary" j >>= stringValue)
    <*> stringsField "changes" j <*> listField "checks" readCheck j <*> stringsField "blockers" j
readProgram :: Result -> Either String ProgramReport
readProgram r = do
  j <- parseJSON (text r)
  ProgramReport <$> readCompletion j <*> (field "summary" j >>= stringValue)
    <*> listField "artifacts" artifact j <*> stringsField "run" j
    <*> listField "checks" readCheck j <*> stringsField "blockers" j
  where artifact j = Artifact <$> (field "path" j >>= stringValue) <*> (field "language" j >>= stringValue)

report :: Prompt a => String -> b -> (Result -> Either String b) -> [(String,Json)] -> a -> IO (Output b)
report name placeholder decode properties input = do
  inspectCommand name
  let validate r = do
        _ <- either (throwIO . InvalidResult) pure (decode r)
        validateJSON name (parseJSON . text) r
  output placeholder decode $ structured name [] (toResult input)
    (encodeJSON (objectSchema (reportFields ++ properties))) validate

-- These are validated reports of the agent's actions, not independent proof
-- that remote actions or reported checks succeeded.
act :: Prompt a => a -> IO (Output ActionReport)
act = report "act" (ActionReport Blocked "" [] [] []) readAction [("changes",arraySchema stringSchema)]
make :: Prompt a => a -> IO (Output ProgramReport)
make = report "make" (ProgramReport Blocked "" [] [] [] []) readProgram
  [("artifacts",arraySchema (objectSchema [("path",stringSchema),("language",stringSchema)])),("run",arraySchema stringSchema)]

-- | Schema is JSON text; use load to read one from a file.
jeff :: (Prompt a, Prompt b) => a -> b -> IO (Output Json)
jeff schema input = inspectCommand "jeff" >> jsonOutput "jeff" (withTemp "commander4-schema.json" (\path -> do
  writeUtf8 path (text (toResult schema))
  withOptions defaults { outputSchema = Just path } $
    runNamed "jeff" [("schema", text (toResult schema)), ("content", text (toResult input))]
      (joinText schema input)))

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  bytes <- BS.readFile path
  either (throwIO . InvalidResult . (("Invalid UTF-8 in " ++ path ++ ": ") ++) . show)
    (pure . T.unpack) (TE.decodeUtf8' bytes)

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path = BS.writeFile path . TE.encodeUtf8 . T.pack

printResult :: Result -> IO Result
printResult r = do
  opts <- currentOptions
  when (fromMaybe True (streamOutput opts)) $ emitResultText (resultMarkdown r)
  pure r

loadSilent :: FilePath -> IO Result
loadSilent path = do
  absolute <- makeAbsolute path
  contents <- readUtf8 absolute
  record "load" absolute contents [] Nothing []

load :: FilePath -> IO (Output LoadedFile)
load path = do
  inspectCommand "load"
  rejectCapture "load"
  absolute <- makeAbsolute path
  output (LoadedFile absolute "") (\r -> Right (LoadedFile absolute (text r))) (loadSilent absolute >>= printResult)

update, append :: Prompt a => FilePath -> a -> IO (Output FileWrite)
update = writeOutput Replaced False
append = writeOutput Appended True

writeOutput :: Prompt a => WriteMode -> Bool -> FilePath -> a -> IO (Output FileWrite)
writeOutput mode adding path input = do
  inspectCommand (if adding then "append" else "update")
  absolute <- makeAbsolute path
  output (FileWrite absolute mode 0) (Right . fileReceipt absolute mode) (editFile adding absolute input)

fileReceipt :: FilePath -> WriteMode -> Result -> FileWrite
fileReceipt path mode r = FileWrite path mode (BS.length (TE.encodeUtf8 (T.pack (text r))))

editFile :: Prompt a => Bool -> FilePath -> a -> IO Result
editFile adding path instruction = do
  inspectCommand (if adding then "append" else "update")
  absolute <- makeAbsolute path
  exists <- doesFileExist absolute
  old <- if exists then loadSilent absolute else
    if adding then record "load-missing" absolute "" [] Nothing [] else
      throwIO (ConfigurationError ("update requires an existing file: " ++ absolute))
  generated <- runNamed (if adding then "append" else "update")
    [("path", absolute), ("existing", text old), ("instruction", text (toResult instruction))]
    (joinText old instruction)
  capturing <- currentCapture
  case capturing of
    Just _ -> pure generated
    Nothing -> commitEdit adding absolute exists (text old) generated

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
saveOrigin path r = inspectCommand "saveOrigin" >> atomicWrite path (show (1::Int, text r, origin r) ++ "\n")

loadOrigin :: FilePath -> IO Result
loadOrigin path = do
  inspectCommand "loadOrigin"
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

-- Normalize singleton CLI options without invoking a shell. Unknown options
-- pass through unchanged. The caller must not supply positional subcommands.
normalizeArgs :: Bool -> [String] -> Either String [String]
normalizeArgs bypass xs = fmap concat (go <$> chunks xs)
  where
    aliases = [("-m", "--model"), ("-s", "--sandbox"), ("-C", "--cd"),
               ("-p", "--profile"), ("-c", "--config"), ("--yolo", "--dangerously-bypass-approvals-and-sandbox")]
    canonical key = fromMaybe key (lookup key aliases)
    valued = ["--model", "--sandbox", "--cd", "--profile", "--config", "--color",
              "--output-schema", "--local-provider", "--image", "-i", "--add-dir", "--enable", "--disable",
              "--env", "--remote", "--remote-auth-token-env", "--thread-source", "--cyber-access-program"]
    managed = ["--json", "--experimental-json", "--output-last-message", "-o", "--help", "-h", "--version", "-V", "--color"]
    conflicts = ["--sandbox", "--full-auto", "--approve-for-me", "--not-so-yolo"]
    repeatable = ["--image", "-i", "--add-dir", "--enable", "--disable"]
    singleton = valued ++ ["--skip-git-repo-check", "--ephemeral", "--oss", "--cloud",
      "--strict-config", "--trust", "--ignore-user-config", "--ignore-rules", "--worktree",
      "--dangerously-bypass-approvals-and-sandbox", "--dangerously-bypass-hook-trust"]
    chunks [] = Right []
    chunks (arg:rest) = do
      let (raw, suffix) = break (=='=') arg
          key = canonical raw
      when (key `elem` managed || raw `elem` managed) $
        Left ("Commander4 manages the final-output transport; unsupported argument: " ++ arg)
      when (arg == "--" || arg == "-") $ Left ("Unexpected positional separator: " ++ arg)
      (value, remaining) <- if key `elem` valued && null suffix then case rest of
        [] -> Left ("Missing value for " ++ arg)
        (v:vs) -> Right (Just v, vs)
        else Right (if null suffix then Nothing else Just (drop 1 suffix), rest)
      tailChunks <- chunks remaining
      let identity = if key == "--config" then key ++ ":" ++ takeWhile (/='=') (fromMaybe "" value) else key
          tokens = key : maybe [] (:[]) value
      pure ((identity, key, tokens) : tailChunks)
    go [] = []
    go ((identity,key,tokens):rest)
      | bypass && key `elem` conflicts = go rest
      | key `elem` singleton && identity `elem` map (\(i,_,_) -> i) rest && key `notElem` repeatable = go rest
      | otherwise = tokens : go rest

execute :: Options -> String -> IO (String, [String], FilePath, Maybe String)
execute = executeInSession Nothing

executeInSession :: Maybe String -> Options -> String -> IO (String, [String], FilePath, Maybe String)
executeInSession requestedSession opts prompt = withTemp "commander4-final.txt" $ \finalPath -> do
  rejectCapture "Executing a raw Codex process"
  -- Resolve explicit relative executable/schema paths before changing cwd.
  bin <- let p = fromMaybe "codex" (executable opts)
         in if any isPathSeparator p then makeAbsolute p else pure p
  schemaPath <- traverse makeAbsolute (outputSchema opts)
  let bypass = fromMaybe (any (`elem` ["--yolo", "--dangerously-bypass-approvals-and-sandbox"])
                     (extraArgs opts)) (bypassPermissions opts)
      opt flag value = maybe [] (\v -> [flag,v]) value
      settings = opt "--model" (model opts) ++ opt "--sandbox" (sandbox opts) ++
        opt "-c" ((\v -> "model_reasoning_effort=" ++ show v) <$> reasoningEffort opts) ++
        extraArgs opts ++ opt "--output-schema" schemaPath
      visible = fromMaybe True (streamOutput opts)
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
      command = (proc bin args) { cwd = Just cwd, std_in = CreatePipe,
        std_out = CreatePipe, std_err = CreatePipe, create_group = True }
  (status, reportedSession, diagnostic) <- withCreateProcess command $ \mi mo me ph ->
    case (mi,mo,me) of
      (Just input, Just output, Just err) -> do
        mapM_ (`hSetBinaryMode` True) [input,output,err]
        -- Drain both pipes while feeding stdin, so large prompts and verbose
        -- subprocesses cannot deadlock each other.
        let launch action = do
              done <- newEmptyMVar
              tid <- forkFinally action (putMVar done)
              pure (tid, done)
            stop (tid,_) = killThread tid
            collect (_,done) = takeMVar done >>= either throwIO pure
        bracket (launch (pumpSession output)) stop $ \outWorker ->
          bracket (launch (pump True err)) stop $ \errWorker ->
            bracket (launch (BS.hPut input (TE.encodeUtf8 (T.pack prompt)) `finally` hClose input)) stop $ \inWorker -> do
              code <- waitForProcess ph `onException` ignoreIO (interruptProcessGroupOf ph)
              (returnedId, eventErrors) <- collect outWorker
              errors <- collect errWorker
              -- Prefer the process failure to an incidental broken stdin pipe.
              case code of ExitSuccess -> void (collect inWorker); _ -> pure ()
              pure (code, returnedId, errors <> eventErrors)
      _ -> throwIO (InvalidResult "Could not create Codex process pipes")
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
      when visible $ emitResultText final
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
    pumpSession source = loop Nothing BS.empty
      where
        loop known savedErrors = do
          ended <- hIsEOF source
          if ended then pure (known, savedErrors) else do
            line <- BSC.hGetLine source
            let event = if BS.length line <= 16384 then sessionEvent (decode line) else Nothing
                failure = case parseJSON (decode line) >>= field "type" of
                  Right (JString kind) -> kind `elem` ["error", "turn.failed"]
                  _ -> False
                kept = if failure then BS.take 65536 (savedErrors <> line <> BSC.pack "\n") else savedErrors
            case (known, event) of
              (Just before, Just after) | before /= after ->
                throwIO (InvalidResult "Codex reported conflicting session IDs")
              _ -> loop (case event of Just sid -> Just sid; Nothing -> known) kept
    -- Drain both pipes without displaying CLI logs. Retain stderr for failures.
    pump retain source = loop []
      where
        loop chunks = do
          chunk <- BS.hGetSome source 8192
          if BS.null chunk then pure (BS.concat (reverse chunks)) else do
            loop (if retain then chunk:chunks else chunks)

-- Read only top-level thread.started metadata, never a nested tool/message
-- payload that happens to contain a thread_id. Other JSONL events are ignored.
sessionEvent :: String -> Maybe String
sessionEvent line = case parse (spaces *> object <* spaces <* eof) "Codex JSONL" line of
  Right fields | lookup "type" fields == Just (Just "thread.started") ->
    case lookup "thread_id" fields of
      Just (Just sid) | not (null sid) && all (\c -> isAlphaNum c || c == '-') sid -> Just sid
      _ -> Nothing
  _ -> Nothing
  where
    lexeme p = p <* spaces
    quoted = lexeme (char '"' *> many (escaped <|> noneOf "\"\\\r\n") <* char '"')
    escaped = char '\\' *> (choice
      [char '"' >> pure '"', char '\\' >> pure '\\', char '/' >> pure '/',
       char 'n' >> pure '\n', char 'r' >> pure '\r', char 't' >> pure '\t',
       char 'b' >> pure '\b', char 'f' >> pure '\f',
       char 'u' >> count 4 hexDigit >> pure '?'])
    object = between (lexeme (char '{')) (lexeme (char '}')) (pair `sepBy` lexeme (char ','))
    pair = do key <- quoted; void (lexeme (char ':')); value <- jsonValue; pure (key, value)
    jsonValue = (Just <$> quoted) <|> (object >> pure Nothing) <|>
      (between (lexeme (char '[')) (lexeme (char ']')) (jsonValue `sepBy` lexeme (char ',')) >> pure Nothing) <|>
      (lexeme (many1 (noneOf ",]} \t\r\n")) >> pure Nothing)

data Format = HTML | Plain | Markdown | JSON | Haskell | Python | JavaScript | Lean4
  deriving (Eq, Read, Show)

-- | Default is HTML. A recognized extension selects a literal text format.
-- With no extension, append .html. exportAs always uses the exact supplied path.
export :: Prompt a => FilePath -> a -> IO (Output FileWrite)
export path input = inspectCommand "export" >> exportAs format destination input
  where
    ext = map toLower (takeExtension path)
    destination = if null ext then path <.> "html" else path
    format = case ext of
      ".txt" -> Plain; ".md" -> Markdown; ".json" -> JSON; ".hs" -> Haskell
      ".py" -> Python; ".js" -> JavaScript; ".lean" -> Lean4; _ -> HTML

exportAs :: Prompt a => Format -> FilePath -> a -> IO (Output FileWrite)
exportAs format path input = do
  inspectCommand "exportAs"
  rejectCapture "export/exportAs (use them after the combined model call)"
  let r = toResult input
  absolute <- makeAbsolute path
  let saved = if format == HTML then htmlDocument (takeFileName path) (text r) else text r
  atomicWrite absolute saved
  result <- record "export" (show format ++ " " ++ absolute) (text r) [] Nothing (origin r)
  opts <- currentOptions
  when (fromMaybe True (streamOutput opts)) $ putStrLn ("Saved " ++ absolute)
  let receipt = FileWrite absolute (Exported format) (BS.length (TE.encodeUtf8 (T.pack saved)))
  pure (Output receipt result (const (Right receipt)))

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

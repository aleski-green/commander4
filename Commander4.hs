{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE GADTs #-}

-- | A prompt DSL over @codex exec@. Load with @ghci Commander4.hs@.
-- Requires aeson >= 2.1.2. See README.md for setup and explicit execution.
module Commander4
  ( Command(Call, Answer, Trim, Rubric, Judge, Pick, FormatAs, Jeff, Jsonify, Act, Make, Resume)
  , Config, loadConfig, configure, run, prompt, schema, validate
  , WordLimit, Count, mkWordLimit, mkCount
  , Result, Output, value, text, origin, Origin(..), Prompt(..), decorate, (<+>), history
  , Reply, replyText, Shortened, shortenedText, wordLimit, wordCount, Formatted, formattedText, formatName, Assessment, judgment, totalScore
  , Selection, excerpts, Excerpt, start, end, excerptText, Position, rowNumber, wordNumber, LoadedFile, loadedPath, loadedContent, FileWrite, writtenPath, writeMode, writtenBytes, WriteMode(..)
  , Completion(..), CheckOutcome(..), Check, checkName, checkOutcome, checkEvidence, ActionReport, actionStatus, actionSummary, actionChanges, actionChecks, actionBlockers, ProgramReport, programStatus, programSummary, artifacts, runInstructions, programChecks, programBlockers, Artifact, artifactPath, artifactLanguage
  , Json(..), parseJSON, encodeJSON, decodeOutput
  , call, answer, trim, rubric, judge, cherrypicker, format, jeff, jsonify
  , session, resume, Session, sessionId
  , Rubric, criteria, Criterion, criterion, question, importance, Importance(..), Confidence(..)
  , Judgment, judgments, JudgedCriterion, judgedCriterion, verdict, confidence, score, resultMarkdown, rescore
  , act, make, yolo, export, exportAs, Format(..), load, update, append
  , saveOrigin, loadOrigin, info
  , Options(..), defaults, quiet, CommanderError(..)
  ) where

import Prelude hiding (readFile, writeFile, appendFile)
import Control.Concurrent (forkFinally, killThread)
import Control.Concurrent.MVar
import Control.Exception hiding (handle)
import Control.Monad (unless, when, void, foldM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (chr, isAlphaNum, isSpace, toLower)
import Data.List (intercalate, isInfixOf, isPrefixOf, stripPrefix, nub, group)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy(..))
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Numeric (readHex)
import System.Directory hiding (executable)
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.Process
import Text.Parsec hiding (try, space, token, tokens, Reply)
import qualified Text.Parsec as P
import Text.Parsec.String (Parser)
import Text.Read (readMaybe)

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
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
data Output a = Output a Result
value :: (Output a) -> a
value (Output x _) = x
outputResult :: (Output a) -> Result
outputResult (Output _ x) = x
instance Eq a => Eq (Output a) where
  a == b = value a == value b && outputResult a == outputResult b
instance Show (Output a) where show = resultMarkdown . toResult
instance Prompt (Output a) where toResult = outputResult

text :: Prompt a => a -> String
text = resultText . toResult
origin :: Prompt a => a -> [Origin]
origin = resultOrigin . toResult

newtype Reply = Reply { replyText :: String } deriving (Eq, Show)
data Shortened = Shortened String Int Int deriving (Eq, Show)
shortenedText :: Shortened -> String
shortenedText (Shortened x _ _) = x
wordLimit :: Shortened -> Int
wordLimit (Shortened _ x _) = x
wordCount :: Shortened -> Int
wordCount (Shortened _ _ x) = x
data Formatted = Formatted
  { formattedText :: String, formatName :: String } deriving (Eq, Show)
data Assessment = Assessment Judgment Double deriving (Eq, Show)
judgment :: Assessment -> Judgment
judgment (Assessment x _) = x
totalScore :: Assessment -> Double
totalScore (Assessment _ x) = x
data Position = Position Int Int deriving (Eq, Show)
rowNumber :: Position -> Int
rowNumber (Position x _) = x
wordNumber :: Position -> Int
wordNumber (Position _ x) = x
data Excerpt = Excerpt Position Position String deriving (Eq, Show)
start :: Excerpt -> Position
start (Excerpt x _ _) = x
end :: Excerpt -> Position
end (Excerpt _ x _) = x
excerptText :: Excerpt -> String
excerptText (Excerpt _ _ x) = x
data Selection = Selection [Excerpt] deriving (Eq, Show)
excerpts :: Selection -> [Excerpt]
excerpts (Selection x) = x
data LoadedFile = LoadedFile FilePath String deriving (Eq, Show)
loadedPath :: LoadedFile -> FilePath
loadedPath (LoadedFile x _) = x
loadedContent :: LoadedFile -> String
loadedContent (LoadedFile _ x) = x
data WriteMode = Exported Format | Replaced | Appended deriving (Eq, Show)
data FileWrite = FileWrite FilePath WriteMode Int deriving (Eq, Show)
writtenPath :: FileWrite -> FilePath
writtenPath (FileWrite x _ _) = x
writeMode :: FileWrite -> WriteMode
writeMode (FileWrite _ x _) = x
writtenBytes :: FileWrite -> Int
writtenBytes (FileWrite _ _ x) = x
data Completion = Done | Partial | Blocked deriving (Eq, Read, Show)
data CheckOutcome = Passed | Failed | NotRun deriving (Eq, Read, Show)
data Check = Check String CheckOutcome String deriving (Eq, Show)
checkName :: Check -> String
checkName (Check x _ _) = x
checkOutcome :: Check -> CheckOutcome
checkOutcome (Check _ x _) = x
checkEvidence :: Check -> String
checkEvidence (Check _ _ x) = x
data ActionReport = ActionReport Completion String [String] [Check] [String] deriving (Eq, Show)
actionStatus :: ActionReport -> Completion
actionStatus (ActionReport x _ _ _ _) = x
actionSummary :: ActionReport -> String
actionSummary (ActionReport _ x _ _ _) = x
actionChanges :: ActionReport -> [String]
actionChanges (ActionReport _ _ x _ _) = x
actionChecks :: ActionReport -> [Check]
actionChecks (ActionReport _ _ _ x _) = x
actionBlockers :: ActionReport -> [String]
actionBlockers (ActionReport _ _ _ _ x) = x
data Artifact = Artifact FilePath String deriving (Eq, Show)
artifactPath :: Artifact -> FilePath
artifactPath (Artifact x _) = x
artifactLanguage :: Artifact -> String
artifactLanguage (Artifact _ x) = x
data ProgramReport = ProgramReport Completion String [Artifact] [String] [Check] [String] deriving (Eq, Show)
programStatus :: ProgramReport -> Completion
programStatus (ProgramReport x _ _ _ _ _) = x
programSummary :: ProgramReport -> String
programSummary (ProgramReport _ x _ _ _ _) = x
artifacts :: ProgramReport -> [Artifact]
artifacts (ProgramReport _ _ x _ _ _) = x
runInstructions :: ProgramReport -> [String]
runInstructions (ProgramReport _ _ _ x _ _) = x
programChecks :: ProgramReport -> [Check]
programChecks (ProgramReport _ _ _ _ x _) = x
programBlockers :: ProgramReport -> [String]
programBlockers (ProgramReport _ _ _ _ _ x) = x


-- | Validate application-specific JSON into a domain ADT, preserving history.
decodeOutput :: Prompt p => (Json -> Either String a) -> p -> Either String (Output a)
decodeOutput decode original = do
  v <- parseJSON (text original) >>= decode
  pure (Output v (toResult original))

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


type family TextPayload a where
  TextPayload Reply = 'True
  TextPayload Shortened = 'True
  TextPayload Formatted = 'True
  TextPayload Result = 'True
  TextPayload a = 'False

type family SelectLeft a b where
  SelectLeft 'False 'True = 'True
  SelectLeft a b = 'False

type family PickType side a b where
  PickType 'True a b = a
  PickType 'False a b = b

type family PreferLeft a b where
  PreferLeft a Result = 'True
  PreferLeft Result b = 'False
  PreferLeft a b = SelectLeft (TextPayload a) (TextPayload b)

type Selected a b = PickType (PreferLeft a b) a b


newtype WordLimit = WordLimit Int deriving (Eq, Show)
newtype Count = Count Int deriving (Eq, Show)
mkWordLimit :: Int -> Either String WordLimit
mkWordLimit n = if n > 0 then Right (WordLimit n) else Left "trim requires a positive word limit"
mkCount :: Int -> Either String Count
mkCount n = if n > 0 then Right (Count n) else Left "rubric requires a positive criterion count"

data Choice a b c where
  LeftOutput :: Choice a b a
  RightOutput :: Choice a b b
class Choose side a b where choose :: Proxy side -> Choice a b (PickType side a b)
instance Choose 'True a b where choose _ = LeftOutput
instance Choose 'False a b where choose _ = RightOutput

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
  Jsonify :: Command Json
  Act :: Command ActionReport
  Make :: Command ProgramReport
  Resume :: Session -> Command Reply
  Edit :: Bool -> FilePath -> Command FileWrite
  Editing :: Bool -> FilePath -> Bool -> String -> Command FileWrite
  Load :: FilePath -> Command LoadedFile
  Export :: Format -> FilePath -> Command FileWrite
  Together :: Choice a b c -> Command a -> Command b -> Command c
  Instruction :: Result -> Command Result
  Yolo :: Command a -> Command a
  Invalid :: String -> Command a

infixr 5 <+>
type family CommandLike a where
  CommandLike (Command a) = 'True
  CommandLike a = 'False
type family EitherCommand a b where
  EitherCommand 'True b = 'True
  EitherCommand a 'True = 'True
  EitherCommand a b = 'False
type family Operand a where
  Operand (Command a) = a
  Operand a = Result
type family Joined flag a b where
  Joined 'True a b = Command (Selected (Operand a) (Operand b))
  Joined 'False a b = Result
class AsCommand a where asCommand :: a -> Command (Operand a)
instance AsCommand (Command a) where asCommand = id
instance AsCommand String where asCommand = Instruction . toResult
instance AsCommand Result where asCommand = Instruction
instance AsCommand (Output a) where asCommand = Instruction . toResult
class JoinValues flag a b where joinValues :: Proxy flag -> a -> b -> Joined flag a b
instance (Prompt a, Prompt b) => JoinValues 'False a b where joinValues _ = joinText
instance (AsCommand a, AsCommand b, Choose (PreferLeft (Operand a) (Operand b)) (Operand a) (Operand b)) => JoinValues 'True a b where
  joinValues _ a b = Together (choose (Proxy :: Proxy (PreferLeft (Operand a) (Operand b)))) (asCommand a) (asCommand b)
(<+>) :: forall a b. JoinValues (EitherCommand (CommandLike a) (CommandLike b)) a b
      => a -> b -> Joined (EitherCommand (CommandLike a) (CommandLike b)) a b
a <+> b = joinValues (Proxy :: Proxy (EitherCommand (CommandLike a) (CommandLike b))) a b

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
leaves (Together _ a b) = leaves a ++ leaves b
leaves (Yolo c) = leaves c
leaves c = [SomeCommand c]
name :: Command a -> String
name c = case c of
  Call -> "call"; Answer -> "answer"; Trim _ -> "trim"; Rubric _ -> "rubric"
  Judge _ -> "judge"; Pick _ -> "cherrypicker"; FormatAs _ -> "format"; Jeff _ -> "jeff"
  Jsonify -> "jsonify"; Act -> "act"; Make -> "make"; Resume _ -> "resume"
  Edit a _ -> if a then "append" else "update"
  Editing a _ _ _ -> if a then "append" else "update"
  Load _ -> "load"; Export _ _ -> "export"; Instruction _ -> "instruction"
  Together {} -> "combine"; Yolo a -> name a; Invalid _ -> "invalid"

parameters :: Command a -> Result -> [(String,String)]
parameters c input = ("input",text input) : case c of
  Trim (WordLimit k) -> [("words",show k)]
  Rubric (Count n) -> [("count",show n)]
  Judge r -> [("rubric",text r),("content",text input)]
  Pick context -> [("context",text context),("filter",text input),("indexed_context",indexed (text context))]
  FormatAs target -> [("format",target)]
  Jeff s -> [("schema",text s),("content",text input)]
  Editing _ path _ old -> [("path",path),("existing",old),("instruction",text input)]
  _ -> []
  where indexed s = unlines [show row ++ ": " ++ unwords ["[" ++ show col ++ "]" ++ word | (col,word) <- zip [1::Int ..] (words line)] | (row,line) <- zip [1::Int ..] (lines s)]

schema :: Command a -> Either String (Maybe String)
schema c = case c of
  Answer -> pure (Just (encodeJSON (objectSchema [("answer",maybeBoolSchema)])))
  Rubric (Count n) -> pure (Just (criteriaSchema n False))
  Judge r -> pure (Just (criteriaSchema (length (criteria (value r))) True))
  Pick _ -> pure (Just selectionSchema)
  Jeff s -> parseJSON (text s) >> pure (Just (text s))
  Act -> pure (Just (encodeJSON (objectSchema (reportFields ++ [("changes",arraySchema stringSchema)]))))
  Make -> pure (Just (encodeJSON (objectSchema (reportFields ++ [("artifacts",arraySchema (objectSchema [("path",stringSchema),("language",stringSchema)])),("run",arraySchema stringSchema)]))))
  Together _ a b -> do
    x <- schema a; y <- schema b
    case (x,y) of
      (Just l, Just r) | l /= r -> Left "Combined commands specify different output schemas"
      _ -> pure (case y of Just _ -> y; _ -> x)
  Yolo a -> schema a
  Invalid e -> Left e
  _ -> pure Nothing

validate :: Command a -> Result -> Either String a
validate c r = case c of
  Call -> Right (Reply (text r))
  Resume _ -> Right (Reply (text r))
  Answer -> parseJSON (text r) >>= field "answer" >>= boolValue
  Trim (WordLimit k) -> let n = length (words (text r)) in if n <= k then Right (Shortened (text r) k n) else Left "Word limit exceeded"
  Rubric (Count n) -> readRubric n r
  Judge rub -> readAssessment (criteria (value rub)) r
  Pick context -> readSelection (text context) r
  FormatAs target -> if all isSpace target then Left "format requires a target format" else Right (Formatted (text r) target)
  Jeff _ -> parseJSON (text r)
  Jsonify -> parseJSON (text r)
  Act -> readAction r
  Make -> readProgram r
  Editing adding path _ _ -> Right (fileReceipt path (if adding then Appended else Replaced) r)
  Load _ -> Left "Local file results are constructed by run"
  Export {} -> Left "Local file receipts are constructed by run"
  Together choice a b -> do
    x <- validate a r; y <- validate b r
    pure (case choice of LeftOutput -> x; RightOutput -> y)
  Instruction _ -> Right r
  Yolo a -> validate a r
  Edit {} -> Left "File edit requires preparation through run"
  Invalid e -> Left e

readAssessment :: [Criterion] -> Result -> Either String Assessment
readAssessment rows r = do
  checked <- readJudgment rows r
  pure (Assessment checked (judgmentTotal (judgments checked)))

-- Configuration is a value loaded explicitly; info and prompt are pure.
data Config = Config Settings Options String
configure :: Options -> Config -> Config
configure opts (Config settings previous source) = Config settings (overlay previous opts) source
quiet :: Config -> Config
quiet = configure defaults {streamOutput = Just False}
localSettings :: Config -> String -> M.Map String Value
localSettings (Config settings _ _) key = M.findWithDefault M.empty ("commands." ++ key) settings
resolve :: Config -> String -> Options
resolve cfg@(Config settings runtime _) key =
  let layers = [settingsOptions (M.findWithDefault M.empty "defaults" settings), settingsOptions (localSettings cfg key), runtime]
      opts = foldl overlay defaults layers
  in opts {model=Nothing,reasoningEffort=Nothing,directory=Nothing,sandbox=Nothing,outputSchema=Nothing,extraArgs=concatMap optionArgs layers}

template :: Config -> String -> String -> Either String String
template cfg key fieldName = case M.lookup fieldName (localSettings cfg key) of
  Just (VString s) -> Right s
  _ -> Left ("Missing " ++ fieldName ++ " in [commands." ++ key ++ "]")
prompt :: Prompt p => Config -> Command a -> p -> Either String String
prompt cfg command input = render False command (toResult input)
  where
    render :: Bool -> Command b -> Result -> Either String String
    render combined c r = case c of
      Call -> Right (text r)
      Resume _ -> Right ("Continue this conversation: " ++ text r)
      Instruction s -> Right (text s)
      Yolo a -> render combined a r
      Invalid e -> Left e
      Together {} -> do
        instructions <- mapM (\(SomeCommand leaf) -> (("[" ++ name leaf ++ "]\n") ++) <$> render True leaf (toResult "(the SHARED INPUT below)")) (leaves c)
        t <- template cfg "combine" "prompt"
        renderTemplate [("instructions",intercalate "\n\n" instructions),("input",text r)] t
      FormatAs target | all isSpace target -> Left "format requires a target format"
      Load _ -> Left "load is a local operation"
      Export {} -> Left "export is a local operation"
      Edit {} -> Left "File edit requires preparation through run"
      _ -> do
        let key = if combined && M.member "combine_prompt" (localSettings cfg (name c)) then "combine_prompt" else "prompt"
        t <- template cfg (name c) key
        renderTemplate (parameters c r) t

-- Includes current templates and real source, without evaluating any command.
info :: Config -> Command a -> Output Formatted
info cfg@(Config _ _ source) command = Output (Formatted body "markdown") (toResult body)
  where
    body = "# Commander4 command info\n\nPure inspection; no model call.\n\n" ++ concatMap describe (leaves command) ++
      either (const "") (fenced "text") (prompt cfg command "{{input}}") ++
      concat ["### " ++ key ++ " implementation\n\n" ++ fenced "haskell" (sourceDefinition key source) | key <- ["prompt","schema","validate","run"]]
    describe (SomeCommand c) = "## " ++ name c ++ "\n\n" ++ fenced "haskell" (commandType c) ++
      concat ["### " ++ key ++ "\n\n" ++ fenced "text" t | key <- ["prompt","combine_prompt","retry_prompt"], Right t <- [template cfg (name c) key]] ++
      "### Code\n\n" ++ fenced "haskell" (sourceDefinition (name c) source)
    commandType :: Command b -> String
    commandType c = "run cfg command input :: IO (Output " ++ case c of
      Call -> "Reply)"; Resume _ -> "Reply)"; Answer -> "(Maybe Bool))"; Trim _ -> "Shortened)"
      Rubric _ -> "Rubric)"; Judge _ -> "Assessment)"; Pick _ -> "Selection)"; FormatAs _ -> "Formatted)"
      Jeff _ -> "Json)"; Jsonify -> "Json)"; Act -> "ActionReport)"; Make -> "ProgramReport)"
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

parseSettings :: String -> Either String Settings
parseSettings raw = do
  es <- either (Left . show) Right (parse tomlDocument "prompts.toml" raw)
  snd <$> foldEntries ("", M.empty) es
  where
    foldEntries state [] = pure state
    foldEntries (section, m) (entry:rest) = case entry of
      Section s -> do
        unless (s == "defaults" || s `elem` map ("commands." ++) commandNames) $
          Left ("Unknown section: " ++ s)
        when (M.member s m) $ Left ("Duplicate section: " ++ s)
        foldEntries (s, M.insert s M.empty m) rest
      Binding k v -> do
        when (null section) $ Left "Put settings in [defaults] or [commands.name]"
        unless (k `elem` ["prompt", "combine_prompt", "retry_prompt", "executable", "model", "reasoning_effort", "directory",
                          "sandbox", "output_schema", "stream", "yolo", "args"]) $
          Left ("Unknown setting: " ++ section ++ "." ++ k)
        unless (validType k v) $ Left ("Wrong type: " ++ section ++ "." ++ k)
        let fields = M.findWithDefault M.empty section m
        when (M.member k fields) $ Left ("Duplicate setting: " ++ section ++ "." ++ k)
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


data Importance = Low | Med | High | Crucial deriving (Eq, Read, Show)
data Confidence = LowConfidence | MedConfidence | HighConfidence deriving (Eq, Read, Show)
data Criterion = Criterion String String Importance deriving (Eq, Show)
criterion :: Criterion -> String
criterion (Criterion x _ _) = x
question :: Criterion -> String
question (Criterion _ x _) = x
importance :: Criterion -> Importance
importance (Criterion _ _ x) = x
data Rubric = MkRubric [Criterion] deriving (Eq, Show)
criteria :: Rubric -> [Criterion]
criteria (MkRubric x) = x
instance Prompt Rubric where
  toResult = toResult . encodeJSON . JObject . (:[]) . (,) "criteria" . JArray . map (JObject . criterionFields) . criteria

data JudgedCriterion = JudgedCriterion Criterion (Maybe Bool) Confidence Double deriving (Eq, Show)
judgedCriterion :: JudgedCriterion -> Criterion
judgedCriterion (JudgedCriterion x _ _ _) = x
verdict :: JudgedCriterion -> Maybe Bool
verdict (JudgedCriterion _ x _ _) = x
confidence :: JudgedCriterion -> Confidence
confidence (JudgedCriterion _ _ x _) = x
score :: JudgedCriterion -> Double
score (JudgedCriterion _ _ _ x) = x
data Judgment = Judgment [JudgedCriterion] deriving (Eq, Show)
judgments :: Judgment -> [JudgedCriterion]
judgments (Judgment x) = x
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
  pure (MkRubric entries)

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


-- Aeson's tokenizer handles JSON grammar, Unicode and escapes. We reject
-- duplicate keys while building the public AST (Aeson Value loses duplicates).
data Json = JObject [(String,Json)] | JArray [Json] | JString String
          | JNumber Double | JBool Bool | JNull deriving (Eq, Show)
parseJSON :: String -> Either String Json
parseJSON s = do
  (v,rest) <- decode (textToTokens (T.pack s))
  unless (T.all (`elem` " \n\r\t") rest) (Left "Trailing JSON content")
  pure v
  where
    decode :: Tokens k String -> Either String (Json,k)
    decode (TkText t k) = Right (JString (T.unpack t),k)
    decode (TkLit l k) = Right (case l of LitNull -> JNull; LitTrue -> JBool True; LitFalse -> JBool False,k)
    decode (TkNumber n k) = let d = case n of NumInteger x -> fromInteger x; NumDecimal x -> realToFrac x; NumScientific x -> realToFrac x
                           in if isInfinite d || isNaN d then Left "Non-finite JSON number" else Right (JNumber d,k)
    decode (TkArrayOpen a) = do (xs,k) <- array a; pure (JArray xs,k)
    decode (TkRecordOpen a) = do (xs,k) <- object [] a; pure (JObject xs,k)
    decode (TkErr e) = Left e
    array (TkArrayEnd k) = Right ([],k)
    array (TkArrayErr e) = Left e
    array (TkItem t) = do (v,rest) <- decode t; (vs,k) <- array rest; pure (v:vs,k)
    object _ (TkRecordEnd k) = Right ([],k)
    object _ (TkRecordErr e) = Left e
    object keys (TkPair key t) = do
      unless (key `notElem` keys) (Left "Duplicate JSON key")
      (v,rest) <- decode t; (vs,k) <- object (key:keys) rest
      pure ((K.toString key,v):vs,k)
encodeJSON :: Json -> String
encodeJSON = T.unpack . TE.decodeUtf8 . BL.toStrict . A.encode . convert
  where
    convert (JObject xs) = A.object [(K.fromString k,convert v) | (k,v) <- xs]
    convert (JArray xs) = A.toJSON (map convert xs)
    convert (JString s) = A.toJSON s
    convert (JNumber n) = A.toJSON n
    convert (JBool b) = A.Bool b
    convert JNull = A.Null
sessionEvent :: String -> Maybe String
sessionEvent line = case parseJSON line of
  Right j | field "type" j == Right (JString "thread.started") -> case field "thread_id" j of
    Right (JString sid) | not (null sid) && all (\c -> isAlphaNum c || c == '-') sid -> Just sid
    _ -> Nothing
  _ -> Nothing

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
      (_,rest) | null rest -> []
      (spaces,rest) -> let { (word,tail') = span (not . isSpace) rest
                           ; begin = offset + length spaces
                           ; finish = begin + length word }
                      in (Position row col,(begin,finish)) : scan row (col+1) finish tail'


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


-- io. Explicit configuration, per-session state, subprocesses and files only.
loadConfig :: FilePath -> IO Config
loadConfig path = do
  settings <- readUtf8 path >>= either (throwIO . ConfigurationError) pure . parseSettings
  let sourcePath = takeDirectory path </> "Commander4.hs"
  exists <- doesFileExist sourcePath
  source <- if exists then readUtf8 sourcePath else pure ""
  pure (Config settings defaults source)

data Session = Session (MVar ()) (IORef (Maybe (FilePath,String,[Origin])))
instance Eq Session where Session a _ == Session b _ = a == b
instance Show Session where show _ = "<Session; use sessionId to inspect>"
session :: IO Session
session = Session <$> newMVar () <*> newIORef Nothing
sessionId :: Session -> IO (Maybe String)
sessionId (Session _ state) = fmap (\(_,sid,_) -> sid) <$> readIORef state

-- Resolve file inputs once; later commit checks they have not changed.
prepare :: Command a -> IO (Command a)
prepare c = case c of
  Together choice a b -> Together choice <$> prepare a <*> prepare b
  Yolo a -> Yolo <$> prepare a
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
  result <- case command of
    Load path -> readUtf8 path >>= \s -> record "load" path s [] Nothing []
    Export fmt path -> do
      let saved = if fmt == HTML then htmlDocument (takeFileName path) (text input) else text input
      atomicWrite path saved
      record "export" path (text input) [] Nothing (origin input)
    _ -> modelRun cfg command (toResult input)
  payload <- either (throwIO . InvalidResult) pure (payloadValue command result)
  let finalPayload = case command of
        Export fmt path -> fileReceipt path (Exported fmt) (toResult (if fmt == HTML then htmlDocument (takeFileName path) (text input) else text input))
        _ -> payload
      out = Output finalPayload result
  when (fromMaybe True (streamOutput (resolve cfg (name command)))) (putStrLn (resultMarkdown out) >> hFlush stdout)
  pure out

modelRun :: Config -> Command a -> Result -> IO Result
modelRun cfg command input = do
  requestedSchema <- either (throwIO . ConfigurationError) pure (schema command)
  message <- either (throwIO . ConfigurationError) pure (prompt cfg command input)
  let items = leaves command
      chats = nub [chat | SomeCommand (Resume chat) <- items]
      opts = foldl overlay (resolve cfg (name command)) [resolve cfg (name c) | SomeCommand c <- items]
      bypass :: Command b -> Bool
      bypass c = case c of Yolo _ -> True; Together _ a b -> bypass a || bypass b; _ -> False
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
        _ <- either (throwIO . InvalidResult) pure (validate command limited)
        rendered <- canonical command limited
        foldM (\r (adding,path,exists,old) -> commitEdit adding path exists old r) rendered edits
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

contextOrigins :: Command a -> [Origin]
contextOrigins c = case c of
  Judge r -> origin r; Pick r -> origin r; Jeff r -> origin r; Instruction r -> origin r
  Editing _ path exists old -> [Origin (if exists then "load" else "load-missing") path old [] Nothing Nothing []]
  _ -> []

withSchema :: Options -> Maybe String -> (Options -> IO a) -> IO a
withSchema opts Nothing action = action opts
withSchema opts (Just s) action = withTemp "commander4-schema.json" $ \path -> do
  writeUtf8 path s
  action opts {outputSchema=Just path}

canonical :: Command a -> Result -> IO Result
canonical c r = case c of
  Together choice a b -> case choice of LeftOutput -> canonical a r; RightOutput -> canonical b r
  Yolo a -> canonical a r
  Judge rub -> do
    v <- either (throwIO . InvalidResult) pure (readJudgment (criteria (value rub)) r)
    record "judge-data" (text r) (encodeJSON (judgmentJSON (judgments v))) [] Nothing (origin r)
  _ | name c `elem` ["answer","rubric","cherrypicker","jeff","jsonify","act","make"] ->
        record (name c ++ "-data") (text r) (text r) [] Nothing (origin r)
    | otherwise -> pure r

shorten :: Config -> (Result -> IO ()) -> Options -> Int -> Int -> Result -> IO Result
shorten cfg observe opts limit retries previous
  | actual <= limit = pure previous
  | retries >= 3 = throwIO (TrimLimitExceeded limit (retries+1) previous)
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

rescore :: Prompt p => p -> Either String (Output Assessment)
rescore input = do
  expected <- parseJSON (text input) >>= field "criteria" >>= arrayValue >>= mapM readCriterion
  assessment <- readAssessment expected (toResult input)
  let raw = encodeJSON (judgmentJSON (judgments (judgment assessment)))
  pure (Output assessment (Result raw [Origin "judge-data" (text input) raw [] Nothing Nothing (origin input)]))

fileReceipt :: FilePath -> WriteMode -> Result -> FileWrite
fileReceipt path mode r = FileWrite path mode (BS.length (TE.encodeUtf8 (T.pack (text r))))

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

executeInSession :: Maybe String -> Options -> String -> IO (String, [String], FilePath, Maybe String)
executeInSession requestedSession opts prompt = withTemp "commander4-final.txt" $ \finalPath -> do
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

-- The whole combined response is validated before committing any edit.
-- Decode the selected payload from the committed result (e.g. total file bytes).
payloadValue :: Command a -> Result -> Either String a
payloadValue (Together choice a b) r = case choice of LeftOutput -> payloadValue a r; RightOutput -> payloadValue b r
payloadValue (Yolo a) r = payloadValue a r
payloadValue (Load path) r = Right (LoadedFile path (text r))
payloadValue (Export fmt path) r = Right (fileReceipt path (Exported fmt) r)
payloadValue c r = validate c r

splitSchemas :: [String] -> ([FilePath], [String])
splitSchemas [] = ([], [])
splitSchemas ("--output-schema":path:rest) =
  let (paths, args) = splitSchemas rest in (path:paths, args)
splitSchemas (arg:rest)
  | Just path <- stripPrefix "--output-schema=" arg =
      let (paths, args) = splitSchemas rest in (path:paths, args)
  | otherwise = let (paths, args) = splitSchemas rest in (paths, arg:args)

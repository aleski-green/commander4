{-# LANGUAGE ScopedTypeVariables #-}
import Commander4
import Control.Exception
import Control.Monad
import Data.List (isInfixOf)
import System.Environment
import System.Directory hiding (executable)
import System.Timeout (timeout)

assertC label yes = unless yes (error label) >> putStrLn ("PASS: " ++ label)
reject label action = do
  r <- try (void action) :: IO (Either CommanderError ())
  assertC label (either (const True) (const False) r)
main = do
  root <- getCurrentDirectory
  let dir=root++"/.build/tests/core"
      opts=defaults {executable=Just(root++"/tests/fake_codex.py")}
      mode = setEnv "SIMPLE_MODE"
      logs = readFile (dir++"/calls.jsonl") >>= \s -> length s `seq` pure (lines s)
  createDirectoryIfMissing True dir
  writeFile (dir++"/calls.jsonl") ""
  setEnv "SIMPLE_TEST_DIR" dir
  cfg <- quiet . configure opts <$> loadConfig "prompts.toml"
  do
    mode "answer-true"; a <- run cfg answer "Yes?"; assertC "answer true" (value a==Just True)
    mode "answer-false"; a <- run cfg answer "No?"; assertC "answer false" (value a==Just False)
    mode "answer-maybe"; a <- run cfg answer "Unknown?"; assertC "answer maybe" (value a==Nothing)
    mode "bad-answer"; reject "reject string boolean" (run cfg answer "bad")
    mode "invalid-json"; reject "reject duplicate JSON key" (run cfg answer "bad")
    mode "rubric"; rub <- run cfg (rubric 2) "task"
    assertC "rubric rows and table" (length(criteria (value rub))==2 && "| criteria | question | importance |" `isInfixOf` resultMarkdown(toResult rub))
    assertC "rubric stores JSON" (take 1 (text(toResult rub))=="{")
    reject "reject zero rubric count" (run cfg (rubric 0) "bad")
    mode "bad-rubric"; reject "enforce N" (run cfg (rubric 2) "bad")
    mode "judge"; review <- run cfg (judge rub) "Evidence"
    let j = judgment (value review); total = totalScore (value review)
    assertC "scores deterministic; maybe half credit; divide by N" (map score (judgments j)==[0.99,0.0825] && abs(total-0.53625)<1e-12)
    assertC "judgment table columns and total" ("| answer | confidence | score |" `isInfixOf` resultMarkdown review && "0.53625" `isInfixOf` text review)
    mode "bad-judge"; reject "judge preserves row identity/order" (run cfg (judge rub) "bad")
    mode "rubric"; before <- length <$> logs
    let combined = rubric 2 <+> format "markdown"
    built <- length <$> logs
    assertC "typed composition builds without a call" (built==before)
    r <- run cfg combined (toResult "task")
    after <- length <$> logs
    assertC "rubric composition retains payload in one call" (length (criteria (value r))==2 && after==before+1 && "| criteria |" `isInfixOf` resultMarkdown r)
    mode "judge"
    let jcmd = judge rub <+> trim 100 <+> format "markdown"
    r <- run cfg jcmd (toResult "Evidence")
    assertC "judge composition validates and calculates score" (abs(totalScore (value r)-0.53625)<1e-12 && "0.53625" `isInfixOf` text r)
    mode "answer-true"
    let acmd = answer <+> trim 10
    r <- run cfg acmd (toResult "Yes?")
    assertC "answer combines" (value r==Just True && not (null (origin r)) && resultMarkdown r=="Just True")
    reject "conflicting typed schemas rejected" $ run cfg (answer <+> rubric 2) "task"
    mode "normal"; before <- length <$> logs
    chat <- session; fresh <- sessionId chat; built <- length <$> logs
    assertC "session creation local and lazy" (fresh==Nothing && built==before)
    r1 <- run cfg (resume chat) "Remember blue"; first <- sessionId chat
    r2 <- run cfg (resume chat) "What color?"; second <- sessionId chat
    assertC "exact same session resumed" (first==second && first/=Nothing && "resume" `isInfixOf` show (origin r2))
    assertC "session full history" ("Remember blue" `isInfixOf` show(origin r2))
    other <- session; _ <- run cfg (resume other) "Unrelated"; third <- sessionId other
    assertC "independent handles" (third/=first)
    reject "ephemeral sessions rejected" (run (configure defaults {extraArgs=["--ephemeral"]} cfg) (resume chat) "bad")
    mode "trim"; r <- run cfg (trim 3) "A long answer"
    assertC "trim resumes; never slices" (wordCount (value r)==3 && wordLimit (value r)==3 && text r=="Keep complete sentences." && "trim-retry" `isInfixOf` show(origin r))
    mode "normal"
    let c = call <+> trim 20 <+> format "markdown"
    _ <- run cfg c (toResult "task")
    assertC "text concatenation" (text (joinText "a" "b")=="a\nb")
    writeFile (dir++"/input.txt") "loaded without a model"
    before <- length <$> logs; loaded <- run cfg (load (dir++"/input.txt")) ""; after <- length <$> logs
    assertC "load is local" (before==after && text loaded=="loaded without a model")
    _ <- run cfg (export (dir++"/rubric.json")) rub
    saved <- readFile (dir++"/rubric.json")
    assertC "export typed JSON" (saved==text(toResult rub))
    _ <- run cfg (update (dir++"/input.txt")) "replace"; _ <- run cfg (append (dir++"/input.txt")) "append"
    saved <- readFile (dir++"/input.txt"); assertC "file updates remain supported" (saved=="A complete reply.\nA complete reply.")
    assertC "pure command inspection" (all (isInfixOf "Commander4 command info" . text) [info cfg answer,info cfg (rubric 2),info cfg (judge rub),info cfg (trim 10),info cfg (resume chat)])
    firstConfig <- run (configure defaults {model=Just "model-one"} cfg) call "first"
    secondConfig <- run (configure defaults {model=Just "model-two"} cfg) call "second"
    originalConfig <- run cfg call "original"
    assertC "explicit configurations are isolated" ("model-one" `isInfixOf` show (origin firstConfig) && "model-two" `isInfixOf` show (origin secondConfig) && not ("model-one" `isInfixOf` show (origin originalConfig)))
    bypassed <- run (configure defaults {sandbox=Just "read-only"} cfg) (yolo (call <+> trim 100)) "hello"
    let argv = concatMap arguments (origin bypassed)
    assertC "declarative yolo sets bypass and removes sandbox conflict" ("--dangerously-bypass-approvals-and-sandbox" `elem` argv && "--sandbox" `notElem` argv)
  -- Parser replacement must retain strict configuration checks.
  let checkConfig label body = writeFile (dir++"/settings.toml") body >> reject label (loadConfig (dir++"/settings.toml"))
  checkConfig "TOML duplicate keys rejected" "[defaults]\nmodel='one'\nmodel='two'\n"
  checkConfig "TOML unknown keys rejected" "[defaults]\nmodle='typo'\n"
  checkConfig "TOML unknown command rejected" "[commands.critic]\nprompt='old command'\n"
  checkConfig "TOML wrong type rejected" "[defaults]\nstream='yes'\n"
  checkConfig "TOML mixed argv rejected" "[defaults]\nargs=['ok', 4]\n"
  writeFile (dir++"/settings.toml") "[commands.trim]\nprompt=\"\"\"Shorten λ to {{words}} words.\\n{{input}}\"\"\"\nargs=[\"-c\", \"web_search=\\\"live\\\"\"]\n"
  parsed <- loadConfig (dir++"/settings.toml")
  assertC "TOML multiline Unicode and escapes" (prompt parsed (trim 3) "hello" == Right "Shorten λ to 3 words.\nhello")
  mode "answer-true"
  let leftTyped :: Command Reply
      leftTyped = call <+> answer
  leftOutput <- run cfg leftTyped "yes?"
  assertC "composition keeps left payload" (replyText (value leftOutput) == text leftOutput)
  mode "bad-answer"
  reject "right component still validates" (run cfg leftTyped "bad")
  mode "large-transport"
  large <- timeout 10000000 (run cfg call (replicate 300000 'x'))
  assertC "large stdin and concurrent output do not deadlock" (maybe False ((== "A complete reply.") . text) large)
  mode "process-failure"
  failure <- try (run cfg call "fail") :: IO (Either CommanderError (Output Reply))
  assertC "failure preserves stderr and JSON event diagnostics" (case failure of Left (ExecutionError _ _ 7 detail) -> "transport stderr" `isInfixOf` detail && "transport event" `isInfixOf` detail; _ -> False)
  mode "conflicting-session"
  reject "conflicting reported session IDs rejected" (run cfg call "bad session")
  mode "missing-final"
  reject "successful process without final answer rejected" (run cfg call "empty")
  putStrLn "TYPED_CORE_OK"

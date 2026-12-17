{-# LANGUAGE ScopedTypeVariables #-}
import Commander4
import Control.Exception
import Control.Monad
import Data.List (isInfixOf)
import System.Environment
import System.Directory hiding (executable)

assertC label yes = unless yes (error label) >> putStrLn ("PASS: " ++ label)
reject label action = do
  r <- try (void action) :: IO (Either CommanderError ())
  assertC label (either (const True) (const False) r)
main = do
  root <- getCurrentDirectory
  let dir=root++"/.build/tests/core"
      opts=defaults {configFile=Just (root++"/prompts.toml"), executable=Just(root++"/tests/fake_codex.py")}
      mode = setEnv "SIMPLE_MODE"
      logs = readFile (dir++"/calls.jsonl") >>= \s -> length s `seq` pure (lines s)
  createDirectoryIfMissing True dir
  writeFile (dir++"/calls.jsonl") ""
  setEnv "SIMPLE_TEST_DIR" dir
  withOptions opts $ quiet $ do
    mode "answer-true"; a <- answer "Yes?"; assertC "answer true" (value a==Just True)
    mode "answer-false"; a <- answer "No?"; assertC "answer false" (value a==Just False)
    mode "answer-maybe"; a <- answer "Unknown?"; assertC "answer maybe" (value a==Nothing)
    mode "bad-answer"; reject "reject string boolean" (answer "bad")
    mode "invalid-json"; reject "reject duplicate JSON key" (answer "bad")
    mode "rubric"; rub <- rubric 2 "task"
    assertC "rubric rows and table" (length(criteria (value rub))==2 && "| criteria | question | importance |" `isInfixOf` resultMarkdown(toResult rub))
    assertC "rubric stores JSON" (take 1 (text(toResult rub))=="{")
    reject "reject zero rubric count" (rubric 0 "bad")
    mode "bad-rubric"; reject "enforce N" (rubric 2 "bad")
    mode "judge"; review <- judge rub "Evidence"
    let j = judgment (value review); total = totalScore (value review)
    assertC "scores deterministic; maybe half credit; divide by N" (map score (judgments j)==[0.99,0.0825] && abs(total-0.53625)<1e-12)
    assertC "judgment table columns and total" ("| answer | confidence | score |" `isInfixOf` resultMarkdown review && "0.53625" `isInfixOf` text review)
    mode "bad-judge"; reject "judge preserves row identity/order" (judge rub "bad")
    mode "rubric"; before <- length <$> logs
    combined <- rubric 2 <+> format "markdown"
    built <- length <$> logs
    assertC "typed composition builds without a call" (built==before)
    r <- combined (toResult "task")
    after <- length <$> logs
    assertC "rubric composition retains payload in one call" (length (criteria (value r))==2 && after==before+1 && "| criteria |" `isInfixOf` resultMarkdown r)
    mode "judge"; jcmd <- judge rub <+> trim 100 <+> format "markdown"
    r <- jcmd (toResult "Evidence")
    assertC "judge composition validates and calculates score" (abs(totalScore (value r)-0.53625)<1e-12 && "0.53625" `isInfixOf` text r)
    mode "answer-true"; acmd <- answer <+> trim 10; r <- acmd (toResult "Yes?")
    assertC "answer combines" (value r==Just True && not (null (origin r)) && resultMarkdown r=="Just True")
    reject "conflicting typed schemas rejected" $ do cmd <- answer <+> rubric 2; cmd (toResult "task")
    mode "normal"; before <- length <$> logs
    chat <- session; fresh <- sessionId chat; built <- length <$> logs
    assertC "session creation local and lazy" (fresh==Nothing && built==before)
    r1 <- resume chat "Remember blue"; first <- sessionId chat
    r2 <- resume chat "What color?"; second <- sessionId chat
    assertC "exact same session resumed" (first==second && first/=Nothing && "resume" `isInfixOf` show (origin r2))
    assertC "session full history" ("Remember blue" `isInfixOf` show(origin r2))
    other <- session; _ <- resume other "Unrelated"; third <- sessionId other
    assertC "independent handles" (third/=first)
    reject "ephemeral sessions rejected" (withOptions defaults {extraArgs=["--ephemeral"]} session)
    mode "trim"; r <- trim 3 "A long answer"
    assertC "trim resumes; never slices" (wordCount (value r)==3 && wordLimit (value r)==3 && text r=="Keep complete sentences." && "trim-retry" `isInfixOf` show(origin r))
    mode "normal"; c <- call <+> trim 20 <+> format "markdown"; _ <- c (toResult "task")
    assertC "text concatenation" (text ("a" <+> "b")=="a\nb")
    writeFile (dir++"/input.txt") "loaded without a model"
    before <- length <$> logs; loaded <- load (dir++"/input.txt"); after <- length <$> logs
    assertC "load is local" (before==after && text loaded=="loaded without a model")
    _ <- export (dir++"/rubric.json") rub
    saved <- readFile (dir++"/rubric.json")
    assertC "export typed JSON" (saved==text(toResult rub))
    _ <- update (dir++"/input.txt") "replace"; _ <- append (dir++"/input.txt") "append"
    saved <- readFile (dir++"/input.txt"); assertC "file updates remain supported" (saved=="A complete reply.\nA complete reply.")
    forM_ [info answer,info rubric,info judge,info trim,info resume,info session] $ \x -> void x
    reject "removed command info rejected" (info "critic")
  putStrLn "TYPED_CORE_OK"

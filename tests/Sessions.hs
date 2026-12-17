{-# LANGUAGE ScopedTypeVariables #-}
import Commander4
import Control.Exception
import Control.Monad
import Data.List (isInfixOf,nub)
import System.Environment
import System.Directory hiding (executable)

check label yes = unless yes (error label) >> putStrLn ("PASS: "++label)
flatten o = o:concatMap flatten (parents o)
main = do
 root <- getCurrentDirectory
 let dir=root++"/.build/tests/sessions"
     opts=defaults {executable=Just(root++"/tests/fake_session.py")}
     mode=setEnv "SIMPLE_MODE"
     logs=readFile(dir++"/calls.jsonl") >>= \s -> length s `seq` pure(lines s)
 createDirectoryIfMissing True dir
 writeFile(dir++"/calls.jsonl") ""
 setEnv "SIMPLE_TEST_DIR" dir
 cfg <- quiet . configure opts <$> loadConfig "prompts.toml"
 do
  chat <- session
  before <- length <$> logs
  let brief = inSession chat (format "markdown" <+> trim 3)
  built <- length <$> logs
  check "building has no model calls" (before==built)
  sid0 <- sessionId chat
  check "building leaves lazy session unstarted" (sid0==Nothing)
  mode "trim"
  r <- run cfg brief (toResult "Explain it")
  sid1 <- sessionId chat
  check "combined call starts lazy session and trims by resume" (sid1/=Nothing && text r=="Keep complete sentences.")
  after <- length <$> logs
  check "one initial call plus one retry" (after==before+2)
  let tree=concatMap flatten(origin r)
      ids=nub[outputText o | o<-tree,operation o=="codex-session"]
  check "retry exact same ID" (map Just ids==[sid1])
  r2 <- run cfg brief (toResult "Again")
  sid2 <- sessionId chat
  let latestCombine = [o | o<-concatMap flatten(origin r2), operation o=="combine"]
  check "reused function stays in same session" (sid1==sid2 && case latestCombine of o:_ -> "resume" `elem` arguments o; _ -> False)
  mode "normal"
  r3 <- run cfg (resume chat) "Continue after correction"
  check "plain resume retains correction history" ("trim-retry" `isInfixOf` show(origin r3))
  let extended = brief <+> instruction "Be direct."
  extendedResult <- run cfg extended (toResult "Short followup")
  check "text instructions preserve payload" (formatName(value extendedResult)=="markdown")
  let same = resume chat <+> resume chat
  _ <- run cfg same (toResult "Same handle twice is OK")
  other <- session
  let conflict = resume chat <+> resume other
  before <- length <$> logs
  bad <- try(run cfg conflict (toResult "bad")) :: IO(Either CommanderError (Output Reply))
  after <- length <$> logs
  check "different sessions rejected before calling Codex" (either (const True) (const False) bad && before==after)
  failing <- session
  let limit = inSession failing (trim 3)
  mode "exhaust"
  bad <- try(run cfg limit (toResult "Long")) :: IO(Either CommanderError (Output Shortened))
  kept <- sessionId failing
  check "trim exhaustion preserves new session" (kept/=Nothing && case bad of Left(TrimLimitExceeded _ _ _) -> True; _ -> False)
  mode "normal"
  _ <- run cfg (resume failing) "Continue despite previous oversized answer"
  kept2 <- sessionId failing
  check "next resume uses session retained after failure" (kept==kept2)
  mode "rubric"
  let typed = inSession chat (rubric 2 <+> format "markdown")
  typedResult <- run cfg typed (toResult "Rubric task")
  check "structured combined session validates and renders" (length(criteria(value typedResult))==2 && "| criteria |" `isInfixOf` resultMarkdown typedResult)
  mode "normal"
  _ <- run cfg (resume chat) "Next message has no temporary schema"
  webChat <- session
  mode "website-text"
  page <- run cfg (resume webChat) "Open the website and extract its visible text."
  fetchedSession <- sessionId webChat
  let pick = inSession webChat (cherrypicker page)
  mode "website-pick"
  evid <- run cfg pick (toResult "Evidence of teamwork or workflow automation")
  pickedSession <- sessionId webChat
  check "website fetch and selection share one session" (fetchedSession /= Nothing && fetchedSession == pickedSession)
  check "website excerpts are exact and typed" (map excerptText (excerpts (value evid)) == ["Automate team workflows."])
  let invocations = [head [arguments o | o <- concatMap flatten (origin r), operation o `elem` ["resume","combine"]] | r <- [toResult page,toResult evid]]
  check "web lookup available in both turns" (all (elem "web_search=\"live\"") invocations)
  check "pure composed inspection" ("trim" `isInfixOf` text (info cfg brief))
 putStrLn "SESSION_COMPOSE_OK"

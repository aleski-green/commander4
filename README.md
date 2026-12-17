# Commander4

A small Haskell DSL over `codex exec`. Prompts live in `prompts.toml`.
Use it in GHCi, `runghc`, compiled Haskell, or the included Jupyter notebooks.

```haskell
call "Explain this design in two sentences."
answer "Is 2 + 2 equal to 4?"  -- Just True, Just False, or Nothing
```

## Sessions

```haskell
llmchat <- session
resume llmchat "Remember: the project is a local reading tracker."
resume llmchat "What project are we discussing?"
sessionId llmchat
```

Combine session messages with prompt instructions too:

```haskell
briefChat <- resume llmchat <+> trim 100
briefChat (toResult "Explain the tradeoffs.")
briefChat (toResult "Now compare the alternatives.")
```

The combined call and any shortening retries use that same session. Building
sends no message; on a fresh handle, the first invocation starts the session.
The handle retains completed turns even if a later retry or validation fails.
Combining two different session handles is rejected before any model call.

Use `<-` without `let` for IO actions. `let` is for pure definitions.
`session` creates a local handle without calling a model. Its first `resume`
starts a Codex session; later messages use `codex exec resume` with that exact
ID. Calls on one handle are serialized. The handle retains conversation origins
and execution settings; `withOptions` can override settings for a call. The session’s saved defaults
remain in effect for subsequent calls.
`--ephemeral` is incompatible with reusable sessions. A kernel restart loses
in-memory handles. Standalone commands start independent sessions.

## Commands

Every model/file command returns a typed `Output a`. Use `value result` for its
payload, `text result` for text/JSON, and `origin result` for the full history.
The notebook renders the result automatically. `session` returns its own handle;
`yolo`, `quiet`, and `withOptions` preserve the wrapped action's type.

| Command | Return type | Payload |
|---|---|---|
| `call input` | `IO (Output Reply)` | `replyText` |
| `answer input` | `IO (Output (Maybe Bool))` | `Just True`, `Just False`, or `Nothing` |
| `trim k input` | `IO (Output Shortened)` | `shortenedText`, `wordLimit`, `wordCount` |
| `rubric n subject` | `IO (Output Rubric)` | `criteria :: [Criterion]` |
| `judge rub subject` | `IO (Output Assessment)` | `judgment`, `totalScore` |
| `cherrypicker context filter` | `IO (Output Selection)` | `excerpts :: [Excerpt]`; verified text and coordinates |
| `format "markdown" input` | `IO (Output Formatted)` | `formattedText`, `formatName` |
| `jeff schema input` | `IO (Output Json)` | Parsed JSON AST; schema passed to Codex |
| `jsonify input` | `IO (Output Json)` | Parsed JSON AST |
| `load path` | `IO (Output LoadedFile)` | `loadedPath`, `loadedContent`; no model call |
| `export path input` | `IO (Output FileWrite)` | `writtenPath`, `writeMode`, `writtenBytes` |
| `update path instruction` | `IO (Output FileWrite)` | Replacement receipt |
| `append path instruction` | `IO (Output FileWrite)` | Append receipt |
| `act input` | `IO (Output ActionReport)` | Status, summary, changes, checks, blockers |
| `make input` | `IO (Output ProgramReport)` | Status, artifacts, run instructions, checks, blockers |
| `session` | `IO Session` | Conversation handle |
| `resume chat input` | `IO (Output Reply)` | Reply in the same session |
| `yolo action` | `IO a -> IO a` | Keeps the enclosed action's type |
| `info command` | `IO (Output Formatted)` | Local Markdown documentation |

Removed: `proposer`, `critic`, `formalizator`, `detective`, `reason`, `search`,
`plan`, `sumup`, and `jeffFile`. Use `call` with an explicit instruction for
those tasks. Read schemas with `schema <- load "schema.json"`, then
`jeff schema input`.

## Website text and excerpts

Web search is enabled for model calls in `[defaults].args`. The task decides
whether it is needed; formatting, trimming, and exact context selection do not
need new sources. `load` remains a local file read.

```haskell
let website = "https://sapiens4.ai/"
webChat <- session
page <- resume webChat ("Open " ++ website ++ ". Find evidence of teamwork or workflow automation; use web search if needed. Return brief exact quotes with source URLs, at most 25 quoted words per source.")
pick <- resume webChat <+> cherrypicker page
evid <- pick (toResult "Evidence of teamwork or workflow automation")
evid
```

These are two model calls in the **same session**. `page` contains short retrieved excerpts with URLs;
a string such as `"extract text from https://…"` is only an instruction until
sent to the model. Cherrypicker returns exact excerpts from the supplied text,
with locally validated coordinates. It does not fetch a URL by itself.
`evid` renders as a table without another call. New sessions pick up changed
defaults; rebuild combined commands after changing their settings.

## Rubrics and scores

```haskell
let website = "https://sapiens4.ai/"
let input = "Assess the quality, usefulness, and credibility of this website: " ++ website
rub <- rubric 10 input
rub

assessment <- judge rub input
assessment
export "assessment.json" assessment
```

`rubric` targets the actual website, product, artifact, or document described by
the request. For a website, criteria concern the site's content, evidence,
accuracy, usefulness, accountability, and functionality—not the completeness of
a review. A report is the target only when you explicitly ask to grade a report.

`judge` investigates the referenced subject using available tools. For a URL,
it opens the site and relevant pages and checks evidence against the rubric.
Both prompts enable live web search. A URL or investigation request is enough;
you do not need to generate a report with `call` first. Existing rubric values
and combined commands capture old instructions: rebuild them after this update.

Blocked access or insufficient evidence produces `null` with low confidence,
rather than an unsupported `false`. Unknown answers receive half credit (`0.5`), weighted by importance and confidence;
**a low total can still reflect insufficient evidence, not demonstrated poor quality**.
Inspect the `answer` column before interpreting the total. Scores measure the
selected criteria, not a probability of AI authorship; AI use alone is not a
failure. Inspecting the subject does not authorize making changes to it.

Rubric JSON has a `criteria` array. Each row contains `criteria`, `question`,
and `importance`. Importance is `low`, `med`, `high`, or `crucial` (`high` is
the canonical spelling of “hight”). Questions are yes/no questions where yes
means the criterion is satisfied.

Judgment preserves every rubric row and its order, adding `answer`
(`true`, `false`, or `null` for maybe), `confidence`, and `score`. Its JSON also
includes `total`. Haskell calculates scores after validating the model output:

```text
importance: low=0.3, med=0.5, high=0.8, crucial=1.0
confidence: low=0.33, med=0.66, high=0.99
answer:     true=1, false=0, null/maybe=0.5

row score = importance × confidence × answer
     total = sum(row scores) / N
```

Recalculate an existing judgment without another model call with
`assessment <- rescore assessment`. For a saved origin, use
`loadOrigin "assessment.origin" >>= rescore`.

N includes uncertain rows. The maximum possible score is **0.99**. No rounding
or scores are delegated to the model. Malformed JSON, a wrong row count, or
changed rubric rows raise an error rather than silently accepting a bad result.

Use `criteria (value rub)`, `judgments (judgment (value assessment))`, and
`totalScore (value assessment)` to read typed data. `text output` gives JSON;
`origin output` includes full history, including for `answer`.

## Working with typed outputs

```haskell
decision <- answer "Is 2 + 2 equal to 4?"
case value decision of
  Just True -> putStrLn "yes"
  Just False -> putStrLn "no"
  Nothing -> putStrLn "uncertain"

assessment <- judge rub input
print (totalScore (value assessment))
mapM_ (print . verdict) (judgments (judgment (value assessment)))

selected <- cherrypicker input "requirements"
mapM_ (print . start) (excerpts (value selected))

receipt <- export "assessment.json" assessment
print (writtenPath (value receipt), writtenBytes (value receipt))
```

`Output` is abstract. The command validates the response before returning its
payload; malformed responses raise `InvalidResult`. `CommanderError` also
covers configuration, execution, concurrent file changes, and trim failures.
Use `try`/`catch` from `Control.Exception` at your application's boundary.

`Completion` is `Done | Partial | Blocked`; `CheckOutcome` is
`Passed | Failed | NotRun`. Action/program payloads are validated **reports**
from the model, not independent proof that an action or test succeeded.
Cherrypicker verifies every excerpt against its coordinates locally. File
receipts describe actual local writes, with UTF-8 byte counts.

`jeff` and `jsonify` return the JSON ADT (`JObject`, `JArray`, `JString`,
`JNumber`, `JBool`, `JNull`). A runtime JSON schema cannot determine a Haskell
type at compile time. Use a decoder for your domain:

```haskell
newtype Project = Project { projectName :: String } deriving Show
let decodeProject (JObject fields) = case lookup "name" fields of
      Just (JString name) -> Right (Project name)
      _ -> Left "Missing name"
    decodeProject _ = Left "Expected object"

raw <- jeff schema input
let project = decodeOutput decodeProject raw
-- project :: Either String (Output Project)
```

`decodeOutput` is local and preserves provenance. It also accepts `load` output
or a saved origin. `jeff` passes the schema to Codex; the wrapper always parses
JSON, while your decoder enforces application invariants. JSON numbers currently
use `Double`; represent exact monetary values or large identifiers as strings.
See `examples/TypedOutputs.hs` for a complete compiled example.

**Migration:** `value` unwraps the payload; `judge`/`rescore` now return a named
`Assessment` instead of a tuple. Rebuild existing `<+>` bindings after reloading.
Saved origin files remain compatible. `loadOrigin`, `decorate`, text joins, and
`history` retain the generic `Result` representation because they do not know a
command's output schema.

## Prompt composition and strings

```haskell
shortCall <- call <+> trim 100 <+> format "markdown"
shortCall (toResult "Explain the tradeoffs of local storage.")

review <- judge criteriaSet <+> trim 200 <+> format "markdown"
review (toResult "Implementation evidence…")
```

Building with `<+>` makes no model call. Applying the function combines the
instructions into **one initial call**. The returned `Output` keeps the structured
payload: `judge criteriaSet <+> trim 200 <+> format "markdown"` returns
`Output Assessment`. Text modifiers preserve a structured payload; otherwise
the rightmost command determines the type. Conflicting schemas fail before a
model call. Commands validate JSON and calculate scores locally. JSON schemas take
precedence over presentation instructions; the notebook renders their tables
locally. Incompatible schemas are rejected. A trim limit may require additional
turns in that same session. Very small limits can be impossible for a full table.

```haskell
"first line" <+> "second line"  -- Result joined with a newline
"hello " ++ "world"            -- ordinary Haskell String concatenation
trim 100 input >>= format "markdown"  -- two separate model calls
```

`<+>` accepts all prompt commands with their fixed arguments supplied first.
Use `resume chat` as the session operand. Creating a session and local operations
(`load`, `export`) remain separate operations.
Use `toResult input` when passing a plain string to a combined function.
String functions work on `text result`; `decorate f result` applies one while
retaining history.

Triple quotes are enabled by default in the notebook:

```haskell
let input = """
  Paste multiple lines here.
  Keep your Markdown tables, lists, and paragraphs.
  """
```

GHC 9.12+ supports this syntax with `:set -XMultilineStrings` in GHCi or
`{-# LANGUAGE MultilineStrings #-}` in a source file. Shared indentation is
removed; ordinary Haskell backslash escapes still apply.

## Trim behavior

`trim` never slices text. An overlong answer triggers a request to shorten it
using `codex exec resume <exact-session-id>`. The retry prompt preserves Markdown,
complete sentences, table rows, and code fences. All versions remain in history.
After three unsuccessful correction turns, `TrimLimitExceeded` retains the
complete last result. A missing ID or ephemeral session raises
`TrimRetryUnavailable`. Edit `[commands.trim].retry_prompt` to adjust the rewrite
instructions. The wrapper validates word count; Markdown preservation and
semantic quality remain model instructions.

## Files

- `Commander4-Playground.ipynb` — your working notebook.
- `Commander4.ipynb` — runnable command examples.
- `Commander4.hs` and `prompts.toml` — DSL implementation and prompts.
- `examples/` — standalone Haskell examples.
- `results/` — your local outputs and origin histories (ignored by Git).
- `support/` — notebook rendering adapter, loaded automatically.
- `Start-Commander4.command` — notebook launcher.

Compiler artifacts and test state live in `.build/` (ignored by Git).
For manual reloads or terminal builds, use the output-directory flags below to
keep this folder clean.

## Notebook and terminal

For terminal use, install GHC and the Codex CLI, authenticate Codex, and run the
commands below from the repository root. GHC 9.12+ is required for triple-quoted
strings in these examples; this project was tested with GHC 9.14.1.

For notebooks, install JupyterLab and a working IHaskell kernel first. Then:

```sh
python3 -m pip install jupyterlab jupyter-client
python3 scripts/install_kernel.py --base-kernel haskell
python3 -m jupyterlab Commander4-Playground.ipynb
```

Use `jupyter kernelspec list` to find your IHaskell kernel's name if it is not
`haskell`. The installer reuses that kernel's executable, package environment,
and GHC configuration; it does not install or compile IHaskell. It adds
Commander4's startup configuration and creates a `commander4-haskell` kernel.
On macOS, `Start-Commander4.command` opens the playground after setup.
`Commander4.ipynb` contains examples for every command. The **Haskell · Commander4**
kernel loads the module, triple quotes, and Markdown display automatically.
Only the final returned value displays; intermediate model answers stay silent.
Rubrics and assessments render as tables. CLI logs are suppressed.

```haskell
-- After editing the module, run these in separate notebook cells:
:set -odir .build/notebook -hidir .build/notebook
:reload

import Commander4Notebook
enableNotebookOutput
:set -XMultilineStrings
```

In a terminal, from this directory:

```sh
ghci Commander4.hs
runghc -i. examples/Example.hs
mkdir -p .build/examples
ghc -i. -outputdir .build/examples examples/Example.hs -o .build/examples/commander-example
```

Codex must be installed and authenticated. Core Commander4 uses only packages
shipped with GHC; notebook display additionally needs the installed IHaskell
kernel. Default model: Terra with low reasoning effort, configured in
`prompts.toml`. The config is read on invocation. Combined commands snapshot
instructions when built; rebuild them after changing templates.

## Local helpers and options

```haskell
info trim                 -- type, prompt, retry prompt, implementation
info rubric
info "session"
info review               -- captured combined instructions

withOptions defaults {model = Just "MODEL"} (call "Hello")
withOptions defaults {extraArgs = ["--sandbox", "read-only"]} (call "Inspect")
using "other-prompts.toml" (call "Hello")
quiet (call "No automatic terminal printing")

origin result
saveOrigin "result.origin" result
saved <- loadOrigin "result.origin"
```

`Options` supports executable, model, reasoning effort, working directory,
sandbox, schema, output visibility, and extra argv entries. Arguments are passed
as an argv list, never through a shell. `withOptions` scopes are thread-local.
Origins can contain the full prompt, output, and previous context; save them
only where you want that content stored. File updates are atomic and reject
concurrent changes. `act` and `make` use the tools and permissions available to
the Codex subprocess; they cannot guarantee access to app-only connectors.

## Tests

From the repository root:

```sh
python3 scripts/test.py
```

The regression tests use a fake Codex executable. They make no model calls and
cover typed outputs, JSON validation, exact excerpts, scoring, session reuse,
trim retries, prompt composition, file receipts, and provenance. The example
programs are also compiled without running their model calls.

Notebooks are committed with outputs cleared. Local results, origins, virtual
environments, checkpoints, and build artifacts are ignored by Git.

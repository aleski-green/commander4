# Commander4

A typed Haskell prompt DSL over `codex exec`. The core stays in one `Commander4.hs` file; templates live in `prompts.toml`.
Commands are immutable data. Building or inspecting them never executes a model, reads a file, or changes configuration.

```haskell
cfg <- loadConfig "prompts.toml"
run cfg answer "Is 2 + 2 equal to 4?"
let brief = call <+> trim 100 <+> format "markdown"
run cfg brief "Explain the design tradeoffs."
```

## Explicit API

```haskell
run      :: Prompt p => Config -> Command a -> p -> IO (Output a)
prompt   :: Prompt p => Config -> Command a -> p -> Either String String
schema   :: Command a -> Either String (Maybe String)
validate :: Command a -> Result -> Either String a
info     :: Config -> Command a -> Output Formatted
```

`prompt`, `schema`, `validate`, and `info` are pure. `run` is the execution boundary for commands, including local file commands.
`loadConfig` loads templates and source documentation once. Reload it explicitly after editing `prompts.toml`.
No global mutable state, command interception, or `unsafePerformIO` is used.

`Output a` holds a validated payload (`value`), its original representation (`text`), and full provenance (`origin`).
Constrained payload constructors are hidden and their accessors are read-only functions.
`mkCount` and `mkWordLimit` construct positive domain values for `Rubric` and `Trim`.
The shorthand `rubric 10` and `trim 100` validate their integer argument before execution; invalid arguments fail without a model call.

## Commands

Use each command as `run cfg command input`.

| Command value | Output payload | Behavior |
|---|---|---|
| `call` | `Reply` | Direct prompt |
| `answer` | `Maybe Bool` | `Just True`, `Just False`, or `Nothing` |
| `trim k` | `Shortened` | Rewrite within K words; retry in the same session |
| `rubric n` | `Rubric` | N distinct criteria for the actual subject |
| `judge rub` | `Assessment` | Inspect subject; validate rows; calculate scores |
| `cherrypicker context` | `Selection` | Exact excerpts with validated row/word coordinates |
| `format "markdown"` | `Formatted` | Change presentation, preserve content |
| `jeff jsonSchema` | `Json` | Pass JSON Schema to Codex; parse response locally |
| `jsonify` | `Json` | Infer JSON structure from text |
| `load path` | `LoadedFile` | Local UTF-8 read; use `""` as unused input |
| `export path` | `FileWrite` | Local write; HTML by default or format from extension |
| `exportAs Plain path` | `FileWrite` | Local write in an explicit format |
| `update path` | `FileWrite` | Generate replacement and overwrite existing file |
| `append path` | `FileWrite` | Generate new content and append |
| `act` | `ActionReport` | General tool use |
| `make` | `ProgramReport` | Create and test a program, Haskell by default |
| `resume chat` | `Reply` | Next message in the same session |
| `yolo command` | Same as command | Explicitly bypass approvals and sandbox |

`info cfg command` returns Markdown documentation locally. It includes the command type, loaded templates, source, and shared implementation.
`session :: IO Session` creates a local handle without a model call. `sessionId chat` reads its current Codex ID.
`saveOrigin path result`, `loadOrigin path`, `history result`, and `decorate f result` preserve provenance.
Saved origin files from the previous API remain compatible.

## Composition and sessions

```haskell
chat <- session
let briefChat = resume chat <+> trim 100
run cfg briefChat "Remember: we are making a reading tracker."
run cfg briefChat "Compare the storage options."
```

`<+>` combines instructions into **one initial model call**. `let` builds a command; `<-` binds an executed result.
Text modifiers preserve a structured payload; otherwise the rightmost command supplies the type.
Conflicting schemas or different session handles fail before a model call.
All component validators run before file writes. Very small trim limits may be incompatible with a full JSON structure.
Local `load` and `export` are separate operations, not prompt instructions.

An overlong response triggers up to three shortening requests using the exact same Codex session.
Text is never sliced. Retries ask for complete sentences and valid Markdown; word count is checked locally, while semantic preservation depends on the model.
`TrimLimitExceeded` retains the complete final response and history. Missing session IDs and ephemeral sessions raise errors.
A session serializes its turns and retains completed turns even if validation or a retry fails.
Explicit configuration applies on each run; the session retains its working directory and conversation history. Kernel restart loses in-memory handles.

```haskell
"first" <+> "second"                         -- Result joined with newline
"hello " ++ "world"                         -- ordinary String
run cfg (trim 100) input >>= run cfg (format "markdown") -- two calls
```

Ordinary strings and prior outputs are accepted directly, including by combined commands.
Use `text result` with ordinary Haskell string functions; use `decorate f result` to retain origins.

## Website → extraction → cherrypicker

```haskell
webChat <- session
page <- run cfg (resume webChat) "Open https://sapiens4.ai/. Find evidence of teamwork or workflow automation. Use web search if needed. Return brief exact quotes with source URLs, at most 25 quoted words per source."
let pick = resume webChat <+> cherrypicker page
evid <- run cfg pick "Evidence of teamwork or workflow automation"
evid
```

Both calls use the same session. A URL-containing request is an instruction until executed.
Cherrypicker selects only from supplied context; it does not fetch pages. Coordinates are 1-based rows and whitespace-separated words, inclusive at both ends.
Web search is available by default; content-only formatting, trimming, and selection need no new sources.

## Rubrics and scores

```haskell
let subject = "Assess the quality and usefulness of https://sapiens4.ai/"
rub <- run cfg (rubric 10) subject
assessment <- run cfg (judge rub <+> trim 300) subject
totalScore (value assessment)
judgments (judgment (value assessment))
```

Rubric criteria concern the subject itself. Judge inspects referenced sources; unknown evidence becomes `Nothing` (JSON `null`, displayed as “maybe”).
Haskell preserves row identity and order and calculates:

```
importance: low=.3, med=.5, high=.8, crucial=1
confidence: low=.33, med=.66, high=.99
answer: true=1, false=0, maybe=.5
row score = importance × confidence × answer
total = sum(row scores) / N
```

N includes uncertain rows. The maximum is .99. Low scores can reflect missing evidence; inspect verdicts before interpreting them.
`rescore previous` returns `Either String (Output Assessment)` locally without calling a model.

`jeff` passes the schema to Codex and parses JSON locally. Use `decodeOutput decoder output` for application-specific validation and an `Output YourType` with preserved history.
JSON parsing uses Aeson and rejects duplicate keys, malformed input, and non-finite numbers. The public JSON AST retains its existing `Double` numbers; use strings for exact money or large IDs.
Action/program payloads validate model reports, not independent proof of tool success. File receipts describe actual writes and UTF-8 byte counts.

## Configuration and failures

```haskell
let debug = configure defaults {model = Just "gpt-6.1-terra"} cfg
run debug call "Hello"
run (quiet cfg) call "Return silently"
run cfg (yolo act) "Do the authorized task"
```

Precedence: global TOML settings, command settings, explicit `configure` overrides. Options are immutable; independent configs cannot interfere.
Extra CLI arguments are argv entries, never shell fragments. CLI progress and system logs stay hidden; failures retain diagnostics.
Use `try`/`catch` with `CommanderError` at application boundaries. File updates check for concurrent changes before atomic replacement.
Origins may contain all prompts and responses; save them only where that content should be stored.

## Setup and notebooks

Requires GHC, Cabal, and an authenticated Codex CLI. GHC 9.12+ enables triple quotes; tested with 9.14.1.
Aeson is the one additional core library, replacing the handwritten JSON parser. Install dependencies into a local, ignored package environment:

```sh
cabal install --lib aeson bytestring containers text time directory filepath process parsec --package-env .
ghci Commander4.hs
runghc -i. examples/Example.hs
python3 scripts/test.py
```

For notebooks, first install JupyterLab and a working IHaskell kernel using the same GHC version:

```sh
python3 -m pip install jupyterlab jupyter-client
python3 scripts/install_kernel.py --base-kernel haskell
python3 -m jupyterlab Commander4-Playground.ipynb
```

The installer reuses IHaskell, exposes the locally installed Aeson package, and loads Commander4, Markdown display, triple quotes, and an explicit quiet `cfg` binding.
Model commands return values for rich display; intermediate bound results remain silent.
After changing templates: `cfg <- enableNotebookOutput`. After changing Haskell: reload and bind `cfg` again.

```haskell
let input = """
  Paste multiple lines here.
  Markdown tables, lists, and paragraphs are allowed.
  """
run cfg call input
```

The core is one file. The existing `support/Commander4Notebook.hs` only adapts display for IHaskell.
`Commander4.ipynb` has every command; `Commander4-Playground.ipynb` is the working notebook.
Examples are in `examples/`; generated files belong in ignored `results/`; compiler/test artifacts go in `.build/`.
Tests use fake Codex processes and compile examples without making model calls.

## Migration from executable command functions

- `answer input` → `run cfg answer input`
- `review <- judge rub <+> trim 200` → `let review = judge rub <+> trim 200`
- `review input` → `run cfg review input`
- `load path` → `run cfg (load path) ""`
- `info command` → `info cfg command` (pure)
- `withOptions opts action` → `run (configure opts cfg) command input`
- `using path action` → `cfg <- loadConfig path`, then `run cfg ...`
- `quiet action` / `refined action` → execute with `quiet cfg`, display the final value
- `setResultPrinter` is removed; presentation belongs to the caller or notebook adapter.

## Measured refactor

Core size: 1,813 → 1388 physical lines (23.4% reduction). The estimated 800–1,000-line target was not reached. Global mutable variables: 4 → 0. `unsafePerformIO` uses: 4 → 0. The core remains one file; validators, process transport, history, and file protections remain in that file.

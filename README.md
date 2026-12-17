# Commander4

A typed Haskell prompt DSL over `codex exec`. The core stays in one `Commander4.hs` file; templates live in `prompts.toml`.
Commands are immutable data. Building or inspecting them never executes a model, reads a file, or changes configuration.

```haskell
cfg <- loadConfig "prompts.toml"
let runcmd command input = run cfg command input
runcmd answer "Is 2 + 2 equal to 4?"
let brief = call <+> trim 100 <+> format "markdown"
runcmd brief "Explain the design tradeoffs."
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

Use each command as `runcmd command input`. The notebook binds `runcmd` automatically. In a script, bind it after loading `cfg`:

```haskell
let runcmd command input = run cfg command input
```

The explicit arguments keep the shortcut polymorphic in ordinary Haskell scripts too. It captures the current configuration; rebind it after changing `cfg`. For another config, define `let runfast command input = run fast command input`.

| Command value | Output payload | Behavior |
|---|---|---|
| `call` | `Reply` | Direct prompt |
| `answer` | `Maybe Bool` | `Just True`, `Just False`, or `Nothing` |
| `trim k` | `Shortened` | Rewrite within K words; retry in the same session |
| `rubric n` | `Rubric` | N distinct criteria for the actual subject |
| `judge rub` | `Assessment` | Inspect subject; validate rows; calculate scores |
| `cherrypicker context` | `Selection` | Exact excerpts with validated row/word coordinates |
| `format "markdown"` | `Formatted` | Change presentation, preserve content |
| `jeff jsonSchema` | `Json` | Pass JSON Schema to Codex; validate response locally |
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
let briefChat = inSession chat (trim 100)
runcmd briefChat "Remember: we are making a reading tracker."
runcmd briefChat "Compare the storage options."
```

`<+>` combines instructions into **one initial model call**. `let` builds a command; `<-` binds an executed result.
`a <+> b` keeps the **left command’s output type** and validates both instructions. Use `inSession chat command` to retain that type in a conversation. Add prompt text with `command <+> instruction "Be direct."`; join inputs with `joinText first second`.
Conflicting schemas or different session handles fail before a model call.
All component validators run before file writes. Very small trim limits may be incompatible with a full JSON structure.
Local `load` and `export` are separate operations, not prompt instructions.

An overlong response triggers up to three shortening requests using the exact same Codex session.
Text is never sliced. Retries ask for complete sentences and valid Markdown; word count is checked locally, while semantic preservation depends on the model.
`TrimLimitExceeded` retains the complete final response and history. Missing session IDs and ephemeral sessions raise errors.
A session serializes its turns and retains completed turns even if validation or a retry fails.
Explicit configuration applies on each run; the session retains its working directory and conversation history. Kernel restart loses in-memory handles.

```haskell
joinText "first" "second"                         -- Result joined with newline
"hello " ++ "world"                         -- ordinary String
runcmd (trim 100) input >>= runcmd (format "markdown") -- two calls
```

Ordinary strings and prior outputs are accepted directly, including by combined commands.
Use `text result` with ordinary Haskell string functions; use `decorate f result` to retain origins.

## Website → extraction → cherrypicker

```haskell
webChat <- session
page <- runcmd (resume webChat) "Open https://sapiens4.ai/. Find evidence of teamwork or workflow automation. Use web search if needed. Return brief exact quotes with source URLs, at most 25 quoted words per source."
let pick = inSession webChat (cherrypicker page)
evid <- runcmd pick "Evidence of teamwork or workflow automation"
evid
```

Both calls use the same session. A URL-containing request is an instruction until executed.
Cherrypicker selects only from supplied context; it does not fetch pages. Coordinates are 1-based rows and whitespace-separated words, inclusive at both ends.
Web search is available by default; content-only formatting, trimming, and selection need no new sources.

## Rubrics and scores

```haskell
let subject = "Assess the quality and usefulness of https://sapiens4.ai/"
rub <- runcmd (rubric 10) subject
assessment <- runcmd (judge rub <+> trim 300) subject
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

`score` and `totalScore` return `Scientific`. Row scores and their sum are exact. The average is computed as an exact `Rational` internally and rounded once to 12 decimal places, using ties-to-even; for example, `0.099 / 7` becomes `0.014142857143`. The maximum absolute rounding error is `0.0000000000005`. Scientific cannot represent infinitely repeating decimals. JSON serialization uses these same values directly.

N includes uncertain rows. The maximum is .99. Low scores can reflect missing evidence; inspect verdicts before interpreting them.
`rescore previous` returns `Either String (Output Assessment)` locally without calling a model.

## JSON Schema validation

`jeff` checks the schema before calling Codex and validates the raw JSON response locally before returning `Output Json`. Malformed or unsupported schemas raise `ConfigurationError`; invalid responses raise `InvalidResult` with an instance path such as `#/users/0/name`. Validation also runs in compositions, after trim retries, and before file writes. No automatic schema-repair calls are made; a session remains available for an explicit correction. `validate (jeff schemaText) (toResult rawJSON)` performs the same checks without IO.

Supported: draft 2020-12 object/boolean schemas, types (including nullable unions), required/additional properties, arrays and tuples, enums/constants, numeric/string/collection bounds, unique items, contains counts, dependencies, conditionals, combinations, and local JSON Pointer references through object keys. Count/length bounds must fit a nonnegative Haskell `Int`. Numbers are checked using Aeson's exact representation before conversion to the public AST.

This is an explicit subset, backed by `jsonschema-0.3.0.1`, not full JSON Schema conformance. Unknown keywords, regex (`pattern`/`patternProperties`), `format`, `content*`, `unevaluated*`, remote/anchor/percent-encoded references, array-index reference paths, `$id`/`$vocabulary`/dynamic references, and other draft declarations are rejected before a model call. Constraints beside `$ref` must be expressed using `allOf` because the library ignores assertion siblings. Local reference evaluation has the library's 256-hop limit. Annotation values such as `default` and `examples` are not assertions.

Use `decodeOutput decoder output` for additional application-specific validation and an `Output YourType` with preserved history.
JSON parsing uses Aeson and rejects duplicate keys, malformed input, and non-JSON values such as NaN/Infinity. `JNumber Scientific` retains exact base-10 values (within Scientific's `Int` exponent range); parsing and encoding no longer round through `Double`. JSON numeric spelling can change during encoding. Keep identifiers as strings when leading zeros or text identity matter.

`Scientific` is re-exported for payload type signatures. Existing `JNumber` numeric literals still work. Code supplying a `Double` must convert explicitly with `Data.Scientific.fromFloatDigits`; this cannot recover precision already lost in a `Double`. Parse original JSON or construct decimals with `scientific coefficient exponent` for exact values. `score` and `totalScore` now return `Scientific`; callers requiring `Double` can convert explicitly with `realToFrac`. Avoid dividing Scientific values by arbitrary counts: use an explicit rational-to-decimal rounding policy for non-terminating results.
Action/program payloads validate model reports, not independent proof of tool success. File receipts describe actual writes and UTF-8 byte counts.

## Configuration and failures

```haskell
let debug = configure defaults {model = Just "gpt-6.1-terra"} cfg
run debug call "Hello"
run (quiet cfg) call "Return silently"
runcmd (yolo act) "Do the authorized task"
```

Precedence: global TOML settings, command settings, explicit `configure` overrides. Options are immutable; independent configs cannot interfere.
Extra CLI arguments are argv entries, never shell fragments. CLI progress and system logs stay hidden; failures retain diagnostics. `typed-process` drains stdin/stdout/stderr concurrently; stdout and stderr are buffered in memory until the process exits.
Use `try`/`catch` with `CommanderError` at application boundaries. File updates check for concurrent changes before atomic replacement.
Origins may contain all prompts and responses; save them only where that content should be stored.

## Setup and notebooks

Requires GHC, Cabal, and an authenticated Codex CLI. GHC 9.12+ enables triple quotes; tested with 9.14.1.
Aeson handles JSON, `jsonschema` validates Jeff responses, `toml-reader` handles TOML, and `typed-process` manages subprocess streams and cleanup. Install dependencies into a fresh local, ignored package environment:

```sh
cabal install --lib aeson scientific jsonschema-0.3.0.1 toml-reader typed-process stm bytestring containers text time directory filepath process --allow-newer=jsonschema:base,jsonschema:aeson --package-env .
ghci Commander4.hs
runghc -i. examples/Example.hs
python3 scripts/test.py
```

For an existing Commander4 environment, expose Scientific and the validator (Scientific is already a transitive dependency):

```sh
cabal install --lib scientific jsonschema-0.3.0.1 --allow-newer=jsonschema:base,jsonschema:aeson --package-env .
```

`--allow-newer` is scoped to the validator's older base/Aeson bounds; this combination is tested with GHC 9.14.1 and Aeson 2.3.3.0. Reinstall the notebook kernel after exposing these dependencies, then start a fresh kernel.

For notebooks, first install JupyterLab and a working IHaskell kernel using the same GHC version:

```sh
python3 -m pip install jupyterlab jupyter-client
python3 scripts/install_kernel.py --base-kernel haskell
python3 -m jupyterlab Commander4.ipynb
```

The installer reuses IHaskell, exposes the locally installed core libraries, and loads Commander4, Markdown display, triple quotes, and an explicit quiet `cfg` binding and the `runcmd` shortcut.
Model commands return values for rich display; intermediate bound results remain silent.
After changing templates: reload `cfg` and rebind `runcmd`. After changing Haskell: reload the module, then run:

```haskell
cfg <- enableNotebookOutput
let runcmd command input = run cfg command input
```

```haskell
let input = """
  Paste multiple lines here.
  Markdown tables, lists, and paragraphs are allowed.
  """
runcmd call input
```

For GHC 9.14, IHaskell’s `ghc-parser` must pass `supportedLanguagesAndExtensions (platformArchOS (targetPlatform flags))` to `getOptions`; an empty list rejects valid LANGUAGE pragmas. The local IHaskell build has this compatibility fix.

The core is one file. The existing `support/Commander4Notebook.hs` only adapts display for IHaskell.
`Commander4.ipynb` is the single notebook: practical examples for every command, followed by two Jeff website research workflows. Run cells in order; the examples share typed results and a research session.
Examples are in `examples/`; generated files belong in ignored `results/`; compiler/test artifacts go in `.build/`.
Validation: 242 regression/type-safety checks passed and both examples compiled. All 36 notebook code examples were checked with mock model responses, including both Jeff workflows. Tests cover schema preflight, nested violations, references, session recovery, trim corrections, and validation before file writes. No real model calls were made.

## Migration from executable command functions

- `answer input` → `runcmd answer input`
- `review <- judge rub <+> trim 200` → `let review = judge rub <+> trim 200`
- `review input` → `runcmd review input`
- `load path` → `runcmd (load path) ""`
- `info command` → `info cfg command` (pure)
- `withOptions opts action` → `run (configure opts cfg) command input`
- `using path action` → `cfg <- loadConfig path`, rebind `runcmd`, then call it
- `quiet action` / `refined action` → execute with `quiet cfg`, display the final value
- `resume chat <+> rubric n` → `inSession chat (rubric n)` to keep `Rubric` as the payload
- `command <+> "extra text"` → `command <+> instruction "extra text"`
- `first <+> second` for text → `joinText first second`
- `setResultPrinter` is removed; presentation belongs to the caller or notebook adapter.

## Measured refactor

Core size after the original refactor: **1,813 → 1,203 physical lines** (33.6% reduction). Local Jeff schema validation adds 95 lines, bringing the core to **1,298 lines**. Switching JSON numbers to Scientific adds one import line, for **1,299 lines**. Scientific scoring adds two lines, bringing the current core to **1,301 lines**. The estimated 800–1,000-line target has **not** been reached. No implementation was moved to another core file.

Removed custom TOML parsing, composition type families, manual process worker management, repeated final decoding, stored derived scores/counts, and repeated table formatting. Constrained constructors remain hidden; unidirectional record patterns supply read-only accessors. Global mutable variables and `unsafePerformIO` uses remain zero.

The remaining size includes domain validation, JSON schemas and duplicate-key rejection, session/retry handling, argument normalization, file concurrency checks, provenance, and offline HTML highlighting. Further removal of these features would change the functionality; a smaller design would need a separate review rather than formatting compression.

Following [spec4’s Haskell style](https://github.com/fatmahalqaisi-code/spec4/blob/main/flow/step_5.implementation.hs.yaml), domain logic and prompt generation are pure, configuration is explicit, and pure/IO code is separated. This is not full spec4 conformance: resource-management IO helpers remain private, some local helpers remain, and the existing Haskell regression suite is retained. No Lean specification or verification-agent workflow is claimed.

Measured with `o200k_base`: **18,400 tokens**, **11,400 above** spec4’s 7,000-token cap. The explicit project decision is to retain one core file and all functionality and report this overage.

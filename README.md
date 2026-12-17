# Commander4

A typed Haskell DSL over `codex exec`. Commands are data; `run` executes them. The core is one file, `Commander4.hs`; model settings and command templates live in `config.toml`.

```haskell
cfg <- loadConfig "config.toml"
let runcmd command input = run cfg command input

runcmd answer "Is 2 + 2 equal to 4?"
let brief = call <+> trim 100 <+> format "markdown"
runcmd brief "Explain the design tradeoffs."
```

[Notebook: every command and two Jeff workflows](Commander4.ipynb) · [Typed Haskell example](examples/TypedOutputs.hs)

## Setup

Requires GHC, Cabal, and an authenticated Codex CLI. Tested with GHC 9.14.1 and Aeson 2.3.3.0. Install into a fresh local package environment:

```sh
cabal install --lib aeson scientific jsonschema-0.3.0.1 toml-reader typed-process stm bytestring containers text time directory filepath process --allow-newer=jsonschema:base,jsonschema:aeson --package-env .
ghci Commander4.hs
```

The scoped `--allow-newer` flags accommodate the validator's older dependency bounds.

For notebooks, install JupyterLab and a working IHaskell kernel built with the same GHC, then:

```sh
python3 -m pip install jupyterlab jupyter-client
python3 scripts/install_kernel.py --base-kernel haskell
python3 -m jupyterlab Commander4.ipynb
```

The notebook loads Commander4, `cfg`, `runcmd`, Markdown rendering, and triple quotes automatically. Run cells in order with **Shift+Enter**. Reinstall the kernel after changing dependencies; restart it after changing the module. Restarting clears variables and session handles.

For GHC 9.14, IHaskell's `ghc-parser` must pass `supportedLanguagesAndExtensions (platformArchOS (targetPlatform flags))` to `getOptions`, rather than `[]`. The local build includes this fix. On this Apple Silicon setup, the tested kernel uses native module loading with `+RTS -N1 -xn -A32m -RTS` (the nonmoving collector). Bytecode loading and the default collector produced intermittent crashes during notebook runs.

Notebook inputs live in `notebook.toml`. Edit its multiline strings, save, then rerun `brief <- notebookPrompt "brief"` (or the setup cell). Each lookup reads the current file; no kernel restart or model call is needed. Add more named strings as needed.

## Commands

Use `runcmd command input`. Each result is `Output a`: `value` gets the typed payload, `text` its representation, and `origin` its history.

| Command | Payload | Purpose |
|---|---|---|
| `call` | `Reply` | Direct prompt |
| `answer` | `Maybe Bool` | Yes, no, or uncertain |
| `trim k` | `Shortened` | Shorten to at most K words |
| `rubric n` | `Rubric` | Generate N criteria for the subject |
| `judge rub` | `Assessment` | Inspect and score the subject |
| `cherrypicker context` | `Selection` | Select exact excerpts and coordinates |
| `format "markdown"` | `Formatted` | Change presentation, preserve content |
| `jeffAs @YourType` | `YourType` | Derive schema, validate JSON, and decode the typed result |
| `jeff jsonSchema` | `Json` | Generate and locally validate structured JSON |
| `jsonify` | `Json` | Infer JSON structure from text |
| `load path` | `LoadedFile` | Read UTF-8 locally; pass `""` as input |
| `export path` | `FileWrite` | Save locally; HTML by default, otherwise use extension |
| `exportAs Plain path` | `FileWrite` | Save in an explicit format |
| `update path` | `FileWrite` | Generate replacement content and overwrite |
| `append path` | `FileWrite` | Generate content and append |
| `act` | `ActionReport` | General tool use |
| `make` | `ProgramReport` | Create and test a program |
| `resume chat` | `Reply` | Continue a session |
| `yolo command` | Same as command | Bypass approvals and sandbox |

`info cfg command` shows types, prompts, and code without a model call. `prompt`, `schema`, and `validate` are pure. Invalid counts and word limits fail before calling Codex.

## Composition and sessions

```haskell
chat <- session
let shortChat = resume chat <+> trim 100
runcmd shortChat "Remember: we are building a reading tracker."
runcmd shortChat "Compare storage options for it."
```

- `<+>` combines instructions into one initial call, keeps the left output type, and validates every component. Add instructions with `instruction "Be direct."`.
- `inSession chat command` keeps a command's type while sharing a conversation. `sessionId chat` reads its Codex ID.
- `joinText a b` joins inputs with a newline and retains origins; `++` is ordinary string concatenation. Commands accept strings or previous outputs.
- `trim` retries up to three times in the same session; it never cuts text. Exhaustion returns `TrimLimitExceeded` with the final response and history.
- Conflicting schemas/sessions fail before a call. Validation precedes file writes. Local `load` and `export` run separately.

For website research, fetch content with `resume chat` first, then use `inSession chat (cherrypicker page)`. Cherrypicker only selects supplied text; it does not fetch URLs. Coordinates are inclusive, 1-based rows and whitespace-separated words.

## Scores and numbers

```
importance: low=.3, med=.5, high=.8, crucial=1
confidence: low=.33, med=.66, high=.99
answer: true=1, false=0, maybe=.5
row score = importance × confidence × answer
total = sum(row scores) / N
```

`score` and `totalScore` return `Scientific`. Row scores are exact; the total uses exact rational arithmetic and rounds once to **12 decimal places, ties-to-even**. N includes uncertain rows; the maximum score is .99. Unknown evidence is `Nothing`/JSON `null`, displayed as “maybe”. `rescore saved` recalculates locally.

`JNumber Scientific` preserves decimal values without `Double` rounding, within its `Int` exponent range. JSON spelling may change on encoding. Keep identifiers as strings to retain leading zeros. For repeating averages, use an explicit rounding policy; `Scientific` cannot represent infinite decimal expansions. Convert to `Double` explicitly with `realToFrac` when needed.

## JSON Schema validation

Derive from records using the existing `jsonschema` dependency:

```haskell
:set -XDeriveGeneric -XDeriveAnyClass -XTypeApplications
import GHC.Generics (Generic)
import qualified Data.Aeson as A

data Action = Action { label :: String, isDemo :: Bool }
  deriving (Show, Generic, A.FromJSON, ToJSONSchema)
data WebsiteBrief = WebsiteBrief { primaryAction :: Maybe Action, actions :: [Action] }
  deriving (Show, Generic, A.FromJSON, ToJSONSchema)

briefSchema <- either fail pure (schemaFor @WebsiteBrief) -- local
brief <- runcmd (jeffAs @WebsiteBrief) input
value brief :: WebsiteBrief
```

No sample is needed. Nested records, `Maybe`, lists, integers, and `Scientific` work; every field is required, with `Nothing` encoded as `null`. Empty lists keep their element schema. `jeffAs` checks both the schema and `FromJSON`, retaining history and composition. Nested references and the library's larger-record product trees are normalized locally. Save `encodeJSON briefSchema` to pass the schema file to `codex exec --output-schema`.

Use default Aeson record encoding. Custom encodings and sum types need matching `ToJSONSchema` instances; recursive generic types are unsupported. The root must resolve to an object. Finite derived schemas are limited to 64 traversal levels. `schemaFor` reports schema errors as `Left`; `jeffAs` rejects them before calling Codex.

`schemaFromExample example` remains available for `ToJSON` samples, but cannot infer optionality, integer restrictions, empty arrays, or unseen alternatives. Manual `jeff schema` returns `Json`; `decodeOutput` can then decode it into your own type.

`jeff` checks schemas before calling Codex and validates responses locally, including after trim retries. Bad schemas raise `ConfigurationError`; bad responses raise `InvalidResult` with a path such as `#/users/0/name`. There are no automatic schema-repair calls.

```haskell
validate (jeff schemaText) (toResult rawJSON) -- local; no model call
```

Supported: a draft 2020-12 subset covering types, nullable unions, objects, arrays/tuples, required/additional properties, enums/constants, bounds, uniqueness, contains counts, dependencies, conditionals, combinations, and local JSON Pointers through object keys. Count/length bounds must fit a nonnegative `Int`; reference evaluation is limited to 256 hops.

Rejected: unknown keywords, regex, `format`, `content*`, `unevaluated*`, `$id`, `$vocabulary`, dynamic/remote/anchor/percent-encoded references, array-index reference paths, and other drafts. Put constraints beside `$ref` in `allOf`. Defaults and examples are annotations, not assertions.

`decodeOutput decoder output` adds application-specific validation and returns `Output YourType` with its history. JSON parsing rejects duplicate keys, malformed input, and NaN/Infinity. Action reports describe model-reported tool results, not independent verification.

## Configuration and saved work

```haskell
let fast = configure defaults {model = Just "gpt-6.1-terra"} cfg
run fast call "Hello"
```

Precedence: TOML defaults → command settings → explicit options. `runcmd` captures its configuration. After editing prompts, reload `cfg` and rebind it; in the notebook:

```haskell
cfg <- enableNotebookOutput
let runcmd command input = run cfg command input
```

`quiet cfg` suppresses printing; the notebook renders returned values. Codex logs stay hidden. Catch `CommanderError` with `try`/`catch`; failed session turns retain history. File updates check for concurrent changes before writing.

Use `saveOrigin path result` / `loadOrigin path` to persist history, `history result` to inspect it, and `decorate f result` to transform text while preserving origins. Saved history can contain prompts and responses.

Examples live in `examples/`, generated files in `results/` (local only; ignored by Git), notebook support in `support/`, and build/test artifacts in `.build/`.

## Tests

```sh
python3 scripts/test.py
```

276 passing assertions, including parameterized cases and compiler rejection checks; both Haskell examples compile. Notebook checks use mock responses. No real model calls are needed for tests.

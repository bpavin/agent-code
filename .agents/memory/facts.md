# Facts

## Project identity and repository
Tags: overview, git, layout

`agent-code` is a Common Lisp coding agent: a REPL library plus a CLOG web UI. It calls LLMs through OpenRouter and lets the model invoke tools against a local project directory.

- Git repo, remote `git@github.com:bpavin/agent-code.git`
- Active working branch: `openrouter`
- Branches present: `main`, `openrouter`, `webui`, `autonomy`, `with-memory`
- No CI, no Makefile, no scripts, no linter config, no CLI executable entry point — everything is driven from the SBCL/quicklisp REPL

## Repository layout
Tags: layout, files

```
agent-code.asd            main system (:agent-code) + test system (:agent-code/tests)
agent-code-ui.asd         CLOG UI system (:agent-code-ui)
README.markdown           stale, still mentions ollama
README.org                empty
.agents/skills/memory.md  the memory skill (source of this memory convention)
.agents/memory/           persistent project memory (this directory)
src/                      all library source, one package per file
src/ui/                   CLOG UI sources
tests/                    rove tests + tests/resources/testfile.txt
```

## Source module map
Tags: layout, packages

Every file = one package (ASDF `:package-inferred-system`), package name mirrors the path, usually with a nickname.

| file | package / nickname | contents |
|---|---|---|
| `src/main.lisp` | `:agent-code/src/main`, nick `:agent-code` | entry points: `main`, `init`, `ask`, `ask-analysis`, `ask-implement`, `initial-analysis`, `create-session`, `fork-session`, `get-session-history`, `clear-session-history`; global `*ctx*` |
| `src/llm.lisp` | `:llm` | `llm` class (host, model, api-key, history, mcps, tools, shared-memory, limitation, subagents-history…), `send-query`, `send-query/internal`, `handle-function-call`, `subagent-tool`, limitator, loop detection, history compaction, `clone-llm`, `create-subagent` |
| `src/api-provider.lisp` | `:api-provider` | abstract `api-provider`, `chat-completion-api-provider` (`/v1/chat/completions`), `responses-api-provider` (`/v1/responses`, the currently active one — see `main.lisp:45`) |
| `src/llm-response.lisp` | `:llm-response` | `llm-response` object plus history helpers: `create-message`, `create-function-output`, `find-history-upto`, `find-history-index`, `generate-request-id` |
| `src/tool.lisp` | `:tool` | `tool` base class + built-ins read-many-files, write, edit-file, delete, bash, patch, line-edit, dir, validation, loop-detection; `call-system-shell` |
| `src/persona.lisp` / `src/personas.lisp` | `:persona` / `:personas` | `persona` class and the personas: base, analyzer, coder, writer, explorer, planner, validator, coordinator |
| `src/summary-persona.lisp` | `:summary-persona` | history-summarizing persona |
| `src/task-tool.lisp` | `:task-tool` | `task_list` tool backed by `llm:shared-memory` |
| `src/skill-tool.lisp` | `:skill-tool` | loads `.agents/skills/*.md` |
| `src/mcp.lisp` | `:mcp` | MCP client, HTTP + OAuth PKCE — incomplete/dormant |
| `src/validation-config.lisp` | `:validation-config` | `*validation-rules*`, `*test-commands*`, `get-test-command-from-path` |
| `src/conditions.lisp` | `:conditions` | condition hierarchy + `print-log` |
| `src/ui/ui-main.lisp` | `:ui-main` | `start-ui`, `stop-ui` |
| `src/ui/ui-components.lisp`, `ui-session.lisp`, `ui-helpers.lisp`, `ui-css.lisp` | UI-support packages | CLOG components, per-connection session state, helpers, stylesheet |

## Condition hierarchy
Tags: conditions, observability

`src/conditions.lisp`: `llm-condition` is the root, with `llm-request`, `llm-response`, `llm-response-raw`, `tool-call`, `tool-response`, `limit-exceeded`. Observability is done by `signal`ing these conditions rather than CLO callbacks; UI and logging handlers attach to them. `print-log` prints a log line.

## Dependencies
Tags: dependencies, asdf, quicklisp

`:class :package-inferred-system` (one package per file, package name mirrors path, nicknames like `:llm`).

Declared in `agent-code.asd`: `defclass-std`, `lparallel`, `cl-json`, `trivial-timeout`, `random-uuid`, `hunchentoot`, `clack`, `clack-handler-hunchentoot`.

Used implicitly / transitively: `alexandria`, `serapeum`, `rutils`, `cl-ppcre`, `dexador`, `log4cl`, `uiop`, `ironclad`, `jose`, `quri`, `bordeaux-threads`.

UI system adds `clog`. Tests use `rove`.

Environment: SBCL with quicklisp at `/home/borna/quicklisp`.

## Build, run and test entry points
Tags: build, test, repl

There are no scripts; all procedures are REPL calls.

- Load: `(ql:quickload :agent-code)` / `(ql:quickload :agent-code-ui)`
- Run: `(agent-code:main "/path/to/project")` then `(agent-code:ask "..." :mode :coordinator)`; modes: `:base`, `:write`, `:plan`, `:implement`, `:coordinator`
- Test: `(asdf:test-system :agent-code)` or `sbcl --noinform --non-interactive --eval "(asdf:test-system :agent-code)"`
- UI: `(ui-main:start-ui :port 8080)`, `(ui-main:stop-ui)`
- Adding a test file requires adding it to the `agent-code/tests` system in `agent-code.asd`

## Request flow
Tags: architecture, flow

1. `init` builds an `llm` object using `responses-api-provider` and reads `<project-path>/agent-code.md` as the project summary.
2. `ask` selects a persona by `:mode` and calls `llm:send-query`.
3. `send-query` → `send-query/internal` → `send-request` → `request-post` (dexador, 180s timeout, retries on HTTP 429 up to 10 times; "context exceeded" is detected from the response body and triggers `compact-history`).
4. `api-provider:handle-response` parses the payload.
5. `act-on-llm-response` executes `function_call` outputs via `tool:tool-execute` and recurses until a plain text message arrives.

## Subagents and parallel thinking
Tags: subagents, lparallel, architecture

Subagents are separate `llm` instances, one per persona. `subagent-tool` supports `deep-thinking-p`, which fans out with `lparallel:pmapcar` over temperatures 0.4 / 0.6 / 1.0 and keeps persistent agent-ids in `subagents-history`.

`ask-implement` runs `iterative-code-validation`: coder ↔ validator, up to 5 iterations.

## Coding conventions
Tags: conventions, style

- Lowercase kebab-case names everywhere.
- One package per file, with a nickname.
- Classes via `defclass-std:defclass/std`; inherited slots are specialized by re-declaring them with `:initform`.
- Tools subclass `tool`, declaring name/description/properties/required via `:initform`, plus a `tool-execute` method. Arguments arrive as alists and are read with `tool:aget`.
- Observability through `signal`ing `conditions:*` conditions, never callbacks.
- Persona prompts are large strings in `src/personas.lisp`. `persona:get-user-prompt` does `(format nil (user persona) tool-list)`, so `:user` strings may contain `~A` placeholders.
- `alexandria:switch` for string dispatch; serapeum for string helpers.
- JSON request bodies are built inline with `format` + `cl-json`.
- Persona prompt chain resolves `before-in-chain` names that must match persona `:name` strings (e.g. `"planner"` → `"explorer"`, `"coder"` → `"planner"`).

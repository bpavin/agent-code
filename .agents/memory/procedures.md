# Procedures

## Load the system
Tags: build, quicklisp

```lisp
(ql:quickload :agent-code)      ; library
(ql:quickload :agent-code-ui)   ; CLOG UI
```

SBCL + quicklisp live at `/home/borna/quicklisp`. There is no Makefile/script wrapper.

## Run the agent against a project
Tags: run, repl

```lisp
(agent-code:main "/path/to/project")          ; builds *ctx* / llm, reads <project>/agent-code.md
(agent-code:ask "do the thing" :mode :coordinator)
```

Available `:mode` personas: `:base`, `:write`, `:plan`, `:implement`, `:coordinator`.

Useful session helpers in `:agent-code`: `create-session`, `fork-session`, `get-session-history`, `clear-session-history`.

## Run the test suite
Tags: test, rove

```lisp
(asdf:test-system :agent-code)
```

Non-interactive one-liner:

```sh
sbcl --noinform --non-interactive --eval "(asdf:test-system :agent-code)"
```

Test files live in `tests/` (`main.lisp`, `tool-test.lisp`, `api-provider-test.lisp`, fixture `resources/testfile.txt`) and are driven with `rove`.

## Add a new test file
Tags: test, asdf

1. Create `tests/<name>.lisp`.
2. Register it in the `agent-code/tests` system inside `agent-code.asd` — an unregistered test file is never loaded, so it silently never runs.

## Start and stop the web UI
Tags: ui, clog

```lisp
(ui-main:start-ui :port 8080)
(ui-main:stop-ui)
```

UI state is stored in CLOG `connection-data-item`, i.e. per connection.

## Add a new tool
Tags: tool, development

1. In `src/tool.lisp` (or a dedicated file like `src/task-tool.lisp`), subclass `tool` with `defclass-std:defclass/std`, giving `:initform` values for name, description, properties and required.
2. Implement a `tool-execute` method. Arguments arrive as an alist — read them with `tool:aget`.
3. Register it in the tool list that `init`/persona setup passes to the `llm`.
4. Signal `conditions:tool-call` / `conditions:tool-response` (or a more specific condition) so the UI and logs see it.

## Add or change a persona
Tags: persona, prompts

1. Add the persona string/class in `src/personas.lisp` (or `src/persona.lisp` for the class).
2. `:user` prompt strings go through `(format nil (user persona) tool-list)`, so any `~A` in them is substituted with the tool list — escape literal tildes.
3. Wire `before-in-chain` to the exact `:name` of the preceding persona, and add the `:mode` keyword to the dispatch in `main.lisp`.

## Regenerate the memory index
Tags: memory, index

After **any** write to a file in `.agents/memory/`, rewrite `.agents/memory/MEMORY.md` so every entry appears as a link, grouped by source file (`facts.md`, `decisions.md`, `procedures.md`, `notes.md`). Never leave the index stale — this is the hard rule of `.agents/skills/memory.md`.

Entry format in the source files:

```
## Title
Tags: tag1, tag2

Body.
```

`Tags:` is optional; one `## ` heading per entry.

## Debug a failed LLM call
Tags: debugging, llm

1. Check `src/main.lisp:44-53` — the active `api-provider` is `responses-api-provider` (`/v1/responses`); MCP servers there are commented out.
2. `request-post` retries HTTP 429 up to 10 times; other failures surface as `conditions:llm-request` / `llm-response` conditions.
3. "Context exceeded" is detected from the response body and triggers `compact-history`, not an error.
4. Check history length: crossing a multiple of 50 in history length fires loop detection (`llm.lisp:212-214`) and spawns `loop-detector-persona`.

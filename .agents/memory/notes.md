# Notes

## Quirks and gotchas
Tags: gotchas, bugs

Things that will bite you if you read the code assuming it is correct:

- Secrets in the repo: hardcoded OpenRouter API key at `src/llm.lisp:49-51`, host at `src/llm.lisp:37`.
- `create-subagent` does not copy `api-provider` / `api-key` / `model` from the parent `llm`; it relies on class defaults (fragile — a subagent may silently use a different model/key).
- `line-edit-tool`: `required` lists `:operations` (typo) while the actual property is `:operation`; only one op is ever applied.
- `edit-file-tool` condition at `src/tool.lisp:140-144` appears inverted: it errors "Old content was not found" when the old content *was* found and lengths are equal.
- `bash-tool` only blocks commands starting with `"rm "` or containing `" rm "` — trivially bypassable (e.g. via absolute paths or other deletion commands). Do not treat it as a sandbox.
- `src/mcp.lisp` OAuth PKCE flow is incomplete (`authenticate-mcp` has an empty `let*` body); MCP is effectively dormant, and both MCP servers are commented out in `src/main.lisp:44-53`.
- Loop detection fires when the history length crosses a multiple of 50 (`src/llm.lisp:212-214`) and spawns `loop-detector-persona`.
- Persona prompt chaining depends on `before-in-chain` strings matching persona `:name` values exactly (e.g. `"planner"` → `"explorer"`, `"coder"` → `"planner"`). Renaming a persona silently breaks the chain.
- `agent-code-ui.asd` `:static-root` points at `agent-code-ui/static/`, which does not exist on disk.
- UI session state lives in CLOG `connection-data-item`, so it is per-connection and does not survive the connection.
- `.fasl` files exist on disk inside `src/` even though `.gitignore` ignores them — don't commit them, and don't be surprised by them.
- `.gitignore` ignores `.agent-code/`, but the memory skill stores memory in `.agents/memory/` (plural), so memory files are tracked unless `.gitignore` is updated.
- The `.asd` files have no `:author` / `:license` metadata; there is no CI, no linter config, and no CLI executable entry point (REPL-only).

## Stale or failing tests
Tags: tests, tech-debt

Expect breakage when you run `(asdf:test-system :agent-code)`:

- `tests/tool-test.lisp` asserts `"Patch applied successfully"`, but the bash/patch tools return the raw command output.
- `tests/api-provider-test.lisp` calls `handle-response` without the required `request-id` argument.

Also note `tests/resources/testfile.txt` is the fixture used by tool tests.

## Documentation drift
Tags: docs

`README.markdown` is stale — it still describes ollama usage while the code targets OpenRouter. `README.org` is empty. Trust the source over the READMEs.

## Quick file/line landmarks
Tags: landmark

- `src/main.lisp:44-53` — where the `api-provider` is chosen; MCP servers commented out here.
- `src/main.lisp:45` — active provider is `responses-api-provider`.
- `src/llm.lisp:37` — LLM host; `:49-51` — hardcoded API key.
- `src/llm.lisp:212-214` — loop-detection trigger (history length multiple of 50).
- `src/tool.lisp:140-144` — suspicious inverted condition in `edit-file-tool`.
- `.agents/skills/memory.md` — the authoritative memory convention (entry format + index regeneration rule).

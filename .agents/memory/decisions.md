# Decisions

## Use the Responses API as the active provider
Tags: api-provider, openrouter

`init` in `src/main.lisp` (around line 45) instantiates `responses-api-provider` (`/v1/responses`) rather than `chat-completion-api-provider` (`/v1/chat/completions`). Both classes exist in `src/api-provider.lisp`; switching is a one-line change in `main.lisp`. Whatever the active provider returns must be handled by that provider's `handle-response`, which expects a `request-id`.

## Observability via conditions, not callbacks
Tags: conditions, design

Tool and LLM activity is reported by `signal`ing the condition hierarchy in `src/conditions.lisp` (`llm-request`, `llm-response`, `llm-response-raw`, `tool-call`, `tool-response`, `limit-exceeded`) instead of threading callback functions through the API. New observability should follow the same pattern: add a condition, signal it, handle it where needed (UI, log).

## Tool arguments are alists
Tags: tool, api-design

`tool-execute` receives slot values as an alist and reads them with `tool:aget`. This keeps tool implementation decoupled from JSON parsing, which happens in `src/llm-response.lisp`.

## Personas as classes with prompt strings
Tags: persona, design

Each persona is a class carrying name, chain position and prompts; prompts are large literal strings in `src/personas.lisp`. Prompt chaining is name-based (`before-in-chain` must equal another persona's `:name`), which keeps chains declarative but means renames break chains silently.

## Subagent parallelism for deep thinking
Tags: subagents, lparallel

`subagent-tool` with `deep-thinking-p` runs several `llm` instances concurrently via `lparallel:pmapcar` at temperatures 0.4, 0.6 and 1.0, then merges. Persistent agent ids are kept in `subagents-history` so results can be referenced later.

## Memory convention chosen: `.agents/memory/`
Tags: memory, convention

Project memory lives in `.agents/memory/{facts,decisions,procedures,notes}.md` with `MEMORY.md` as generated index, per `.agents/skills/memory.md`. Note that `.gitignore` currently ignores `.agent-code/` (singular, different path), so these files are tracked unless `.gitignore` is updated.

## Known open issues that call for decisions
Tags: bugs, tech-debt

Recorded here so a future agent does not re-litigate them from scratch:

- Hardcoded OpenRouter API key string at `src/llm.lisp:49-51` and host at `:37` — secrets in the repo; should be externalized to env/config.
- `create-subagent` does not copy `api-provider` / `api-key` / `model` from the parent `llm`; it relies on class defaults — fragile.
- `edit-file-tool` condition at `src/tool.lisp:140-144` looks inverted (errors "Old content was not found" when it *was* found and lengths are equal).
- `mcp.lisp` OAuth is unfinished (`authenticate-mcp` has an empty `let*` body); MCP is effectively dormant.
- `agent-code-ui.asd` `:static-root` points at `agent-code-ui/static/`, which does not exist.
- Tests are stale: `tests/tool-test.lisp` expects the string `"Patch applied successfully"`, but bash/patch now return command output; `tests/api-provider-test.lisp` calls `handle-response` without the required `request-id` argument.

---
name: memory
description: Where persistent project memory lives, the entry format, and the index-regeneration rule. Load this when you learn a durable fact, make a decision, or want to recall prior knowledge about the project.
---

# Persistent memory

The project keeps a persistent memory at `.agents/memory/`:

- `.agents/memory/facts.md` — stable facts about the project, code and environment
- `.agents/memory/decisions.md` — decisions taken and their rationale
- `.agents/memory/procedures.md` — reusable step-by-step procedures
- `.agents/memory/notes.md` — anything else worth remembering

Entries are markdown, formatted as:

```
## Title
Tags: tag1, tag2

Markdown body.
```

The `Tags:` line is optional; the body is free-form markdown. One `## ` heading per entry.

Memory is read and written with the ordinary file tools (read/read-many-files to read, file write/edit tools to write). There is no dedicated memory API.

**Rule:** after ANY write to a `.agents/memory/*.md` file you MUST regenerate the index `.agents/memory/MEMORY.md`, which lists every entry as a link, grouped by source file. Never leave the index stale.

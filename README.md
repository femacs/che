# `che` — AI-Native General Agent Engine

`che` is a general-purpose, dual-host (GNU Emacs 31/32 + Eliscript) AI Agent engine and native Emacs workbench built on a layered **Component / Base / Assembly** architecture, a **Scoped Plugin Microkernel** (`che-kernel`), **Full-System Self-Awareness & Controlled Self-Operation** (`che-self-model`), append-only tree JSONL sessions, high KV-cache efficiency, unified dual-backend Markdown rendering, structured telemetry & filterable logs, bidirectional ACP, isolated multi-profile memory, and a calendar/formula Bot scheduler.

## Quick Start

```bash
# Static architecture, full-async, and hygiene checks
make check-boundaries

# Byte-compile under Emacs + dual-host test suites
make check-compile test

# Run one-shot CLI (default Eliscript runtime; pass --runtime emacs to run on Emacs)
./bin/che "Inspect README.md and summarize the architecture."

# Launch interactive TUI
./bin/che

# Filter structured telemetry logs offline (Manual Override)
./bin/che logs --level warn --min-ms 200 --since 1h

# Manage calendar/formula schedules offline
./bin/che schedule list
./bin/che schedule preview --expr '(and (workday?) (not (holiday?)))' --count 5
```

## Architecture Overview

- **Components (`lisp/components/`)**: Self-contained domain bricks exposing a single public file `che-<name>.el` (`host`, `kernel`, `self-model`, `types`, `config`, `session`, `telemetry`, `markdown`, `llm`, `policy`, `spill`, `rules`, `skills`, `context`, `tools`, `loop`, `mcp`, `mailbox`, `acp-client`, `memory`, `scheduler`, `bot`).
- **Bases (`lisp/bases/`)**: Thin entry adapters (`cli`, `tui`, `emacs`, `daemon`, `acp-server`, `webhook`).
- **Assemblies (`lisp/assemblies/`)**: Declarative topologies (`embedded`, `emacs-client`, `daemon`, `acp-stdio`).
- **Specifications (`specs/01..07-*.md`)**: Concise authoritative system contracts.

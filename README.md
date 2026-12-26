<div align="center">
  <img src="assets/logo.png" alt="CH.E emblem" width="88">
  <br>
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="assets/wordmark-dark.svg">
    <img src="assets/wordmark-light.svg" alt="CH.E" width="210">
  </picture>

  <p><strong>AI-Native Dual-Host General Agent Engine &amp; Native Emacs Workbench</strong></p>

  <p>
    <a href="https://github.com/femacs/che/actions/workflows/ci.yml"><img src="https://github.com/femacs/che/actions/workflows/ci.yml/badge.svg" alt="CI"></a>
    <a href="https://femacs.github.io/che/"><img src="https://img.shields.io/badge/Docs-femacs.github.io%2Fche-7F5AB6?style=flat-square" alt="Documentation"></a>
    <img src="https://img.shields.io/badge/Hosts-FEmacs%200.0.4%20%7C%20GNU%20Emacs%2031%2F32%20%7C%20Eliscript%200.1.6-5B4DF5?style=flat-square" alt="Dual Hosts">
    <a href="LICENSE"><img src="https://img.shields.io/badge/License-1PL--1.0-4B5563?style=flat-square" alt="License 1PL-1.0"></a>
  </p>

  <p>
    <a href="#quick-start">Quick Start</a> ·
    <a href="#features">Features</a> ·
    <a href="#configuration">Configuration</a> ·
    <a href="#macro-design">Macro Design</a> ·
    <a href="#license">License</a>
  </p>
</div>

---

**CH.E** (`che`) is a general-purpose AI Agent engine and native GNU Emacs workbench built in pure Lisp. One codebase runs inside **FEmacs 0.0.4 / GNU Emacs 31/32** and standalone in **Eliscript 0.1.6**, sharing the same branching sessions, tools, telemetry, isolated profiles, and automation across your editor, terminal, background service, and ACP integrations.

> [!NOTE]
> Online User Guide &amp; Interactive Docs: **[https://femacs.github.io/che/](https://femacs.github.io/che/)**

---

<h2 id="quick-start">Quick Start</h2>

Requires **FEmacs 0.0.4 / GNU Emacs 31/32** (default CLI runtime) and an API key via environment variables (`OPENAI_API_KEY`, `ANTHROPIC_API_KEY`, etc.), `auth-source`, or `~/.authinfo`. Pass `--runtime femacs|emacs|eliscript` (or `CHE_HOST=eliscript`) anytime to switch hosts.

### Terminal (TUI &amp; One-Shot CLI)

```bash
git clone https://github.com/femacs/che.git
cd che

# Launch the full-screen interactive terminal UI (/copy, /files, /steps, /logs, /compact, /branch, /model, /effort)
./bin/che tui

# Run a one-shot task (supports piped stdin, --runtime, --base-url, --api-key, --reasoning-effort, --context-window, --output-format json)
./bin/che run --mode readonly "Inspect the repository structure and summarize it."
git diff | ./bin/che run --mode readonly -p "Summarize this diff."

# Check local runtime, optional CLI tools, and credential readiness (no secrets printed)
./bin/che doctor

# Start, inspect, or stop the headless loopback daemon (0600 Bearer + seq SSE catch-up)
./bin/che daemon start
./bin/che daemon status
./bin/che daemon stop
```

### FEmacs 0.0.4 / GNU Emacs 31/32 Workbench

```elisp
(add-to-list 'load-path "/path/to/che")
(require 'che)

;; M-x che  -> open the interactive workbench (Work Shelf, clickable footer actions, M-x che-log-view)
```

<details>
<summary>More CLI workflows: sessions, filtered logs, offline self-control, ACP &amp; schedules</summary>

```bash
# List and resume append-only branching sessions (interactive TUI or one-shot -p)
./bin/che sessions
./bin/che resume
./bin/che resume <session-id> -p "Continue from the last step."

# Query redacted rotating telemetry logs offline
./bin/che logs --level warn --limit 30

# Inspect resolved config & run offline self-model checks (Manual Override)
./bin/che config show
./bin/che self inspect

# Preview calendar & safe workday/holiday formula schedules
./bin/che schedule preview --expr '(and (workday?) (not (holiday?)))' --count 5

# Start bidirectional ACP stdio bridge for external editors
./bin/che acp

# Run dual-host verification suites
make test
```

</details>

---

<h2 id="features">What You Can Do</h2>

| Area | Highlights |
| --- | --- |
| **Native Emacs Workbench** | Run `M-x che` on FEmacs 0.0.4 / GNU Emacs 31/32: unified conversation transcript and editable bottom input page (`RET`/`C-c C-c` submit & mid-run steer, `S-RET`/`C-j` newline, `M-p`/`M-n` history), smooth live streaming with cursor/scroll lock, lossless raw Markdown copy, syntax highlighting across 15+ languages, `[Copy]`/`[Fold]` code blocks, inline `[Allow]/[Session]/[Deny]` approvals, visible `[error]` diagnostics, collapsible Work Shelf (`[Open]`/`[Diff]`), `che-log-view`, and 6 reverse editor tools (including `emacs_apply_diff_review`). |
| **Terminal TUI &amp; Scriptable CLI** | Full-screen interactive terminal UI (`./bin/che tui`) with automatic resizing, arrow/history/multiline editing, live tool output tails, `[y/a/n]` approval bar, CJK-aligned tables, native clipboard + OSC-52 fallback, and `/copy`, `/files`, `/steps`, `/logs`, `/compact`, `/branch`, `/model`, `/effort`, `/clear`—plus `./bin/che run --reasoning-effort --context-window --output-format json` and `./bin/che resume -p`. |
| **Branching Sessions &amp; Resilient Streaming** | Crash-safe append-only tree JSONL sessions (`sessions`, `resume`, branch/fork/rewind without history rewrites), date-stable frozen system prefixes, model capability/window/cost registry, calibrated `first_kept_id` zero-duplication compaction retaining active files/todos/errors, automatic backoff retry on `429`/`5xx`/premature SSE drops (fast-fail on `400`/`401`), and disk spill summaries for oversized outputs. |
| **Predictable Safety Modes** | Four deterministic approval policies (`readonly`, `default`, `auto-workspace`, `full-auto`), per-tool session approvals, plus generation-stamped human takeover barriers—without extra guard-model latency. |
| **Prompt-Clean Telemetry &amp; Offline Override** | Records steps, duration, TTFT, reasoning duration &amp; depth, tool call counts &amp; kinds, token/cache reuse, and diff stats—strictly isolated from LLM prompts, rotated with key redaction (`che logs`), and paired with offline `che self inspect\|operate` controls. |
| **Profiles, Skills, Tools &amp; MCP** | Project `AGENTS.md` rules, on-demand `SKILL.md` skills, multimodal `read`/`edit`/`apply_patch` with per-path write locks, streaming + background `bash` (`bash_status`/`bash_kill`), pluggable `web_search` / HTML→Markdown `web_fetch`, deferred `mcp_search`/`mcp_activate` above 15 MCP tools, and isolated profiles (`personal`, `work`, `team-*`) backed by local SQLite FTS5 memory. |
| **ACP, Daemon &amp; Formula Automation** | Bidirectional ACP stdio bridge (`./bin/che acp`) with thought/tool streams, permission roundtrips, and instant cancel; headless local JSON-RPC/SSE daemon (`./bin/che daemon`) with persistent monotonic `seq`, `after=<seq>` catch-up, `session.page`, and `409` generation fencing; persistent mailbox &amp; `prefix-fork` subagents; HMAC webhooks, silent Heartbeats, and a 6-mode calendar/holiday/formula scheduler (`./bin/che schedule`). |

---

### Coding workflows

Use `grep` with `literal` or `ignore_case` for source searches. Set `files_only` to get matching paths without printing every matching line. For several independent changes to one file, `edit` accepts an `edits` array of `old_string` and `new_string` pairs. All pairs refer to the same original. If another writer changed an observed file, read it again before retrying.

For literal changes across tracked files, use `replace_preview` to inspect matches and optional filename changes. To preserve a more specific literal, include it with identical `old_string` and `new_string` in the same preview. Review the per-rule counts and paths, then pass the latest `preview_id` to `apply_patch`. The tool reads back the changed paths and reports remaining source literals. If any input has changed, generate a fresh preview. To run a focused migration without offering a shell, try

```sh
che run --mode auto-workspace --tools replace_preview,apply_patch,grep,git_check \
  -p 'Rename GreenWidget to BlueWidget in tracked sources and filenames. Preview, apply and verify.'
```

`--tools` limits the tools advertised and dispatched for **one invocation**. Supply it again on `che resume ID -p PROMPT`. It does not isolate the filesystem or restrict what an allowed tool can do. Resume uses the recorded working directory unless you specify `--cwd`. An unfinished run returns a nonzero exit code.

The run summary shows total input separately from uncached input and the final request's context usage. A missing cache measurement displays as `n/a`. The workbench and `/files` distinguish staged and unstaged `git_check` results. A later file edit or shell invocation invalidates those checks.

For a multi-file change, ask for an `apply_patch` preview with `dry_run: true`. During approval, **Review** shows the proposed arguments without accepting them. After a run, open the file count in the workbench to inspect changes and command outcomes, or use `/files` and `/steps` in the terminal. See the [file tool contract](specs/04-harness-tools-markdown-and-ui.md) for supported patch forms and recovery limits.

<h2 id="configuration">Configuration</h2>

Settings layer in three scopes (project overrides profile, profile overrides global):

1. Global: `~/.che/config.el`
2. Profile: `~/.che/profiles/<profile>/config.el` (`default`, `personal`, `work`, `team-*`)
3. Workspace: `<project>/.che/config.local.el`

```elisp
;; ~/.che/config.el
(setq che-default-provider 'openai
      che-default-model "gpt-5"
      che-default-approve-mode 'auto-workspace)
```

Credentials resolve automatically from explicit `--api-key` / provider config, environment variables, GNU Emacs `auth-source`, or `~/.authinfo`—never stored in project files. Standard `HTTP_PROXY`, `HTTPS_PROXY`, and `NO_PROXY` environment variables are supported for corporate or sandboxed networks. Point `che` at any OpenAI-, Anthropic-, DeepSeek-, or Gemini-compatible gateway or local test simulator via `--base-url <url>`. Inspect resolved values anytime via `./bin/che config show` or `./bin/che doctor`.

---

<h2 id="macro-design">Macro Design</h2>

```mermaid
flowchart LR
    A["Deployment Modes<br/>CLI/TUI · Emacs Client<br/>Daemon · ACP Stdio"] --> B["Interfaces<br/>Emacs UI · Terminal UI<br/>RPC/SSE · ACP · Webhooks"]
    B --> C["Agent Capabilities<br/>Loop · Sessions · Telemetry<br/>Markdown · Memory · Scheduler"]
    C --> D["Dual-Host Runtime<br/>FEmacs 0.0.4 · GNU Emacs 31/32<br/>Eliscript 0.1.6"]
```

- **Dual-Host Pure Lisp Runtime**: One shared codebase runs natively inside **FEmacs 0.0.4 / GNU Emacs 31/32** and standalone in **Eliscript 0.1.6** with identical features across editor and terminal.
- **Layered Composition**: Shared agent capabilities power every user and automation interface cleanly, so new workflows stay consistent everywhere.
- **Modular Scoped Capabilities**: Tools, providers, and integrations register with explicit scopes, automatic cleanup, safe replacement, and local or remote routing.
- **Self-Awareness with Human Manual Override**: Every capability exposes read-only health inspection and audited control actions so AI workflows and offline human operators share the same registry.

---

<h2 id="license">License</h2>

Licensed under the **[One Public License v1.0 (1PL)](LICENSE)**.

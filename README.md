# che

<p align="center">
  <img src="assets/logo.png" alt="che" width="192">
</p>

`che` is a pure Emacs Lisp AI chat client for long-running conversations and
coding work. It keeps the conversation, tool activity, approvals, plans,
context accounting, and recovery state in one Emacs session
instead of hiding the agent loop behind a separate terminal process.

The project is pre-1.0 and under active development. Use it on work you can
review and recover, and report failures with the request diagnostics and session
record when possible.

## Highlights

- one chat surface for ordinary conversation and project-aware coding work
- asynchronous streaming and tool execution that keep the Emacs main loop free
- durable JSONL sessions, branches, checkpoints, staged input, and safe export
- OpenAI-compatible and Anthropic-compatible provider adapters
- typed file, process, VCS, Emacs, MCP, workflow, and sub-agent tools
- manual, guarded, and explicitly dangerous approval modes
- mid-run append, queue, interrupt, pause, hold, resume, and stop controls
- context budgets, protected resident instructions, compaction, and usage display
- Markdown rendering, folded reasoning/tool detail, localization, and an
  append-only transcript that leaves committed text untouched while it streams
- durable Goals, evidence-backed work plans, and enforced read-only Plan Mode
- one recorded turn from `bin/che`, using the same sessions as Emacs

## Requirements

- Emacs 31 or newer, the current stable release and later
- an API key for at least one configured model provider
- optional project tools such as Git, language runtimes, and LSP clients when a
  workflow needs them

The core package uses Emacs built-ins and standard libraries. External programs
are capabilities used by particular tools, not package startup dependencies.

## Install

For a source checkout, compile the Session persistence hot paths before the next
cold start:

```sh
make compile-session-runtime
# If Emacs is not on PATH: make compile-session-runtime EMACS=/path/to/emacs
```

This builds eight standard `.elc` files beside their sources. It does not reload a
running instance, load personal configuration or call a model. Compilation stages
all outputs before installation; a compiler failure preserves existing artifacts.
The normal loader prefers newer source files, so rebuild after editing these
modules. This is an optional build step, not a Session migration or permission to
reload a partially changed record layout. Other modules remain source-loadable.

Load the package from a checkout:

```elisp
(add-to-list 'load-path "/path/to/che")
(require 'che)
```

Then `M-x che` or `M-x che-new-session`.

Keep credentials outside the repository. `auth-source` is preferred:

```text
machine deepseek-api user api-key password YOUR_KEY
machine deepseek-intl-api user api-key password YOUR_KEY
machine kimi-api user api-key password YOUR_KEY
machine openai-api user api-key password YOUR_KEY
machine custom-gateway user api-key password YOUR_KEY
```

Provider configuration can live in `~/.che.el`, `~/.che/config.el`, or a
git-ignored `che-config.local.el` in this checkout. Later files override earlier
files. Start from [che-config.local.el.example](che-config.local.el.example).

## Start

Run:

```text
M-x che-new-session
```

Choose or paste the working directory. A new session starts anonymously and can
receive a short generated title after its first successful request. Rename it at
any time with `M-x che-rename-session`.

Useful Emacs commands:

| Command | Purpose |
| --- | --- |
| `M-x che` | Open or resume the current chat buffer |
| `M-x che-new-session` | Create an anonymous session for a working directory |
| `M-x che-list-sessions` | Open another saved session |
| `M-x che-show-help` | Show the complete in-Emacs command guide |
| `M-x che-settings` | Edit scoped personalization and Agent rules |
| `M-x che-show-current-request-status` | Inspect the active request |
| `M-x che-export-session` | Export a privacy-safe Markdown transcript |

Common input commands:

| Input | Purpose |
| --- | --- |
| `/send <message>` | Send a normal recorded message |
| `/quick <question>` | Ask without tools or transcript persistence |
| `/cmd <command>` | Run a human-entered shell command |
| `/cd [directory]` and `/pwd` | Change or show the session working directory |
| `/model [provider/model]` | Prepare or schedule a model change |
| `/approve [mode]` | Show or change the approval mode |
| `/pause`, `/hold`, `/resume`, `/stop` | Control a multi-step Agent run |
| `/goal` and `/plan` | Work with durable goals and governed plans |
| `/help` | Show command help in the chat buffer |

Any slash-prefixed input must name a registered command. Unknown commands fail
locally instead of being sent to the model. Fullwidth command punctuation and
letters are normalized only where che owns the syntax; prompt and shell data
remain unchanged.

Opening a session fills the frame.

## From the shell

`bin/che` runs one recorded turn and exits. It uses the same sessions as Emacs.
A terminal Emacs, including `emacs -nw`, stays the interactive product. Link
the script onto `PATH` if you want to type `che` from any directory:

```bash
ln -s /path/to/che/bin/che ~/.local/bin/che
che "summarize the files in this directory"
```

Arguments after the options are the prompt. With no prompt, a pipe supplies it.
`--continue` resumes the latest session; `--resume <id-or-name>` resumes one
session. `--output-format json` distinguishes `runStatus` from `taskOutcome`
and includes the composed `status` and failure `reason`. Exit status is 0 when
the Run and any tracked Task complete, 1 when either is incomplete or unknown,
and 2 when the arguments are wrong. Calls
that need approval are denied; the command does not wait for input. The option
list is in the [user guide](docs/books/user-guide.md#one-turn-from-the-shell).

## Configuration

A small configuration is enough to begin:

```elisp
(setq che-default-model 'deepseek)
(setq che-llm-enabled-providers '(deepseek kimi openai custom-gateway))
(setq che-llm-custom-gateway-default-model "glm-5.3-flash"
      che-llm-custom-gateway-models
      '(("glm-5.3-flash" . openai)
        ("glm-5.3" . openai)
        ("deepseek-v4.1-flash" . openai)
        ("deepseek-v4-pro" . openai)
        ("deepseek-v4-flash" . openai)
        ("union-alpha" . anthropic)))
(setq che-ui-use-streaming t)
(setq che-session-auto-save t)
```

The package includes registrations for common providers and lets local
configuration register additional OpenAI-compatible or Anthropic-compatible
endpoints. Model capabilities are declared or discovered; behavior is not guessed
from a model-name substring.

custom-gateway Go is opt-in as `custom-gateway`. che contains no custom-gateway model
catalog: configuration supplies each exact model id and marks it as `openai` for
Chat Completions or `anthropic` for Messages. The example uses the current
official Go ids for GLM 5.3, three non-vision DeepSeek V4 variants and Union
Alpha Free. Failures do not automatically switch protocol, model, provider or
custom-gateway Zen/Go product family.

File and process tools are scoped to the session's frozen execution context.
Approval decides whether an operation may run; it does not silently change the
working directory, environment, command, or target path.

## Documentation

Start with the [documentation index](docs/README.md), then choose the level of
detail you need:

- [User guide](docs/books/user-guide.md): complete interaction, command, storage,
  approval, and coding workflow reference
- [Code workflows](docs/code-mode-usage.md): project-aware coding tasks and editor
  commands
- [Quick reference](docs/code-mode-cheatsheet.md): compact command sheet
- [Architecture](docs/architecture/design.md): current runtime boundaries and data
  flow
- [Project status](docs/PROJECT_STATUS.md): supported, experimental, and deferred
  areas without revision-bound test claims
- [Troubleshooting](docs/troubleshooting-pitfalls.md): recurring failure modes,
  causes, and repairs
- [Context budget](docs/context-budget.md) and
  [resident context](docs/resident-context.md): context allocation and protected
  instruction spans
- [UI performance diagnostics](docs/ui-performance-diagnostics.md): request-level
  responsiveness evidence

The same public guide is available through the
[GitHub Pages documentation site](https://liuchong.github.io/che/).

## Architecture

The repository keeps one root entry point and divides runtime ownership by
domain:

```text
che                     package entry and public wiring
lisp/agent/             Agent loop, profiles, failure control, evaluation
lisp/core/              sessions, events, context, approvals, tasks, persistence
lisp/llm/               provider contracts and wire adapters
lisp/tools/             tool registry, execution, MCP, workflows, sub-agents
lisp/ui/                chat buffer, transcript, work shelf, diagnostics
lisp/cli/               one-turn shell command
bin/che                 executable script for that command
lisp/code/              project context and coding integrations
lisp/wiki/              linked local knowledge base
specs/                  normative product contracts
docs/                   human-facing guides and GitHub Pages
.agents/                Agent-only context, decisions, records, and workflows
tests/                  unit, integration, end-to-end, and spike verification
```

The event-driven Agent kernel is independent of the UI. Providers normalize to
one model-event stream, tool effects pass through one approval and execution
boundary, and the UI projects durable records plus a bounded live tail.

## Development

Read [AGENTS.md](AGENTS.md) before changing the repository. The canonical local
test entry is:

```bash
emacs -Q -batch -l tests/run-tests.el -f ert-run-tests-batch-and-exit
```

Run focused tests before the canonical suite, inspect the complete diff, remove
generated bytecode and temporary output, then create a signed commit. Exact test
counts and live-provider campaigns are revision-specific evidence and therefore
belong in Agent records rather than this README.

## License

Copyright 2026 che contributors.
This project is licensed under the [One Public License (1PL)](LICENSE).

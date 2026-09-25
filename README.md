# chat.el

<p align="center">
  <img src="assets/logo.png" alt="chat.el" width="192">
</p>

`chat.el` is a pure Emacs Lisp AI chat client for long-running conversations
and coding work. It keeps the conversation, tool activity, approvals, plans,
context accounting, and recovery state in one Emacs session instead of hiding
the agent loop behind a separate terminal process.

The project is pre-1.0 and under active development. Use it on work you can
review and recover, and report failures with the request diagnostics and session
record when possible.

Copyright 2026 chat.el contributors.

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

## Requirements

- Emacs 31 or newer, the current stable release and later
- an API key for at least one configured model provider
- optional project tools such as Git, language runtimes, and LSP clients when a
  workflow needs them

The core package uses Emacs built-ins and standard libraries. External programs
are capabilities used by particular tools, not package startup dependencies.

## Install

The recommended install is a **git submodule of your configuration repository**,
pinned at a commit:

```console
cd ~/.config/dotfiles        # whichever repository holds your Emacs config
git submodule add git@github.com:liuchong/chat.el chat.el
```

```elisp
(add-to-list 'load-path (expand-file-name "chat.el" "~/.config/dotfiles"))
(require 'chat)
```

Updating is then a deliberate act -- fetch, check out the commit you want, commit
the new pin in the configuration repository, restart Emacs -- instead of a side
effect of editing files:

```console
cd ~/.config/dotfiles/chat.el && git fetch && git checkout <commit-or-tag>
cd ~/.config/dotfiles && git add chat.el && git commit -m "chat.el: update to <version>"
```

A plain `git clone` plus `load-path` works the same way. What does not work well
is pointing `load-path` at a **working tree you edit**: every half-written change
is in use by the next request, before review or tests or commit. Loading a working
tree is a development convenience; use it for that, and load the pinned copy in
the Emacs you actually work in.

Keep credentials outside the repository. `auth-source` is preferred:

```text
machine deepseek-api user api-key password YOUR_KEY
machine deepseek-intl-api user api-key password YOUR_KEY
machine kimi-api user api-key password YOUR_KEY
machine openai-api user api-key password YOUR_KEY
machine custom-gateway user api-key password YOUR_KEY
```

Provider configuration can live in `~/.chat.el`, `~/.chat/config.el`, or a
git-ignored `chat-config.local.el` in this checkout. Later files override earlier
files. Start from [chat-config.local.el.example](chat-config.local.el.example).

## Start

Run:

```text
M-x chat-new-session
```

Choose or paste the working directory. A new session starts anonymously and can
receive a short generated title after its first successful request. Rename it at
any time with `M-x chat-rename-session`.

Useful Emacs commands:

| Command | Purpose |
| --- | --- |
| `M-x chat` | Open or resume the current chat buffer |
| `M-x chat-new-session` | Create an anonymous session for a working directory |
| `M-x chat-list-sessions` | Open another saved session |
| `M-x chat-show-help` | Show the complete in-Emacs command guide |
| `M-x chat-settings` | Edit scoped personalization and Agent rules |
| `M-x chat-show-current-request-status` | Inspect the active request |
| `M-x chat-export-session` | Export a privacy-safe Markdown transcript |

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
letters are normalized only where chat.el owns the syntax; prompt and shell data
remain unchanged.

## Configuration

A small configuration is enough to begin:

```elisp
(setq chat-default-model 'deepseek)
(setq chat-llm-enabled-providers '(deepseek kimi openai custom-gateway))
(setq chat-llm-custom-gateway-default-model "glm-5.3-flash"
      chat-llm-custom-gateway-models
      '(("glm-5.3-flash" . openai)
        ("glm-5.3" . openai)
        ("deepseek-v4.1-flash" . openai)
        ("deepseek-v4-pro" . openai)
        ("deepseek-v4-flash" . openai)
        ("union-alpha" . anthropic)))
(setq chat-ui-use-streaming t)
(setq chat-session-auto-save t)
```

The package includes registrations for common providers and lets local
configuration register additional OpenAI-compatible or Anthropic-compatible
endpoints. Model capabilities are declared or discovered; behavior is not guessed
from a model-name substring.

custom-gateway Go is opt-in as `custom-gateway`. chat.el contains no custom-gateway model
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
[GitHub Pages documentation site](https://liuchong.github.io/chat.el/).

## Architecture

The repository keeps one root entry point and divides runtime ownership by
domain:

```text
chat.el                 package entry and public wiring
lisp/agent/             Agent loop, profiles, failure control, evaluation
lisp/core/              sessions, events, context, approvals, tasks, persistence
lisp/llm/               provider contracts and wire adapters
lisp/tools/             tool registry, execution, MCP, workflows, sub-agents
lisp/ui/                chat buffer, transcript, work shelf, diagnostics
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

This project is licensed under the [One Public License (1PL)](LICENSE).

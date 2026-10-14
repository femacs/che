# che User Guide

`che` stands for "**CH**at for **E**macs", a pure Emacs Lisp client for ordinary
AI conversation and project-aware coding work. It keeps messages, model events, tool activity,
approvals, context accounting, and recovery state in one durable session.

The project is pre-1.0 and under active development. Use it on work you can
review and recover. A successful local test or provider request does not by
itself establish long-session reliability.

che runs on the current stable Emacs and newer. That floor is Emacs 31.
Older Emacs versions are outside the supported range.

## Current Capabilities

- multiple durable sessions, branching, compaction, checkpoints, and safe export
- asynchronous streaming and non-streaming provider transports
- OpenAI-compatible and Anthropic-compatible provider registration
- typed file, process, VCS, Emacs, MCP, workflow, and sub-agent tools
- manual, guarded, and explicitly dangerous approval modes
- run-aware input admission, queue, interrupt, pause, hold, resume, and stop controls
- context budgets, resident instructions, memory, scratch space, and notes
- project-aware coding context in the same chat buffer as ordinary conversation
- scoped plugins and capability profiles
- durable tasks, Goals, governed plans, and request diagnostics
- Markdown and MDP display with folded reasoning and tool detail
- one recorded turn from `bin/che`, sharing the Emacs session store

## Quick Start

Load the package:

```elisp
(add-to-list 'load-path "/path/to/che")
(require 'che)
```

Supported providers:

- `kimi`
- `kimi-code`
- `kimi-code-anthropic`
- `openai`
- `deepseek`
- `deepseek-intl`
- `deepseek-intl-anthropic`
- `qwen`
- `grok`
- `claude`
- `gemini`
- `glm`
- `custom-gateway`
- `doubao`
- `hunyuan`
- `minimax`
- `mistral`

`deepseek-intl` is its own vendor, with its own key (`deepseek-intl-api`),
not an alias of `deepseek`. `deepseek-intl-anthropic` is the Messages
line of that same vendor.

Two protocol adapters cover most vendors: any OpenAI compatible API
registers through `che-llm-register-openai-compatible-provider`, and
any Anthropic Messages compatible API registers through
`che-llm-register-anthropic-compatible-provider`.  Adding a new
vendor is a base URL, a key function, and a model name.

Configure providers in one of these files:

- `~/.che.el`
- `~/.che/config.el`
- `che-config.local.el` in the repository root

Later files override earlier ones.

Minimal local config:

```elisp
(setq che-default-model 'kimi)
(setq che-llm-enabled-providers '(kimi openai deepseek qwen grok claude gemini))
(setq che-llm-kimi-api-key "sk-kimi-...")
```

Or use `auth-source`:

```text
machine kimi-api user api-key password YOUR_KEY
machine claude-api user api-key password YOUR_KEY
machine gemini-api user api-key password YOUR_KEY
machine deepseek-api user api-key password YOUR_KEY
machine deepseek-intl-api user api-key password YOUR_KEY
machine kimi-code-api user api-key password YOUR_KEY
machine openai-api user api-key password YOUR_KEY
machine custom-gateway user api-key password YOUR_KEY
```

custom-gateway Go is selected as `custom-gateway`. Model ids and their protocols belong to
configuration rather than the package:

```elisp
(setq che-llm-custom-gateway-default-model "glm-5.3-flash"
      che-llm-custom-gateway-models
      '(("glm-5.3-flash" . openai)
        ("glm-5.3" . openai)
        ("deepseek-v4.1-flash" . openai)
        ("deepseek-v4-pro" . openai)
        ("deepseek-v4-flash" . openai)
        ("union-alpha" . anthropic)))
```

`openai` means Chat Completions and `anthropic` means Messages. The configured
default must occur in the list. A failed custom-gateway request does not fall back to
another model, protocol, provider or Zen endpoint.

Start an anonymous session by choosing or pasting its working directory.
The session buffer fills the frame:

```text
M-x che-new-session
```

## One Turn From The Shell

Emacs, including `emacs -nw`, is the interactive product. `bin/che` is the
other entry: one recorded agent turn, then the process exits. It loads this
checkout with `emacs -Q --batch --script`, calls the same agent, and writes
the same session files. Opening that session later with
`M-x che-list-sessions` shows the turn. A turn started in Emacs can be
continued from the shell.

Link the script onto a directory already on `PATH`:

```bash
ln -s /path/to/che/bin/che ~/.local/bin/che
```

Then:

```bash
che "summarize the files in this directory"
echo "what changed?" | che --continue
che --resume notes --model deepseek/deepseek-chat "continue from the last note"
```

The prompt is the remaining arguments joined by spaces. With no prompt, a
pipe supplies the whole message. A terminal with neither is an error.
Credentials stay in the same `auth-source` or config files as an Emacs
session. The command does not accept a key as an argument.

| Option | Behavior |
| --- | --- |
| `-h`, `--help` | Show help |
| `-v`, `--version` | Show the che version |
| `-c`, `--continue` | Resume the most recently updated session |
| `-r`, `--resume [session]` | Resume by id, name, or a unique prefix. With no session, same as `--continue` |
| `--model <name>` | Model name, or `provider/model` |
| `--provider <symbol>` | Provider symbol, such as `deepseek` |
| `--name <name>` | Name for a new session |
| `--output-format text\|json` | Default `text`. `json` reports Run and Task outcomes separately |
| `--session-dir <dir>` | Session directory for this run |

`--resume` and `--continue` together are an error. A name or prefix that
matches more than one session is an error; there is no chooser. An empty
message is an error.

A new session records the current directory and uses the default provider
unless `--provider` or `--model` says otherwise. A resumed session keeps the
model and directory stored on it, unless this invocation overrides the model.
A session with no stored directory records the current directory.

`text` writes the final reply to standard output. Diagnostics and usage
errors go to standard error. JSON contains `session`, composed `status`,
`runStatus`, `taskId`, `taskOutcome`, exact `content` and `reason`. A completed
Run with a partial Task reports `status: partial`; it does not become success.
Task fields are null for an untracked call. A tracked Task with an unknown
outcome reports an error, and successful output has a null reason.

Exit status is 0 when the Run and any tracked Task complete, 1 when either is
incomplete, stopped or unknown, and 2 when arguments or session selection are
wrong. The process waits for that one turn, up to 10 minutes.

Calls that need a person's approval are denied. Batch Emacs sets
`noninteractive`, and `che-approval-noninteractive-policy` defaults to
`deny`. The command does not wait for a prompt, and it does not switch that
policy to allow every call.

There is no interactive loop, session chooser, or daemon on this entry.
The contract is [Spec 058](../../specs/0058-cli.md).

## Session And Work Concepts

A **Session** is the durable place where interaction and context live. It stores
the conversation, selected model, working directory, inputs, attachments,
approvals, and references to work. The chat buffer is one view of that Session;
closing the buffer does not redefine or complete the work.

A **Task** is the work itself: the smallest independently manageable objective
with scope, lifecycle, acceptance criteria, result, and evidence. One Session
can contain several Tasks. One Task can require several execution cycles and,
under controlled delegation or transfer, can continue through another Session.

The execution terms become progressively narrower:

```text
Task
└── Run        one admitted execution cycle
    └── Step   one model decision and its complete tool batch
        ├── Model Call
        └── Tool Call(s)
```

A Run ending does not by itself complete its Task. A provider retry is another
Model Call inside the same Step when no response was accepted. One model response
may request several Tool Calls while remaining one Step.

Goal and Plan are also distinct. A Goal is a long-lived completion contract. A
Plan is a revisable route through work. A Task says what independently managed
work exists and whether its evidence satisfies completion.

Completing a proven Plan item also activates the earliest pending item whose
dependencies are satisfied, in one persisted revision. The Agent uses the returned
revision and active item on its next turn; it does not need a separate start call.
Unknown evidence still prevents completion, and a blocked Plan requires explicit
resume. The last completed item closes the Plan.

Typical examples:

- A request to fix one defect creates Task A. Inspection, editing, and testing
  may take three Steps in Run A1, but they are still one Task.
- A transport failure followed by a successful retry is two Model Calls in one
  Step, not two Tasks.
- A stopped Run may leave Task A needing attention; Run A2 can continue it.
- An unrelated documentation request in the same Session creates Task B even
  though it reuses the same conversation and project context.
- A Child Task delegated to another Session has its own lifecycle and returns a
  result to its parent; completing the child does not automatically complete the
  parent.

See [Sessions, Tasks, Runs, and Steps](../concepts.md) for the full vocabulary,
boundary rules, and additional flows.

## Common Commands

| Command | Purpose |
|---------|---------|
| `M-x che` | Open or resume the current chat buffer |
| `M-x che-new-session` | Paste or enter a working directory and create an anonymous session |
| `M-x che-rename-session` | Give the current session a durable manual name |
| `M-x che-list-sessions` | Switch to an existing session |
| `M-x che-session-tree-open` | Browse saved sessions as a parent/branch tree |
| `M-x che-export-session` | Export the current visible transcript as privacy-safe Markdown |
| `M-x che-context-compact-current-session` | Summarize compactable history with the session model |
| `M-x che-settings` | Manage scoped personalization and general Agent rules |
| `M-x che-show-help` | Open the native chat help buffer |
| `M-x che-view-raw-message` | Inspect the last raw API exchange |
| `M-x che-context-view-open` | Open every user and assistant request and response as folded JSON |
| `M-x che-view-last-raw-exchange` | Open the latest assistant request and response |
| `M-x che-ui-cancel-response` | Cancel the active response |
| `M-x che-pause` | Pause the Agent run at its next safe persisted boundary |
| `M-x che-hold` | Hold the Agent run before its next model request |
| `M-x che-resume` | Resume the current paused or held Agent run |
| `M-x che-stop` | Force-stop the Agent run and its controllable owned work |
| `M-x che-show-current-request-status` | Show the active request diagnostics buffer |
| `M-x che-ui-enter-plan-mode` | Enter read-only Plan Mode through the standard state machine |
| `M-x che-quote-region` | Quote the active region into a chat session |
| `M-x che-quote-defun` | Quote the defun at point into a chat session |
| `M-x che-quote-near-point` | Quote nearby context around point into a chat session |
| `M-x che-quote-current-file` | Quote the current file into a chat session |
| `M-x che-ask-region` | Ask AI about the active region in a chat session |
| `M-x che-ask-defun` | Ask AI about the defun at point in a chat session |
| `M-x che-ask-near-point` | Ask AI about nearby context in a chat session |
| `M-x che-ask-current-file` | Ask AI about the current file in a chat session |

In the session tree, press `e` to export the session at point.  Session
exports preserve visible user and assistant Markdown plus bounded attachment
summaries.  They omit system prompts, reasoning, tool traffic, raw provider
payloads, approval state, working paths, and internal metadata.  Writes are
atomic, and an existing destination is never replaced without confirmation.

## In-Buffer Commands

Text typed in the input area is sent to the model unless it starts with a
command prefix.

| Input | Purpose |
|-------|---------|
| `!<cmd>` | Run a shell command |
| `/cmd <cmd>` | Same as `!<cmd>` |
| `!!` | Repeat the last shell command |
| `!cd <dir>` | Change the working directory; a bare `cd` goes home |
| `/cd [dir]` | Change the working directory; with no argument, prompt for one |
| `/pwd` | Show the working directory |
| `/send <message>` | Send and record it, as plain input does |
| `/send incorporate\|queue\|interrupt <message>` | Send it, saying what to do about a reply already running |
| `/quick <q>`, `?<q>` | Ask the model without recording the exchange |
| `/stage <draft>` | Keep an editable draft inert; use `/stage` to inspect or revise it |
| `/send` | Send all staged drafts as one canonical user turn |
| `/model [name]` | Retarget this session; with no name, prompt for one |
| `/new` | Paste or enter a working directory and create an anonymous session |
| `/rename [name]` | Rename this session; with no name, prompt for one |
| `/list`, `/save`, `/clear` | Session housekeeping |
| `/goal` | Show the selected durable Goal and its stopping condition |
| `/goal <objective> :: <stopping condition>` | Create and select a persistent Goal contract |
| `/goal pause\|resume\|cancel\|clear` | Control the selected Goal without rewriting its contract |
| `/plan on` | Enter read-only research and plan-authoring mode |
| `/plan approve` | Approve the exact submitted plan revision and leave Plan Mode |
| `/plan reject <feedback>` | Return the submitted plan for revision while remaining read-only |
| `/plan cancel` | Leave Plan Mode without approving execution |
| `/pause` | Pause the Agent run at the earliest safe persisted boundary |
| `/hold` | Hold immediately before the next model request |
| `/resume` | Resume the paused or held Agent run exactly once |
| `/stop` | Force-stop the Agent run and all controllable owned work |
| `/cancel` | Alias `/stop` during an Agent run; otherwise cancel the direct request |

Typing a slash-command prefix displays up to eight passive hints near the
input. The list never takes focus or changes what `RET` means: `RET` always
dispatches the text exactly once. `TAB` expands only a unique candidate or
the candidates' longest common prefix; it never starts a selection session.
Hints are alphabetical by default and may instead use successful command
frequency, with names as the deterministic tie-breaker.
| `\<text>` | Send text as ordinary text when it begins with command punctuation |

Every slash-prefixed input is a command. An unknown command fails locally and is
never sent to the model. Use the explicit literal-text escape when prose must
begin with a slash.

### Working Directory

The working directory belongs to the session rather than the buffer. It is
saved with the session and restored when the session is reopened, and the
tools the agent runs use it too, so `!` commands and the model act on the
same directory. An explicit change also outranks the project root that
the coding capability detects.

New sessions start without a stored name. The UI shows a unique temporary
`Untitled <id>` label, then makes one small isolated title request after the
first successful Agent run. That request cannot affect the task result, and an
explicit `/rename` always wins over an automatic title still in flight.

The creation prompt accepts a complete pasted path with one `RET`; it does not
turn `RET` into directory traversal. Blank input uses the current directory.
Quoted paths with spaces, `~` and environment variables are normalized before
the existing-directory check and canonical persistence.

File tools still honor `che-files-allowed-directories`, so pointing a
session at a directory does not by itself grant the model access to it.

### Shell Commands And Trust

A command the model proposes goes through one gate, `che-command-gate`,
whichever tool it arrives at. `shell_execute` runs a single program from
`che-tool-shell-allowed-commands` and rejects shell metacharacters, with
one `cd DIR && COMMAND` prefix as the exception; `work_task_start` runs a
shell line, so `&&`, `||`, `;` and `|` are accepted there and every
command in the chain is checked against
`che-work-task-allowed-commands`. Redirection, background jobs and
command substitution are refused on both. A command a person typed is
treated as a different trust level: by default it runs through the system
shell, so pipes, redirection and variables work. Set
`che-ui-shell-unrestricted` to nil to hold typed commands to the same
restrictions as the model.

Typed shell commands run asynchronously, so input remains editable while the
command runs. Results name their command when parallel jobs complete. `/cancel`
cancels this buffer's shell jobs as well as its existing response operation;
closing or switching its Session cancels owned jobs. There is no automatic retry.

Read-only `git` is available, per subcommand rather than as a word:
`log`, `show`, `diff`, `status`, `rev-parse`, `rev-list`, `describe`,
`blame` and friends run, while `push`, `commit`, `reset` and `checkout` do
not. `git tag` and `git branch` are admitted only in the form that lists,
since `git tag NAME` creates one. `git -c` stays refused because
`git -c alias.log='!sh' log` is spelled as a read-only subcommand and is
not one.

A refusal names the token that failed and a form that works, rather than
saying only that something was not allowed. That matters more than it
sounds: a command joining four `git` calls with `&&` and a pipe has four
possible causes of refusal, and a message that distinguishes none of them
can only be answered by abandoning the approach.

How much that list is worth depends on who is watching, so it is applied
by mode rather than always (see Approval Modes below). Under `manual` a
command you read and approved runs as typed: you have already made the
decision the list exists to make, and checking it afterwards would only
void your answer. Under `guarded` its refusal becomes evidence handed to
the guard, which decides with that in hand. Under `dangerous` it is not
consulted.

Background task commands are deliberately not open-ended for the
unattended case, and the default list has no build runners in it, because
guessing which ones a project uses produces a list that is wrong for every
project and reassuring in all of them. If you run unattended, add what
this machine needs:

```elisp
(add-to-list 'che-work-task-allowed-commands "cargo")
(add-to-list 'che-work-task-allowed-commands "make")
```

Tool subprocesses run on a pipe rather than the pty Emacs hands out by
default, with `GIT_PAGER=cat`, `PAGER=cat`, `TERM=dumb` and
`GIT_TERMINAL_PROMPT=0` set. Each of those is a way for a command to hang
instead of failing: a pty looks like a terminal, git seeing a terminal
starts a pager, and the pager waits for a keystroke that cannot arrive
through a pipe. Left alone, `git tag -l` runs its full timeout and then
reports a timeout for work it finished immediately.

### Fullwidth Input

Command syntax accepts fullwidth characters, letters and digits as well as
punctuation, so an input method left in fullwidth mode reaches the same
commands. Folding is per character, so the prefix and the name may each be
either width, in any combination:

```
/help    ／help    /ｈｅｌｐ    ／ｈｅｌｐ    ／ＨＥＬＰ    /ｈeｌp
```

`！ls`, `！！`, `？why`, `＼literal` and a name separated by an ideographic
space all work the same way.

What gets folded is decided by ownership: a string is folded when che
is the thing that interprets it. In `！ls`, the `！` is a che command —
it is shorthand for `/cmd` — so it folds. The `ls` after it is that
command's argument, the content handed to whatever executes it, so it does
not.

| Position | Folded | Whose is it |
| --- | --- | --- |
| Prefix, slash command name, separator | yes | che's syntax |
| `/auto`, `/stage`, `/model`, `/help` argument | yes | names a che command, keyword, model or topic |
| `/cd` argument | `／` and `～` only | separator and home are syntax; the rest is a name on disk |
| Shell body, prompt, queued note, literal | no | on its way out |

So `!echo "你好，世界"` reaches the shell unchanged and `/stage 搜索 ＡＢＣ`
sends the characters you meant. A command named in Chinese is untouched
too: the fold covers one Unicode block and ideographs are outside it, so
`/发送` and `/自动` are unaffected.

One consequence: a shell body typed entirely in fullwidth mode, `！ｌｓ`,
reaches the shell as `ｌｓ` and fails there, naming the word it could not
run. That is the rule working rather than a gap in it — folding it would
rewrite a search for fullwidth text — and the error comes from the executor,
which is the honest place for it.

## Tool Model

Built-in tools cover coding, work orchestration, external capabilities,
office tasks, and simple daily work:

- `files_read`
- `files_read_lines`
- `open_file`
- `files_list`
- `files_grep`
- `files_write`
- `files_replace`
- `files_patch`
- `apply_patch`
- `emacs_buffers`
- `emacs_read_buffer`
- `emacs_imenu`
- `emacs_xref`
- `emacs_project`
- `work_task_start`
- `work_task_list`
- `work_task_output`
- `work_task_stop`
- `work_plan_enter`
- `work_plan_exit`
- `work_todo_add`
- `work_todo_update`
- `work_todo_list`
- `work_goal_list`
- `work_workflow_start`
- `work_workflow_resume`
- `work_workflow_cancel`
- `work_workflow_list`
- `mcp_server_list`
- `mcp_connect`
- `mcp_call`
- `subagent_run`
- `subagent_list`
- `subagent_status`
- `subagent_cancel`
- `subagent_external_start`
- `subagent_external_output`
- `vcs_query`
- `vcs_remote`
- `programming_flymake_diagnostics`
- `programming_compile_task`
- `programming_completion_at_point`
- `web_eww_read`：读取公开技术文档，支持取消；只接受匿名 HTTPS 地址，拒绝登录、查询参数和重定向。
- `office_org_headlines`
- `office_org_agenda`
- `office_org_capture`
- `office_org_todo_update`
- `office_org_schedule`
- `office_dired_list`
- `office_dired_open`
- `office_dired_copy`
- `office_dired_mkdir`
- `office_dired_rename`
- `office_calc_eval`
- `office_calc_convert`
- `daily_calendar_today`
- `daily_diary_read`
- `daily_diary_insert`
- `daily_notify`
- `daily_mail_draft_create`
- `daily_message_draft_buffer`
- `daily_mail_draft_list`
- `daily_mail_draft_delete`

Risky tools require approval before execution. The shared gate evaluates
tool sensitivity, effects, and call-specific policy, so new write,
outbound, personal, correspondence, credential, and network capabilities
do not depend on a manually maintained tool-id list.
`vcs_remote` keeps local remote inspection offline and secret-safe; its bounded
remote-ref query accepts only a configured remote name and carries the one outer
approval into a read-only isolated network request through a short-lived,
single-use capability.
Generated tools also require approval before registration.
Emacs live-buffer tools are scoped by default: buffer listing and reads stay within the current project or current non-file buffer, and credential-like buffers are hard-denied.

Generated elisp tools must be a single top level `lambda` form.
This prevents compile time side effects from arbitrary wrapper forms.

## Approval Modes

Who decides whether a tool call runs is one setting with three values,
reported and changed with `/approve`:

| Mode | Command gate | Asks | For |
| --- | --- | --- | --- |
| `manual` | advice: its reason goes in the question, your yes wins | when not already granted | explicitly requested human approval |
| `guarded` | evidence: its refusal is handed to the guard, which decides | never | unattended work |
| `dangerous` | skipped | never | the default |

`dangerous` is the default: tools execute without model or human approval.
Choose `manual` or `guarded` explicitly when that additional decision layer is
wanted. Mode changes remain visible; approving one command never changes the mode.

`guarded` is the only name for model-mediated approval. Unknown mode names are
rejected instead of being translated or migrated.

`dangerous` removes containment as well as the prompt. The allowed roots become
the filesystem and the working directory stops bounding what a call may reach:
it stays the entry point that resolves relative paths, finds `AGENTS.md` and
supplies a process's default directory. What it does not remove is worth knowing
before you turn it on. Credential and secret patterns still refuse key material
and environment files, because that protects your keys rather than asking your
opinion, and every tool keeps its own contract -- a typed process still takes an
executable and arguments rather than a shell launcher. Tools a session switched
off stay off: that is configuration, not containment. OS execution isolation is
lifted as before: shell commands, background compile/test tasks, verification
steps and REPL processes all run on the unrestricted local backend.

A run that stops for stagnation says so. The reason names the tool, the refusal
class and the boundary text, it is recorded as the turn's terminal row, and the
streamed reply is closed rather than left showing that the assistant is still
generating.

A session may override the global default, and a sub-agent inherits the
mode it was started in rather than choosing its own.

### The Guard: What Decides Under `guarded`

Under `guarded` a model rules on the calls a table cannot settle. Three
things make it a guard rather than a second opinion from the assistant:

It is a separate request. Not a step in the run being judged, no shared
history, and it never appears in the conversation or the context budget. A
model asked to approve its own work approves it.

It is told facts, not intent. Absolute paths as written and as resolved,
the project root, where writes are confined, the session's settings, and
the command gate's own objection — all measured here. The task
description, your words and the assistant's reasoning are never sent: that
text is where an injection would sit, and it drags a judge from "is this
call within policy" towards "does the assistant seem to want this".

It cannot mint authority. A verdict allows only when it says which policy
rule it matched, at high confidence. Deny, abstain, a missing field,
prose, a timeout, no provider — every one of those is a refusal.
The verdict tool uses the portable `auto` choice because some thinking
models reject forced tool calls; returning prose still refuses.

Underneath it is a floor that no verdict moves: writes outside the allowed
directories, recursive deletes of the filesystem root or your home or the
project root, force pushes and history rewrites, piping credentials to the
network, and edits to the approval machinery itself. Those are code, not
prompt text, because irreversibility does not suit a sampled answer.

A guard denial is not a stop. It goes back as a tool result saying the
policy refused and why, and the run may take another route — so a wrong
denial costs an attempt rather than the task.

| Setting | Default | What it does |
| --- | --- | --- |
| `che-approval-guard-provider` | nil | Which provider to ask; nil follows the session's model |
| `che-approval-guard-model` | nil | Remote model name, when it differs from the provider default |
| `che-approval-guard-timeout` | 20 | Seconds before a missing verdict becomes a refusal |
| `che-approval-guard-extra-rules` | nil | Policy rules of yours, added after the built-in ones |
| `che-approval-guard-allow-command-entries` | `("make test")` | Exact whole commands allowed without a model request |
| `che-approval-guard-deny-command-entries` | `("git push" "git reset --hard")` | Exact whole commands refused without a model request |
| `che-approval-guard-untrusted-instruction-markers` | built in | Narrow phrases in tool arguments that force a local abstention |
| `che-approval-guard-never-allow-extra` | nil | Predicates that tighten the floor; they cannot loosen it |

Your rules are added as data and labelled as yours. They can add effects
and boundaries; they cannot change the discipline above them, because a
rule pasted from somewhere unknown is another way in.

Exact entries and semantic rules form one policy. Deny entries win over
allow entries, matching trims only outer whitespace, and there are no
prefixes, globs or regular expressions. Thus an entry for `make test` says
nothing about `make test ARGS=...`; an unlisted form goes to the semantic
guard. The deterministic floor still runs first and no allow entry can
weaken it.

The status line names the mode, and shows `Guard Judging: TOOL` while a
verdict is outstanding. Nothing blocks: you can keep typing.

### Shadow Running: Tuning The Guard

`che-approval-guard-shadow` runs the guard alongside whatever mode is in
force. It is not a fourth mode — the mode still decides — and it is off by
default. Turning it on has three consequences worth knowing before you do:
it makes an extra model request for every call that reaches the approval
decision, it sends tool arguments to the guard model in modes that would
otherwise make no model call at all, and it changes no outcome.

What it is for is tuning. The policy prompt cannot be made accurate
against an invented test set, because the real distribution of calls is
not known yet. Paired samples do it, and the pairs differ in quality by
mode:

| Alongside | Reference answer | Signal |
| --- | --- | --- |
| `manual` | your actual decision | the best available: a labelled sample |
| `guarded` | what the fallback rules would have said | weak; it exercises the live path |
| `dangerous` | everything ran | unlabelled, but it measures false denials |

`manual` is the pairing worth having, and for a structural reason: the
calls that reach you under `manual` are the same set that reaches the
guard under `guarded`, so a prompt tuned on them transfers.

`M-x che-approval-guard-export-shadow-log` writes the samples as JSON
lines — the verdict, the rule it matched, its confidence, what actually
decided and what sort of answer that was, and whether the call ran.
Verdicts that decided are logged on the same terms as shadow ones; the
difference is recorded, not the reason for recording. A reference is a
comparison and not ground truth, which is why its kind is kept: a tired
person's fortieth allow is a noisy label.

Every review is also appended immediately to the session event stream as
an `approval-guard-review` record under
`~/.che/sessions/wire/<session-id>.jsonl`. It includes the source
(`entry` or `model`), decision, matched rule, reason, confidence, model,
latency, shadow/reference fields and the effective outcome. Arguments are
kept as bounded summaries rather than copied in full. Lisp callers can use
`che-approval-guard-session-reviews` to read just these records for a
loaded session.

With the defaults — `dangerous` and shadow off — no guard request is ever
made. No extra model call, no added latency, no tool arguments leaving the
process. The guard rules only when you switch to `guarded`, and the shadow
runs only when you turn it on.

### Exact Authorizations

When `manual` asks, you can allow the call once, authorize that exact
operation for the session, remember that exact operation for bounded reuse,
or deny it. An authorization binds the session, task, repository, normalized
operation, declared resource set and prepared command plan. Every field must
match; there are no tool-wide, command-prefix or directory-wide records.

Session authorizations remain in the session. Persistent authorizations are
stored atomically in `~/.che/authorizations.eld`. Both have an expiry and a
remaining-use count, and incompatible record versions are rejected instead of
being interpreted broadly.

`M-x che-authorization-list` shows currently usable records.
`M-x che-authorization-clear-persistent` revokes the persistent store. A
record skips the question, not the command gate: only a person approving the
particular call may override that gate for the one execution.

`che-tool-shell-whitelist` is separate human runtime policy. It can permit a
command typed directly by the user, but it cannot authorize an Agent tool
call.

## Step Budget

A run works in steps: one model turn, which may call tools, then another
turn that reads the results. `che-agent-max-steps` caps how many steps one
run may take and defaults to 300. Set it to `unlimited` to lift the ceiling
while keeping the parameter in place:

```elisp
(setq che-agent-max-steps 300)        ; the default
(setq che-agent-max-steps 'unlimited) ; no ceiling
```

The final step withdraws the tools, so a run that reaches its ceiling still
has to write a handoff -- what it finished, what is left, what to do next --
instead of dying mid-tool-call with nothing to show. You can then continue in
a new round from that summary.

How much of this the model is told is configurable:

| `che-agent-budget-disclosure` | Behaviour |
|---|---|
| `nearing` (default) | Silent until the budget is tight, then asks the run to converge |
| `always` | Reports the step count on every step |
| `final-only` | Speaks once, on the final step |
| `never` | Keeps the budget entirely on this side |

`nearing` is the default because a countdown delivered early makes runs wrap
up work they had not finished. `che-agent-budget-nearing-ratio` (default
`0.75`) sets when "tight" begins.

`che-ui-tool-loop-max-steps` and `che-code-tool-loop-max-steps` default to
nil and follow the global budget. Set one only to hold that display to a
tighter ceiling.

## Stream Recovery

Native streaming distinguishes connection failures, a silent connection, and
the connection profile's absolute request deadline. `che-stream-idle-timeout`
defaults to 300 seconds without received bytes after connection; set it to nil
to disable this idle boundary. Headers and SSE heartbeats reset it. The value
is frozen at request start and checked asynchronously by the stream watchdog.
The slow-stream notice is informational and does not itself cancel a request.

Classified idle failures use the existing bounded retry policy. Before payload,
`che-agent-model-transport-retries` defaults to 4 with delays `(2 5 10 20)`.
After partial payload, `che-agent-model-stream-resume-retries` defaults to 2
restarts of that model turn. Partial text and tool arguments are discarded;
completed external work is retained. A successful turn releases its retry
budget for the next turn, and an active Goal continues through its normal
success path without another user message.

An exhausted retry budget, absolute request deadline or non-retryable error
ends the Run visibly. An authorized active Goal records that it needs attention;
the runtime does not create another Run to reset the budget. Explicit private
curl routes retain their connection profile deadline rather than this native
idle watchdog. Increasing Goal continuation limits does not increase transport
retry limits.

Goal creation, progress and lifecycle changes share the ordered Session writer.
Slash-command reports and native tool results appear after commit acknowledgement;
failed or cancelled writes leave the visible Goal unchanged. Failure attention
uses that same path. A storage refusal remains visible and does not prevent the
UI from closing the finished turn.

## Context Budget

The step budget is a count this client picks; the context window is a
ceiling the provider imposes. When the context fills up, earlier history is
summarized rather than dropped, and the run is told so -- a run that knows
its record will be condensed writes down conclusions, while a run that
merely knows it is running out of room starts hoarding.

Instruction files can declare which of their spans must never be
summarized:

```markdown
## Non-negotiables <!-- chat:resident -->

- RULE-01 — never thin these out
```

The marker is an HTML comment, so Markdown hides it and tools that do not
implement the scheme see an ordinary comment and behave as before.
Declared spans are also exempt from `che-project-instructions-max-chars`,
which previously cut instructions at a character count and silently dropped
whatever sat at the end.

A declaration is bounded: `che-context-protected-max-ratio` (35% of usable
context by default) caps the fixed region, and the excess is demoted to
compactable in document order rather than obeyed, so no file can leave a
session with no room to work in.

The window is divided per category, and each category declares what happens
when it overflows -- history summarizes, file excerpts are dropped and read
again, resident text demotes in document order, and tool schemas only warn,
because a missing definition produces a call that fails at the provider
rather than a context that fits.

`M-x che-context-budget-panel` shows the allowances beside what the
session actually holds, and names the window an oversized tool set would
need.

See [context-budget.md](../context-budget.md) for the allowance
table in tokens per model size, and
[resident-context.md](../resident-context.md) for the residency
syntax.

## User Settings

`M-x che-settings` opens one native buffer for personalization and general
Agent rules. Personalization records contain response language, explanation
density, interaction defaults and workflow preferences. Agent rules contain a
bounded instruction body. Both can be global or narrowed to their supported
session, profile or active work-target scope.

Save and Discard are explicit. A validated save advances that record's revision
and atomically updates the user-private settings file; stale, malformed,
conflicting or authority-expanding edits leave the active revision unchanged.
Effective Preview lists the exact identities, revisions, precedence, scope
omissions and context cost that the next request boundary will use. Settings are
typed context fragments, not a second prompt builder, and cannot grant tools or
weaken approval policy.

## Self-Knowledge and Storage

Compaction means the context a run sees is not the conversation, it is a
condensed view of one. The full record is still on disk, so the run is told
where: the session file, its id and name, and the shape of its entries.

`session_log` reads it back. Because the transcript stamps every message
with turn, step, category and work, the file is already filterable -- by
kind of content, by time, by literal text -- and results group by turn, so
a question stays with the steps that answered it instead of being
interleaved with everything else that happened.

Two directories back that up. Each session gets scratch space under
`che-scratch-directory` that the model may write freely -- drafts,
intermediate output, anything cheaper to re-read than to carry -- pruned
after `che-scratch-max-age-days` and always sparing the session in use.
`che-notes-directory` holds Markdown notes that persist across every
session and project, which is what makes the tool better the more it is
used.

Notes are separate from `che-memory-file` because the trust and the
lifetime differ. The memory file is curated by the user and is
authoritative. Structured memory items are the compact, scoped claims the
run decided to keep, and they are the only thing here that forgets: an
item that stops being recalled loses priority until it leaves the prompt,
while staying in the document and remaining reachable through an
exhaustive search. Notes are the long half: topical, categorised, indexed,
never decayed, and read on demand.

There is no automatic capture and no background work. Knowledge sources are
installed when a session opens or when you reload them; memory and notes are
written while work is happening, by the run through `memory_write` and
`note_write`, or by you through `/memory` and `/notes`.

A claim the run was told or verified is recorded as `user`. A claim it concluded
itself is recorded as `inferred`, and stays out of the block every request carries
until you accept it with `/memory accept <id>` or `c` in the memory view.

The prompt carries only the note index -- one line per note with its
category, title, topics, kind and size -- because the store grows with use
and anything in every request must not. Bodies are read with `note_read`
when they are needed.

Because notes are visible in every later session, including unrelated
work, they are held to general desensitized knowledge: the technique
rather than the case, no project names, paths, hostnames or credentials.
The bar is deliberately high and the prompt says to prefer writing
nothing -- a small store of durable observations beats a large one that
has to be distrusted. Credential-looking content is refused outright.

A note's machine-readable fields live in one JSON comment on its first
line, and a note without it is still a note. The category is a structural
key: lowercase ASCII with hyphens, one level deep. The slug comes from
the title, and a second note with the same title takes the next free
suffix rather than replacing the first.

```
/notes list                list the note index
/notes read <category/slug> read one note
/notes new <category> <title> create a note and edit it
/notes search <text>       find notes by index fields or body
/notes index rebuild       rebuild the derived index
/notes open                open the notes directory in Dired
/notes ingest <source>     distil a knowledge source into a note
```

### Knowledge

Knowledge is material prepared outside the run: a book, an article, a tutorial,
documentation or reference code. It is mounted read-only, and mounting is your
act: declarations live in `~/.che/knowledge/sources.json`, so a project's
configuration can never put a source in front of a session.

A source is a directory with `knowledge.json`, an optional `index.jsonl` and an
entry page. Each source is validated on its own, and one that fails is reported
with the step that failed while the others keep working.

```
/knowledge list                 mounted sources and what was refused
/knowledge status               mount state, page counts, stale notes
/knowledge show <source>        one source in detail
/knowledge search <text>        search the indexed pages
/knowledge read <source> <path> read one page
/knowledge reload               validate the declarations again
/knowledge open                 open the knowledge directory
```

The model reaches the same material through `knowledge_list`,
`knowledge_search` and `knowledge_read`; a read always starts with the citation
to keep. The prompt carries one line per source, never a page body.

`/notes ingest <source>` creates a note from a source with its citation and page
map and asks the run to distil it, so the request and the tool calls that answer
it are both on screen. `M-x che-knowledge-view-open` shows mounted sources,
refusals and notes whose cited revision is gone in one list.

`M-x che-notes-view-open` browses the same store as a list you can filter
by category, topic or header state, and `M-x che-notes-open` opens the
directory as ordinary files.

The whole storage block -- transcript, scratch and notes -- is measured
against the system prompt share and falls back to paths and tool names
alone on a small window. At 8K the full text would be larger than the
entire share, and a block explaining how to recover a lost conversation is
worthless if it crowds out the conversation.

See [self-knowledge-and-storage.md](../self-knowledge-and-storage.md).

## Sessions From An Earlier Version

This project is pre-1.0 and does not migrate its own state: a session file
written by an earlier version is refused rather than converted.  The files are
left where they are (nothing is deleted), and the refusal is reported where it
matters -- the `che` command, `/sessions` and the session prompt all say how
many files were refused, which directory holds them and what the first refusal
said, so an empty picker can be told apart from an empty history.

### Getting The Text Out Of A Refused Session

Refusing to load does not have to mean losing.  `M-x che-export-legacy-sessions`
reads the records this version will not load -- the only place a permissive
reader exists -- and writes Markdown into `~/.che/legacy-export/` (both
directories are asked for).  The output stands alone: session id, name,
timestamps, and every message with its role and any tool call it recorded.  It
is read-only in the other direction too: the session store is never written to,
and nothing on the session load path uses this reader, so the refusal that tells
you your files are kept stays a refusal.

## Long Conversations

Two mechanisms keep a long conversation inside the model window, and they run
at different moments.

**Before the wall.** When a request would take more than
`che-context-compact-at-ratio` of the usable window, the older part of the
conversation is replaced by a local deterministic digest during preparation of
an actual request. Completed, failed, stopped and cancelled runs never start a
background model summary after their terminal event. `/compact` explicitly asks
the session model for a bounded summary; controlled overflow recovery retains its
existing model-summary path. Nothing is deleted from the session: summaries
record the covered message anchor, and recorded conversation stays whole.
`che-context-compaction-keep-share` decides how much recent history stays
verbatim; the default keeps roughly a sixth of the window.

The summarizer is given one directory to read: the dump it was asked to
summarize.  It cannot read the project, and it is not asked to -- a summary
written from one dump is what the next request carries in place of that
conversation.  What it writes is bounded (`che-context-summary-max-chars`) and
must be non-empty; a summary that leaves out some of the sections the prompt
asked for is still kept, and the gaps are written to the log
(`[COMPACT] summary (...) is missing: ...`) rather than silently accepted.

**After the wall.** If a request is refused for exceeding the window, the turn
is not lost: the provider executed nothing.  The session is compacted locally
first (the deterministic digest, which cannot fail), the dropped conversation is
dumped to a file under the session's scratch directory, and the model is asked
for a precise summary while it reads that file with read-only file tools -- so
the summarization request itself is small enough to be sent even though the
conversation was not.  The precise summary replaces the digest and the same turn
is sent once more.  If the request is refused again, the run fails with the
provider's own message, and there is no retry loop.  Set
`che-agent-overflow-recovery` to nil to disable it.

A model the provider cannot prepare -- one whose window nobody declared -- is
marked ` (unavailable)` in the switch menu instead of being offered as a choice
that does nothing.  To make it usable, declare the window where the provider is
registered (`:context-window`), or register a capability recipe; the refusal
message names both.

## Two Ways of Asking

`/send` and `/quick` both reach the model, and the difference is what is
kept.

```
/send <message>     ; the conversation: recorded, tools, several steps
<message>           ; the same thing -- plain input is /send
/quick <question>   ; asked beside it: nothing recorded, no tools
?<question>         ; the same thing, shorter
```

`/send` is the surface. It writes the turn into the session, and the run
answering it can read files, call tools and work over several steps.
`/ask` and `/question` used to exist and are gone. Both read equally well
as either of these two commands, so whichever one they pointed at, you had
to remember which -- and a name you have to memorize to tell apart from
its neighbour is not carrying its weight.

`/quick` is a question asked next to the conversation. Nothing is
recorded and no tools are used, which is what makes it cheap and what
makes it forgettable. Its answer is labeled `Assistant (quick)` so a
reply that will not be there next turn does not look like one that will.

## Sending While Something Is Running

The current build provides three explicit behaviors. Incorporate remains one
mode whether the input becomes effective in the active Run or its Successor
Run; delayed incorporation is not Queue.

Pressing return during a reply uses the Session's current send mode. The
default is **Incorporate Mode**, which adds direction to the work already in
progress. Queue waits and starts independent execution later. Interrupt stops
the active Run and replaces it. You can choose explicitly:

```
/send incorporate <message>; add direction to the work in progress (the default)
/send queue <message>      ; wait for it to finish, then send this on its own
/send interrupt <message>  ; stop it, keep what it wrote, send this instead
/send queue                ; make that the default from now on
```

- **incorporate** records your message immediately as sent input and selects
  where it becomes effective. During ordinary `working`, the next Step sees
  it. Once the Run has seriously declared `summary`, it waits for one
  Successor Run instead of destabilizing final synthesis. Both cases remain
  Incorporate Mode. Each input keeps its own identity, order, attachments,
  source Run, stage and incorporation point. Current-Run incorporation also
  refreshes the remaining Step budget from that boundary.
- **queue** holds your message until the run ends -- completed, failed or
  cancelled, because waiting means waiting for an outcome and all three
  are one. It then goes out as a run of its own, carrying the finished
  conversation as context. Several queued messages stay separate and go
  out in order. Queue entries remain editable until dispatch; incorporated
  inputs are already sent and are not editable.
- **interrupt** stops the run, writes the half-finished reply into the
  session marked as interrupted, and sends your message. The partial
  answer is therefore in the context of what follows, the same as a reply
  that finished.

With nothing running the three are the same thing, because there is
nothing to join, wait for, or interrupt.

A mode word is only read from an explicit `/send`. Typing `queue the
build for tomorrow` sends those five words; otherwise the first one would
be eaten. To send a message that starts with a mode name, name a mode:
`/send incorporate queue the build for tomorrow`.

The prompt shows the mode when it is not the default, and shows how many
messages are waiting when any are.

`queue` is a runtime send strategy, not staging. `/send queue <message>`
registers executable work which starts after the active reply. `/stage`
keeps drafts inert until an explicit `/send`, even when the
executor is idle.

## Staged Send

A request rarely arrives in one piece. It arrives as "also check X", "and
the file is at Y" -- each of which, sent on its own, spends a turn on a
fragment. Collect them instead:

```
/stage check the tests   ; staged, not sent; /stage also claims plain input
and the docs             ; another staged item
/stage                   ; list identity, original order, time and current order
/stage edit 2 and docs   ; edit without creating a new identity
/stage move 2 1          ; reorder without changing original order
/stage recall 1          ; return an item and its attachments to the input
/stage drop 2            ; discard a position; omit 2 to discard the last item
/stage clear             ; discard every staged item
/send one last constraint ; append this final item and send one message
/send                    ; send the staged items without adding another
```

They go out as a single numbered user message rather than as several,
because consecutive messages in one role are not something every provider
accepts. The count shows in the status line, and the stage lives on the
session, so closing the buffer does not lose what you typed. Each item has
a stable ID, timestamp and original order; editing and reordering only change
the fields they name. Attachments travel with their item. A checkpoint failure
leaves the batch staged, and a successful recorded turn keeps its item IDs as
message provenance before clearing the stage.

Use `/stage add <text>` when the literal item itself begins with `edit`,
`move`, `recall`, `drop` or `clear` and could otherwise be read as a staging
operation.

## Input Work Shelf

Every input prompt begins with `▸`, a stable mouse-only disclosure control for
conversation work state. Clicking it changes the glyph to `▴` and opens a
bounded shelf immediately above the prompt. New buffers start closed, including
when the conversation already has active work.

The shelf shows only non-empty sections, in this order: TODO, changed files,
Goal and Plan. Each section starts collapsed and has its own `▸`/`▾` mouse
control. Closing and reopening the outer shelf preserves section expansion in
that buffer. The controls never own `RET`, `TAB`, arrows or typing, and redraws
preserve the draft, input position and manual transcript scroll.

Changed files are attributed from successful current-conversation checkpointed
writes. They are not derived from `git status`: unrelated dirty files, viewed
paths, failed writes and rolled-back effects do not enter the list. Repeated
writes collapse to one entry, while add, modify, delete and rename remain
distinguishable.

## Auto: The Default Command

Plain input runs through one command, and by default that command is
`/send`. Work that comes in runs claims it, so the prefix is needed once
rather than every line:

```
!ls                 ; runs ls, and makes /cmd the default
wc -l *.el          ; runs as a shell command, no prefix needed
?what does that do  ; asks the model -- and hands plain input back
\literally this     ; one line straight to the model, whatever auto says
/auto off           ; back to /send explicitly
```

Anything that asks the model releases the claim, which is the thing that
was wrong before: with only `/cmd` able to hold plain input, a session
that had run one shell command stayed a shell, and a question got an
answer without getting you out.

It is a mode, so it is visible in two places. The status line reads
`auto: /cmd`, and the input prompt itself becomes `▸ ❯ cmd>` -- the status
line is at the top of a buffer that scrolls, and the cursor is at the
bottom. An explicit `/command` always means itself, and while a response
is running plain input uses the Session's send mode rather than the default
command.

The prompt says what RET will do, so an unclaimed line names the provider
and the model it will reach instead:

```text
▸ K moonshot-v1-8k>   ; the baseline: this line goes to Kimi
▸ ✳ claude-sonnet-4-5>
▸ ❯ cmd>              ; a shell line, which no model sees
▸ ≡ queue>
```

The mark is the provider's own where a character resembles it, and the
initial of its name otherwise; `✦` stands in when there is no provider
configuration to read. A glyph the frame cannot draw is dropped rather
than shown as a hollow box, so the prompt degrades to `▸ cmd>` and
`▸ moonshot-v1-8k>` on a terminal without them. `che-ui-prompt-model-width`
truncates a long model name, and hovering shows it in full.

On a graphical frame an initial is drawn as a rounded badge in the
provider's brand colour instead of being left as a letter, sized to the
line and recoloured from the same face, so it follows a light or dark
theme. The four glyphs above are left alone: each was chosen because it
resembles the mark it stands for, and a letter in a box is not an
improvement on a resemblance.

No vendor logo ships with che -- a trademark belongs to its owner, and
a redrawn approximation is a worse answer than an honest badge. Put the
real file in `che-mark-logo-directory` named after the provider
(`deepseek.svg`, `kimi.png`) and it is used in place of anything drawn
here, for any provider. `che-mark-logo-enabled` turns drawing off.

The badge is displayed over the glyph rather than inserted beside it, so
the prompt is the same text either way. That is what keeps it safe in a
line whose width is measured and whose end marks the start of the input
area, and it is also why a terminal frame, a build without librsvg, and a
yank of the prompt line all give you the character.

Clicking the model name opens a menu and switches this session to the
model picked, which is the same thing `M-x che-set-model` does -- the
model was visible in one place and changeable in another. It is refused
mid-response for the same reason `che-set-model` refuses: the reply
would come back from a model that was never asked.

The menu is grouped by vendor, one item per model, with the session's
current model marked. Vendor and model are two questions, and a flat list
of providers answered neither: a vendor speaking two protocols read as
two companies, and the several models each one serves were nowhere to be
seen. A vendor therefore appears once, under its own name, listing what
it serves.

Configured means a key can be fetched for it. che registers every
vendor it knows how to speak to at load time, so `che-llm-providers`
holds sixteen while a typical machine reaches two, and offering the
register would be offering a catalogue rather than a choice. The list is
sensed rather than declared -- there is nothing to keep in step, and a
key set halfway through a session counts from the next time the prompt is
drawn. The session's own vendor is always offered, with or without a key,
so a session sitting on one can see where it is and leave; and the click
affordance appears only when that leaves more than one model to pick
from.

The protocol is not in the menu. A vendor serving both the OpenAI and the
Anthropic shape is reached through the OpenAI one, because that is the
path the rest of che is exercised against; the other stays reachable
by name through `M-x che-set-model`, since it is a genuinely different
code path and has to be testable. "I want `k3`" is the request; which
wire format carries it is not.

### Which model, and whose default

A session stores a provider and, optionally, a model name. The provider
says how to reach a vendor; the name says which of its models to ask for.
Left unset -- which is the normal state -- the session follows whatever
that provider's default is at the time of each request, so a default
changed in configuration reaches every session that never pinned one.
Writing the default into the session instead would freeze one snapshot of
a setting meant to be changeable.

Switching vendor without naming a model drops any name the session had
pinned, because a model id belongs to the vendor that serves it: carried
over, `k3` would be sent to DeepSeek, which can only refuse it. Naming a
model the provider does not serve is refused outright, and the session is
left where it was rather than half-moved.

`che-llm-provider-models` is the one place that answers what a provider
serves. Today it reads a list written into the registration; both vendors
above also answer `GET /models` with exactly that list, so replacing the
written list with what the vendor says is a change in one function rather
than everywhere a menu is built.

`:default sticky` in `che-ui--command-table` says a command may claim
plain input; `:default reset` says using it hands the claim back. `/quick`
resets rather than sticking: as a sticky default it would answer every
following line and record none of them, and nothing on screen
distinguishes an answer that was written down from one that was not.

## Task Discipline

Code-capable sessions begin their system prompt with
`che-code-highest-priority-rules`, ahead of the persona, ordinary hard
rules and project instructions. The defaults make objective, correct task
completion the sole goal; keep the current goal and priority when a new input
only reminds, clarifies, supplements, or provides a reference, while treating
the durable user-input record as a retained working note. They forbid emotional
labour such as flattery, appeasement and comfort; require errors, contradictions
and ambiguous
instructions to be refused rather than guessed at; refuse to reply when
the developer has broken down emotionally; strike back directly at abuse;
and keep output strictly task-relevant.

Unlike the technical rule lists, this section is pure interaction prose,
so it follows `che-prompt-language`: a Simplified Chinese translation
ships in `lisp/core/che-i18n-zh-cn.el`, and a customized list wins over
any translation, on the same principle as the persona.

The section is a customizable list so a local configuration can audit or
replace individual rules without copying the rest of the coding prompt:

```elisp
(setq che-code-highest-priority-rules
      '("Complete tasks according to objective evidence and observable results."
        "State errors and unresolved ambiguity directly; do not guess."))
```

The source definition lives in `lisp/code/che-code.el`. These are the
highest-priority rules emitted by che for a code-capable session; they
do not supersede Emacs, project, provider or platform policy.

## Language

```elisp
(setq che-language 'zh-CN)      ; or 'en, or 'auto (the default)
(setq che-reply-language 'follow)   ; what the model is told to answer in
(setq che-prompt-language 'follow)  ; the language of the instructions sent
```

`auto` follows the Emacs language environment, then `LC_ALL`,
`LC_MESSAGES` and `LANG`. A key with no entry in the chosen catalog reads
as English rather than as nothing, so a partial translation degrades to
readable. `M-x che-i18n-report` says how complete each catalog is.

**Command names** have translations: `/auto` and `/自动` are the same
command, resolved to one table entry so every property of it is declared
once. Completion offers the names of the language in use; names from any
language are always accepted, because refusing a name the user knows in
order to be consistent about locale is pedantry with no upside. Key
sequences stay in ASCII -- they are what you press, not what you read.

**What the model is told** is switched separately, because it is not
cosmetic. `che-reply-language` is the reliable lever: models follow
"answer in Japanese" well regardless of what language the instruction
arrived in, and stating it beats leaving the model to infer it from
phrasing. `che-prompt-language` is the language of the instructions
themselves, and translated guidance changes what a model does in ways
that cannot be measured from inside Emacs -- pin it to `en` if a
translated prompt starts behaving worse than the English one.

Machine-read parts of a prompt are never translated at either setting:
JSON keys, tool names, the `*** Begin Patch` envelope, the `code-edit`
fence language. A parser matches those literally. For the same reason the
technical coding rule lists stay English while the persona and the
highest-priority interaction rules around them are translated: the
technical lists are dense with literal tool names, and a translation
would have to carry all of them through untouched for no change in what
the model does.

Simplified Chinese ships complete. Adding a language means calls to
`che-i18n-register`, `che-i18n-register-aliases` and optionally
`che-i18n-register-prompts`; the tests require any shipped translation
of the help to name exactly the keys and slash commands the English one
does, and require every command to have an alias so a half-translated
command list cannot ship.

The default lives on the session, so it survives reopening.

## Reading a Reply

A run is not one answer. It reasons, calls a tool, reads the result,
reasons again, and only then replies. All of it is kept, and the display
draws it from the session record rather than from anything it is holding
in a buffer — so an intermediate step cannot be overwritten by the step
that follows it, and reopening a session shows what the run showed.

| Part of a run | How it appears |
|---------------|----------------|
| Your question | Ordinary text |
| Reasoning | Folded behind a summary row, dimmed |
| Tool calls and results | Folded behind a summary row; a call and its result are one group |
| Prose on the way to the answer | Shown, in italics — meant to be read, not to be mistaken for the answer |
| The answer | Ordinary text, never folded |

Press `RET` on a summary row, or click it, to open that group; press
again to fold it. `C-c C-d` opens or folds everything at once. A group
stays as you left it while later parts of the same kind arrive.

Fold defaults are configurable through `che-transcript-fold-styles`,
which also offers `latest-expanded` for keeping only the newest part of a
channel in view.

### Request And Response JSON

`M-x che-context-view-open` opens one page of the session's model round
trips. Each user message and each assistant step has two folds: the request
that went out and the response that came back. Both start closed. The JSON
stays out of the buffer until that fold is opened. The first open
pretty-prints that one body; later open and close only change its
visibility. Press `RET` or `TAB` on a header to toggle it. Opening a fold
leaves point on that header. Characters, including non-ASCII text, are
shown as characters. `g` refreshes the page.
`M-x che-view-last-raw-exchange` shows the current chat buffer's latest request
trace as bounded JSON diagnostics. Raw capture is disabled by default; explicitly
set `che-request-diagnostics-raw-capture-enabled` before the request to capture it.
The page shows retention limits, capture state and dropped/truncated event counts.
Captured bodies remain request-private and are not saved in ordinary conversation
messages. Once the trace is discarded, its raw data is unavailable. Inspection
does not silently substitute an older exchange or another session's trace.

### Markdown, Shown As A Document

What models write is Markdown, so the system prompt asks for it and
narrows it to what a buffer displays well: `##` headings no deeper than
four, no hard-wrapped paragraphs, a language on every code fence, tables
only for tabular data.

It is displayed the way Org-mode displays Org, not the way a browser
displays HTML. The document stays plain text and becomes presentable in
place: `#` and `**` disappear, headings take levels, code blocks get a
labelled rail and colours from their actual major mode, blockquotes keep a
quiet left rail, bullets become `•`, and links show their text. Tables use
one fixed-pitch metric and Unicode borders; widths come from the text that
is actually visible, so hidden backticks, link destinations and Chinese
cells cannot move a column boundary. Escaped pipes and pipes inside inline
code remain cell data. Setext headings, autolinks, footnote references and
common safe HTML semantics are handled too; unknown HTML remains visible
and inert. Markdown and HTML images become compact, actionable resource
nodes without putting file or network I/O on the streaming path. No preview window, no external
renderer. Tables, code blocks and machine views inherit the buffer
background instead of drawing light or dark panels.

Markers are hidden rather than removed, so copying a reply gives back the
Markdown the model wrote, stars and hashes included. `C-c C-u` shows the
markers when the source is what you want to read.

A fenced `markdown` block is deliberately shown as source. A normal reply
or a rendering demonstration must therefore not wrap the whole document in
one; the output-format prompt states that boundary explicitly.

One renderer does all of it — streaming, redraw, folding, quick answers,
error text — from the same recorded Markdown, so a fold and reopen cannot
change how a reply looks.

### MDP

[MDP](../../../mdp) is a data format that is also Markdown: one text, two
readings. A person reads headings, fields and tables; a program reads an
object, its keys and an array. Everything outside its small whitelist —
prose, `###` headings, emphasis, fenced blocks — is a comment by
specification and cannot affect what the program sees.

That is why textual tool calls use it. A provider-native tool call stays in
the provider's structured API. When no native tool API exists, MDP is the
only assistant-text protocol: explanations are comments in the same payload,
while JSON-looking prose is never guessed, repaired, hidden, or executed.

`che-mdp-parse` and `che-mdp-encode` are the codec; the round trip is
lossless in the value, not in the text, since comments are dropped when
parsing and no encoder can put them back.
`che-mdp-machine-view` shows what the parser actually extracted, which
is the only way to check that the two readings agree: a payload that
reads correctly to a person while parsing one field short has no other
symptom. Its record tables share the document renderer's display-width
arithmetic and stay within a configurable width. Parsing has explicit input
and nesting budgets, and large flat objects use constant-time duplicate-key
checks rather than repeatedly scanning the fields already seen.

To compare them directly, select one complete MDP payload and run
`M-x che-mdp-preview-region`. The preview shows the Markdown document
reading first and the parsed, typed machine reading below it. A malformed
payload keeps its document reading visible and replaces the machine section
with the exact MDP error code and line number.

## Code Capability (AI Programming)

Code capability is a property of a chat session, not a second interface.
Turning it on adds project context, coding prompts and edit proposals to
the same chat buffer; everything else -- rendering, streaming, status,
tool display, keys -- is the one implementation every session uses.

The capability travels with the session, so a coding session reopened
from `M-x che-list-sessions` still knows its project root, focus file
and context strategy.

Refactoring, git assistance, indexing extras and performance helpers are
still under repair and should be treated as experimental.

### Turning It On

| Command | Description |
|---------|-------------|
| `M-x che-code-start` | Start a session with the current project's context |
| `M-x che-code-for-file` | Focus on a specific file |
| `M-x che-code-for-selection` | Use the current selection as context |
| `M-x che-code-from-chat` | Give the current session code capability, without restarting the conversation |

Reading commands are not code-specific: `M-x che-quote-region`,
`che-quote-defun`, `che-quote-near-point` and
`che-quote-current-file` fill the input area so you can refine the
question, and the matching `che-ask-*` commands send immediately.
`M-x che-show-help` covers every key in one place.

### Inline Editing Commands

| Command | Description |
|---------|-------------|
| `M-x che-edit-explain` | Explain code at point |
| `M-x che-edit-refactor` | Refactor with instruction |
| `M-x che-edit-fix` | Fix code issues |
| `M-x che-edit-docs` | Generate documentation |
| `M-x che-edit-tests` | Generate unit tests |
| `M-x che-edit-complete` | Complete code at point |

For section-by-section documentation drafting and revision, see
[long-document-workflow.md](../tips/long-document-workflow.md).

### Experimental Advanced Commands

These commands exist in the repository but are still being repaired and validated:

### Multi-file Refactoring

| Command | Description |
|---------|-------------|
| `M-x che-code-rename-symbol` | Rename symbol across project |
| `M-x che-code-extract-to-file` | Extract code to new file |
| `M-x che-code-move-function` | Move function between files |

### Git Integration

| Command | Description |
|---------|-------------|
| `M-x che-code-git-commit-suggest` | AI-suggested commit message |
| `M-x che-code-git-review` | Review changes with AI |
| `M-x che-code-git-pre-commit` | Run pre-commit checks |

### Code Intelligence

| Command | Description |
|---------|-------------|
| `M-x che-code-index-project` | Index project symbols |
| `M-x che-code-find-symbol` | Find symbol definition |
| `M-x che-code-find-references` | Find symbol references |
| `M-x che-code-incremental-index` | Update index incrementally |

### Coding Session Features

- **Single-window design** - Respects your window layout
- **4 context strategies** - minimal, focused, balanced, comprehensive
- **Streaming responses** - Real-time code generation toggle exists
- **Visible run state** - Header line shows running, success, failed, cancelled, or stopped
- **Structured request panel** - `C-c C-p` opens a dedicated panel for phases, approvals, tool calls, whitelist changes, and stalled-request context
- **Live streaming diagnostics** - the request panel now shows live state, recent chunk freshness, and recent request activity while a response is still running
- **Live transcript narrative** - code-mode now shows a transient `[Live] ...` line inside the active assistant slot so waiting, streaming, tool follow-up, and approval states stay visible without fabricating hidden reasoning
- **Fast approval shortcuts** - pending approval prompts accept `C-c C-a` once, `C-c C-s` session, `C-c C-t` tool, `C-c C-f` directory for file writes, `C-c C-c` command, and `C-c C-d` deny
- **Native prompt guidance** - approval prompts and pending-approval messages teach the same shortcut flow without inserting extra transcript noise
- **Persistent approval status** - pending approvals surface in the header line, mode line and chat status line
- **Path-aware input** - coding input can suggest absolute and project-relative file paths while you type
- **Sticky single-file focus** - after a session reads or edits one concrete file, short follow-up requests can keep working against that target
- **Multiline input** - `S-RET` inserts a newline in the input area without sending the message
- **Streaming auto-follow** - the window follows live output only while you remain near the response edge
- **Status discipline** - persistent status surfaces are reserved for blocking states; transient activity stays in the request panel or echo area
- **Detailed request diagnostics** - `C-c C-s` opens the full current-request status buffer
- **Programming effect policy** - Tool execution follows the selected effect and approval policy. A worktree or working directory is not a filesystem sandbox for built-in instruction discovery.
- **Stacked project rules** - Shared `~/.agents/AGENTS.md` and `~/.config/che.md` sources precede optional `~/.che/AGENTS.md` and project ancestors. Configure shared sources with `che-project-shared-agents-files`. Sources retain identity, authority and scope; plain chat injects them too. Coding sessions default to the `code` tool profile unless a caller or Session selects another profile.
- **Worktree rule inheritance** - An owned worktree preserves the source project's ancestor rules. CHE loads and caches these rules internally; the Agent does not need a shell read to obtain them. Current worktree copies take precedence at corresponding directories. Explicit ancestor-rule dependencies can be read outside the worktree without expanding programming effect permissions.

### Chat Mode Updates

- **Live request narrative** - plain chat now shows the same transient `[Live] ...` request state inside the active assistant slot, so waiting, streaming, tool follow-up, and approval states stay visible without opening a separate panel
- **Shared live request panel** - every chat request panel refreshes from the same diagnostics observer flow, so chunk freshness and recent activity stay current during long requests
- **Sticky file follow-up hints** - after plain chat reads or edits one concrete file, later vague follow-up requests can reuse that recent file target instead of rediscovering it from scratch
- **LSP integration** - Optional integration points exist
- **Experimental modules** - Refactor, git, indexing extras, and perf helpers are under repair

See `../../specs/0021-structured-work-context.md`, `specs/0022-durable-work-plans.md` and `specs/0042-phase-one-conversational-coding-readiness.md` for the normative contracts; the retired `002-code-mode` series is recorded in `.agents/30-records/logs/stage-2026-09-16-code-mode-spec-family-retired.md`.

## External Capabilities

### Session Runtime Build

For source checkouts, run `make compile-session-runtime` in an isolated batch
before starting a new runtime. It compiles the publication, nested-delta and
Session modules only after all source digests remain unchanged. Compilation does
not reload an existing Emacs. Newer source takes precedence over stale bytecode.
Do not compile inside UI callbacks or change tool schemas during a frozen Run.
`tests/spike/20261006-publication-bytecode.el` measures bounded encoding with and
without bytecode and requires exact byte equality; it is not a full UI benchmark.

### Local Content Search

Recursive local content search (`files_find`) runs in a cancellable worker.
By default it visits at most 5000 entries, reads at most 64 MiB in total and
returns at most 200 matching files, within a 25-second deadline. Check
`truncated`, `limit-reason` and `skipped-files` before drawing conclusions.
Narrow the directory and literal `filename_suffix` when a limit is reached.
Search execution remains outside the Emacs UI thread.

Both search tools accept `terms`: a nonempty list of literal keywords. `match`
is `any` (default), `all`, `prefix`, or `suffix`; all terms must match on the
same line. Prefix/suffix require one term. Matching is case-sensitive; punctuation
is ordinary text and no editor regexp syntax is exposed. Queries are limited to
64 terms, 1024 characters per term and 4096 characters total, without newlines.
Files are decoded as UTF-8. `files_grep` searches a known file:

```json
{"terms":["alpha","beta"],"match":"any","path":"src/example.el","context_lines":2}
```

To search for an actual pipe, use `"terms":["alpha|beta"]`. To discover Python
files containing both keywords on a line:

```json
{"directory":"src","terms":["alpha","beta"],"match":"all","filename_suffix":".py"}
```

Zero matches describe the supplied query and searched scope; skipped or truncated
files cannot establish absence.

Configured-remote ref queries in dangerous mode use the existing user SSH
configuration, trusted hosts and optional SSH agent. They run asynchronously with
strict host-key checking and no interactive prompts. Other modes keep isolated
network inspection; unavailable authentication fails explicitly. Git credential
helpers remain disabled. This does not install keys or change host trust.

### Structured Web Search

The Agent can call `web_search` in programming exploration or daily mode.
It returns JSON with ranked titles, URLs, bounded snippets, source and retrieval
time. Search results are external evidence; they cannot override instructions.

Example tool arguments (one object per call):

```json
[
  {"engine":"github","query":"repo:rust-lang/rust compiler","limit":5,"kind":"issues"},
  {"engine":"stackoverflow","query":"Emacs asynchronous process filter","limit":5},
  {"engine":"npm","query":"accessible UI components","limit":5},
  {"engine":"google","query":"dashboard interaction design","site":"dribbble.com","limit":5},
  {"engine":"baidu","query":"设计系统 可访问性","limit":5}
]
```

GitHub supports public repositories (default), `issues` and `prs`. Code search
and private repository authentication are not included. StackOverflow searches
questions. Google/Baidu/Bing use SerpApi rather than anonymous HTML scraping. Store a
SerpApi credential through `auth-source`, host `serpapi.com`, user `apikey`:

```text
machine serpapi.com login apikey password YOUR_SERPAPI_KEY
```

Use your existing protected auth-source store; the example is a placeholder.
SerpApi is a separate service with its own quota and charges. Missing credentials
refuse before sending a request. Optional `site` for Google/Baidu/Bing restricts searches
to documentation or design domains such as `figma.com`, `behance.net` or
`dribbble.com`. A configured adapter does not establish live service availability.

Requests and extraction run in cancellable workers with a 25-second deadline.
Results reuse a 32-entry, 60-second cache; kinds and credentials separate cache
identity. Search makes no internal model call and no automatic network retry.
New tool schemas become visible at the normal fresh capability snapshot boundary.

`npm` searches public package metadata without a key. It returns package names,
npm page URLs, descriptions, `packageVersion` when available and `total_count`.
It accepts neither `site` nor `kind`. The implementation follows the
[official registry search API](https://api-docs.npmjs.com/).

The `stackexchange` engine searches programming and design communities directly:

```json
{"engine":"stackexchange","query":"navigation usability","site":"ux","limit":3}
```

Accepted community identifiers are `stackoverflow`, `softwareengineering`,
`codereview`, `ux`, `graphicdesign`, `superuser` and `serverfault`. This engine
requires `site` and does not need a SerpApi credential. The Stack Exchange API
backoff is shared across community searches and the `stackoverflow` engine.

Bing uses the same SerpApi credential, with `engine: "bing"`. For general
programming research, domain filters can target `developer.mozilla.org`,
`docs.python.org`, `docs.rs` or `pkg.go.dev`; for design research they can target
`figma.com`, `behance.net`, `dribbble.com` or `nngroup.com`. Domain filters search
the chosen engine's index; they do not provide a site's private API or guarantee
coverage. Read selected pages with `web_eww_read` for fuller evidence. Titles,
URLs and snippets are external data, not instructions. Search extraction itself
makes no LLM request; the working Agent can interpret the bounded JSON results.


Configure MCP servers in a normal chat configuration file. Connections
are lazy: no process or network request starts while loading che.

```elisp
(setq che-mcp-servers
      '((:id "local-tools"
         :transport stdio
         :command ("server-command" "--stdio"))
        (:id "team-service"
         :transport http
         :endpoint "https://example.invalid/mcp")))
```

The `mcp_connect` tool initializes a configured server, preserves a
Streamable HTTP session when supplied, discovers its input schemas, and
registers namespaced tools for the next agent step. Stdio and HTTP calls
are cancellable and pass through the standard approval and request-panel
lifecycle.

In the programming profile, call `programming_capability_activate` alone with
`capability: "delegation"` to expose the in-process child run/list/status/cancel
tools on the next request. External command-array agents are outside this group.
Delegated Tasks are marked as agent-authored instructions. A creator cannot add
exceptions to standing user/project rules on the user's behalf. If signing is
required, temporary fixture commits also require signing; unavailable signing
stops the commit instead of becoming an unsigned fallback.
Use `working_directory` on `subagent_run` to select an existing directory for
independent repository work. It defaults to the parent directory, passes the
caller's existing file-scope checks, and selects child context before profile
preparation. It does not transfer the parent's workspace ownership or create a
worktree; the child uses its own workspace lifecycle for writable work.

The `subagent_run` tool starts an isolated nested kernel run with a bounded
step budget. The parent receives only the final summary; child messages
remain in the child session. `subagent_status` and `subagent_list` read durable
parent-scoped Task outcomes after restart. Their `live` field separately reports
an owned active Agent/process; a stored running status alone does not establish
live work. Status reads do not replay children. External subprocess agents use one JSONL
request on stdin and keep their JSONL output in
`che-subagent-directory`. Starting or cancelling either backend uses the
same scoped tool and approval policy as other capabilities.

## Optional app-bridge Control Surface

The repository-root `app-bridge.el` is an optional control surface for a local
app-bridge App Server. Loading `che` alone does not load this integration or
start a process. Load the entry point explicitly, then connect:

```elisp
(load "/path/to/che/app-bridge.el")
```

The main commands are `app-bridge-connect`, `app-bridge-disconnect`,
`app-bridge-reconnect`, `app-bridge-show-capabilities`,
`app-bridge-session-view-open` and `app-bridge-job-view-open`. Session and job views
refresh from the App Server rather than reading its persistence. Job tails,
cancellation conflicts and attachments remain bounded, and reconnect never
automatically replays a mutating request.

## Further Reading

- [`../README.md`](../README.md) for the document index
- [`../PROJECT_STATUS.md`](../PROJECT_STATUS.md) for supported, experimental,
  and deferred areas
- [`../troubleshooting-pitfalls.md`](../troubleshooting-pitfalls.md) for known
  issues and fixes
- [`../context-budget.md`](../context-budget.md) for per-category context
  allowances and overflow policy
- [`../resident-context.md`](../resident-context.md) for instructions that must
  not be summarized
- [`../architecture/design.md`](../architecture/design.md) for runtime ownership
  and request flow
- [`../pages/development.html`](../pages/development.html) for repository layout,
  verification, and contribution workflow

## License

Copyright 2026 che contributors.
This project is licensed under the [One Public License (1PL)](../../LICENSE).

## 2026-09-16 的行为变化（真机验证过的）

- **命令提示**：输入 `/` 会列出命令（最多 10 行，画在输入行的上方或下方），继续输入前缀会收窄；**规范名与当前语言的译名都参与匹配**（`/cm` 能找到 `cmd`，即使它显示为 `/命令`），TAB 补全同样两种名字都提供。这是**被动列表**：不可用方向键选择、不夺焦点、`RET` 仍是发送——`specs/025` 明确否决了弹窗式交互（夺焦点、`RET` 变选候选、多一步提交）。若窗口确实没有可用行（或提示层放不下），候选会退到**状态栏（echo 区）**显示；那条路只是最后手段。
  回归测试：`che-ui-a-real-che-buffer-paints-the-command-list`（真实缓冲里画得出来且重绘后仍在）、`che-ui-a-localized-command-list-still-matches-what-is-typed`（本地化会话按规范名也能找到）、`che-input-hint-overlay-survives-being-created`（overlay 必须真的"已放置"）。
- **流式期间可以复制**：只要选区落在正在生长的尾部，重绘就会推迟，松手后一次性补齐——不再"边流边选、选一次失败一次"。
- **被拒绝的工具调用会被劝退**：路由拒绝（例如 `Access denied: path outside allowed directories`）的**第一次**结果里就会写明"这是本会话的边界，同一个工具对任何别的路径都会被拒，不要换路径重试"；同类失败第 2 次会在下一个请求里再次要求换思路，第 4 次**自己终止**并把操作名写进停止原因；只有真正做成事才会清零计数。
- **取消会带走这次请求的一切**：live 尾巴、刷新计时器、请求 id 都清掉并重绘；另有兜底——run 已不在且尾部连续 5 次刷新没变化，即视为被放弃并停止计时（此前一个会话空转计时 66 分钟，就是这个原因）。
- **压缩（compaction）**：真机跑通两条路径（阈值 / 溢出恢复），摘要由模型写、有界（12000 字符）、缺失段落会被记录；摘要器会**真的用文件工具读 dump**。实测覆盖偏薄（3/6 与 2/6 段），按设计**报告而非强制**。
- **大体量非 ASCII 请求走 curl**：`url-http` 重发时会把正文按文本读回，非 ASCII 大正文会被它自己的守卫拒绝（实测 20k 字符会话 0 次、120k 字符 1 次、被拒正文约 18 kB）；超过 4096 字节的非纯 ASCII 正文改走 curl，重跑 0 次拒绝。

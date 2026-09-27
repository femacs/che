# che Architecture

This document explains the current runtime structure and the boundaries that
keep long-running chat and coding sessions recoverable. Normative product
behavior belongs in `../../specs/`; this document describes how the
implementation is organized to satisfy those contracts.

## Architectural Priorities

1. **Keep Emacs responsive.** Network traffic, process execution, persistence,
   and transcript rendering must not monopolize the main loop.
2. **Make work durable.** User input, model events, tool outcomes, approvals,
   checkpoints, and recovery state are records rather than transient UI text.
3. **Freeze execution identity.** A request runs against an explicit provider,
   model, session root, working directory, work target, and approval state.
4. **Use one effect boundary.** Model output proposes work; typed tools validate,
   authorize, execute, and record effects.
5. **Project state into the UI.** The chat buffer renders durable history plus a
   bounded live tail. It is not the source of truth for execution state.
6. **Prefer clean replacement before 1.0.** When an accepted design changes,
   update its contract and implementation together instead of preserving an
   abandoned internal shape through aliases or fallback paths.

## Authority And Documentation

The repository separates product truth from explanation and execution history:

| Location | Responsibility |
| --- | --- |
| `specs/` | Accepted and proposed product contracts |
| `docs/` | Human-facing operation and architecture guidance |
| `.agents/` | Active focus, decisions, evidence, reviews, and historical records |
| `tests/` | Executable behavior and regression evidence |

If this document disagrees with an accepted specification, the specification is
authoritative. If a specification changes, the related guide, code, help text,
and tests should converge in the same development stage.

## Runtime Layers

| Layer | Main location | Owns |
| --- | --- | --- |
| Package entry | `che`, `app-bridge.el` | Public loading and top-level wiring |
| Command line | `lisp/cli/`, `bin/che` | One recorded turn, then exit; same sessions and agent |
| User interface | `lisp/ui/` | Chat buffer, transcript projection, input, shelves, diagnostics |
| Agent kernel | `lisp/agent/` | Multi-step loop, profiles, progress, failure policy, evaluation |
| Session core | `lisp/core/` | Sessions, events, context, tasks, approvals, persistence |
| Provider adapters | `lisp/llm/` | Request construction, transport contracts, response normalization |
| Tool runtime | `lisp/tools/` | Registry, schemas, approval, execution, MCP, workflows, sub-agents |
| Coding support | `lisp/code/` | Project context, source navigation, diagnostics, code workflows |
| Notes | `lisp/core/che-notes.el` | Topical notes with a derived index |
| Knowledge | `lisp/knowledge/che-knowledge.el` | Read-only mounted external sources |

Dependencies flow inward through explicit interfaces. Provider-specific wire
formats stay in `lisp/llm/`; UI code consumes normalized events; tool code does
not write directly into presentation buffers.

The interactive product stays in Emacs, including a terminal frame. `bin/che`
parses arguments, resumes or creates one session, runs one agent turn, prints
the reply, and exits. It waits for that turn because batch Emacs would
otherwise leave before the reply arrives. It does not own a second agent or a
second session format. Approval prompts are not available there; the
noninteractive policy denies calls that need a person. Opening a session from
Emacs fills the frame.

## Conceptual Model

The product has two related but independent dimensions:

- **Session** belongs to the interaction and context dimension. It owns durable
  conversation history, configuration, inputs, attachments, approvals, and
  references to work. A chat buffer is one Session projection, not the Session
  itself; a Session may be resumed or operated without that buffer.
- **Task** belongs to the workload dimension. It is the smallest independently
  manageable unit with an objective, scope, lifecycle, acceptance criteria,
  result, and evidence. A Session can contain several Tasks, and controlled
  delegation or transfer may continue one Task through another Session.

Tasks may contain requirements, plan revisions, Child Tasks, and Runs. A **Run**
is one admitted execution cycle. A **Step** is one model decision cycle and the
complete Tool Batch produced by its accepted response. A Step may require more
than one Model Call when transport retry is needed, and one Tool Batch may hold
several Tool Calls.

Goal is a long-lived completion contract; Plan is a revisable route through the
work. Session closure, Run termination, Plan completion, and final-looking model
prose do not complete a Task without its required evidence.

The complete vocabulary, boundary tests, and typical flows are defined in
[Sessions, Tasks, Runs, and Steps](../concepts.md). Architecture, diagnostics,
Specs, and UI copy use those terms without redefining them.

## Request Lifecycle

A normal request crosses the following boundaries:

1. **Admission** validates input mode, slash-command syntax, Session state, and
   whether the input starts a Run, is incorporated into active work, waits for a
   later Run, interrupts execution, or applies a control operation.
2. **Snapshot** freezes the provider, model, connection profile, approval mode,
   working directory, active work target, tool set, and context budget.
3. **Context projection** combines resident instructions, selected history,
   project context, attachments, and the new user input within the budget.
4. **Provider projection** converts the canonical request into one supported
   wire format without guessing behavior from a model name.
5. **Asynchronous transport** streams normalized text, reasoning, usage, error,
   and tool-call events back to the runtime.
6. **Tool planning** validates schemas, resolves paths against the frozen
   execution context, and applies the active approval policy.
7. **Execution** runs authorized effects asynchronously and records stdout,
   stderr, status, timing, and interruption state.
8. **Continuation** adds the tool result to the trajectory and either requests
   the next Step or stops at a pause, hold, failure, or completion
   boundary.
9. **Commit** persists final request state and asks the UI to project the durable
   result without stealing a user's reading position.

Every stage should emit enough structured evidence to explain where a request
stopped. A UI message such as "failed" is a projection of that evidence, not the
only record of the failure.

## Session, Work, And Execution Identity

Several locations are intentionally distinct:

- **Session root** stores conversation-owned state.
- **Working directory** is the default directory for user and Agent commands.
- **Project root** identifies a detected source project when one exists.
- **Work target** identifies the directory an active coding task is allowed to
  inspect or modify.
- **Workspace** is an optional controlled execution environment and is not a
  synonym for any of the locations above.

Changing one identity does not silently rewrite the others. Each request records
the identity snapshot it actually used, so a resumed or inspected request can be
explained without relying on the buffer's current directory.

Work identity is separate from all of these locations. A Task can continue after
its working directory changes, while an unrelated Task can use the same Session,
project, and directory. Input mode and display position never determine whether
two pieces of work are the same Task.

Approval answers whether a proposed effect may run. It must not alter the
command, environment, path, or execution target. A sandbox may restrict effects,
but switching approval modes must not leave stale sandbox-only environment
variables in later unrestricted work.

## Durable Records

Session storage uses append-oriented records and reconstructable snapshots. The
durable model includes:

- user inputs with identifiers, timestamps, relation metadata, and delivery
  state;
- normalized model and tool events;
- request and execution logs;
- context selections, compaction decisions, and usage accounting;
- queued, incorporated, pending, paused, held, stopped, and completed states;
- active goals, plans, tasks, work targets, and checkpoints;
- privacy-safe exports derived from stored records.

Raw provider traffic, diagnostics, and user-visible transcripts have different
retention and privacy needs. They therefore remain separate projections instead
of being merged into one unbounded log file.

Recovery is strongest at explicit boundaries. A completed model response can be
parsed again; a completed tool result can be replayed into context; an unfinished
non-idempotent command cannot be assumed safe to rerun. Checkpoints record that
difference rather than pretending every interrupted action is reversible.

## Event Model

The Agent kernel publishes normalized events for meaningful state changes:

- request admitted, started, paused, resumed, held, stopped, or completed;
- provider connection, response chunk, usage update, retry, and terminal error;
- tool proposed, awaiting approval, started, producing output, and finished;
- context budget and compaction decisions;
- persistence and recovery checkpoints;
- UI projection and performance diagnostics.

Events carry stable request, step, message, and tool identifiers. UI throttling
may coalesce repaint work, but it must not discard the durable event or change
its ordering semantics.

## UI Projection

The chat UI has three independent areas:

1. **Persistent transcript** for committed messages and completed work.
2. **Bounded live region** for streaming output and active tool status.
3. **Composer and work shelf** for input plus collapsible tasks, plans, goals,
   changed files, queue state, and other session tools.

Live updates preserve the selected window, point, mark, and scroll position when
the user is reading history. Follow mode is explicit state, not an unconditional
side effect of receiving output. Rendering work is batched and measured so a
slow transcript projection can be diagnosed separately from network or tool
latency.

The screen-reader-stable mode retains completed text objects longer so assistive
technology is not forced onto each streaming update. Its memory trade-off is an
explicit user choice.

## Provider Boundary

Provider adapters declare capabilities and translate the canonical request into
wire payloads. They own:

- endpoint and authentication shape;
- message, attachment, tool, and reasoning formats;
- streaming and non-streaming response parsing;
- token-limit and usage-field normalization;
- explicit support for cache, tool-choice, image, or reasoning features.

Capability facts come from configuration, discovery, or a verified adapter
contract. The runtime does not infer critical behavior from substrings in model
names. Connection profiles are frozen per request so a configuration reload
cannot mix credentials or endpoints inside an active exchange.

## Tool And Approval Boundary

Tools have stable names, schemas, capability metadata, and execution handlers.
Before an effect runs, the runtime:

1. validates the model-produced arguments;
2. resolves paths and targets against the request snapshot;
3. classifies the effect and required approval;
4. records the decision;
5. executes asynchronously with bounded output and lifecycle tracking;
6. records a normalized result for the next model step.

Read access, write access, process execution, VCS operations, UI automation, and
remote services are separate capabilities. Granting one must not accidentally
grant another. Human-entered commands use the same lifecycle evidence, while
remaining distinguishable from model-proposed effects.

## Extensibility

New integrations should attach at an existing boundary:

- add a provider through the provider registry and normalized event contract;
- add a tool through the typed tool registry and approval lifecycle;
- add an Agent profile through policy and prompt composition, not duplicated
  loops;
- add UI views as projections of durable state;
- add workflows and sub-agents through recorded session-to-session messages.

An extension that needs to bypass persistence, approval, context accounting, or
event normalization is evidence that the owning boundary needs redesign.

## Verification Strategy

Verification is layered because no single test proves long-session reliability:

- unit tests cover parsers, schemas, state transitions, and pure projections;
- integration tests cover provider, persistence, process, and tool boundaries;
- end-to-end tests cover real Emacs interaction and restart recovery;
- responsiveness probes measure rendering cost, event-loop delay, and cursor or
  scroll preservation;
- bounded live-provider campaigns validate negotiated wire behavior;
- real-session evidence reveals long-horizon failures that short campaigns
  cannot reproduce.

Exact totals, timings, model results, and revision hashes belong in `.agents/`
evidence records. This document describes the stable architecture they verify.

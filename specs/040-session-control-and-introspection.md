# Session Control And Introspection

Status: planned
Date: 2026-09-07
Roadmap: M24
Depends on: Specs 004, 009, 027, 036 and 039

## Goal

Give Emacs Lisp callers and the Agent one precise, bounded view of a session while
keeping each simultaneously open chat buffer independent and reconstructable.

## Public API

The core exposes asynchronous public operations equivalent to interactive input:

```text
chat-send(text, session?, mode?, content-parts?)
chat-cmd(command, session?)
chat-open-session(session)
```

The concrete Emacs Lisp signatures may use keyword arguments, but they preserve
these semantics:

- omitting `session` uses the current chat buffer's session and fails outside one;
- a session object or exact id is authoritative;
- a name is accepted only when it resolves uniquely, otherwise the call reports
  ambiguity and performs no action;
- `chat-send` enters the same admission, checkpoint, send-mode, attachment and
  intervention path as typed input;
- `chat-cmd` enters the same command registry and authorization path as slash input;
- neither API bypasses Guard, Goal, Plan, workspace, queue or event recording;
- return values are typed operation handles/results, never echo-area-only text.

## Buffer And Prompt Invariants

Creating a session opens a new uniquely named chat buffer. Reopening the same
session selects its existing buffer unless an explicit second view is requested.
Different session buffers keep independent point, window start, input draft,
history cursor, shelf disclosure, active request and prompt state.

The input prompt is a derived projection anchored by a protected marker, not a
piece of incidental text. Any redraw, locale change, transcript replay, role-face
refresh or stream completion reconstructs a missing prompt without deleting or
moving the user's draft. Prompt absence is a detectable invariant violation with
one runtime event, not silent degradation.

## Session Runtime Projection

The Agent receives a protected, versioned and bounded `session-runtime` fragment
containing only facts available to the current session:

- session id and display name;
- run, turn, task, Goal, plan and intervention identities/revisions;
- concrete provider/model and frozen capability snapshot id;
- session root, working directory, registered work targets and active target;
- workspace and execution backend identities;
- current send mode, queue count and attachment capability;
- references to the session's transcript, user-input ledger, runtime evidence,
  scratch directory and shared-knowledge query interface;
- supported control operations.

This projection is self-awareness, not authority. It includes no credential value,
private data from another session, raw process handle or capability that the active
run does not possess. Files are exposed through scoped references and tools rather
than by telling the model to guess local paths.

The transcript and event references are query handles, not an instruction to load
whole logs. Session inspection filters by message role, event/category, turn,
message/tool/task ID, time range and terminal status, and returns a bounded page
with stable cursors. The permanent capability note tells the Agent these queries
exist and when historical recall is appropriate. Scratch and shared knowledge
remain different stores: scratch is freely writable only inside the owning
session's temporary boundary; shared knowledge uses the governed long-term memory
operations and never accepts an arbitrary scratch-file promotion.

## Role Presentation And Localization

Human, assistant and runtime-process content use separate immutable message groups.
Each group starts with a localized role heading and stable message identity. The
English labels are `You` and `Assistant`; every supported UI locale supplies its own
labels through the normal i18n catalog. Runtime progress never appears under a
human heading and final assistant prose never inherits progress faces.

Role headings, message bodies and separators are redrawn independently. Reopening,
scrolling, folding or changing faces cannot strip role colors from already committed
messages.

## Acceptance

- two new sessions open two independent buffers and can stream concurrently;
- id, unique-name and current-buffer API targeting reach the intended session;
- an ambiguous name, missing current session or invalid command performs no send;
- API sends produce the same checkpoint, admission, wire and transcript records as
  keyboard sends;
- deleting the prompt projection during a fixture redraw reconstructs it with the
  exact draft, point and window start;
- 1,000 interleaved role, fold and stream updates preserve heading faces and group
  ownership;
- every supported locale has human and assistant role labels, with explicit fallback
  for an unknown locale;
- the runtime projection survives compaction/restart and exposes no secret or
  cross-session fact;
- role/event/turn/time queries retrieve the same bounded records before and after
  compaction without loading the complete session log;
- command and API operations remain asynchronous and leave Emacs responsive.

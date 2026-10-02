# Session Modes And Discussion Export

导出侧的既有契约见 `specs/0024-privacy-safe-session-export.md`（已实现）；本 spec 只描述尚未实现的部分，两者不得各写一套导出语义。

Status: planned
Date: 2026-09-07
Priority: P3
Depends on: Specs 015, 017, 021, 024, 027, 032, 040 and 042

## Goal

Let one session declare how it is intended to work and expose only the relevant
capabilities and guidance. The initial modes are `work` for ordinary project work
and `discussion` for low-side-effect idea capture, reflection and structured
export, including use from a mobile client.

Mode is a typed authority boundary, not a prompt personality. A model cannot
escape a mode because it asks for a tool that was not projected.

## Mode Contract

`che-session-mode` contains an ID, schema/revision, capability policy,
instruction-fragment IDs, allowed content types, export policy and display
metadata. A session freezes its current mode revision. Only the current mode's
guidance enters context.

Initial policies:

| Mode | Purpose | Default effects |
|---|---|---|
| `work` | conversation-driven project inspection, editing and verification | capabilities resolved from project, profile, trust and approval contracts |
| `discussion` | capture and discuss ideas, ask questions and produce summaries | no filesystem/process/network mutation; only declared read-only application interfaces |

Discussion mode may store its own session messages, notes and export artifacts.
Those are application-owned persistence, not permission to mutate an arbitrary
project or host path. Optional read interfaces are listed positively; absent
interfaces are unavailable rather than guessed.

## Runtime Facts

Each request receives a bounded `client-runtime` fragment with facts that can
affect interaction:

- client kind and interface: desktop, mobile, terminal, headless or remote;
- current session and mode IDs/revisions;
- locale, input modalities and display capabilities;
- connectivity and foreground/background state when relevant;
- available mode-scoped operations.

Facts are supplied by the authenticated client/runtime, carry provenance and
expiry, contain no device secret, and grant no authority by themselves. Unknown
facts remain unknown. The Agent is not asked to infer device or mode from prose.

## Discussion Summary And Export

Discussion sessions can build a structured review containing topics, user ideas,
decisions, unresolved questions, alternatives, constraints and next actions with
message source IDs. Export uses Spec 024 redaction and provenance rules and Spec
017 artifacts. The generated document is a derived artifact, not the transcript
or a new instruction source.

An export can target Markdown, MDP or another explicitly supported document
format. The preview must show exactly what will be written or shared. Re-export
creates a new artifact revision and preserves source references.

## Mode Change And Clone

There are two explicit operations:

- **change mode** keeps the session identity, waits for a safe runtime boundary,
  records a new mode revision and rebuilds capabilities before the next request;
- **clone into mode** creates a new session with lineage and a selected bounded
  context snapshot, leaving the source unchanged.

Changing from discussion to work never silently grants project access. The user
must select or authorize a work target and its capability snapshot. Changing from
work to discussion removes mutating capabilities before the next request and does
not cancel an already-started atomic operation; pause/stop remain Spec 039 actions.

## Acceptance

- a discussion session exposes zero filesystem, process or remote mutation tools;
- a forged mode name or stale mode revision fails before model dispatch;
- desktop and mobile clients produce the same session semantics while projecting
  only their relevant display/input facts;
- a discussion export preserves topic and message source IDs, contains no hidden
  transcript or private runtime fields and survives restart;
- an in-place mode change occurs once at a safe boundary and the next request uses
  the new frozen capability snapshot;
- a clone has a distinct session ID, immutable lineage and no hidden write
  authority inherited from the source;
- ordinary `work` sessions retain the P1 conversation-driven coding journey.

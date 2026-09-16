# Session Custom System Prompt

Status: implemented (one frozen custom prompt per session, `/system-prompt status|reload|edit`)
Date: 2026-09-15
Priority: P1 usability
Depends on: Specs 021, 036, 042 and 047

## Goal

Allow one project-owned custom system prompt to be loaded into a conversation
without creating another prompt builder, weakening instruction provenance or
making a running conversation change when a file happens to be edited.

The canonical source is the single file `.chat-system-prompt.md` in the
conversation's stable session root. There is no `AGENTS.md` marker form, legacy
filename, fallback search or source-precedence ladder. This clean contract keeps
the custom prompt visibly separate from project Agent rules and avoids rewriting
part of an `AGENTS.md` file through the editor.

## Source Contract

- a missing file or a file containing only whitespace means no custom system
  prompt is configured;
- a present source must be a regular, non-symlink file no larger than 64 KiB and
  must not contain a NUL byte;
- bytes are decoded using Emacs' normal UTF-8 text-file handling and the original
  nonblank text is retained without semantic rewriting;
- invalid, unreadable or oversized sources fail visibly. They are never silently
  dropped and never fall back to another location;
- a conversation whose stable root is missing or has moved has no canonical
  source. Opening it leaves the snapshot uninitialized instead of guessing a
  location, and the next request simply carries no custom prompt;
- writing blank content removes the canonical file; nonblank writes replace it
  atomically in the stable session root.

The service exposes one read/write boundary. `read` reads the source file;
`write` atomically changes that source and may require the digest observed by a
preceding read. Native UI and Lisp callers use these operations rather than
editing the source behind the service.

## Conversation Snapshot

The first time a conversation is opened after its stable root is known, chat.el
reads the source exactly once and persists an exact snapshot in session metadata.
The snapshot records whether content was present, the content, its digest, source
root and load time. Absence is a real snapshot state, so creating the file later
does not make an existing conversation reread it accidentally.

Reopening chat.el or the same saved conversation uses the persisted snapshot and
does not touch the source. A conversation branch inherits its parent's snapshot.
Changing a working directory or stable root also leaves the frozen snapshot
unchanged. These rules preserve the instruction context that earlier turns used.

A conversation that has never been frozen, because it has no accessible stable
root, reads as having no custom prompt rather than as an error. A stored snapshot
that exists but cannot be validated still fails loudly.

Only the explicit reload operation reads the current source and atomically
replaces the conversation snapshot. Reload affects the next request boundary; it
does not mutate an in-flight request or historical message. A malformed stored
snapshot is rejected rather than migrated or reconstructed implicitly.

## Request Context

A present snapshot contributes one typed Spec 021 context fragment:

- kind `system`, authority `user` and source kind `custom-system-prompt`;
- session scope with the conversation ID as scope identity;
- protected residency and resident budget policy;
- snapshot digest, source path and load time as bounded provenance metadata.

The fragment enters the existing context bundle and request-only system-message
path. It is never concatenated into the base Agent prompt, project rules,
personalization records, transcript or tool description. It grants no tool,
filesystem, process, network, approval or cross-session authority.

## Commands And Editor

`/system-prompt` and `/system-prompt status` show the current conversation
snapshot state and canonical source path without printing its body. When the
conversation has no accessible stable root the source is reported as
`no stable root`.

`/system-prompt reload` explicitly replaces the frozen snapshot from the current
source. `/system-prompt edit` opens an ordinary Emacs text buffer. The editor:

- obtains initial content and digest through the public read operation;
- saves through the public write operation with optimistic conflict checking;
- offers explicit Save and Discard actions;
- does not reload the conversation after saving and clearly directs the user to
  run `/system-prompt reload` when the new source should take effect.

The command, its subcommands and localized command alias participate in the same
passive hint and nonselecting TAB completion contract as other slash commands.
They are not allowed while an Agent run is busy, so changing instruction context
cannot race a request boundary.

## Public Operations

- `chat-system-prompt-read` reads and validates the canonical source;
- `chat-system-prompt-write` atomically writes or removes it;
- `chat-system-prompt-initialize-session` creates the first persisted snapshot;
- `chat-system-prompt-reload` explicitly replaces that snapshot;
- `chat-system-prompt-current` returns the validated frozen content;
- `chat-system-prompt-context-fragment` projects the snapshot into request context;
- `chat-system-prompt-edit` opens the native editor over the same read/write API.

## Acceptance

- a new conversation with no source persists an absent snapshot and sends no
  custom fragment;
- a new conversation with a valid source sends exactly one attributable custom
  fragment on every later request;
- editing, creating or deleting the source does not change an already opened
  conversation until explicit reload;
- explicit reload adopts present, changed and absent source states at the next
  request boundary and survives application restart;
- reopening and branching preserve the exact prior snapshot without reading the
  source again;
- source read/write, native edit and reload share one validation path, with stale
  editor writes rejected;
- oversized, symlinked, malformed and invalid stored data fail visibly without
  replacing the last valid snapshot;
- `/system-prompt status|reload|edit`, passive hints, TAB common-prefix completion,
  English help and the Simplified Chinese alias/help remain mutually complete;
- the full deterministic suite passes with zero unexpected results.

## Non-Goals

- parsing marked sections from `AGENTS.md` or any other rule file;
- dynamically rereading the source before each request;
- merging multiple custom prompt files or defining inheritance rules;
- treating prompt content as executable configuration or authorization;
- migrating any experimental filename, metadata shape or prompt-stack state.

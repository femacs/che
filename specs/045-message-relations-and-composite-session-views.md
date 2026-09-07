# Message Relations And Composite Session Views

Status: planned
Date: 2026-09-07
Priority: P3
Depends on: Specs 009, 010, 017, 024, 027, 034 and 044

## Goal

Represent which message answers or quotes which earlier message, and let one page
compose several real sessions without merging their identities, state or
authority. Explicit merge and split operations create traceable new session
lineage instead of concatenating context invisibly.

## Message Relations

Every message has a stable ID. A typed relation record contains:

```text
id, revision, kind(reply-to|quotes|continues|supersedes)
source-message-id, target-message-id
source-session-id, target-session-id
created-by, created-at, evidence-id, bounded-metadata
```

`reply-to` identifies the message primarily being answered. `quotes` identifies
selected cited messages or bounded ranges. `continues` links a later answer to an
interrupted or detached flow. `supersedes` records an explicit edited replacement;
it never deletes the old audit record.

Relations do not copy message bodies, upgrade quoted text into instructions or
grant cross-session access. A relation whose target is unavailable remains a
visible unresolved reference. Providers receive a bounded labelled projection
only when both endpoint scopes are authorized.

## Composite View

`chat-composite-view` is a UI document containing ordered placements. Each
placement references one authoritative session, display title, position, collapsed
state and optional focused topic. The sessions remain ordinary sessions with their
own provider/model, mode, Goal, plan, queue, prompt and permissions.

One placement is the active input target. `RET` always sends through that
session's normal command/admission path. Changing focus never moves draft text or
queues between sessions. Streaming updates remain inside their placement and do
not steal point or window position from another placement.

Users can continue a session in place, move its placement, collapse it or detach
it into a normal standalone buffer. These operations mutate only view layout.

## Session Merge

Merge creates a new session and a lineage manifest. The user selects source
sessions/messages/topics and the target mode, model preparation and work target.
The runtime builds a typed merge snapshot of selected user requirements, accepted
decisions, unresolved work, evidence and message references. It does not append
complete source transcripts or silently combine permissions.

Source sessions remain unchanged and independently resumable. The new session
starts with no active process, queue, intervention or unverified authority. Each
project/target capability is re-resolved for the new session.

## Session Split

Split creates one or more new sessions from a selected message relation subgraph
or topic. Each child receives explicit lineage, selected context references and a
new session state. Messages not selected remain only in the source. Split does not
move an already-running operation; the source must reach a safe boundary or the
new session starts from the last committed state.

## Security And Privacy

- cross-session relation creation requires access to both endpoint metadata;
- loading target content follows Spec 027 catalog/content guards;
- composite layout reveals no hidden session existence;
- merge/split previews enumerate selected sources and omitted categories;
- public export applies Spec 024 redaction after relation resolution;
- deleting a view never deletes sessions or artifacts.

## Acceptance

- reply and quote projections identify the intended messages after compaction and
  restart without duplicating their bodies;
- quoted historical text cannot become a current user command or project rule;
- three sessions stream concurrently in one composite view while keeping model,
  prompt, draft, queue, Goal and permissions isolated;
- moving, collapsing and detaching placements changes zero session bytes;
- merge produces one new session with an inspectable selection manifest and zero
  inherited runtime processes or permissions;
- split produces distinct sessions whose context contains only selected sources;
- source sessions remain byte-for-byte unchanged by merge and split;
- unresolved or unauthorized relation targets are visible as such and never
  replaced by guessed content.

# Session Control And Introspection

Status: active; creation, naming, public controls, buffer/prompt invariants and bounded runtime projection implemented
Date: 2026-09-07
Roadmap: M24
Depends on: Specs 004, 009, 027, 036 and 039

## Goal

Give Emacs Lisp callers and the Agent one precise, bounded view of a session while
keeping each simultaneously open chat buffer independent and reconstructable.

## Public API

The core exposes asynchronous public operations equivalent to interactive input:

```text
che-send(text, session?, mode?, content-parts?)
che-cmd(command, session?)
che-open-session(session)
```

The concrete Emacs Lisp signatures may use keyword arguments, but they preserve
these semantics:

- omitting `session` uses the current chat buffer's session and fails outside one;
- a session object or exact id is authoritative;
- a name is accepted only when it resolves uniquely, otherwise the call reports
  ambiguity and performs no action;
- `che-send` enters the same admission, checkpoint, send-mode, attachment and
  intervention path as typed input;
- `che-cmd` enters the same command registry and authorization path as slash input;
- neither API bypasses Guard, Goal, Plan, workspace, queue or event recording;
- return values are typed operation handles/results, never echo-area-only text.

The Emacs Lisp surface uses these concrete signatures:

```elisp
(che-send text &optional session mode content-parts)
(che-cmd command &optional session)
(che-open-session &optional session)
```

Programmatic input is recorded with `emacs-api` as its source surface. It preserves
the target buffer's visible draft and staged attachments, and returns the durable
`che-user-input-entry` produced by the same admission boundary. `che-cmd` accepts
an optional leading slash but rejects names absent from the command registry; an
unknown command cannot silently become model prose.

## Creation, Naming And Recent Work

Interactive session creation asks for a working directory before any optional
identity. A new conversation is created anonymously: its stable session id is the
identity, while the UI derives a unique temporary `Untitled <id-suffix>` label.
The temporary label is never written as the session name and therefore cannot be
mistaken for a person's naming decision.

The first completed ordinary Agent request triggers one isolated low-budget title
request through the exact provider and model used by that run. It receives only a
bounded copy of the first user message, never tools, project context, transcript
history or authority. Its output must be one non-empty plain-text line, normalized
and truncated to the configured display-width limit. The request and its
`pending`, `requesting`, `complete` or `failed` state are session metadata; the
generated text is a session property, not a chat message. Naming failure never
changes the outcome of the user's task and may be retried only within a bounded
attempt count.

Automatic naming is compare-and-set: it applies only while the durable name is
still empty. `/rename <name>` and `M-x che-rename-session` mark the name as manual
and permanently win over a late automatic callback. Renaming updates persistence,
indexes, the active buffer name and the next transcript projection without
changing the session id, root, working directory or model.

A future recent-work subtitle is a separate bounded metadata field. A session
that already has an explicit name is never renamed by a work-summary result;
name and subtitle must not share ownership or overwrite one another.

## Buffer And Prompt Invariants

Creating a session opens a new uniquely named chat buffer. Reopening the same
session selects its existing buffer unless an explicit second view is requested.
Different session buffers keep independent point, window start, input draft,
history cursor, shelf disclosure, active request and prompt state.

Buffer ownership is keyed by stable session id, never display name. Two sessions
with the same durable name receive distinct Emacs buffer names, while reopening
one id reuses its initialized buffer without replaying setup over an unfinished
draft.

The input prompt is a derived projection anchored by a protected marker, not a
piece of incidental text. Any redraw, locale change, transcript replay, role-face
refresh or stream completion reconstructs a missing prompt without deleting or
moving the user's draft. Prompt absence is a detectable invariant violation with
one `presentation-invariant-repaired` runtime event, not silent degradation. The
event identifies only the missing projection and completed repair; prompt and
draft text are prohibited from its payload. A healthy redraw emits nothing, so
one incident cannot become an unbounded event stream through the post-command
repair hook.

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

The projection is assembled at the model-request boundary after the immutable run
capability snapshot has been synchronized. `sendMode` is part of the sealed Agent
execution context, so an attached run reports the same input behavior before and
after restart. Frozen tool names are summarized as a bounded count, name sample and
truncation flag; the complete schemas remain in the provider tool channel. Capability
snapshot identity uses normalized JSON semantics, so symbol-keyed session decoding
and string-keyed in-process sealing cannot create two identities for one fact set.

Spec 036's work-target owner supplies the projection from the immutable capability
snapshot, never from request-time directory scanning. It reports registry revision,
digest and total count, at most 16 bounded target identity summaries, an explicit
truncation flag and detailed active-target identity with its scoped instruction digest.
The complete frozen registry remains in the capability snapshot. A persisted missing
target path is a typed pre-request failure rather than a fallback to root or cwd; this
does not claim that effect routing or workspace return is complete.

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
- creating a session prompts for and persists its working directory without
  prompting for a name;
- two anonymous sessions have different temporary labels while both durable names
  remain empty;
- the first successful request names an anonymous session with one bounded isolated
  model request, while title failure leaves the main request successful;
- a manual rename made before an automatic callback returns cannot be overwritten;
- named sessions do not issue an automatic rename request;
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

### Current capability and step-budget interpretation

The protected runtime fragment explicitly reports the current Run step-budget
mode, finite limit and remaining steps; unlimited limits have no numeric ceiling
or remaining count. Native delegation identifies its run tool only when present
in the frozen menu and reports its default unlimited step policy. Adapter budget
0 means unlimited, not a disabled delegation capability. Trusted finite overrides
remain unchanged and are not inferred from the default policy.

Work-target count describes only the optional target registry. An empty registry
does not invalidate the independently reported owned workspace, execution backend
or tool menu. Historical tool refusals describe the original call and capability
revision; they cannot establish a current session-wide disable. Current facts
remain facts-only, do not grant authority, and do not replace actual admission.
All changing facts remain after the unchanged transcript prefix (Spec021).

### Current Task work-plan ownership

The runtime `workPlan` projection is scoped to the current Run Task, consistently
with the structured plan context and staged tool advertisement. A selected plan
owned by another Task is historical Session state, not the new Task's active or
blocked plan; omit it from the current workPlan field without deleting, resuming
or reassigning it. A matching Task plan remains visible. A taskless Session or
untracked plan retains the existing unscoped behavior. The full history and
native query tools retain the previous plan for explicit inspection. This changes
no plan ownership, task admission, activation or automatic model dispatch.

## Coding admission instruction invariant

Every Agent request discovers applicable project instruction fragments through the
shared cached instruction graph, independently of UI preparation. Root, current
working directory and explicit target determine scope. A workspace change cannot
leave the old configured target suppressing the new workspace's rules. Instructions
remain attributable request-only fragments; they are not copied into conversation
history or the generic coding system prompt. UI and native callers share discovery.

Agent start owns the request-only coding instruction projection for a Session
with code capability. GUI and CLI message preparation cannot be prerequisites
for this invariant: raw programmatic starts also receive the complete current
coding instructions and tool protocol before model dispatch. Existing tagged
surface instructions retain caller target notes, use one runtime tool instruction
owner, and are rebuilt against the effective execution Session. Empty coding
instructions or multiple runtime tool instruction owners refuse admission.
Persistent history and caller-owned message objects remain unchanged. The same
owner is refreshed on follow-up turns so tool capability changes cannot leave
an obsolete textual tool contract. This does not claim that instructions alone
establish successful implementation; actual writes, tests and delivery remain
separate evidence.

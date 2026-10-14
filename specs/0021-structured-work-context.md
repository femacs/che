# Structured Work Context And Scoped Instructions

Status: implemented baseline; budget self-awareness refinement planned
Date: 2026-09-07
Roadmap: coding reliability M13

## Goal

Keep long-running work coherent across model turns, context compaction and
restart without turning the prompt into an unbounded concatenated document.
The runtime stores typed context fragments and short-lived working notes with
explicit authority, provenance and scope. Provider messages and UI text are
projections over that state.

## Boundaries

This contract does not replace:

- the transcript, which remains the complete conversation record;
- `che-memory-item`, which remains attributable long-term memory;
- session scratch files, which remain temporary arbitrary artifacts;
- `che-task`, which remains schedulable work lifecycle;
- `che-work-plan`, which owns ordered TODO state.

A working note records what the current task must remember. It is evidence or
working state, never an instruction merely because an Agent wrote it.

Verification follows the explicit task criteria. Use the smallest deterministic
check that covers the changed behavior, or an authorized live probe for required
runtime behavior. Report evidence limits for unavailable nonessential facts
instead of expanding inspection. Stop verification when the criteria are met;
inspect implementation when observed behavior needs diagnosis. This does not
authorize extra effects, relax acceptance criteria, or treat unavailable required
evidence as a pass.

Explicit user acceptance criteria define goal scope. Failure causality and scope
are distinct: pre-existing behavior in the authorized target that violates those
criteria remains in scope. Agent notes and individual review findings cannot
weaken the criteria or their regression assertions. Unrelated failures remain
report-only; this rule grants no additional mutation authority.

## Context Fragment Contract

`che-context-fragment` has one unversioned closed shape containing:

- stable ID and content digest;
- kind: `system`, `instruction`, `objective`, `working-note`, `history`,
  `code`, `tool-schema`, `runtime-fact`, `verification` or `artifact`;
- authority: `system`, `user`, `project`, `runtime`, `agent` or `untrusted`;
- source kind, source ID, optional canonical path and source range;
- scope and scope ID;
- priority, residency and budget policy;
- typed payload plus bounded metadata;
- creation/update time and active, superseded or archived status.

`che-context-bundle` contains the target session, turn, task, project, path,
active profile and active work-target identities, the ordered selected
fragments, omitted-fragment diagnostics, token measurements and a deterministic
bundle digest.

The runtime keeps standing-context fragments separate. Transcript history and
the current objective remain typed `che-message` records; native tool schemas
remain structured request options. A transport adapter may serialize fragments
to provider messages only after scope filtering, authority ordering, budget
selection and diagnostics have completed. A serializer must preserve source
labels and cannot merge an Agent note into an instruction message.

Request serialization keeps standing instructions after the leading system
messages and before transcript history. Runtime-authority fragments (including
current step, intervention, Goal and Plan state) go after the complete history,
before request reminders. Their authority and source labels remain unchanged.
Changing runtime facts must not rewrite or precede the reusable history prefix.
Context budgeting includes both placements; compaction and genuine standing
instruction or tool-menu changes may still invalidate that prefix.

## Scope Contract

Supported scopes are:

| Scope | Match |
|---|---|
| `global` | every request |
| `project` | one canonical project root |
| `directory` | canonical path is inside one directory subtree |
| `path` | one exact canonical path |
| `profile` | one active Agent profile ID |
| `work-target` | one active registered work-target ID |
| `session` | one session ID |
| `turn` | one session and turn ID |
| `task` | one task ID |
| `child-task` | one child task and its declared descendants |

Path matching resolves existing symlinks before comparison. A missing target
uses its canonical existing parent plus basename. Project and personal/global
sources stay distinct in provenance even when both apply. Scope mismatch is an
omission with a reason, not silent deletion.

Ordering is deterministic:

1. authority;
2. scope specificity;
3. project directory depth for project instructions;
4. explicit priority;
5. source order and stable ID.

Higher precedence does not erase lower precedence. Conflicting or shadowed
fragments remain inspectable and are reported in bundle diagnostics.
After scope filtering and deterministic ordering, an exact repeated fragment is
referenced once per normalized scope and fragment digest. The highest-ranked
representative remains selected; every duplicate remains inspectable as an
omission with its retained fragment ID. Equal text from different attributable
sources has a different fragment digest and is never collapsed.

## Project Instruction Graph

`che-project` discovers shared user instruction sources, the optional application
global AGENTS source, followed by project
instruction files from filesystem root to the target path. At each directory,
the first existing name in the explicit priority list is selected: AGENTS.md,
AGENTS.MD, agents.md, CLAUDE.md, CLAUDE.MD, claude.md. These are supported source
names for one instruction graph, not schema guessing or a second prompt authority.
Each selected file becomes a separate instruction fragment whose directory
defines a subtree scope. A co-located CLAUDE file does not duplicate an AGENTS
source; explicit includes remain the way to compose additional instructions.
Fragment identity includes its normalized scope, so discovering one physical
source cannot suppress another valid logical placement before scope filtering.

Shared user sources default to `~/.agents/AGENTS.md` and
`~/.config/che.md`. They are explicit configured files, not a recursive
scan of user configuration. Existing sources are canonicalized and deduplicated
with the application-global source and ancestors. They carry user authority and
global scope even outside the project tree; project sources retain their own
directory scope and project authority. All use the same graph, byte/file budget,
source annotations and cache invalidation. An absent optional source is omitted;
an existing unreadable source must not silently disappear. Shared sources do not
change the trusted project root or authorize effects. Ordinary Markdown links
are instructions for the Agent, not automatic dependency traversal.

At native coding admission, an absent caller and Session profile selects the
built-in `code` profile. Explicit caller and Session profiles take precedence;
ordinary noncoding sessions retain their existing selection. Staging narrows the
advertised menu, never grants tools excluded by Session policy. Core file edits
and typed process calls remain available without requiring a plan; optional
capabilities remain discoverable through normal capability activation.

Native tool descriptions must distinguish a built-in function menu from installed
external command capabilities. `process_run` can invoke installed executables with
literal argv, within normal effect/approval/backend policy. An absent specialized
function is not evidence that an authorized operation is impossible. The Agent
may discover an executable or read its help through typed processes; inability,
denial and missing installation remain observable results, not guessed capability.

An AGENTS file may declare dependencies with a hidden JSON directive:

```markdown
<!-- che-agents: {"include":[".agents/00-entry/current.md"]} -->
```

An owned worktree preserves the source project's instruction ancestry. The
Session-owned active/dirty workspace record supplies the source root and worktree
path; it is not a filesystem sandbox. Source ancestors apply to the worktree
root, and source-local directories map to corresponding worktree directories.
At each mapped directory the normal filename priority applies; for the same
filename the worktree version wins. Provenance retains the actual source path.
Foreign, released or nonmatching records cannot supply this mapping. Mapping
and source changes invalidate the same instruction graph cache.

Instruction reading and programming effects are separate policies. Loading a
rule outside the worktree grants no file-write, process or network authority.
Includes are relative to the declaring file unless project-root relative paths
begin with `/`. Project-local includes resolve inside their project root;
an ancestor rule may include files inside its own declaring directory tree.
Dependencies of source-local rules use an existing worktree counterpart before
the source copy. This explicit read authority does not widen the rule's logical
scope. Containment is checked after symlink resolution. Included
files inherit the declaring fragment's scope, authority and priority but keep their own
source path, digest and parent edge. Includes cannot grant wider scope.

The loader enforces:

- canonical-path containment and symlink-escape refusal;
- cycle detection with a visible diagnostic;
- maximum depth 8;
- maximum 64 source files;
- maximum 256 KiB source bytes before normal context budgeting;
- one read per unique digest during a bundle build;
- cache invalidation on source set, file modification stamp or graph
  configuration change; explicit cache clear handles preserved timestamps.

Unsupported or malformed directives leave the ordinary Markdown content
available as instructions but do not load dependencies. A dependency failure
is visible and cannot make a successfully read parent disappear.

## Working Note Contract

`che-work-note` has one unversioned closed shape containing:

- stable ID, key and revision;
- kind: `fact`, `decision`, `constraint`, `hypothesis`, `artifact`, `blocker`,
  `next-step` or `note`;
- typed JSON-safe value and optional bounded display text;
- tags and related IDs;
- session, task and optional path scope;
- source kind and source ID;
- confidence and verification state;
- active, resolved, superseded or archived status;
- timestamps and bounded metadata.

The store is session-owned, atomic and structurally exact. It maintains indexes
for `(scope, key)`, kind and tag. Upsert requires the observed revision when a
key already exists; stale updates fail with the current revision. Superseding
preserves both IDs. Delete and archive are explicit and emit events.

Prompt projection contains only applicable active notes. It favors objective
support, unresolved blockers, accepted decisions and next steps. Hypotheses are
labelled as unverified. Full note history is queried on demand instead of being
injected every turn.

## Budget And Resident Context Contract

"Budget" names two independent limits and they must never share a status field:

- the **step budget** limits model/tool turns in one Agent run. Spec 038 and
  `che-agent-budget` own it. The final permitted step withdraws tools and asks
  for a bounded handoff containing completed work, remaining work and the next
  action; exhaustion is not reported as Goal completion or task failure;
- the **context budget** is the exact model window available to one request.
  `che-context-budget` owns provider/model capacity, usable capacity, measured
  usage, remaining tokens, protected usage/cap, compactable usage and the
  compaction threshold.

The protected `session-runtime` fragment exposes the frozen concrete model,
model window, usable capacity, estimated used/remaining tokens, compaction
threshold and whether a compaction is pending. Values are labelled estimates
when provider tokenization is unavailable. A provider-reported usage record and
the local estimate remain separate facts. An unknown model window fails exact
budget qualification; it is not replaced by an unlabeled guess.

Resident instruction spans use one stable syntax:

```markdown
<!-- chat:resident -->
This whole block is protected.
<!-- chat:end -->

## Protected Section <!-- chat:resident -->

One protected line. <!-- chat:resident -->
```

A configured exact heading name may also declare a resident section. Natural
language that merely asks to remain resident has no mechanical effect unless it
matches such a configured heading; this keeps selection deterministic.

Resident declarations are bounded. They are selected in document order up to
`che-context-protected-max-ratio`; after the first block that does not fit, that
block and all later resident declarations are demoted to compactable and a
visible diagnostic names the overflow and remedy. No declaration can consume the
working region or silently displace higher-authority system content. The same
policy is applied after AGENTS dependency resolution, so include expansion cannot
bypass the cap.

Compaction acts only on fragment classes whose budget policy permits it. Before a
compaction commits, Spec 027 writes an immutable structured snapshot and indexes
it by session, topic, turn, source message range and time. The Agent receives a
small permanent capability note explaining how to query session history,
user-input records, snapshots, work notes, session scratch and shared knowledge;
the stores themselves are never injected wholesale.

Runtime identity snapshots retain a native child's declared parent Task as an
immutable relationship. A foreign parent Task is valid only when its ID equals
the child's `parentTaskId` and its owning Session equals the child's explicit
parent Session. Active Tasks, Plan Tasks, waiter Tasks and authorization Tasks
remain local to the child; a parent relationship does not grant those roles or
inherit authority. Missing or changed parent ownership fails identity verification.
Native in-process delegation starts a tracked Agent Task in the child Session.
That local Task is parented to the adapter Task owned by the parent Session; the
adapter and local Run retain separate lifecycle identities. Background-process
awaits suspend only the local Task, never the adapter or the parent foreground
Task. Registration must precede model work so normal child tools can use durable
nonblocking await rather than spending model requests on status polling.

Spec 026 projects this same budget state as a compact percentage plus bounded
details in the input work shelf. Spec 047 lets the user edit personalization and
general rule fragments, but both continue through this context authority/scope
graph and cannot become a second prompt-concatenation path.

The UI projection reads only `contextBudgetSnapshot` from session metadata. The
strict single-shape snapshot is written at the final request boundary and revised
when normalized provider usage arrives. It stores local estimate and reported
input/output separately, excludes raw provider data, survives restart and emits
one content-free `context-budget-updated` event. Rendering never scans transcript,
project files or provider configuration.

## Receipt-calibrated request estimates

Request budgeting applies a conservative estimate multiplier learned from this
Session's actual provider input usage for the exact provider/model identity.
The local estimate remains an estimate; provider input/output remain separate
receipt facts. Calibration makes no model or network request and reads only
bounded Session metadata. It cannot alter standing rules, tool availability,
context-window selection or durable transcript content.

`contextBudgetCalibration` has provider/model identity, scale, requestScale and
requestEstimate. Each final request records the multiplier actually used with
its estimated total. A corresponding input receipt raises scale to at least
requestScale multiplied by input/requestEstimate; scale is never below1 and
never reduced by a lighter response. Repeated usage events for that request use
its captured requestScale, so duplicate receipts cannot compound calibration.
No positive estimate/input means no calibration update. Provider/model changes
start a separate identity rather than reusing another model's multiplier.
The record survives restart with Session metadata. When a calibration record is
absent, a matching existing provider-reported snapshot supplies an initial ratio.
All values remain content-free; no credentials, prompts or raw response data.

Spec 059 replaces this snapshot's persistence ordering: measurements prepare
against the owned candidate head and metadata plus the update event publish only
after asynchronous commit ACK. Provider usage may extend a pending measurement;
it must not be silently lost before that measurement commits. Transport waits for
snapshot and observer controls before dispatch. Snapshot measurement revisions,
all value/shape validation, budget thresholds and content-free UI projection are
unchanged. A returned measurement draft is not the committed UI snapshot.

## Compaction And Recovery

Native delegated Task text is authored by another agent, not a new human
instruction. Its message retains delegation provenance and identifies this
lower authority explicitly. Neither creator nor child may invent exceptions to
standing user/project constraints. A signed-commit requirement includes temporary
fixtures; missing signing stops the commit, rather than disabling signing. This
does not transfer approvals, authorization receipts or workspace ownership and
does not copy arbitrary parent transcript content into fresh children.

Each request emits the selected bundle identity and rebuilds the active work
slice from durable typed state, not from summary wording. Existing transcript
compaction continues to own conversation summaries. The following cannot be
lost merely because history was compacted:

- current objective and user constraints;
  request preparation retains the exact latest user message even after a long
  tool sequence or a durable summary covering it. Summary text never replaces
  this authority. It appears once, in conversation order. If mandatory context
  cannot fit, the final request budget refuses dispatch instead of dropping it;
- active project instructions and resident spans;
- unresolved blockers;
- accepted decisions and next step;
- verification state needed to avoid a false completion claim.

The current plan item joins this projection when Spec 022 is implemented.

Restart loads the work-context schema without starting tasks or processes.
Malformed future schemas fail before rewrite. Missing state means an empty work
context and does not alter an old session.

## Public Operations

- build and inspect a context bundle;
- explain why a fragment was selected or omitted by status, scope or budget;
- list/query/get/upsert/resolve/supersede/archive/delete work notes;
- list the project instruction graph and its diagnostics;
- project the bounded active work slice for one Agent turn.

## Events And Trace

Events include aggregate bundle build, instruction graph diagnostics and note
lifecycle/conflict transitions. Per-fragment selection and omission reasons
remain on the inspectable bundle. Payloads contain IDs, scope, digest, status,
counts and bounded reasons, never complete prompts or sensitive note values.

Trace reports candidate/selected/token counts, scope refusals, dependency
cycles, truncations and note query/hit/conflict counts.

## Acceptance

- the scope corpus selects every applicable AGENTS source and no sibling or
  unrelated project source;
- include cycles, traversal and symlink escape are refused deterministically;
- Agent notes cannot obtain instruction authority;
- stale note revisions are refused without changing durable bytes;
- blocker, decision and next-step notes survive compaction and restart;
- code context and every applicable project instruction remain separately
  attributable until request projection;
- every selected and omitted fragment has an inspectable reason;
- an exact repeated scope/digest is rendered and budgeted once while distinct
  attributable sources remain separate;
- 8K, 32K and 128K bundle selection is deterministic and bounded;
- exact model window, used, remaining, protected cap and compaction state are
  visible to the current Agent without exposing unrelated session data;
- resident block, section and line markers survive projection until their cap,
  and overflow is deterministic, diagnosed and compactable;
- two compactions create two immutable recall snapshots and do not enlarge the
  resident prompt projection;
- canonical tests pass with zero unexpected results.

Calibration and its corresponding measurement are one detached metadata candidate.
Neither changes the canonical Session before commit acknowledgement and publication
verification. Queued measurements derive calibration from the owned candidate head;
a later pending measurement cannot invalidate its predecessor's live-source check.

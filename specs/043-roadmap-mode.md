# Roadmap Long-Horizon Mode

Status: accepted design; implementation deferred (M27.0 design complete, runtime not started)
Date: 2026-09-11
Priority: P2
Roadmap: M27
Depends on: Specs 009, 016, 018, 019, 021, 022, 026, 027, 038, 039, 040 and 042

## Goal

Provide a durable long-horizon mode for work that spans many Goals, plans,
runtime tasks, sessions, context compactions and restarts. Roadmap mode keeps the
program's direction, current horizon, admitted requirements and evidence coherent
without making one prompt or one Agent run the owner of the program.

Roadmap begins after the completed P1 readiness gate. It is introduced through
bounded vertical stages and does not become the default until deterministic
replay, shadow use and a real multi-milestone program have each supplied their
own evidence.

## No Fast Acceptance Claim

Roadmap is a longitudinal control system. A short model call, one passing fixture
or one successful restart cannot prove that requirements will remain coherent
over weeks of replanning. Acceptance therefore has four distinct meanings:

1. a module gate proves one local invariant deterministically;
2. a composition gate proves that authoritative owners agree at a boundary;
3. a replay or fault-injection gate proves recovery without duplicate effects;
4. a longitudinal use record supplies evidence about drift, usability and
   operational behavior over real elapsed work.

Only the first three can be completed quickly. The fourth is accumulated after
delivery and may reveal corrections. Documentation and UI must never summarize
the first three as proof of long-term production behavior.

## Layering

The layers are intentionally different:

| Layer | Owns | Does not own |
|---|---|---|
| Roadmap | long-term objective, milestones, horizons, priorities, admitted backlog and program evidence | file edits, process handles or one model loop |
| Goal | one durable objective and its success/stopping evidence | ordered implementation steps |
| Work plan / TODO | one replaceable execution path toward a Goal | the Goal's completion definition |
| Runtime task | one schedulable execution unit and its lifecycle | long-term product intent |
| Work note | bounded facts, decisions, blockers and next steps | authority or lifecycle |

A Roadmap references these records by stable typed identity and observed revision
or digest. It never copies their full bodies into a parallel store or flattens
their states into one status field. Roadmap may select work; it cannot directly
execute a tool, mutate a repository or manufacture owner evidence.

## Domain Authority And Storage

The authoritative Roadmap source is one append-only transition journal per
Roadmap. Each committed transition has a stable operation ID, expected aggregate
revision, resulting aggregate revision, actor/source reference, timestamp,
transition kind, bounded typed change, causal references and record digest.

The journal is distinct from the session wire:

- the Roadmap journal owns domain history and can rebuild current Roadmap state;
- a current-state snapshot and catalog index are replaceable read models;
- session wire records bounded lifecycle and correlation facts for replay and
  Trace, but cannot rebuild or mutate Roadmap state by itself;
- diagnostics record parser, storage and runtime health, not domain decisions;
- complete messages, prompts, file bodies and process output stay with their
  existing owners and are never copied into the Roadmap journal.

Mutation holds the Roadmap journal lock, verifies the expected aggregate revision,
checks the operation ID for exact idempotent replay, validates every affected
entity revision and dependency, appends one complete record, then refreshes the
replaceable snapshot and index. A stale revision, operation-ID collision, invalid
transition or failed append changes no authoritative state. Recovery ignores only
an unterminated final line; malformed complete or interior records fail read-only.

An accepted journal record also carries a deterministic projection-event ID. The
wire projector writes that event only after the domain append commits and records
a replaceable per-session projection watermark. Restart backfills committed journal
records after the watermark, while wire idempotency suppresses duplicates. A wire,
snapshot or index failure therefore cannot roll back a committed domain transition
or make it disappear permanently from audit. Refused operations have no domain
transition; their bounded refusal event and any persistence failure remain explicit
diagnostic facts.

Snapshots are optimization checkpoints, not a second truth. A snapshot names the
exact journal sequence and digest it materializes. A missing, stale or malformed
snapshot is rebuilt from the journal. Rotation may archive immutable journal
segments only after a verified snapshot covers them; it never deletes unresolved
history or silently truncates domain facts.

## Durable Contract

`chat-roadmap` has one unversioned closed shape containing at least:

```text
id, revision, title
objective, success-criteria, constraints, non-goals
owner-kind(session|group), owner-id, member-session-ids
status(draft|active|paused|blocked|needs-attention|completed|cancelled)
milestone-ids, horizon-ids, phase-slice-ids
intake-refs, backlog-refs, goal-refs, next-goal-ref
budget-policy, risk-register, evidence-refs
current-milestone-id, current-horizon-id
created-at, updated-at, paused-at, blocked-at, attention-at, completed-at
blocker-reason, unblock-condition, attention-reason, metadata
```

Every cross-owner reference is a `chat-roadmap-ref` containing owner kind,
stable ID, observed revision or immutable digest when the owner supplies one,
relationship kind and optional required flag. A bare copied title, status or
evidence string is not a reference. Dereferencing revalidates owner, scope and
revision; stale or unavailable required references block the dependent transition
instead of being trusted from the snapshot.

Each `chat-roadmap-milestone` contains stable ID and revision, objective,
priority, dependency IDs, acceptance criteria, required typed Goal references,
status, evidence references and bounded schedule metadata. Dependencies form an
acyclic graph. A milestone may not complete while a required dependency or Goal
is incomplete, an acceptance criterion lacks current evidence, or a referenced
owner revision has changed since validation.

`chat-roadmap-horizon` is a bounded planning window, not a date promise. It owns
selected milestone IDs, work-in-progress limits, budget allocation and an exact
review trigger for `now`, `next` or `later`. Only one horizon is current. Only the
current horizon is projected into routine model context.

`chat-roadmap-phase-slice` binds one immutable selection manifest of admitted
requirement references and acceptance criteria to one proposed next Goal. It
stores selection reasons and omissions but no copied request bodies. Activation
revalidates the manifest so omitted, duplicated, reopened or newly invented scope
fails before a Goal can run.

Group ownership is a valid future schema shape but cannot activate until the
group owner from Spec 034 is available and authorization succeeds. The first M27
runtime supports session ownership and fails closed for unavailable owner kinds;
it does not create a pretend group store.

## Lifecycle

- `draft -> active` requires a non-empty objective, acceptance criteria, a valid
  session owner and at least one milestone or explicit discovery milestone.
- `active -> paused` is a user or authorized program-control operation. No new
  Goal or runtime task starts while paused.
- `active -> blocked` requires a blocker and actionable unblock condition.
- `active -> needs-attention` records a budget, stale-reference, ambiguous-effect
  or policy condition that needs an explicit decision. It starts no new work.
- `paused|blocked|needs-attention -> active` creates a new revision after the
  corresponding resume, unblock or budget/reference decision validates.
- `active -> completed` requires every required milestone complete and a final
  acceptance aggregation over freshly resolved evidence references.
- `* -> cancelled` is terminal and preserves the record.

`completed` and `cancelled` are terminal. No restart changes lifecycle state or
starts a model, process, Goal or task. A malformed or unknown future schema fails
read-only. Roadmap recovery never infers completion from assistant prose, a task
ending, a plan ending, a commit existing or a stale snapshot.

## Requirement Admission

Every user request first enters the Spec 027 admission ledger. While a Roadmap is
running:

- urgent safety correction, explicit stop or explicit preemption may interrupt at
  the next allowed Spec 039 boundary;
- an ordinary new requirement is recorded, classified and linked by intake
  reference, then the current atomic item continues;
- duplicate or superseding requirements keep source links and revision history;
- admission may place work in the current Goal, a later milestone, the backlog,
  an inline answer or no-work state;
- the Agent may recommend priority but cannot silently change user-owned
  objective, success criteria or constraints.

This prevents new input from being forgotten without forcing every new thought to
restart the current implementation. One intake can be dispatched at most once for
one phase slice. Reconciliation records completed, superseded, cancelled,
rejected or deliberately deferred status before Roadmap completion.

## Validated Long-Running Use Case

A real program may begin as one Goal, accumulate many requirements, finish some
foundational stages, revise designs, defer large ideas and eventually become too
long to serve as one executable instruction. Roadmap must preserve that history
without keeping the whole text resident or asking a person to reconstruct it.

Every admitted requirement therefore keeps an independent authoritative intake
status. A phase slice selects a bounded set of references plus acceptance
criteria; it never copies the complete Roadmap. Completed requirements retain
immutable evidence references. Superseded wording retains its source and
replacement link. Deferred requirements remain visible but cannot enter the
current Goal unless a revisioned admission transition selects them.

The system materializes four views from the same records:

1. **program view**: all milestones, phases, statuses, dependencies and evidence;
2. **current horizon**: bounded current and next work plus blockers and risks;
3. **next Goal**: one copy-ready objective containing only the selected phase,
   unchanged governing constraints and exact acceptance conditions;
4. **handoff**: completed evidence, current state, remaining work and the precise
   continuation point after pause, restart or context compaction.

Generating a next Goal is deterministic composition followed by optional model
wording. The model may improve prose, but it cannot silently add scope, reopen
completed work, omit admitted current requirements or weaken acceptance. The
deterministic source manifest is the activation authority, and the generated
Goal contains exactly the unfinished current slice.

## Adaptive Planning

Roadmap review occurs on an explicit trigger: milestone completion, blocker,
budget threshold, material new requirement, changed acceptance evidence, anomaly
threshold or user request. Review may replace a work plan, reorder unstarted
milestones or propose a new Goal. It cannot rewrite completed evidence, mutate an
active side effect or lower acceptance criteria.

Each replan commits a typed diff containing reason, old/new aggregate revision,
affected entity revisions, requirement source references, retained evidence,
changed dependencies, changed priority and newly invalidated assumptions. A
free-form model plan is only a proposal until this transition validates.

## Budgets And Context

Roadmap budgets are program controls and remain distinct from Agent-step and
model-context budgets:

- an Agent step budget limits one run and ends with a handoff;
- a context budget limits one request projection and triggers compaction;
- a Roadmap work budget limits admitted runtime work by configured units such as
  task count, model attempts, tool calls, wall-clock allowance or user quota;
- reaching a Roadmap threshold enters `needs-attention` or pauses admission; it
  never fabricates completion.

Routine projection includes only Roadmap identity/revision, objective digest,
current horizon, active milestone/Goal/plan references, unresolved blockers,
recent admitted requirements, budget state and query capability. Full history,
later horizons and completed detail remain queryable by indexed operations. Every
projection stores a bounded manifest of selected and omitted references, reason,
byte/token estimate and source revision so context drift can be diagnosed.

## Observability Contract

Every accepted or refused Roadmap operation is diagnosable without storing user
message bodies. Correlation follows this chain when available:

```text
roadmap -> horizon -> milestone -> phase slice -> intake -> Goal -> plan item
        -> runtime task -> execution/tool attempt -> evidence -> session/turn
```

The Roadmap wire vocabulary includes creation, activation, transition refusal,
milestone and horizon changes, admission linkage, phase-slice activation,
reference invalidation, budget threshold, replan proposal/commit/refusal,
recovery, snapshot rebuild and completion aggregation. Each event contains stable
IDs, old/new revisions, decision/reason code, counts, digests and durations only.
Every new type must be explicitly handled or ignored by the UI and covered by the
event-completeness test in the same stage. Accepted transition events are replayed
from deterministic journal event IDs and a projection watermark, so a projector
crash cannot create an audit gap or a duplicate semantic event.

Diagnostics distinguish storage corruption, unsupported schema, lock/CAS conflict,
resolver failure, stale evidence, projection overflow, scheduler refusal and
adapter failure. They include no credential, prompt, source body or unbounded tool
output. Repeated identical failures carry a fingerprint and count rather than
duplicating large text.

Stage reviews derive, when available, development and acceptance token/time cost,
model and tool attempts, waiting time, restart/replan counts, requirement churn,
duplicate-dispatch refusals, stale-reference refusals, projection size, journal
and artifact bytes, defects found and evidence gained. Unknown counters remain
unknown. Model/API probes are never run merely to increase a pass count.

Retention is owner-specific. Domain transitions and evidence links are retained
for the Roadmap lifetime; replaceable snapshots and indexes may be rebuilt;
execution output follows its existing quota; wire and diagnostics follow Specs
009 and 019. A stage may not add an unbounded body to obtain better diagnostics.

## UI And Commands

The input work shelf gains a Roadmap provider. Its collapsed row shows status,
current milestone and progress. The expanded view shows current horizon,
milestones, linked Goals, blockers, recent intake and evidence without embedding
an editable form in the transcript.

Public operations include create, inspect, activate, pause, resume, block,
cancel, review, admit, reprioritize-unstarted, set-horizon and complete. Slash and
Emacs commands use the same operations and events. A full Roadmap view supports
historical revisions, source-manifest inspection and evidence navigation. UI
rendering performs no journal scan, owner resolution or synchronous filesystem
work.

## Construction

The normative implementation sequence is maintained in
`.agents/10-active/roadmap-mode-plan.md`:

1. M27.0 freezes this architecture, observability, evidence and validation plan.
2. M27.1 implements the pure schema, DAG and lifecycle kernel.
3. M27.2 implements the authoritative journal, CAS and crash recovery.
4. M27.3 resolves typed owner references and evidence freshness.
5. M27.4 composes requirement admission, phase slices and next-Goal manifests.
6. M27.5 adds deterministic horizon selection, budgets and replanning.
7. M27.6 adds bounded context and query projections.
8. M27.7 adds public operations, work shelf and complete views.
9. M27.8 proves restart, compaction and intervention composition by replay and
   fault injection.
10. M27.9 runs shadow use, then one controlled multi-milestone longitudinal
    program and feeds observed defects back through deterministic regressions.

No stage begins because a previous stage merely has code. Its focused gate,
state/log invariant review, signed commit and push must complete first. External
model validation is unnecessary before M27.9 unless a concrete provider boundary
is under test.

## Acceptance

Deterministic and composition gates must prove:

- illegal transitions, stale revisions, operation collisions, cycles and invalid
  owners change no durable bytes;
- an exact operation retry commits once and returns the same result;
- restart after every journal/snapshot boundary yields one authoritative state
  and starts zero work;
- a Roadmap with three dependent milestones survives two compactions and two
  restarts with identical IDs, revisions, links and current horizon;
- five ordinary mid-run requirements are admitted without interrupting the active
  atomic task, remain individually traceable and are dispatched once each;
- urgent preemption stops at the defined intervention boundary and does not lose
  the current tool outcome;
- replacing a work plan leaves Goal and Roadmap acceptance criteria unchanged;
- no milestone completes from assistant prose, task termination, plan completion
  or stale evidence;
- paused, blocked and needs-attention states start zero new tasks until an explicit
  valid transition;
- routine projection stays within its category budget as completed history grows
  by at least 1,000 transitions;
- shelf, full view, public API, journal replay and restart snapshot report the same
  authoritative revision;
- a generated next Goal has a machine-checkable source manifest, so omitted,
  duplicated, reopened or newly invented requirements fail before activation.

Longitudinal evidence must then show:

- one real program executes multiple Goals and plan revisions, recovers after a
  restart, and completes only after required evidence aggregation;
- at least 30 requirement additions cross three phase slices and two Goal rewrites
  while completed, deferred, blocked and superseded states remain distinct;
- periodic stage reviews compare predicted and observed behavior, record resource
  use and convert every confirmed systemic failure into a retained fixture or an
  explicit design revision;
- unresolved usability, drift or recovery observations remain visible and prevent
  a production-ready claim even when all deterministic tests pass.

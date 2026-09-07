# Roadmap Long-Horizon Mode

Status: accepted design; runtime planned after P1
Date: 2026-09-07
Priority: P2
Roadmap: M27
Depends on: Specs 021, 022, 026, 027, 038, 039, 040 and 042

## Goal

Provide a durable long-horizon mode for work that spans many Goals, plans,
runtime tasks, sessions, context compactions and restarts. Roadmap mode keeps the
program's direction, current horizon, admitted requirements and evidence coherent
without making one prompt or one Agent run the owner of the program.

Roadmap mode begins after the P1 readiness gate. It may be designed and tested in
parallel, but it cannot become the default or divert P1 execution work before P1
acceptance is complete.

## Layering

The layers are intentionally different:

| Layer | Owns | Does not own |
|---|---|---|
| Roadmap | long-term objective, milestones, horizons, priorities, admitted backlog and program evidence | file edits, process handles or one model loop |
| Goal | one durable objective and its success/stopping evidence | ordered implementation steps |
| Work plan / TODO | one replaceable execution path toward a Goal | the Goal's completion definition |
| Runtime task | one schedulable execution unit and its lifecycle | long-term product intent |
| Work note | bounded facts, decisions, blockers and next steps | authority or lifecycle |

A Roadmap references these records by stable ID and observed revision. It never
copies their full bodies into a parallel store or flattens their states into one
status field.

## Durable Contract

`chat-roadmap` schema version 1 contains at least:

```text
schema-version, id, revision, title
objective, success-criteria, constraints, non-goals
owner-kind(session|group), owner-id, member-session-ids
status(draft|active|paused|blocked|completed|cancelled)
milestones, horizons, admitted-intake-ids, backlog-ids
current-milestone-id, current-horizon-id
phase-slice-ids, goal-revision-ids, next-goal-id
budget-policy, risk-register, evidence-ids
created-at, updated-at, paused-at, blocked-at, completed-at
blocker-reason, unblock-condition, metadata
```

Each `chat-roadmap-milestone` contains stable ID and revision, objective,
priority, dependency IDs, acceptance criteria, linked Goal IDs, status, evidence
IDs and bounded schedule metadata. Dependencies form an acyclic graph. A
milestone may not complete while any required Goal is not completed or any
acceptance criterion lacks current evidence.

`chat-roadmap-horizon` is a bounded planning window, not a date promise. It owns
the selected milestones, focus limits and review trigger for `now`, `next` or
`later`. Only the current horizon is projected into routine model context.

## Lifecycle

- `draft -> active` requires a non-empty objective, acceptance criteria and at
  least one milestone or explicit discovery milestone.
- `active -> paused` is a user or authorized program-control operation. No new
  Goal or runtime task starts while paused.
- `active -> blocked` requires a blocker and actionable unblock condition.
- `paused|blocked -> active` creates a new revision and retains all evidence,
  intake and checkpoint links.
- `active -> completed` requires every required milestone complete and a final
  acceptance aggregation over current evidence.
- `* -> cancelled` is terminal and preserves the record.

Restart loads state but starts no model, process or task. A malformed or unknown
future schema fails read-only. Roadmap recovery never infers completion from a
previous assistant message.

## Requirement Admission

Every user request first enters the Spec 027 admission ledger. While a Roadmap is
running:

- urgent safety correction, explicit stop or explicit preemption may interrupt at
  the next allowed boundary;
- an ordinary new requirement is recorded, classified and linked to the Roadmap,
  then the current atomic item continues;
- duplicate or superseding requirements keep source links and revision history;
- admission may place work in the current Goal, a later milestone, the backlog,
  an inline answer or no-work state;
- the Agent may recommend priority but cannot silently change user-owned
  objective, success criteria or constraints.

This prevents new input from being forgotten without forcing every new thought to
restart the current implementation.

## Validated Long-Running Use Case

A real program may begin as one Goal, accumulate many requirements, finish some
foundational stages, revise designs, defer large ideas and eventually become too
long to serve as one executable instruction. Roadmap must preserve that history
without keeping the whole text resident or asking a person to manually reconstruct
what is done.

Every admitted requirement therefore has an independent status and owner link:
`unclassified`, `admitted`, `active`, `completed`, `blocked`, `deferred`,
`superseded` or `rejected`. A phase slice selects a bounded set of admitted
requirements plus acceptance criteria; it never copies the complete Roadmap.
Completed requirements retain immutable evidence. Superseded wording retains its
source and replacement link. Deferred requirements remain visible but cannot enter
the current Goal unless a revisioned admission transition selects them.

The system materializes four different views from the same records:

1. **program view**: all milestones, phases, statuses, dependencies and evidence;
2. **current horizon**: bounded current and next work plus blockers and risks;
3. **next Goal**: one copy-ready objective containing only the selected phase,
   unchanged governing constraints and exact acceptance conditions;
4. **handoff**: completed evidence, current state, remaining work and the precise
   continuation point after pause, restart or context compaction.

Generating a next Goal is deterministic composition followed by optional model
wording. The model may improve prose, but it cannot silently add scope, reopen
completed work, omit admitted current requirements or weaken acceptance.

## Adaptive Planning

Roadmap review occurs on an explicit trigger: milestone completion, blocker,
budget threshold, material new requirement, changed acceptance evidence or user
request. Review may replace a work plan, reorder unstarted milestones or create a
new Goal. It cannot rewrite completed evidence, mutate an active side effect or
lower acceptance criteria.

Each replan emits a typed diff containing reason, old/new revision, affected
milestones, requirement source IDs and retained evidence. A free-form model plan
is only a proposal until this transition validates.

## Budgets And Context

Roadmap budgets are program controls and remain distinct from the Agent step and
model context budgets:

- an Agent step budget limits one run and ends with a handoff;
- a context budget limits one request projection and triggers compaction;
- a Roadmap work budget limits admitted runtime work by configured units such as
  task count, model attempts, wall-clock allowance or user-defined quota;
- reaching a Roadmap threshold pauses admission or enters `needs-attention`; it
  never fabricates completion.

Routine projection includes only Roadmap identity/revision, objective digest,
current horizon, active milestone/Goal/plan, unresolved blockers, recent admitted
requirements and budget state. Full history, later horizons and completed detail
remain queryable by indexed tools.

## UI And Commands

The input work shelf gains a Roadmap provider. Its collapsed row shows status,
current milestone and progress. The expanded view shows current horizon,
milestones, linked Goals, blockers, recent intake and evidence without embedding
an editable form in the transcript.

Public operations include create, inspect, activate, pause, resume, block,
cancel, review, admit, reprioritize-unstarted, set-horizon and complete. Slash and
Emacs commands use the same operations and events. A full Roadmap view supports
historical revisions and evidence navigation.

## Construction

1. Freeze schema, transition table, revision/CAS behavior and event vocabulary.
2. Implement an independent Roadmap store whose records reference existing owner
   IDs rather than duplicating them.
3. Integrate Spec 027 admission and immutable source links.
4. Add bounded context projection and on-demand queries.
5. Add shelf and full-view projections over the same records.
6. Add restart, compaction, pause/block/resume and replan replays.
7. Run a representative multi-milestone live program only after deterministic
   state-machine and replay gates pass.

## Acceptance

- a Roadmap with three dependent milestones survives two compactions and two
  restarts with identical IDs, revisions, links and current horizon;
- five ordinary mid-run requirements are admitted without interrupting the active
  atomic task, remain individually traceable and are later dispatched once each;
- urgent preemption stops at the defined intervention boundary and does not lose
  the current tool outcome;
- replacing a work plan leaves the Goal and Roadmap acceptance criteria unchanged;
- no milestone completes from assistant prose, task termination or stale evidence;
- pause and blocked states start zero new tasks until an explicit valid resume;
- routine Roadmap projection stays within its category budget as completed history
  grows by 1,000 records;
- shelf, full view, public API and restart replay report the same authoritative
  state;
- one real program executes multiple Goals and plan revisions, recovers after a
  restart, and completes only after all required evidence is aggregated.
- a long-running program admits at least 30 requirement additions across three
  phase slices, preserves completed/deferred/superseded distinctions through two
  Goal rewrites and produces a bounded next Goal containing exactly the unfinished
  current slice;
- a generated next Goal has a machine-checkable source manifest, so omitted,
  duplicated, reopened or newly invented requirements fail before activation.

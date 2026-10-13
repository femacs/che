# Durable Work Plans And Native Progress UI

Status: implemented
Date: 2026-08-28
Roadmap: coding reliability M14

## Goal

Give substantial coding work an explicit, durable TODO plan that constrains the
Agent loop, preserves progress across compaction and restart, and communicates
current state without destabilizing the chat input surface.

## Boundaries

A `che-task` answers "what schedulable unit of work exists and is it running?"
A `che-work-plan` answers "which ordered steps remain inside that task and
what evidence completes each step?" A work note stores task knowledge. None of
these contracts duplicates the others.

The UI owns fold state and rendering only. Runtime state remains authoritative.

A Session's current Plan is not automatically a new Task's Plan. Task admission
and closeout may use it only when its foreground Task ID matches that Task, or
when the Plan has no assigned Task yet. A Plan assigned to another Task remains
owned by that Task. An explicitly declared Plan ID must resolve in the owning
Session and satisfy the same ownership rule; a missing or foreign binding fails
closeout instead of substituting another Plan. Same-Task continuation and an
unassigned pre-admission Plan retain the usual completion barrier.

The optional Plan ID captured in a Task closeout declaration is immutable
admission evidence, not a mutable alias for the Session's selected Plan. Creating
a later Plan for that Task does not rewrite the declaration. Terminal closeout
must validate the declared binding first and then inspect every retained Plan
explicitly owned by that Task, including Plans created after admission and Plans
that are no longer selected. The applicable unassigned admission/current Plan
also retains its barrier. A completed older Plan cannot satisfy the condition
while another owned Plan remains unfinished. Other Tasks' Plans neither satisfy
nor block this Task's condition. Successful closure records evidence for the
whole inspected set; missing or foreign declared bindings still fail closed.

During an active execution context, mutations of an assigned Plan must match
the current Task. Refuse a foreign Task before evidence resolution or journal
reads, naming both Tasks and explaining that replacing evidence cannot transfer
ownership. Explicit reads by Plan ID retain historical Plan visibility. A default read
without an ID selects only an unassigned Plan or the current Task's Plan; a
foreign selection reports that no current-Task Plan exists and explains the
creation path instead of presenting it as this Task's active work. Manual operations
without a current execution Task and unassigned Plans retain their normal gates.

## Plan Contract

The sole unversioned `che-work-plan` record contains:

- stable ID and optimistic revision;
- session and foreground task ID;
- objective and mode: `auto`, `required` or `off`;
- status: `active`, `completed`, `blocked` or `cancelled`;
- ordered plan items;
- creation, update and completion timestamps;
- bounded metadata.

The sole unversioned `che-work-plan-item` record contains:

- stable item ID, title and order;
- status: `pending`, `in-progress`, `completed`, `blocked` or `skipped`;
- dependency item IDs;
- bounded acceptance description;
- evidence IDs;
- start/completion timestamps and bounded blocker reason;
- bounded metadata.

Invariants:

- one plan has at most one `in-progress` item;
- dependencies must exist and form a DAG;
- an item cannot start before every non-skipped dependency completes;
- completed requires at least one resolvable evidence ID;
- completing the active item of an active Plan atomically starts the earliest
  dependency-ready pending item, if any, under the same new Plan revision;
- a blocked Plan stays blocked; completion never resumes a blocker or grants
  effects beyond the existing Session, Task or approved Plan authority;
- blocked requires a reason;
- terminal plan status cannot return to active without an explicit new
  revision/resume operation;
- every mutation supplies the observed plan revision; stale writes fail.

## Plan Runtime Boundary

The plan record, staged provider menu, lifecycle tools and read-only Plan Mode
are the complete current planning surface. Tool availability derives from the
current plan lifecycle and approval authority, never from a second plan-policy
mode or a bypass record.

Ordinary coding does not require a TODO plan before its first edit. With no
applicable plan, the initial code menu includes core file mutation, typed process
operations and deterministic verification planning, filtered by the authorized
and disabled tool sets. Tool visibility is separate from ordinary approval and
execution admission. Plan creation remains available when durable dependencies,
control points or distinct acceptance outcomes are useful; it is not an implicit
permission switch. Generic background verification and expensive auxiliary tools
retain their on-demand/typed-handle rules.

`programming_plan_create` atomically starts the earliest dependency-ready item
for ordinary coding. Once an applicable active plan exists, the provider menu
removes creation and exposes its lifecycle instead; mutation remains available
only for its active item. Applicable blocked/paused/terminal plans retain their
existing transition rules. Admission uses the new Task identity before snapshot
capture. A foreign plan with a terminal owner in the same Session remains history
and does not hide core coding tools from a successor. A foreign plan whose owner
is missing, live or another Session retains the ownership barrier. No plan is
stolen, resumed or automatically created. Explicit read-only Plan Mode still
withholds execution operations and enforces its effect boundary. Plans are an
optional work structure, not the default prerequisite for programming.

## Operations And Evidence

The programming profile exposes `programming_plan_create`,
`programming_plan_read`, `programming_plan_list`, `programming_plan_update`,
`programming_plan_transition`, `programming_plan_resume`,
`programming_plan_cancel` and `programming_plan_mode_enter`. A single update
may replace the future pending tail while preserving completed item identity
and evidence. Changing the objective increments the revision and records the
source event.

Evidence IDs refer to existing runtime facts, including:

- file observation or write-set records;
- checkpoint and workspace IDs;
- execution and verification result IDs;
- review finding/resolution IDs;
- child task IDs;
- bounded user confirmation events.

The plan store validates that an evidence ID is syntactically valid and known
to the current session/task before completing an item. It stores IDs, not
copied output.
Successful session-owned tool results expose the persisted post-tool event ID
as `Evidence ID`, including untracked CLI runs. `Progress call ID` addresses
run progress and is not a durable Plan evidence reference. Session persistence
and the existing Session/Task evidence resolver remain the authority; a result
without a Session does not advertise a persistent evidence ID.
A native child whose adapter Task is owned by its parent Session still records
its canonical child Plan owner as `agent_task_id` in tool events, using the same
Session foreground/parent-task projection as Plan creation. `task_id` remains the
tool call ID; it must not substitute for the child Plan owner. A tracked Run uses
its own Task first. Evidence cannot complete a foreign Task's Plan.

### Atomic Completion And Advancement

This replaces the former complete-then-start lifecycle sequence. A completion
request supplies the current revision, active item and known evidence. The
runtime clones the Plan, validates evidence, completes the item and selects the
earliest pending item whose dependencies are satisfied in that candidate. If the
Plan is active and such an item exists, it starts that item before publishing.
Both changes use one optimistic revision and one persistence operation. Unknown
evidence, stale revision or candidate validation failure publishes neither change.
The existing completion and start events share that revision; observers see the
whole committed candidate, never a transient Plan between those item changes.
If all items are terminal-success, the Plan completes without starting another
item. If no item is ready, it remains without a new active item. A blocked Plan
is never implicitly resumed. Explicit start remains for an idle Plan after other
lifecycle operations; it is not the ordinary completion path. Snapshot refresh
still occurs only at the next model boundary, and dependent tool calls must not
share a batch. No new execution, approval or restart authority is introduced.

## Agent Projection

Each turn receives only the active slice:

- objective and plan revision;
- current item and its acceptance text;
- incomplete direct dependencies;
- unresolved blockers;
- remaining item titles and aggregate progress;
- evidence added since the previous turn.

Completed history is available through the plan read operation. It is not
repeated in every prompt. The projection is a typed context fragment, has an
independent 2,000-character hard limit and is rebuilt after compaction. Each
run records the last projected plan revision, so later turns include only
evidence added after that revision.

Before tool withdrawal, each of the last configured finalization-attempt count
of tool-enabled turns projects the exact applicable active Plan's current
revision and acceptance with a closure reminder. This request-only reminder is
independent of optional step-count disclosure. It does not extend the run budget,
consume a finalization retry, mutate the Plan, admit effects or mark success.
The final text-only turn retains the ordinary completion barrier; missing evidence
must remain partial or explicitly blocked, never automatically completed.

The provider prompt keeps lifecycle guidance for as long as plan transition
tools are exposed. Before creation it explains the one atomic create step.
After creation it states that the existing plan is authoritative, forbids a
second create call, and tells the Agent to complete the active item with exact
evidence; completion advances to the earliest ready item in the same transaction.
The returned revision and active item are authoritative for the next model turn.
Do not issue a separate start for that automatically activated item. Removing the create tool
must not also remove the instructions needed to close the active plan.
Creation therefore changes the current turn menu atomically: it removes
`programming_plan_create`, exposes every authorized Plan lifecycle operation,
and, outside read-only Plan Mode, exposes the execution tools. A lifecycle tool
present in the provider request must remain executable against that same menu;
schema advertisement without runtime availability is a contract violation.
The textual prompt and native provider schemas derive from the same
session-filtered turn menu. Neither may consult the global registry after a
Session has narrowed its advertised tools.

Both contracts are rebuilt for every request from the current execution Session.
A tool mutation on one turn can change the next turn's menu, Plan revision and
active item, so a system-tools message prepared before the run is only a template,
not an immutable provider contract. The canonical Session is the sole authority
for durable Plan, Goal, note and workflow state. Stateful tools receive that
Session explicitly. The execution Session is a transient policy copy that owns
only the current provider tool menu and approval policy; after every successful
tool call its metadata is replaced from the canonical Session. Synchronization in
the opposite direction is forbidden because a stale execution copy can erase the
state the tool just committed. Plan context and the completion barrier always read
the canonical Session directly.

The provider tool menu is never durable Session state. Current writers omit it,
and the sole current Session reader rejects a persisted menu instead of stripping,
migrating or silently repairing an obsolete record.

An applicable `active` or `blocked` plan is a completion barrier. Tool-free prose
while a plan is active is progress, not a final answer. The runtime may issue a
bounded request-only finalization instruction only when another turn can still
advertise the Plan lifecycle tools. A blocked plan stops with
`work-plan-blocked`; an active plan that cannot be closed within the bounded
attempts stops with `active-plan-unclosed`. A terminal plan permits ordinary Agent
completion.

## Per-Run Authority And Goal Continuation

Automatic Goal continuation is a runtime reminder, not new user authorization.
The current user's constraints remain effective after every natural model stop;
a bounded inspection request must not become a Goal/Plan/note mutation merely
because its selected Goal remains active. Continuation guidance must explicitly
preserve those constraints and may request lifecycle changes only when authorized.

Only a natural model stop (no tool calls and no parse error) consumes an
automatic Goal continuation slot. Ordinary tool turns and protocol recovery
already continue through the Agent loop; they emit no Goal reminder, consume
no Goal slot and cannot report continuation-budget exhaustion. After an actual
natural stop the existing finite budget, scope checks and owned attention
publication remain unchanged. This reminder does not itself complete a Goal.

A caller may supply `:disabled-tools` to `che-agent-start` as a proper list of
non-nil, non-keyword tool symbols. The list only narrows the resolved Session and
profile policy. It is unioned with existing exclusions on a private execution
Session, removed from the advertised menu, and enforced by the ordinary tool
execution gate. Malformed restrictions fail before model dispatch or Task effects.
There is no natural-language scope classifier: callers must provide structured
restrictions when deterministic enforcement is required. A caller can also omit
`:followup-fn` to make its scoped run finish without automatic Goal continuation.

When `programming_goal_progress` is excluded, built-in Task creation must not
implicitly link the Task into the Goal, and the UI must not mutate Goal attention
on terminal events. Task tracking and terminal evidence remain independent.
Callers restricting all Goal writes must omit automatic Goal follow-up, including
its budget-exhaustion attention mutation.

Restrictions apply with or without a profile, never alter canonical Session
policy, and remain in the existing frozen capability policy across synchronization
and refresh. Restart must reproduce the same restricted capability snapshot; a
caller that omits the restrictions fails the existing drift check rather than
resuming with broader authority. They grant no tools or approval authority.
Neither an empty caller list nor a later lifecycle transition clears inherited exclusions. This
extends run configuration without a second durable policy record or mode.

## Recovery

Goal and Plan lifecycle mutations persist only their Session state projection.
For an existing journal they append one complete state snapshot through the
Session state writer, preserving all previous message bytes. They must not
re-encode or rewrite message history. The latest complete state remains the
restart authority; missing journals use the Session writer's initial-save rule.
Durability still precedes lifecycle publication. This removes history-sized
synchronous work without changing revisions, evidence checks or recovery rules;
it does not by itself make state encoding and disk I/O asynchronous.

Plans are atomically persisted and load without starting work. A plan saved
with an `in-progress` item after process restart loads as `blocked` with reason
`interrupted`; it requires explicit resume. Completed evidence remains linked.
Every inexact durable record fails before mutation. A Session without a work
plan remains readable and may create one through the current lifecycle.

Restart recovery is an explicit lifecycle mutation, never a side effect of a
read. Context projection, capability facts, diagnostics, tools and native UI
must return the selected durable revision without changing it. The Agent loop
applies recovery before freezing the first executable capability snapshot. If a
restored run already has a snapshot, recovery declares an exact `plan` refresh
before replacement; unrelated drift remains fail-closed. Recovery records the
bounded `plan-item-blocked` transition and, when replacing an existing snapshot,
the `capability-snapshot-replaced` event with reason `run-recovery`. A first tool
call must not be sacrificed merely to make restart recovery visible.

An admitted normal follow-up owned by the active task appends one new pending
item after every leaf of the existing plan DAG. The append preserves all prior
item IDs, statuses, dependencies, evidence and the current item. Its metadata
links the requirement intake and source input IDs. Replaying the same intake is
idempotent; another task or session cannot append to the plan. Because this is
an authorized future-tail change rather than external drift, the active run
records a one-field capability refresh for `plan` before its next request. The
current in-flight request and atomic item are not preempted.

## Native Chat UI

The chat buffer shows a compact, unframed one-line progress projection directly
above the input area while a plan exists. The line contains current step/total
and title. Runtime facts that do not exist are omitted rather than guessed.

`TAB` or mouse-1 toggles a native folded detail region listing status, title and
blocker reason. Familiar fixed-width glyphs and faces distinguish completed,
active, pending and blocked items. Long CJK titles and paths wrap without
changing the width of controls. A text terminal receives plain glyph fallbacks.

Rendering rules:

- update the existing plan region instead of appending a new one;
- preserve input point and mark;
- preserve every non-following window's `window-start`;
- a window already following the bottom scrolls only by the minimum required;
- no recenter, overlay leak, timer per event or full transcript redraw;
- UI fold state is buffer-local and never changes durable plan state.

The request panel and task detail view may show the same public projection but
cannot become separate sources of plan truth.

## Events And Trace

The session wire records bounded `plan-created`, `plan-updated`,
`plan-requirement-appended`,
`plan-item-started`, `plan-item-completed`, `plan-item-blocked`,
`plan-item-skipped`, `plan-resumed`, `plan-cancelled`, `plan-completed` and
`plan-revision-conflict` events. The Agent loop additionally records
`work-plan-finalization` when it retries closure or stops at the completion
barrier. Payloads contain IDs, revisions, status and bounded facts, never objective
or output bodies. Derived Trace can report these transitions and refusals without
maintaining a second plan store.

## Acceptance

- every non-simple fixture has an active plan before its first governed action;
- completion preserves known evidence, activates the earliest ready next item
  in one revision and one persisted state, and emits both events after publication;
- unknown evidence and stale completion cannot activate a successor, while
  final completion and blocked Plans preserve their existing barriers;
- illegal transitions, cycles, dual active items, stale revisions and
  evidence-free completion are refused without durable mutation;
- cancel, restart, compaction, repair and child tasks preserve plan identity,
  current item and evidence;
- context, UI and diagnostic reads never mutate a plan revision, and restart
  recovery completes before the first capability snapshot and tool preflight;
- an incorporated normal Input extends the existing DAG leaves without
  changing any prior item, while a queued follow-up acquires no active task or
  plan ownership;
- an exact append retry creates no second item or revision, and cross-task
  append fails without mutation;
- UI and public API always show the same revision and status;
- textual tool guidance and native provider schemas expose the same current menu
  after every Plan transition;
- a stateful tool writes the canonical Session, the execution Session observes the
  committed metadata before the next request, and stale execution metadata can
  never overwrite canonical state;
- an applicable Task-owned or unassigned active/blocked plan can never produce
  a completed Agent run, while a terminal plan can complete normally;
- 1,000 consecutive updates move neither input point nor user scroll position
  and leave no timers or overlays behind;
- the active plan projection uses at most 5% of median input tokens on the
  large-task fixture;
- canonical tests pass with zero unexpected results.

## Verification Record

- plan contract and recovery: 16 focused tests;
- native UI stability: 3 focused tests, including 1,000 updates;
- Agent gate and request-only projection: 2 focused tests;
- completion barrier, dynamic tool contract and canonical-state synchronization:
  focused unit and full live-tool-path regressions;
- programming profile surface: capability-pack regression coverage;
- canonical suite: 1,894/1,894 passing after the canonical-state authority fix.

## Native Goal Creation Arguments

The programming Goal creation tool takes native JSON `criteria` objects rather
than JSON encoded inside a string. Each criterion requires a nonempty `title`;
optional `id` is nonempty and optional `required` is boolean. No other input
fields are accepted. The runtime owns pending status and empty evidence. Optional
`constraints`, `non_goals` and `sources` are native string arrays. The old
`*_json` argument names are removed without migration or alternate decoding.
This changes only the provider/tool boundary, not persisted Goal records, scoped
evidence, deterministic completion or human-owned Goal control.

## Goal Attention Idempotence

Repeating the same attention reason on an active scoped Goal is a no-op.
It must not advance the optimistic revision, rewrite the session or emit a
second budget-exhausted event. A distinct reason remains a durable mutation.
This preserves the revision observed by a tool while an exhausted continuation
callback is evaluated again; actual concurrent mutations still reject stale writes.
